// SLDP pilot: send the weekly summary e-mails (run by .github/workflows/weekly-digest.yml).
//
//   node tools/send_digest.mjs <dashboard.json>
//
// Each e-mail has the short summary as its body. The pilot e-mail attaches the Weekly Progress
// Report (tools/report/build_progress_report.py) and the detailed NMEP report (build_report.py);
// facility e-mails attach their facility report. Needs python3 with weasyprint and matplotlib.
//
// Environment (GitHub secrets, never written in the repository):
//   SMTP_USER          Gmail address the e-mails are sent from
//   SMTP_APP_PASSWORD  Gmail app password for that address (not the normal password)
//   DIGEST_RECIPIENTS  JSON, for example
//                      {"pilot": ["a@example.com", "b@example.com"],
//                       "facilities": {"GA0403": ["staff@example.com"], "GA0201": ["x@example.com"]}}
//                      "pilot" receives the whole-pilot report; each facility list receives
//                      a report with that facility's figures only.
//   ONLY_TO            optional: send every report to this one address instead (for a test run)
//   DRY_RUN            "true": build the reports and print who would get them, send nothing
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { execFileSync } from "node:child_process";
import nodemailer from "nodemailer";
import { buildSummary, DASHBOARD_URL } from "./weekly_summary.mjs";

const D = JSON.parse(fs.readFileSync(process.argv[2], "utf8"));
const R = JSON.parse(process.env.DIGEST_RECIPIENTS || "{}");
const only = (process.env.ONLY_TO || "").trim(), dry = (process.env.DRY_RUN || "").toLowerCase() === "true";
const user = process.env.SMTP_USER, pass = process.env.SMTP_APP_PASSWORD;
if (!dry && (!user || !pass)) { console.error("SMTP_USER and SMTP_APP_PASSWORD secrets are required."); process.exit(1); }

const labels = Object.fromEntries(D.facilities.code.map((c, i) => [c, D.facilities.label[i]]));
const jobs = [];
// The programme leads' weekly e-mail now goes out with the district reports (tools/send_district.mjs);
// this script sends the pilot e-mail only when SKIP_PILOT is not "true" (kept for a manual run).
const skipPilot = (process.env.SKIP_PILOT || "").toLowerCase() === "true";
if (!skipPilot && ((R.pilot || []).length || only)) jobs.push({ to: R.pilot || [], codes: [] });
for (const [code, to] of Object.entries(R.facilities || {})) {
  if (!labels[code]) { console.warn(`Unknown facility code ${code} in DIGEST_RECIPIENTS; skipped.`); continue; }
  if ((to || []).length) jobs.push({ to, codes: [code] });
}
if (!jobs.length) { console.log("No recipients configured; nothing to send."); process.exit(0); }

const tx = dry ? null : nodemailer.createTransport({ service: "gmail", auth: { user, pass } });
const wkLabel = iso => new Date(iso + "T00:00:00Z").toLocaleDateString("en-GB", { day: "numeric", month: "short", year: "numeric", timeZone: "UTC" });
const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "sldp-report-"));
const pdfFor = codes => {
  const tag = codes.length ? codes[0] : "pilot", out = path.join(tmp, `${tag}.pdf`);
  execFileSync("python3", [path.join("tools", "report", "build_report.py"), process.argv[2], out, ...codes], { stdio: "inherit" });
  return out;
};
const slug = s => s.replace(/[^A-Za-z0-9]+/g, "_").replace(/^_|_$/g, "");
let sent = 0;
for (const j of jobs) {
  const s = buildSummary(D, j.codes);
  const subject = `SLDP weekly summary${j.codes.length ? ": " + labels[j.codes[0]] : " (all facilities)"}, week of ${wkLabel(s.week)}`;
  const to = only ? [only] : j.to;
  const text = `${subject}\n\n${j.codes.length ? "The facility report is attached as a PDF." : "Attached: the Weekly Progress Report (start here) and the detailed NMEP SLDP Pilot Monitoring Report."} This automated weekly summary is best read as HTML. Open the dashboard: ${DASHBOARD_URL}\nCounts only: no patient names, phone numbers or IDs.`;
  const pdf = pdfFor(j.codes);
  const fname = `NMEP_SLDP_${j.codes.length ? "Facility_Report_" + slug(labels[j.codes[0]]) : "Pilot_Monitoring_Report_detailed"}_${D.meta.today}.pdf`;
  const attachments = [{ filename: fname, path: pdf, contentType: "application/pdf" }];
  if (!j.codes.length) {   // the pilot e-mail leads with the Weekly Progress Report; the detailed report follows as an annex
    const prog = path.join(tmp, "progress.pdf");
    const args = [path.join("tools", "report", "build_progress_report.py"), process.argv[2], prog,
                  "--ratings=history/district_ratings.json", "--replies=config/director_replies.csv", "--history=history/pilot_progress.json"];
    if (!dry && !only) args.push("--history-out=history/pilot_progress.json");
    execFileSync("python3", args, { stdio: "inherit" });
    attachments.unshift({ filename: `NMEP_SLDP_Weekly_Progress_Report_${D.meta.today}.pdf`, path: prog, contentType: "application/pdf" });
  }
  if (dry) { console.log(`[dry run] ${subject} -> ${to.length} recipient(s), attachments ${attachments.map(x => `${x.filename} (${fs.statSync(x.path).size} bytes)`).join(", ")}`); continue; }
  await tx.sendMail({ from: `"SLDP dashboard (automated)" <${user}>`, to: to.join(", "), subject, text, html: s.html,
                      attachments });
  console.log(`sent: ${subject} -> ${to.length} recipient(s)`); sent++;
  if (only) break;   // test mode: one e-mail is enough
}
console.log(dry ? "dry run finished" : `${sent} e-mail(s) sent`);
