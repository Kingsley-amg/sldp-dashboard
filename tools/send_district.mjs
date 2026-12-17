// SLDP pilot: send the weekly District Monitoring Report to each District Health Director
// (run by .github/workflows/district-report.yml every Monday morning). Separate from the
// weekly digest: its own workflow, its own recipient secret, its own e-mails.
//
//   node tools/send_district.mjs <dashboard.json> <queue.json> <history.json>
//
// Each Director receives one e-mail with their district's PDF attached
// (tools/report/build_district_report.py). The addresses in "cc" are not copied on those;
// they receive one combined e-mail with the Weekly Progress Report and every district's PDF
// (this replaces their separate weekly digest), and they are Reply-To on the Directors' e-mails.
// The PDF lists Patient IDs and due dates for follow-up but no names or phone numbers.
// The first report ever sent is marked as the baseline. Each week's red/amber/green ratings
// are added to <history.json> so the next report can count "weeks flagged".
//
// Environment (GitHub secrets):
//   SMTP_USER, SMTP_APP_PASSWORD   the Gmail account the e-mails are sent from
//   DISTRICT_RECIPIENTS  JSON:
//     {"districts": {"Ga East": {"name": "Dr. Maame Yaa Essel", "to": ["..."], "cc": ["facility lead", ...]}, ...},
//      "cc": ["kingsley@...", "boateng@..."]}
//   ONLY_TO   optional: send one district report to this address only (test), history unchanged
//   DRY_RUN   "true": build the reports and print who would get them, send nothing
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { execFileSync } from "node:child_process";
import nodemailer from "nodemailer";
import { buildSummary, DASHBOARD_URL } from "./weekly_summary.mjs";

const [dashFile, queueFile, histFile] = process.argv.slice(2);
const D = JSON.parse(fs.readFileSync(dashFile, "utf8"));
const R = JSON.parse(process.env.DISTRICT_RECIPIENTS || "{}");
const only = (process.env.ONLY_TO || "").trim(), dry = (process.env.DRY_RUN || "").toLowerCase() === "true";
const user = process.env.SMTP_USER, pass = process.env.SMTP_APP_PASSWORD;
const districts = R.districts || {}, cc = R.cc || [];
if (!Object.keys(districts).length) { console.log("No district recipients configured; no district reports sent."); process.exit(0); }
if (!dry && (!user || !pass)) { console.error("SMTP_USER and SMTP_APP_PASSWORD secrets are required."); process.exit(1); }

const known = new Set(D.facilities.district);
const hist = fs.existsSync(histFile) ? JSON.parse(fs.readFileSync(histFile, "utf8")) : { weeks: {} };
const today = new Date(D.meta.today + "T00:00:00Z");
const monday = new Date(today.getTime() - ((today.getUTCDay() + 6) % 7) * 864e5).toISOString().slice(0, 10);
const baseline = !Object.keys(hist.weeks || {}).filter(w => w < monday).length;   // no earlier week on record
const keepHistory = !dry && !only;
const wk = new Date(monday + "T00:00:00Z").toLocaleDateString("en-GB", { day: "numeric", month: "long", year: "numeric", timeZone: "UTC" });
const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "sldp-district-"));
const tx = dry ? null : nodemailer.createTransport({ service: "gmail", auth: { user, pass } });
const slug = s => s.replace(/[^A-Za-z0-9]+/g, "_").replace(/^_|_$/g, "");

let sent = 0; const done = [];
for (const [district, r] of Object.entries(districts)) {
  if (!known.has(district)) { console.warn(`Unknown district "${district}" in DISTRICT_RECIPIENTS; skipped.`); continue; }
  const to = only ? [only] : (r.to || []);
  const dcc = only ? [] : (r.cc || []);   // the district's facility leads, copied on the Director's e-mail
  if (!to.length) continue;
  const pdf = path.join(tmp, `${slug(district)}.pdf`);
  const args = [path.join("tools", "report", "build_district_report.py"), dashFile, queueFile, district, pdf, `--director=${r.name || ""}`, `--history=${histFile}`];
  if (baseline) args.push("--baseline");
  if (keepHistory) args.push(`--history-out=${histFile}`);
  execFileSync("python3", args, { stdio: "inherit" });

  const subject = `SLDP Pilot: District Monitoring Report, ${district}, ${baseline ? "baseline report" : "week of " + wk}`;
  const fname = `NMEP_SLDP_District_Report_${slug(district)}_${D.meta.today}.pdf`;
  const text = [
    `Dear ${r.name || "District Health Director"},`, "",
    `Please find attached the ${baseline ? "first (baseline)" : "weekly"} SLDP pilot monitoring report for ${district}, sent on behalf of Dr. Paul Boateng, Deputy Programme Manager, National Malaria Elimination Programme.`, "",
    "Page 1 lists the actions we ask the facilities in your district to take this week, with deadlines. Section 2 shows enrolment against the targets, and Section 6 lists the patients whose safety follow-up is due or overdue, by Patient ID (no names or phone numbers).", "",
    ...(dcc.length ? ["Facility leads copied on this e-mail: please act on the items listed for your facility, and enter any missing forms in Kobo by the dates given.", ""] : []),
    "This report is generated automatically every Monday from the pilot's KoboToolbox data. Please reply to this e-mail with any questions.", "",
    "Kind regards,", "Kingsley Amegah", "Data Scientist, Monitoring & Evaluation",
  ].join("\n");
  if (dry) { console.log(`[dry run] ${subject} -> to ${to.length}, cc ${dcc.length}, attachment ${fname} (${fs.statSync(pdf).size} bytes)`); done.push({ district, name: r.name || "", to, dcc, fname, pdf }); continue; }
  await tx.sendMail({ from: `"Kingsley Amegah (NMEP SLDP Pilot)" <${user}>`, to: to.join(", "), cc: dcc.length ? dcc.join(", ") : undefined,
                      replyTo: [...new Set([user, ...(only ? [] : cc)])].join(", "), subject, text, attachments: [{ filename: fname, path: pdf, contentType: "application/pdf" }] });
  console.log(`sent: ${subject} -> ${to.length} recipient(s), cc ${dcc.length} facility lead(s)`); sent++;
  done.push({ district, name: r.name || "", to, dcc, fname, pdf });
  if (only) break;   // test mode: one district report is enough
}
// One combined e-mail to the programme leads: the Weekly Progress Report first, then every
// district's PDF, with the weekly summary as the body. This replaces their separate weekly digest.
if (done.length && cc.length && !only) {
  const prog = path.join(tmp, "progress.pdf");
  const pargs = [path.join("tools", "report", "build_progress_report.py"), dashFile, prog,
                 `--ratings=${histFile}`, "--replies=config/director_replies.csv", "--history=history/pilot_progress.json"];
  if (keepHistory) pargs.push("--history-out=history/pilot_progress.json");
  execFileSync("python3", pargs, { stdio: "inherit" });
  const sm = buildSummary(D, []);
  const subject = `SLDP Pilot: Weekly Progress Report and District Monitoring Reports, ${baseline ? "baseline" : "week of " + wk}`;
  const lines = [`Attached: the Weekly Progress Report (start here) and the ${done.length} District Monitoring Reports sent to the District Health Directors this morning.`, "",
    ...done.map(d => `- ${d.district}: sent to ${d.name || "the Director"} (${d.to.join(", ")})${d.dcc.length ? `, with ${d.dcc.length} facility lead${d.dcc.length > 1 ? "s" : ""} in copy` : ""}`), "",
    "Directors' replies come to both of you (Reply-To). When one arrives, add a line to config/director_replies.csv so it shows in the Weekly Progress Report.",
    `Dashboard: ${DASHBOARD_URL}`, "", "Kingsley Amegah", "Data Scientist, Monitoring & Evaluation"];
  const esc = t => t.replace(/&/g, "&amp;").replace(/</g, "&lt;");
  const html = `<div style="font-family:Arial,sans-serif;font-size:14px;color:#1D2733;margin-bottom:16px">${lines.map(l => l ? `<div>${esc(l)}</div>` : "<br/>").join("")}</div><hr/>` + sm.html;
  const attachments = [{ filename: `NMEP_SLDP_Weekly_Progress_Report_${D.meta.today}.pdf`, path: prog, contentType: "application/pdf" },
                       ...done.map(d => ({ filename: d.fname, path: d.pdf, contentType: "application/pdf" }))];
  if (dry) console.log(`[dry run] ${subject} -> ${cc.length} recipient(s), ${attachments.length} attachments: ${attachments.map(x => x.filename).join(", ")}`);
  else {
    await tx.sendMail({ from: `"Kingsley Amegah (NMEP SLDP Pilot)" <${user}>`, to: cc.join(", "), subject, text: lines.join("\n"), html, attachments });
    console.log(`sent: ${subject} -> ${cc.length} recipient(s), ${attachments.length} attachments`);
  }
}
console.log(dry ? "dry run finished" : `${sent} district report(s) sent${keepHistory ? "; ratings saved to " + histFile : ""}`);
