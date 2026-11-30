// SLDP pilot: send the weekly summary e-mails (run by .github/workflows/weekly-digest.yml).
//
//   node tools/send_digest.mjs <dashboard.json>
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
import nodemailer from "nodemailer";
import { buildSummary, DASHBOARD_URL } from "./weekly_summary.mjs";

const D = JSON.parse(fs.readFileSync(process.argv[2], "utf8"));
const R = JSON.parse(process.env.DIGEST_RECIPIENTS || "{}");
const only = (process.env.ONLY_TO || "").trim(), dry = (process.env.DRY_RUN || "").toLowerCase() === "true";
const user = process.env.SMTP_USER, pass = process.env.SMTP_APP_PASSWORD;
if (!dry && (!user || !pass)) { console.error("SMTP_USER and SMTP_APP_PASSWORD secrets are required."); process.exit(1); }

const labels = Object.fromEntries(D.facilities.code.map((c, i) => [c, D.facilities.label[i]]));
const jobs = [];
if ((R.pilot || []).length || only) jobs.push({ to: R.pilot || [], codes: [] });
for (const [code, to] of Object.entries(R.facilities || {})) {
  if (!labels[code]) { console.warn(`Unknown facility code ${code} in DIGEST_RECIPIENTS; skipped.`); continue; }
  if ((to || []).length) jobs.push({ to, codes: [code] });
}
if (!jobs.length) { console.log("No recipients configured; nothing to send."); process.exit(0); }

const tx = dry ? null : nodemailer.createTransport({ service: "gmail", auth: { user, pass } });
const wkLabel = iso => new Date(iso + "T00:00:00Z").toLocaleDateString("en-GB", { day: "numeric", month: "short", year: "numeric", timeZone: "UTC" });
let sent = 0;
for (const j of jobs) {
  const s = buildSummary(D, j.codes);
  const subject = `SLDP weekly summary${j.codes.length ? ": " + labels[j.codes[0]] : " (all facilities)"}, week of ${wkLabel(s.week)}`;
  const to = only ? [only] : j.to;
  const text = `${subject}\n\nThis automated weekly summary is best read as HTML. Open the dashboard: ${DASHBOARD_URL}\nCounts only: no patient names, phone numbers or IDs.`;
  if (dry) { console.log(`[dry run] ${subject} -> ${to.length} recipient(s)`); continue; }
  await tx.sendMail({ from: `"SLDP dashboard (automated)" <${user}>`, to: to.join(", "), subject, text, html: s.html });
  console.log(`sent: ${subject} -> ${to.length} recipient(s)`); sent++;
  if (only) break;   // test mode: one e-mail is enough
}
console.log(dry ? "dry run finished" : `${sent} e-mail(s) sent`);
