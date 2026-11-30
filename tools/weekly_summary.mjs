// SLDP pilot: weekly summary built from the public dashboard data (aggregates only).
//
//   node tools/weekly_summary.mjs <dashboard.json> <out.html> [FACILITY_CODE ...]
//
// With no facility codes the summary covers the whole pilot; with codes it covers only
// those facilities (used for the facility e-mails). The same HTML is published as
// docs/data/summary.html for the dashboard's "Weekly summary" button and is the body of
// the weekly e-mail digest. It never contains names, phone numbers or patient IDs,
// because dashboard.json does not.
import fs from "node:fs";

export const DASHBOARD_URL = "https://kingsley-amg.github.io/sldp-dashboard/";

const rows = t => { if (!t || !Object.keys(t).length) return []; const k = Object.keys(t);
  if (!Array.isArray(t[k[0]])) { const o = {}; k.forEach(c => o[c] = t[c]); return [o]; }   // a one-row table arrives as plain values
  const n = t[k[0]].length, out = []; for (let i = 0; i < n; i++) { const o = {}; k.forEach(c => o[c] = t[c][i]); out.push(o); } return out; };
const sum = (a, k = "n") => a.reduce((s, r) => s + (+r[k] || 0), 0);
const pct = (x, n) => n ? 100 * x / n : null;
const fmtP = v => v == null ? "–" : v.toFixed(v >= 99.95 || v === 0 ? 0 : 1) + "%";
const fmtN = v => v == null ? "–" : Number(v).toLocaleString("en-GB");
const esc = s => String(s ?? "").replace(/[&<>"]/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c]));
const addDays = (iso, d) => { const t = new Date(iso + "T00:00:00Z"); t.setUTCDate(t.getUTCDate() + d); return t.toISOString().slice(0, 10); };
const monday = iso => { const t = new Date(iso + "T00:00:00Z"); t.setUTCDate(t.getUTCDate() - (t.getUTCDay() + 6) % 7); return t.toISOString().slice(0, 10); };
const dlab = iso => new Date(iso + "T00:00:00Z").toLocaleDateString("en-GB", { day: "numeric", month: "short", timeZone: "UTC" });
const pilotStartOf = D => D.meta.pilot_start;
const daysBetween = (a, b) => Math.round((new Date(b + "T00:00:00Z") - new Date(a + "T00:00:00Z")) / 864e5);

export function buildSummary(D, codes = null) {
  const fac = rows(D.facilities).filter(f => f.code !== "unknown");
  const scope = new Set(codes && codes.length ? codes : fac.map(f => f.code).concat("unknown"));
  const F = k => rows(D[k]).filter(r => scope.has(r.f));
  const facs = fac.filter(f => scope.has(f.code));
  const title = codes && codes.length ? facs.map(f => f.label).join(", ") : "All pilot facilities";
  const today = D.meta.today, w1 = addDays(monday(today), -7), w0 = addDays(w1, -7);   // last complete week, and the week before
  const reg = F("reg"), cw = F("contacts_week"), ev = F("ev"), subs = F("subs_week");
  const wk = (a, w, k = "n") => sum(a.filter(r => r.w === w), k);
  const cov = w => pct(wk(reg, w, "given"), wk(reg, w, "pf")), dot = w => pct(wk(reg, w, "dot"), wk(reg, w, "given"));
  const cmp = [
    ["Patients registered", wk(reg, w1, "registered"), wk(reg, w0, "registered"), "n", true],
    ["Primaquine given", wk(reg, w1, "given"), wk(reg, w0, "given"), "n", true],
    ["SLDP coverage (of Pf cases)", cov(w1), cov(w0), "p", true],
    ["Doses directly observed (DOT)", dot(w1), dot(w0), "p", true],
    ["Enrolled in CEM", wk(reg, w1, "enrolled"), wk(reg, w0, "enrolled"), "n", true],
    ["CEM contacts completed", sum(cw.filter(r => r.w === w1 && r.done)), sum(cw.filter(r => r.w === w0 && r.done)), "n", true],
    ["Adverse events recorded", wk(ev, w1), wk(ev, w0), "n", null],
    ["Serious adverse events", sum(ev.filter(r => r.w === w1 && r.serious)), sum(ev.filter(r => r.w === w0 && r.serious)), "n", false],
    ["Forms submitted", wk(subs, w1), wk(subs, w0), "n", true]];
  const arrow = (a, b, up) => { if (a == null || b == null || a === b) return "<span style='color:#888'>no change</span>";
    const d = a - b, good = up == null ? null : (d > 0) === up, col = good == null ? "#555" : good ? "#1a7f37" : "#c0392b";
    return `<span style="color:${col}">${d > 0 ? "▲" : "▼"} ${Number.isInteger(d) ? Math.abs(d) : Math.abs(d).toFixed(1) + " pts"}</span>`; };

  // Snapshot today
  const q = F("queue"), fu = F("fu"), ex = F("exits"), dq = F("dq"), act = new Map(F("fac_activity").map(r => [r.f, r])), sf = F("safety");
  const overdue = sum(q.filter(r => r.status === "Overdue")), dueNow = sum(q.filter(r => r.status === "Due now")), up7 = sum(q.filter(r => r.status === "Upcoming (7 days)"));
  const missed = sum(fu.filter(r => r.status === "Missed")), ltfu = sum(ex.filter(r => String(r.status).startsWith("Meets LTFU")));
  const noD0 = sum(F("consent").filter(r => r.consent === "No Day 0 form yet"));
  const hbd = sum(sf, "hb_drop"), sae = sum(ev.filter(r => r.serious));
  const quiet = facs.filter(f => act.get(f.code) && daysBetween(act.get(f.code).last, today) >= 7), never = facs.filter(f => !act.get(f.code));
  const alerts = [];
  if (overdue || dueNow) alerts.push(["b", `${fmtN(overdue)} contact(s) overdue and ${fmtN(dueNow)} due now. Work through the Patient queue (password page).`]);
  if (noD0) alerts.push(["b", `${fmtN(noD0)} CEM participant(s) enrolled in Form 1 with no Day 0 CEM form yet.`]);
  if (sae) alerts.push(["b", `${fmtN(sae)} serious adverse event(s) recorded in total. Check each has been reported.`]);
  if (hbd) alerts.push(["b", `${fmtN(hbd)} participant(s) with a fall in Hb of 2 g/dL or more between Day 0 and Day 3.`]);
  if (missed) alerts.push(["w", `${fmtN(missed)} scheduled contact(s) missed.`]);
  if (ltfu) alerts.push(["w", `${fmtN(ltfu)} participant(s) meet the loss-to-follow-up definition but are not closed in Form 2.`]);
  if (quiet.length) alerts.push(["w", `No data for 7 days or more from: ${quiet.map(f => `${f.label} (${daysBetween(act.get(f.code).last, today)} days)`).join(", ")}.`]);
  if (never.length && never.length < facs.length) alerts.push(["w", `${never.length} of ${facs.length} facilities have not sent any data yet.`]);
  if (!alerts.length) alerts.push(["g", "Nothing needs attention this week."]);

  // Indicators (cumulative). Whole pilot: the dashboard's own target table. Facility: computed here.
  let targets;
  const tt = (D.analysis || []).find(a => a.id === "t_targets");
  if (!(codes && codes.length) && tt && tt.table) targets = tt.table.rows.map(r => ({ ind: r[0], target: r[1], val: r[2], nN: r[3], st: r[5] }));
  else {
    const R = reg, cs = F("consent"), U = fu.filter(r => ["Completed", "Due now", "Overdue", "Missed"].includes(r.status));
    const p = (ind, target, x, n, thr) => { const v = pct(x, n); return { ind, target, val: fmtP(v), nN: `${fmtN(x)} / ${fmtN(n)}`, st: v == null ? "No data" : n < 30 ? "Too early" : v >= thr ? "Met" : "Not met" }; };
    targets = [p("SLDP coverage (of Pf cases)", "above 80%", sum(R, "given"), sum(R, "pf"), 80),
      p("DOT compliance", "above 95%", sum(R, "dot"), sum(R, "given"), 95),
      p("Pre-screening compliance", "100%", sum(R, "given_screened"), sum(R, "given"), 100),
      p("Day 0 CEM form done (enrolled in Form 1)", "100%", sum(cs.filter(r => r.consent !== "No Day 0 form yet")), sum(cs), 100),
      p("Scheduled contacts completed", "above 90%", sum(U.filter(r => r.status === "Completed")), sum(U), 90)];
  }
  const stCol = { "Met": "#1a7f37", "On track": "#1a7f37", "Close": "#b7791f", "Not met": "#c0392b", "Behind": "#c0392b", "Too early": "#777", "No data": "#777" };

  const td = "padding:6px 10px;border-bottom:1px solid #e5e5e5;", th = td + "text-align:left;background:#f4f4f2;font-weight:600;";
  const tr = cells => `<tr>${cells.map((c, i) => `<td style="${td}${i ? "text-align:right;" : ""}">${c}</td>`).join("")}</tr>`;
  const head = cols => `<tr>${cols.map((c, i) => `<th style="${th}${i ? "text-align:right;" : ""}">${esc(c)}</th>`).join("")}</tr>`;
  const table = (cols, body) => `<table style="border-collapse:collapse;width:100%">${head(cols)}${body.join("")}</table>`;
  const h2 = t => `<h2 style="font-size:16px;margin:22px 0 8px">${esc(t)}</h2>`;

  // CEM enrolment by site against expected by today
  const months = Math.max(0, Math.min(D.meta.protocol.enrol_months, daysBetween(pilotStartOf(D), today) / 30.4375));
  const en = F("enrol_day"), remain = Math.max(0, (D.meta.protocol.enrol_months - months) * 30.4375), d28 = addDays(today, -27);
  const cem = facs.filter(f => f.cem_site).map(f => { const E = en.filter(r => r.f === f.code), n = sum(E), last = sum(E.filter(r => r.d >= d28)), exp = Math.min(f.target_total || 0, (f.target_month || 0) * months);
    return { f, n, exp: Math.round(exp), proj: Math.round(n + last / 28 * remain), tgt: f.target_total || 0 }; });
  // Workload in the next 7 days
  const wl = F("workload"), days7 = Array.from({ length: 7 }, (_, i) => addDays(today, i));
  const wlRows = facs.filter(f => wl.some(r => r.f === f.code)).map(f => [f.label, sum(wl.filter(r => r.f === f.code && r.d === "overdue")), ...days7.map(d => sum(wl.filter(r => r.f === f.code && r.d === d)))]);
  // Safety
  const cemEv = ev.filter(r => r.src === "cem"), spEv = ev.filter(r => r.src === "spont"), expo = sum(F("exposure"));
  // Facility table (all facilities in scope)
  const csAll = F("consent"), lgAll = F("entry_lag");
  const facRows = facs.map(f => { const R = reg.filter(r => r.f === f.code), a = act.get(f.code), st = !a ? "Never reported" : daysBetween(a.last, today) >= 7 ? "Quiet" : "Reporting";
    const C = csAll.filter(r => r.f === f.code), od = sum(q.filter(r => r.f === f.code && r.status === "Overdue"));
    return { f, st, last: a ? dlab(a.last) : "–", reg: sum(R, "registered"), cov: pct(sum(R, "given"), sum(R, "pf")), dot: pct(sum(R, "dot"), sum(R, "given")),
      d0: f.cem_site ? pct(sum(C.filter(r => r.consent !== "No Day 0 form yet")), sum(C)) : null, od: f.cem_site ? od : null, iss: sum(dq.filter(r => r.f === f.code)) }; })
    .sort((x, y) => ({ "Quiet": 0, "Reporting": 1, "Never reported": 2 })[x.st] - ({ "Quiet": 0, "Reporting": 1, "Never reported": 2 })[y.st] || y.reg - x.reg);
  const stc = { "Reporting": "#1a7f37", "Quiet": "#b7791f", "Never reported": "#777" };
  const pilotStart = D.meta.pilot_start;
  const html = `<!DOCTYPE html><html><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>SLDP weekly summary ${esc(today)}</title>
<style>@media print{.noprint{display:none}} body{margin:0}</style></head>
<body style="font-family:Segoe UI,Helvetica,Arial,sans-serif;color:#1f2328;background:#fff;max-width:760px;margin:0 auto;padding:20px;font-size:14px;line-height:1.45">
<div style="font-size:11px;letter-spacing:.08em;text-transform:uppercase;color:#8a6d3b">SLDP pilot, Greater Accra · weekly summary</div>
<h1 style="font-size:22px;margin:4px 0 2px">${esc(title)}</h1>
<div style="color:#555;font-size:13px">Week of ${dlab(w1)} to ${dlab(addDays(w1, 6))} (compared with ${dlab(w0)} to ${dlab(addDays(w0, 6))}) · data as of ${esc(D.meta.pulled_at || D.meta.generated_at)} · pilot start ${esc(pilotStart)}</div>
<p style="margin:12px 0;padding:10px 12px;background:#EAF3F2;border-left:3px solid #0E7C7B;color:#1D2733">The full <b>NMEP SLDP Pilot Monitoring Report</b> (PDF, with narrative, tables and charts) is attached to the e-mail and can also be downloaded from the dashboard.</p>
<p class="noprint" style="margin:12px 0"><a href="${DASHBOARD_URL}data/report.pdf" style="color:#0b5cad">Download the full report (PDF)</a> &nbsp;·&nbsp; <a href="${DASHBOARD_URL}" style="color:#0b5cad">Open the dashboard</a> &nbsp;·&nbsp; <a href="#" onclick="window.print();return false" style="color:#0b5cad">Print or save as PDF</a></p>

<h2 style="font-size:16px;margin:20px 0 8px">Needs attention</h2>
<ul style="padding-left:18px;margin:0">${alerts.map(([l, t]) => `<li style="margin:4px 0;color:${l === "b" ? "#a12a1f" : l === "w" ? "#7a5a10" : "#1a7f37"}">${esc(t)}</li>`).join("")}</ul>

<h2 style="font-size:16px;margin:20px 0 8px">This week compared with last week</h2>
<table style="border-collapse:collapse;width:100%"><tr><th style="${th}">Measure</th><th style="${th}text-align:right">${dlab(w1)} week</th><th style="${th}text-align:right">${dlab(w0)} week</th><th style="${th}text-align:right">Change</th></tr>
${cmp.map(([k, a, b, t, up]) => `<tr><td style="${td}">${esc(k)}</td><td style="${td}text-align:right">${t === "p" ? fmtP(a) : fmtN(a)}</td><td style="${td}text-align:right">${t === "p" ? fmtP(b) : fmtN(b)}</td><td style="${td}text-align:right">${arrow(a, b, up)}</td></tr>`).join("")}</table>

<h2 style="font-size:16px;margin:20px 0 8px">Indicators against targets (since the pilot started)</h2>
<table style="border-collapse:collapse;width:100%"><tr><th style="${th}">Indicator</th><th style="${th}text-align:right">Target</th><th style="${th}text-align:right">Achieved</th><th style="${th}text-align:right">n / N</th><th style="${th}">Status</th></tr>
${targets.map(r => `<tr><td style="${td}">${esc(r.ind)}</td><td style="${td}text-align:right">${esc(r.target)}</td><td style="${td}text-align:right">${esc(r.val)}</td><td style="${td}text-align:right">${esc(r.nN)}</td><td style="${td}color:${stCol[r.st] || "#555"};font-weight:600">${esc(r.st)}</td></tr>`).join("")}</table>
<p style="color:#666;font-size:12px">"Too early" means fewer than 30 patients so far, too few to judge.</p>

<h2 style="font-size:16px;margin:20px 0 8px">Follow-up today</h2>
<table style="border-collapse:collapse;width:100%"><tr><td style="${td}">Contacts overdue</td><td style="${td}text-align:right">${fmtN(overdue)}</td></tr>
<tr><td style="${td}">Due now</td><td style="${td}text-align:right">${fmtN(dueNow)}</td></tr><tr><td style="${td}">Due in the next 7 days</td><td style="${td}text-align:right">${fmtN(up7)}</td></tr>
<tr><td style="${td}">Open data-quality issues</td><td style="${td}text-align:right">${fmtN(sum(dq))}</td></tr></table>

${cem.length ? h2("CEM enrolment against the target") + table(["CEM site", "Enrolled", "Expected by today", "Of expected", "5-month target", "Projected at 5 months"],
  cem.map(r => tr([esc(r.f.label), fmtN(r.n), fmtN(r.exp), fmtP(pct(r.n, r.exp)), fmtN(r.tgt), `${fmtN(r.proj)} (${fmtP(pct(r.proj, r.tgt))})`]))
  .concat(cem.length > 1 ? [tr(["<b>All CEM sites</b>", `<b>${fmtN(sum(cem, "n"))}</b>`, fmtN(sum(cem, "exp")), fmtP(pct(sum(cem, "n"), sum(cem, "exp"))), fmtN(sum(cem, "tgt")), fmtN(sum(cem, "proj"))])] : []))
  + `<p style="color:#666;font-size:12px">Expected by today counts ${months.toFixed(1)} of ${D.meta.protocol.enrol_months} enrolment months from the pilot start (${esc(pilotStart)}). Projection: the pace of the last 28 days continued.</p>` : ""}

${wlRows.length ? h2("Contacts to make in the next 7 days") + table(["Facility", "Before today", ...days7.map(dlab)], wlRows.map(r => tr([esc(r[0]), ...r.slice(1).map(v => v ? fmtN(v) : "·")]))) : ""}

${h2("Safety (since the pilot started)")}${table(["Measure", "Count"], [
  tr(["Adverse events recorded in CEM (Form 2)", fmtN(sum(cemEv))]), tr(["of which serious", fmtN(sum(cemEv.filter(r => r.serious)))]),
  tr(["Reports for patients not in CEM (Form 3 events)", fmtN(sum(spEv))]), tr(["of which serious", fmtN(sum(spEv.filter(r => r.serious)))]),
  tr(["Hb fall of 2 g/dL or more (Day 0 to Day 3)", fmtN(hbd)]), tr(["Inadvertent exposures (for example pregnancy found after treatment)", fmtN(expo)])])}

${h2(facs.length > 1 ? "Facilities" : "Facility")}${table(["Facility", "Status", "Last data", "Registered", "Coverage", "DOT", "Day 0 forms done", "Overdue contacts", "Data issues"],
  facRows.map(r => tr([esc(r.f.label) + (r.f.cem_site ? " <span style='color:#888'>(CEM)</span>" : ""), `<span style="color:${stc[r.st]}">${r.st}</span>`, r.last, fmtN(r.reg), fmtP(r.cov), fmtP(r.dot), r.d0 == null ? "–" : fmtP(r.d0), r.od == null ? "–" : fmtN(r.od), fmtN(r.iss)])))}

${dq.length ? h2("Open data-quality issues") + table(["Check", "Records"], [...new Set(dq.map(r => r.check))].map(c => tr([esc(c), fmtN(sum(dq.filter(r => r.check === c)))]))) : ""}

<p style="color:#777;font-size:12px;margin-top:24px;border-top:1px solid #e5e5e5;padding-top:10px">This is an automated summary from the SLDP pilot monitoring dashboard, sent every week. It contains counts only: no patient names, phone numbers or IDs. Names and phone numbers are in the password-protected Patient queue on the dashboard.</p>
</body></html>`;
  return { html, title, week: w1 };
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const [, , inp, out, ...codes] = process.argv;
  if (!inp || !out) { console.error("usage: node tools/weekly_summary.mjs <dashboard.json> <out.html> [FACILITY_CODE ...]"); process.exit(2); }
  const D = JSON.parse(fs.readFileSync(inp, "utf8"));
  const s = buildSummary(D, codes);
  fs.writeFileSync(out, s.html);
  console.log(`wrote ${out} (${s.title}, week of ${s.week})`);
}
