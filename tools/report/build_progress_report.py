"""
NMEP SLDP pilot: Weekly Pilot Progress Report (PDF) for the programme leads.

    python3 tools/report/build_progress_report.py <dashboard.json> <out.pdf>
        [--sample] [--ratings=history/district_ratings.json] [--replies=config/director_replies.csv]
        [--history=history/pilot_progress.json] [--history-out=history/pilot_progress.json]

Written for a reader who is not a statistician: every section ends with a plain-language
"What this means" box. Covers the risks and key dates, what changed since last week, where
enrolment will end up and what that means for the pilot's safety conclusions, how many
participants can be used for the safety analysis, patient safety, follow-up and retention,
next week's workload, districts and escalation, dosing and patients missed, non-CEM sites,
and data quality. Uses the published aggregates only (no names, phone numbers or Patient IDs).

--ratings      weekly facility ratings saved by the district reports (weeks flagged, escalation)
--replies      a CSV kept in the repository: week,district,replied,note (Directors' replies)
--history      / --history-out keep a few pilot-level figures per week for week-on-week change
"""
import csv, datetime as dt, json, math, os, sys
from collections import defaultdict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import build_report as B
import build_district_report as DR
from build_report import rows, S, pct, fp, fn, d_, dlong, dshort, esc, plural, svg, table, plt, GOOD, WARN, BAD, NAVY, TEAL, GOLD, INK2

PREPARED_FOR = os.environ.get("SLDP_PREPARED_FOR", "Dr. Paul Boateng, Deputy Programme Manager, National Malaria Elimination Programme")
PREPARED_BY = os.environ.get("SLDP_PREPARED_BY", "Kingsley Amegah, Data Scientist, Monitoring & Evaluation")
HIST = {"weeks": {}}
OPT = {}
SNAP = [None]
VISITS = [("d0", "Day 0"), ("d3", "Day 3"), ("d7", "Day 7"), ("d14", "Day 14"), ("d28", "Day 28")]
andj = lambda L: "" if not L else L[0] if len(L) == 1 else ", ".join(L[:-1]) + " and " + L[-1]
lc = lambda k: k if k.split()[0].isupper() else k[0].lower() + k[1:]
one_in = lambda p: "–" if not p else f"1 in {round(1 / p):,}"

LAY_CSS = """
.lay{background:#EEF5F4;border:0.6pt solid #CFE3E0;border-radius:3pt;padding:7pt 11pt;margin:6pt 0 12pt;break-inside:avoid}
.lay p{margin:0;font-size:9.6pt}.lay b.t{font:700 8.4pt Inter;color:#0E7C7B;letter-spacing:.06em;text-transform:uppercase;display:block;margin-bottom:2pt}
.risk td:first-child{font-weight:600}.risk td:nth-child(2){white-space:nowrap}
.kp{break-inside:avoid}
.dot{display:inline-block;width:8pt;height:8pt;border-radius:50%;vertical-align:-1pt;margin-right:4pt}
"""


def lay(text):
    return f'<div class="lay"><b class="t">What this means</b><p>{text}</p></div>'


def wilson(x, n, z=1.96):
    if not n: return (None, None)
    p = x / n; d = 1 + z * z / n; c = p + z * z / (2 * n); h = z * math.sqrt(p * (1 - p) / n + z * z / (4 * n * n))
    return ((c - h) / d, (c + h) / d)


def arrow(a, b, good_up=True, unit=""):
    if a is None or b is None: return '<span class="small">–</span>'
    d = b - a
    if abs(d) < 1e-9: return '<span class="small">no change</span>'
    return f'<span style="color:{GOOD if (d > 0) == good_up else BAD};font-weight:600">{"+" if d > 0 else "−"}{fn(round(abs(d)))}{unit}</span>'


def rag(c):
    col = {"Red": BAD, "Amber": WARN, "Green": GOOD}[c]
    return f'<span class="dot" style="background:{col}"></span>{c}'


def _style(ax):
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
    ax.grid(axis="y", color="#E6EAEE", lw=0.6); ax.tick_params(labelsize=7.5)


def chart_projection(E, today):
    import matplotlib.dates as mdates
    start, end, T = E["start"], E["end"], E["T"]
    xs = [start + dt.timedelta(days=i) for i in range(0, (end - start).days + 1, 7)] + [end]
    fig, ax = plt.subplots(figsize=(7.2, 2.6))
    ax.plot(xs, [min(T, E["tmonth"] * ((x - start).days + 1) / DR.MONTH_DAYS) for x in xs], ls="--", color=GOLD, lw=1.5, label=f"Target ({fn(T)} by {end.day} {end:%b})")
    run = 0; px, py = [start], [0]
    for d in sorted(E["daily"]): run += E["daily"][d]; px.append(d); py.append(run)
    px.append(today); py.append(run)
    ax.step(px, py, where="post", color=NAVY, lw=2, label=f"Enrolled so far ({fn(run)})")
    for lab, r, c, ls in E["scen"]:
        ax.plot([today, end], [run, min(T, run + r * (end - today).days / 7)], ls=ls, color=c, lw=1.6, label=lab)
    ax.set_ylim(0, T * 1.08); ax.set_xlim(start, end + dt.timedelta(days=3))
    ax.xaxis.set_major_locator(mdates.MonthLocator()); ax.xaxis.set_major_formatter(mdates.DateFormatter("%b %Y"))
    _style(ax); ax.legend(fontsize=7.2, frameon=False, loc="upper left")
    fig.tight_layout(); return svg(fig)


def chart_precision(rows_):
    """Upper limit of the serious-event rate the pilot can rule out, by sample size."""
    fig, ax = plt.subplots(figsize=(7.2, 2.0))
    labs = [r[0] for r in rows_]; vals = [300 / r[1] for r in rows_]; cols = [r[2] for r in rows_]
    ax.barh(range(len(labs)), vals, color=cols, height=0.55, zorder=3)
    for i, v in enumerate(vals): ax.text(v + max(vals) * 0.01, i, f"{v:.1f}%  ({one_in(v / 100)} patients)", va="center", fontsize=7.6, color=INK2)
    ax.set_yticks(range(len(labs))); ax.set_yticklabels(labs, fontsize=7.8); ax.invert_yaxis()
    ax.set_xlim(0, max(vals) * 1.45); ax.set_xlabel("Highest serious-event rate that could still be hidden (%)", fontsize=7.5)
    for sp in ("top", "right", "left"): ax.spines[sp].set_visible(False)
    ax.grid(axis="x", color="#E6EAEE", lw=0.6, zorder=0); ax.tick_params(axis="x", labelsize=7)
    fig.tight_layout(); return svg(fig)


def chart_funnel(F):
    cats = [("Completed", GOOD), ("Due now", GOLD), ("Overdue", WARN), ("Missed", BAD), ("Upcoming", "#9DB7C4"), ("Not yet due", "#E1E7EC")]
    fig, ax = plt.subplots(figsize=(7.2, 1.9))
    for i, (v, _) in enumerate(VISITS):
        left = 0
        for k, c in cats:
            val = F[v].get(k, 0)
            if val:
                ax.barh(i, val, left=left, color=c, height=0.62, zorder=3)
                if val >= 3: ax.text(left + val / 2, i, str(val), ha="center", va="center", fontsize=7, color="white" if k not in ("Not yet due", "Upcoming", "Due now") else INK2)
            left += val
    ax.set_yticks(range(len(VISITS))); ax.set_yticklabels([l for _, l in VISITS], fontsize=8); ax.invert_yaxis()
    for sp in ("top", "right", "left"): ax.spines[sp].set_visible(False)
    ax.grid(axis="x", color="#E6EAEE", lw=0.6, zorder=0); ax.tick_params(axis="x", labelsize=7)
    from matplotlib.patches import Patch
    ax.legend(handles=[Patch(color=c, label=k) for k, c in cats], fontsize=7, frameon=False, ncol=6, loc="upper center", bbox_to_anchor=(0.5, -0.18))
    fig.tight_layout(); return svg(fig)


def chart_noncem(weeks, series):
    fig, ax = plt.subplots(figsize=(7.2, 1.9)); x = range(len(weeks))
    ax.plot(x, series, marker="o", ms=3.5, color=TEAL, lw=1.8)
    ax.set_xticks(list(x)); ax.set_xticklabels([f"{w.day} {w:%b}" for w in weeks], fontsize=7); ax.set_ylim(0, max(series + [1]) * 1.3)
    ax.set_ylabel("Patients registered", fontsize=7.5); _style(ax)
    fig.tight_layout(); return svg(fig)


def build(D, sample=False):
    rep = B.Report(D); n = rep.nums(); m = D["meta"]
    today = d_(m["today"]); w1, w0 = rep.w1, rep.w0; wk_end = (d_(w1) + dt.timedelta(days=6)).isoformat()
    a, b = rep.week(w0), rep.week(w1)
    gen = dt.datetime.now(dt.timezone.utc).strftime("%d %B %Y, %H:%M GMT")
    d_safety = DR.working_day(today, 3)
    fac = [f for f in rows(D["facilities"]) if f["code"] != "unknown"]; lab = {f["code"]: f["label"] for f in fac}
    act = {r["f"]: r for r in rows(D.get("fac_activity"))}
    this_wk = (today - dt.timedelta(days=today.weekday())).isoformat()

    # ================= enrolment and the endline
    M = DR.enrol_model(D, [{"f": f} for f in fac], today)
    daily = defaultdict(int)
    for r in rows(D.get("enrol_day")): daily[d_(r["d"])] += r["n"]
    T = m["protocol"].get("sample_size") or n["tgt"]; enrolled = sum(daily.values())
    rate = sum(v for d, v in daily.items() if (today - d).days < 14) / 2
    weeks_left = max(0.1, (M["end"] - today).days / 7); need = max(0, (T - enrolled) / weeks_left)
    due_now = sum(c["to_date"] for c in M["cem"])
    final = lambda r: min(T, round(enrolled + r * weeks_left))
    mid = (rate + need) / 2
    scen = [(f"Current pace ({fn(round(rate))} a week)", rate, BAD, ":"), (f"Halfway to the needed pace ({fn(round(mid))} a week)", mid, WARN, "-."), (f"Needed pace ({fn(round(need))} a week)", need, GOOD, "--")]
    E = dict(start=M["start"], end=M["end"], T=T, tmonth=sum(c["f"]["target_month"] for c in M["cem"]), daily=daily, scen=scen)
    gaps = sorted(M["cem"], key=lambda c: -(c["to_date"] - c["total"]))
    last14_f = defaultdict(int)
    for r in rows(D.get("enrol_day")):
        if (today - d_(r["d"])).days < 14: last14_f[r["f"]] += r["n"]
    n_cur = final(rate)

    # ================= follow-up, evaluable, retention
    F = {v: defaultdict(int) for v, _ in VISITS}
    for r in rows(D.get("fu")):
        st = "Upcoming" if r["status"].startswith("Upcoming") else r["status"]
        if r["visit"] in F: F[r["visit"]][st] += r["n"]
    fallen = lambda v: F[v]["Completed"] + F[v]["Due now"] + F[v]["Overdue"] + F[v]["Missed"]
    sf, hm = rows(D.get("safety")), rows(D.get("haem"))
    hb_pairs, hb_drop, signs = S(sf, "hb_pairs"), S(sf, "hb_drop"), S(hm, "any_sign")
    d3_due = fallen("d3"); eval_frac = (hb_pairs / d3_due) if d3_due else None
    ltfu_f = defaultdict(int)
    for r in rows(D.get("exits")):
        if str(r["status"]).startswith("Meets LTFU"): ltfu_f[r["f"]] += r["n"]
    d7_due = fallen("d7"); ltfu_rate = (n["ltfu"] / d7_due) if d7_due else None   # among those followed long enough to be classed
    end_d28 = M["end"] + dt.timedelta(days=28); window_close = end_d28 + dt.timedelta(days=5)

    # ================= safety
    ev = rows(D.get("ev")); sae = [r for r in ev if r["serious"]]
    sae_late = S(sae, f=lambda r: not r["on_time"]); deaths = S(ev, f=lambda r: r["death"]); hosp = S(ev, f=lambda r: r["hospitalised"])

    # ================= districts, ratings, escalation
    if OPT.get("ratings") and os.path.exists(OPT["ratings"]): DR.HISTORY.update(json.load(open(OPT["ratings"])))
    dists = sorted({f["district"] for f in fac if f["district"] != "Unknown"})
    V_by = {}
    for dn in dists:
        V = DR.facility_view(D, [], dn, today, w1, w0)
        for v in V: v["weeks"] = DR.weeks_flagged(DR.HISTORY, v["f"]["code"], v["rag"])
        V_by[dn] = V
    allV = [v for V in V_by.values() for v in V]
    prev_wk = max((w for w in DR.HISTORY.get("weeks", {}) if w < this_wk), default=None)
    prev = DR.HISTORY["weeks"].get(prev_wk, {}) if prev_wk else {}
    rk = {"Green": 0, "Amber": 1, "Red": 2}
    flagged_prev = [v for v in allV if prev.get(v["f"]["code"]) in ("Red", "Amber")]
    improved = [v for v in flagged_prev if rk[v["rag"]] < rk[prev[v["f"]["code"]]]]
    same = [v for v in flagged_prev if rk[v["rag"]] == rk[prev[v["f"]["code"]]]]
    worse = [v for v in allV if v["f"]["code"] in prev and rk[v["rag"]] > rk[prev[v["f"]["code"]]]]
    escal = [v for v in allV if (v.get("weeks") or 0) >= 4]
    replies = {}
    if OPT.get("replies") and os.path.exists(OPT["replies"]):
        for r in csv.DictReader(open(OPT["replies"])):
            if r.get("district"): replies[r["district"].strip()] = r

    # ================= dosing and cascade
    R = rows(D.get("reg")); g = lambda k: S(R, k)
    mk = rows(D.get("mgkg_hist")); mk_n = S(mk); mk_lo = S(mk, f=lambda r: r["bin"] < 0.15); mk_hi = S(mk, f=lambda r: r["bin"] >= 0.4)
    g6 = defaultdict(int)
    for r in hm: g6[r["g6"]] += r["n"]
    g6_tested = sum(v for k, v in g6.items() if k not in ("Not recorded", "Unknown / not tested"))
    u5 = S(R, "registered", f=lambda r: r.get("age") == "Under 5")
    reasons = defaultdict(int)
    for k, pre in (("not_elig", "Not eligible: "), ("refusal", "Declined: "), ("not_disp", "Not dispensed: ")):
        for r in rows(D.get(k)): reasons[pre + r["reason"]] += r["n"]
    missed_pts = g("pf") - g("given")

    # ================= non-CEM
    non = [f for f in fac if not f["cem_site"]]; non_codes = {f["code"] for f in non}
    non_rep = [f for f in non if f["code"] in act]
    non_w = [sum(r.get("registered") or 0 for r in R if r["f"] in non_codes and r["w"] == w.isoformat()) for w in M["weeks"]]
    non_total = S(R, "registered", f=lambda r: r["f"] in non_codes)

    # ================= data quality and history
    lag = rows(D.get("entry_lag")); timely = pct(S(lag, f=lambda r: r["lag"] in ("Same day", "1 day")), S(lag))
    d0l = rows(D.get("d0lag")); d0t = pct(S(d0l, f=lambda r: r["lag"] in ("Same day", "1 day")), S(d0l, f=lambda r: r["lag"] != "No Day 0 date"))
    dq_by = defaultdict(int)
    for r in rows(D.get("dq")): dq_by[r["f"]] += r["n"]
    snap = dict(enrolled=enrolled, dq=n["dq"], dq_crit=n["dq_crit"], timely=timely, d0t=d0t, no_d0=n["no_d0"], overdue=n["overdue"], ltfu=n["ltfu"], reporting=n["rep_facs"], hb_pairs=hb_pairs)
    SNAP[0] = (this_wk, snap)
    ph = max((w for w in HIST.get("weeks", {}) if w < this_wk), default=None); P = HIST["weeks"].get(ph) if ph else None

    # ================= risk register
    pace = (rate / need) if need else 1
    rep_share = n["rep_facs"] / len(fac)
    cem_never = [f for f in fac if f["cem_site"] and f["code"] not in act]
    no_d0_share = n["no_d0"] / n["cohort"] if n["cohort"] else 0
    risks = [
        ("Enrolment pace", "Green" if pace >= 0.9 else "Amber" if pace >= 0.6 else "Red",
         f"{fn(round(rate))} a week against {fn(round(need))} needed; on this pace about {fn(n_cur)} of {fn(T)} by the end of enrolment."),
        ("Safety signals", "Red" if sae else "Amber" if (hb_drop or signs) else "Green",
         f"{len(sae)} serious {plural(len(sae), 'event')}; {hb_drop} haemoglobin {plural(hb_drop, 'fall')} of 2 g/dL or more; {signs} with haemolysis warning signs."),
        ("Baseline (Day 0) data", "Green" if no_d0_share < 0.05 else "Amber" if no_d0_share < 0.15 else "Red",
         f"{n['no_d0']} of {n['cohort']} enrolled patients ({fp(pct(n['no_d0'], n['cohort']), 0)}) have no Day 0 form, so no baseline haemoglobin."),
        ("Retention", "Green" if (ltfu_rate or 0) < 0.10 else "Amber" if (ltfu_rate or 0) < 0.20 else "Red",
         f"{n['ltfu']} participants meet the lost-to-follow-up definition (about {fp(100 * (ltfu_rate or 0), 0)} of those followed to Day 7)."),
        ("Facilities reporting", "Red" if cem_never or rep_share < 0.7 else "Amber" if rep_share < 0.9 else "Green",
         f"{n['rep_facs']} of {len(fac)} facilities have sent data" + (f"; CEM {plural(len(cem_never), 'site')} {andj([esc(f['label']) for f in cem_never])} never." if cem_never else ".")),
        ("Data quality", "Red" if n["dq_crit"] else "Amber" if (n["dq"] or (timely or 100) < 70) else "Green",
         f"{n['dq']} open issues ({n['dq_crit']} critical); {fp(timely, 0)} of records entered within a day."),
    ]

    # ================= decisions
    dec = []
    if sae: dec.append((0, f"<b>Serious adverse events:</b> {len(sae)} reported{f', {sae_late} of them late' if sae_late else ''}. Review each case with the safety team by <b>{d_safety:%A %d %B}</b>."))
    if hb_drop: dec.append((0, f"<b>Haemoglobin fall:</b> {hb_drop} CEM {plural(hb_drop, 'participant')} had a fall of 2 g/dL or more after primaquine. The safety team should review {plural(hb_drop, 'the case', 'each case')}, confirm the result in Kobo and record management by <b>{d_safety:%A %d %B}</b>."))
    if signs: dec.append((0, f"<b>Haemolysis warning signs</b> (dark urine, jaundice or pallor) in {signs} {plural(signs, 'participant')}: confirm each was assessed and managed."))
    if cem_never: dec.append((1, f"<b>CEM {plural(len(cem_never), 'site')} not reporting:</b> {andj([esc(f['label']) + ' (target ' + fn(f['target_total']) + ')' for f in cem_never])}. A call from NMEP to {'the' if len(cem_never) == 1 else 'each'} in-charge this week."))
    if pace < 0.9:
        top3 = [c for c in gaps[:3] if c["to_date"] > c["total"]]
        dec.append((1, f"<b>Decide on enrolment:</b> on the current pace the pilot ends with about {fn(n_cur)} of {fn(T)} patients, too few for firm safety conclusions (Section 4). Options: a catch-up plan with {andj([esc(c['f']['label']) for c in top3])}, more CEM sites, or a longer enrolment period."))
    if n["no_d0"]: dec.append((1, f"<b>{n['no_d0']} patients have no Day 0 form</b>; without it they cannot count in the main safety analysis (Section 5). The district reports ask for them by {d_safety:%A %d %B}."))
    if n["ltfu"]: dec.append((2, f"<b>Trace {n['ltfu']} participants lost to follow-up</b> ({andj([esc(lab.get(c, c)) + ' ' + str(k) for c, k in sorted(ltfu_f.items(), key=lambda x: -x[1])[:2]])}) by phone and home visit before their Day 28 window closes."))
    if escal: dec.append((1, f"<b>Escalate to the Regional Health Directorate:</b> {andj([esc(v['f']['label']) for v in escal])}, flagged 4 weeks or more."))
    dec.sort(key=lambda x: x[0]); dec = dec[:6]

    # ================= page 1
    head = f"""<div class="head"><div class="org">Ghana Health Service · National Malaria Elimination Programme (NMEP)</div>
<h1>SLDP Pilot: Weekly Progress Report</h1>
<div class="sub">Week of {dlong(w1)} to {dlong(wk_end)}, with figures to {dlong(m['today'])}<br/>
Report generated {gen} · data as of {esc(m.get('pulled_at') or m.get('generated_at'))} · pilot start {dlong(m['pilot_start'])}</div></div>
<p class="small" style="margin:-4pt 0 8pt">Prepared for {esc(PREPARED_FOR)}.<br/>Prepared by {esc(PREPARED_BY)}.</p>"""
    samp = '<div class="sample"><b>SAMPLE FOR REVIEW.</b> All figures are the live data as of the time above.</div>' if sample else ""
    wks_in = max(1, round((today - M["start"]).days / 7))
    glance = (f"<p>The single low-dose primaquine (SLDP) pilot is testing whether one small dose of primaquine, given with the usual malaria treatment, is safe in routine use in Greater Accra. "
              f"Safety is judged by following {fn(T)} patients for 28 days after the dose. {wks_in} weeks in, <b>{fn(enrolled)}</b> are being followed, against about {fn(due_now)} that should be by now. "
              + ("Enrolment, missing Day 0 forms and possible safety signals are the issues that need decisions this week." if (hb_drop or signs) else "Enrolment and missing Day 0 forms are the issues that need decisions this week.") + "</p>")
    alert = ""
    if sae or hb_drop or signs or deaths:
        alert = (f'<div class="callout warn" style="border-left-color:#C0392B"><p style="font:700 10.5pt Inter;color:#A12A1F;margin-bottom:3pt">Patient safety</p><p style="margin:0">'
                 f"{len(sae)} serious adverse {plural(len(sae), 'event')}{f' ({sae_late} reported late)' if sae_late else ''}; {hb_drop} {plural(hb_drop, 'participant')} with a haemoglobin fall of 2 g/dL or more (of {hb_pairs} with Day 0 and Day 3 results); "
                 f"{signs} with haemolysis warning signs; {hosp} hospitalised; {deaths} {plural(deaths, 'death')}. Section 6 has the detail.</p></div>")
    decbox = ('<div class="callout warn" style="margin-top:4pt;break-inside:auto"><p style="font:700 10.5pt Inter;color:#A12A1F;margin-bottom:4pt">Decisions and actions this week</p><ol style="margin:0 0 2pt 16pt;padding:0">'
              + "".join(f'<li style="margin:3pt 0;text-align:left">{t}</li>' for _, t in dec) + "</ol></div>") if dec else '<div class="callout"><p><b>No decision needed this week.</b></p></div>'
    kp = [(fn(enrolled), f"enrolled of {fn(T)} ({fp(pct(enrolled, T), 0)})", "r" if enrolled < 0.8 * due_now else "g"),
          (fn(n_cur), "expected at the end on the current pace", "r" if n_cur < 0.8 * T else "g"),
          (fn(round(need)), f"a week needed (now {fn(round(rate))})", "r" if pace < 0.6 else "a" if pace < 0.9 else "g"),
          (f"{hb_pairs}/{d3_due}", "past Day 3 usable for the main safety analysis", "r" if (eval_frac or 0) < 0.7 else "g"),
          (f"{n['rep_facs']}/{len(fac)}", "facilities that have sent data", "a" if n["rep_facs"] < len(fac) else "g"),
          (str(len(sae)), "serious adverse events", "r" if sae else "g")]
    kpt = '<table class="kp"><tr>' + "".join(f'<td class="{c}"><span class="v">{v}</span><span class="k">{esc(k)}</span></td>' for v, k, c in kp) + "</tr></table>"

    # ================= 1 risks and key dates
    nred = sum(1 for r in risks if r[1] == "Red")
    dates = [("Pilot started", m["pilot_start"]), ("Enrolment closes", M["end"].isoformat()),
             ("Last Day 28 contact (patients enrolled on the last day)", end_d28.isoformat()), ("Last Day 28 window closes", window_close.isoformat())]
    d_rows = [[esc(k), dlong(v), "passed" if v <= m["today"] else f"{(d_(v) - today).days // 7} weeks"] for k, v in dates]
    s1 = ('<h2><span class="num">1</span>Risks and key dates</h2>'
          + table(["Risk", "Status", "Why"], [[k, rag(c), w] for k, c, w in risks], cls="t sm risk")
          + '<p class="small"><b>Table 1.</b> Risk register, recalculated every week from the data. Red: needs a decision now. Amber: watch and act. Green: on track.</p>'
          + table(["Milestone", "Date", "Time left"], d_rows, right=(2,), cls="t sm")
          + '<p class="small"><b>Table 2.</b> Enrolment runs for 5 months from the first registration. Data lock and the final report follow the last Day 28 window; their dates are for the programme to set.</p>'
          + lay(f"{nred} of the 6 risks are red. The pilot has {fn(round(weeks_left))} weeks of enrolment left. Every week at the current pace adds about {fn(round(rate))} patients against the {fn(round(need))} needed, "
                f"so the weekly need keeps rising the longer the gap stays open. Once enrolment closes no patients can be added, which is why the enrolment decision has to be taken in the next few weeks rather than at the end."))

    # ================= 2 what changed
    act_w = lambda w: len({r["f"] for r in rows(D.get("subs_week")) if r["w"] == w})
    ch = [("Patients registered", a["reg"], b["reg"], True, ""), ("SLDP doses given", a["giv"], b["giv"], True, ""),
          ("SLDP coverage of P. falciparum cases", a["cov"], b["cov"], True, "%"), ("Doses directly observed", a["dotp"], b["dotp"], True, "%"),
          ("Patients enrolled in CEM", a["enr"], b["enr"], True, ""), ("Follow-up contacts completed", a["contacts"], b["contacts"], True, ""),
          ("Facilities that sent data", act_w(w0), act_w(w1), True, ""), ("Forms submitted", a["subs"], b["subs"], True, ""), ("Adverse events reported", a["ev"], b["ev"], False, "")]
    show = lambda v, u: "–" if v is None else (fp(v, 0) if u == "%" else fn(v))
    started = [f for f in fac if f["code"] in act and act[f["code"]].get("first") and act[f["code"]]["first"] >= w1]
    quiet = [f for f in fac if f["code"] in act and 7 <= (today - d_(act[f["code"]]["last"])).days < 14]
    up = [k for k, x, y, gu, u in ch if x is not None and y is not None and (y > x) == gu and y != x]
    down = [k for k, x, y, gu, u in ch if x is not None and y is not None and (y > x) != gu and y != x]
    s2 = ('<h2><span class="num">2</span>What changed since last week</h2>'
          + f"<p>Last week ({dshort(w1)} to {dshort(wk_end)}) against the week before ({dshort(w0)} to {dshort((d_(w0) + dt.timedelta(days=6)).isoformat())}). "
          + (f"{andj([esc(f['label']) for f in started])} sent {'its' if len(started) == 1 else 'their'} first data. " if started else "No facility started reporting. ")
          + (f"{andj([esc(f['label']) for f in quiet])} {'has' if len(quiet) == 1 else 'have'} gone quiet (nothing for 7 to 13 days)." if quiet else "") + "</p>"
          + table(["Indicator", f"Week of {dshort(w0)}", f"Week of {dshort(w1)}", "Change"], [[esc(k), show(x, u), show(y, u), arrow(x, y, gu, " pts" if u == "%" else "")] for k, x, y, gu, u in ch], right=(1, 2, 3), cls="t sm")
          + lay((f"Better than the week before: {andj([lc(k) for k in up])}. " if up else "") + (f"Worse: {andj([lc(k) for k in down])}. " if down else "")
                + f"The number to watch is CEM enrolment ({a['enr']}, then {b['enr']}), because it decides whether the pilot can answer its main question; at least {fn(round(need))} a week are needed."))

    # ================= 3 endline forecast
    sc_rows = [[esc(l.split(" (")[0]), fn(round(r)), fn(final(r)), fp(pct(final(r), T), 0), (lambda d: f"{d:%B %Y}" if d else "–")((today + dt.timedelta(weeks=(T - enrolled) / r)) if r > 0 else None)] for l, r, _, _ in scen]
    gap_rows = [[esc(c["f"]["label"]), esc(c["f"]["district"]), fn(c["f"]["target_total"]), fn(c["to_date"]), fn(c["total"]), fn(max(0, c["to_date"] - c["total"])),
                 fn(last14_f.get(c["f"]["code"], 0)), "Never reported" if c["f"]["code"] not in act else ""] for c in gaps]
    s3 = ('<h2><span class="num">3</span>Where the pilot will end up</h2>'
          + f"<p>The target is <b>{fn(T)}</b> patients enrolled in cohort event monitoring (CEM) by {dlong(M['end'].isoformat())}. <b>{fn(enrolled)}</b> are enrolled ({fp(pct(enrolled, T), 0)}), against about {fn(due_now)} due by now. "
          + f"Over the last two weeks enrolment averaged {fn(round(rate))} a week; from now, {fn(round(need))} a week are needed to finish on time.</p>"
          + B.fig(chart_projection(E, today), 1, "CEM enrolment so far, and where three different paces would end", "Dashed gold: the target, built from each site's monthly target. Lines from today: the current pace (red), halfway (amber) and the needed pace (green).")
          + table(["Pace", "Patients a week", "Enrolled when enrolment closes", "% of target", f"{fn(T)} reached in"], sc_rows, right=(1, 2, 3), cls="t sm")
          + '<p class="small"><b>Table 3.</b> Forecasts assume the pace stays the same until enrolment closes.</p>'
          + "<h3>CEM sites, largest gap first</h3>"
          + table(["CEM site", "District", "Overall target", "Due by now", "Enrolled", "Gap", "Last 2 weeks", "Note"], gap_rows, right=(2, 3, 4, 5, 6), cls="t sm")
          + '<p class="small"><b>Table 4.</b> Gap: due by now minus enrolled.</p>'
          + lay(f"If nothing changes, enrolment will close in {M['end']:%B %Y} with about <b>{fn(n_cur)} patients instead of {fn(T)}</b>. To reach the target, the sites together must enrol about {fn(round(need))} patients every week from now, "
                f"roughly {fn(round(need / max(rate, 1)))} times the current pace. {esc(gaps[0]['f']['label'])} alone was given {fp(pct(gaps[0]['f']['target_total'], T), 0)} of the target, so its pace largely decides the outcome"
                + (f", and {len(cem_never)} other CEM {plural(len(cem_never), 'site has', 'sites have')} not started at all" if cem_never else "") + ". "
                f"The realistic choices are to push the existing sites hard now, to add CEM sites, or to extend the enrolment period. Each needs a decision soon, because new sites take time to train and supply."))

    # ================= 4 precision
    prec_rows = [("Today", max(enrolled, 1), "#9DB7C4"), ("Current pace", n_cur, BAD), ("Halfway", final(mid), WARN), ("Target", T, GOOD)]
    lo, hi = wilson(hb_drop, hb_pairs)
    s4 = ('<h2><span class="num">4</span>What the number of patients means for the safety conclusions</h2>'
          + "<p>A safety study cannot prove that a harm never happens. What it can show is that a harm is rarer than a certain level, and the fewer patients followed, the higher that level stays. "
          + "If no serious event is seen among a group of patients, the highest rate that could still be hiding is about 3 divided by the number of patients (the statistical rule of three).</p>"
          + B.fig(chart_precision([(f"{l} ({fn(v)} patients)", v, c) for l, v, c in prec_rows]), 2, "How rare a serious harm the pilot could rule out, if none is seen", "Upper 95% limit of the serious adverse event rate when no event is observed (rule of three).")
          + (f"<p>The same applies to the haemoglobin falls already seen: {hb_drop} of {hb_pairs} participants with both results had a fall of 2 g/dL or more ({fp(pct(hb_drop, hb_pairs), 0)}). "
             f"With so few results the true figure could be anywhere from about {fp(100 * lo, 0)} to {fp(100 * hi, 0)} (95% confidence interval). More complete Day 0 and Day 3 data would narrow this quickly.</p>" if hb_pairs and hb_drop else "")
          + lay(f"With the full {fn(T)} patients and no serious event, the programme could say a serious harm affects fewer than {one_in(3 / T)} patients, which is strong enough to support a national policy. "
                f"With about {fn(n_cur)} patients it could only say fewer than {one_in(3 / max(n_cur, 1))}, which leaves room for a harm that would reach many people once SLDP is given across the country. "
                f"Put simply, a much smaller pilot may end without a clear answer on safety, and the work would have to be done again."))

    # ================= 5 evaluable
    proj_eval = round(n_cur * eval_frac) if eval_frac is not None else None
    s5 = ('<h2><span class="num">5</span>Participants usable for the main safety analysis</h2>'
          + f"<p>The main safety measure is a fall in haemoglobin between Day 0 and Day 3. A participant counts only if both results are recorded. "
          + f"Of the {fn(d3_due)} participants whose Day 3 visit has come due, <b>{fn(hb_pairs)}</b> have both results ({fp(100 * (eval_frac or 0), 0)}). "
          + f"Most of the rest have no Day 0 form ({n['no_d0']} participants in all), so there is no starting value to compare with.</p>"
          + table(["", "Participants", "Usable for the Hb analysis"],
                  [["Now", fn(n["cohort"]), f"{fn(hb_pairs)} of {fn(d3_due)} past Day 3"],
                   ["End of enrolment, current pace, completeness as now", fn(n_cur), "about " + fn(proj_eval) if proj_eval is not None else "–"],
                   ["End of enrolment, current pace, every Day 0 and Day 3 form complete", fn(n_cur), fn(n_cur)]], right=(1, 2), cls="t sm")
          + lay((f"{'Less than half' if (eval_frac or 0) < 0.5 else 'Only part'} of the patients being followed can be used to answer the pilot's main safety question. If this does not change, the usable number at the end would be about {fn(proj_eval)}, "
                 f"much smaller than the {fn(n_cur)} enrolled. This is the cheapest problem to fix: the patients are already in the pilot, and the facilities only need to record the Day 0 and Day 3 haemoglobin on the day of the visit.") if proj_eval is not None else "Not enough Day 3 visits are due yet to judge completeness."))

    # ================= 6 safety
    ev_new = S(ev, f=lambda r: r["w"] >= w1)
    sf_rows = [["Adverse events reported (CEM and spontaneous)", fn(S(ev)), fn(ev_new)], ["Serious adverse events", fn(S(sae)), fn(S(sae, f=lambda r: r["w"] >= w1))],
               ["Serious events reported within 7 days", f"{S(sae, f=lambda r: r['on_time'])} of {S(sae)}" if sae else "–", ""], ["Hospitalised after an adverse event", fn(hosp), ""], ["Deaths", fn(deaths), ""],
               ["Haemoglobin fall of 2 g/dL or more (Day 0 to Day 3)", f"{hb_drop} of {hb_pairs}", ""], ["Haemolysis warning signs (dark urine, jaundice, pallor)", fn(signs), ""],
               ["CEM participants with an adverse event, per 1,000", f"{1000 * n['ae'] / n['cohort']:.0f}" if n["cohort"] else "–", ""]]
    s6 = ('<h2><span class="num">6</span>Patient safety</h2>'
          + f"<p>{fn(n['cohort'])} patients are in cohort event monitoring. {fn(S(ev))} adverse {plural(S(ev), 'event has', 'events have')} been reported, {fn(S(sae))} serious.</p>"
          + table(["Indicator", "Since the pilot started", "Last week and this week"], sf_rows, right=(1, 2), cls="t sm")
          + lay((f"No serious harm has been reported so far. That is reassuring, but with {fn(n['cohort'])} patients it does not yet mean much (Section 4). " if not sae else f"{len(sae)} serious {plural(len(sae), 'event has', 'events have')} been reported and each must be reviewed. ")
                + (f"The {hb_drop} haemoglobin {plural(hb_drop, 'fall', 'falls')} and {signs} {plural(signs, 'case')} with warning signs are the findings to watch. Primaquine can break down red blood cells in people with G6PD deficiency, and these can be the early signs of that. "
                   f"Each case needs a clinician to confirm the result, check the patient's G6PD status and record what was done. If any turn out to be data-entry errors, the records must be corrected so a false signal does not stay in the data." if (hb_drop or signs) else "")))

    # ================= 7 follow-up and retention
    fu_rows = [[l, fn(fallen(v)), fn(F[v]["Completed"]), fp(pct(F[v]["Completed"], fallen(v)), 0), fn(F[v]["Due now"]), fn(F[v]["Overdue"]), fn(F[v]["Missed"]), fn(F[v]["Upcoming"] + F[v]["Not yet due"])] for v, l in VISITS]
    tot_due = sum(fallen(v) for v, _ in VISITS); tot_done = sum(F[v]["Completed"] for v, _ in VISITS)
    proj_complete = round(n_cur * (1 - (ltfu_rate or 0)))
    top_l = esc(lab.get(max(ltfu_f, key=ltfu_f.get), "")) if ltfu_f else ""
    s7 = ('<h2><span class="num">7</span>Follow-up and retention</h2>'
          + f"<p>Of {fn(tot_due)} follow-up contacts that have come due, {fn(tot_done)} were completed ({fp(pct(tot_done, tot_due), 0)}). {fn(F['d0']['Missed'])} Day 0 forms were never entered. "
          + f"{n['ltfu']} {plural(n['ltfu'], 'participant meets', 'participants meet')} the lost-to-follow-up definition (two contacts missed), about {fp(100 * (ltfu_rate or 0), 0)} of those followed to at least Day 7.</p>"
          + B.fig(chart_funnel(F), 3, "Follow-up contacts by visit and status", "Missed: the visit window closed without a contact. Overdue: past the due date but still in the window.")
          + table(["Visit", "Come due", "Completed", "% completed", "Due now", "Overdue", "Missed", "Not yet due"], fu_rows, right=(1, 2, 3, 4, 5, 6, 7), cls="t sm")
          + lay(f"About {fp(100 * (ltfu_rate or 0), 0)} of the participants followed long enough are dropping out. Patients who drop out are the ones whose later side effects are never seen, so the pilot could miss the very harms it is looking for. "
                f"If this continues, about {fn(proj_complete)} of the {fn(n_cur)} expected participants would complete Day 28. "
                + (f"Most of the losses are at {top_l}. " if top_l else "") + "A phone call followed by a home visit before the window closes usually brings many of them back."))

    # ================= 8 workload
    wl = rows(D.get("workload")); wend = today + dt.timedelta(days=6)
    wk = defaultdict(lambda: defaultdict(int)); od = defaultdict(int)
    for r in wl:
        if r["d"] == "overdue": od[r["f"]] += r["n"]
        elif today <= d_(r["d"]) <= wend: wk[r["f"]][r["visit"]] += r["n"]
    for c in od: wk[c]
    wl_rows = [[esc(lab.get(c, c))] + [fn(v[x]) if v[x] else "" for x, _ in VISITS] + [fn(sum(v.values())), fn(od[c]) if od[c] else "", f"<b>{fn(sum(v.values()) + od[c])}</b>"]
               for c, v in sorted(wk.items(), key=lambda kv: -(sum(kv[1].values()) + od[kv[0]]))]
    wl_tot = sum(sum(v.values()) for v in wk.values()); od_tot = sum(od.values())
    s8 = ('<h2><span class="num">8</span>Workload for the coming week</h2>'
          + f"<p>{fn(wl_tot)} follow-up contacts fall due between {dlong(m['today'])} and {dlong(wend.isoformat())}, and {fn(od_tot)} earlier contacts are past their due date and still not done (overdue or missed), at {len(wk)} {plural(len(wk), 'facility', 'facilities')} in all.</p>"
          + (table(["Facility"] + [l for _, l in VISITS] + ["Due this week", "Past due, not done", "Total"], wl_rows, right=(1, 2, 3, 4, 5, 6, 7, 8), cls="t sm") if wl_rows else "")
          + lay("This is the list each CEM focal person should plan the week around. Day 3 is an in-person visit with a blood test; if the patient cannot come it can be done by phone, and the patient is then asked in for the blood test. Day 7, 14 and 28 are phone calls. "
                "Facilities at the top of the table need the most staff time this week. If one person is doing all of it, contacts will slip into the overdue list by next Monday."))

    # ================= 9 districts and escalation
    drows = []
    for dn, V in V_by.items():
        cc = [c for c in M["cem"] if c["f"]["district"] == dn]; rp = replies.get(dn)
        drows.append([esc(dn), f"{sum(v['status'] != 'Never reported' for v in V)} of {len(V)}", str(sum(v["rag"] == "Red" for v in V)), str(sum(v["rag"] == "Amber" for v in V)),
                      f"{fn(sum(c['total'] for c in cc))} of {fn(sum(c['to_date'] for c in cc))}", fn(sum(v["no_d0"] for v in V)), fn(sum(1 for v in V if (v.get("weeks") or 0) >= 4)),
                      (esc(rp.get("replied", "")) + (f" ({esc(rp.get('week', ''))})" if rp.get("week") else "")) if rp else "Not recorded"])
    s9 = ('<h2><span class="num">9</span>Districts and escalation</h2>'
          + "<p>Each District Health Director receives their own district report every Monday. This table, for the programme only, shows where their support is most needed, whether flagged facilities improved, and whether the Directors have replied.</p>"
          + table(["District", "Reporting", "Red", "Amber", "CEM enrolled of due", "No Day 0", "Escalate", "Director replied"], drows, right=(1, 2, 3, 4, 5, 6), cls="t sm")
          + '<p class="small"><b>Table 5.</b> Ratings follow the district report rules. Escalate: facilities red or amber for 4 weeks or more, to be raised with the Regional Health Directorate. Director replied: from the replies log (config/director_replies.csv), updated when a reply arrives.</p>'
          + (f"<p>Of the {len(flagged_prev)} facilities flagged last week, {len(improved)} improved, {len(same)} stayed the same" + (f" and {len(worse)} got worse" if worse else "") + ". "
             + (f"Improved: {andj([esc(v['f']['label']) for v in improved])}. " if improved else "") + (f"Escalate now: {andj([esc(v['f']['label']) for v in escal])}." if escal else "") + "</p>"
             if prev else "<p>This is the first week of district reports, so whether flagged facilities improve will show from next week.</p>")
          + lay("The district reports only work if the Directors act on them. This table shows which Directors are following up and which need a call from Dr. Boateng. "
                "A facility that stays red for four weeks after its Director has been told needs the Regional Health Directorate, not another reminder."))

    # ================= 10 dosing and missed patients
    rs_rows = [[esc(k), fn(v)] for k, v in sorted(reasons.items(), key=lambda x: -x[1])]
    s10 = ('<h2><span class="num">10</span>Dosing safety and patients missed</h2>'
           + table(["Measure", "Value"],
                   [["Doses checked against the dosing table", f"{fn(g('dose_ok'))} correct, {fn(g('dose_flag'))} flagged"],
                    ["Dose in mg per kg body weight outside 0.15 to 0.4", f"{fn(mk_lo)} below, {fn(mk_hi)} at 0.4 or above, of {fn(mk_n)}"],
                    ["G6PD status recorded (CEM participants)", f"{fn(g6_tested)} of {fn(S(hm))}"],
                    ["Children under 5 registered", fn(u5)],
                    ["P. falciparum cases who did not receive SLDP", f"{fn(missed_pts)} of {fn(g('pf'))}"]], right=(1,), cls="t sm")
           + (table(["Why SLDP was not given", "Patients"], rs_rows, right=(1,), cls="t sm") if rs_rows else "")
           + lay((f"All doses matched the dosing table. " if not g("dose_flag") else f"{fn(g('dose_flag'))} doses did not match the dosing table and need checking. ")
                 + (f"{fn(mk_lo)} doses worked out below 0.15 mg per kg; these are usually heavier adults on the 15 mg maximum or a weight typed wrongly, so the recorded weights are worth a check. " if mk_lo else "")
                 + f"G6PD status was recorded for only {fn(g6_tested)} of {fn(S(hm))} CEM participants, and without it a haemoglobin fall cannot be linked to G6PD deficiency. "
                 + ("No child under 5 has been registered yet, so the pilot cannot yet say anything about safety in young children. " if not u5 else "")
                 + f"Of the {fn(missed_pts)} patients who did not get SLDP, most were correctly excluded, for example for dark urine or severe anaemia. Refusals and dispensing problems are the ones to follow up."))

    # ================= 11 non-CEM
    s11 = ('<h2><span class="num">11</span>Non-CEM sites: pharmacies, chemical shops and clinics</h2>'
           + f"<p>{len(non)} non-CEM sites give SLDP without enrolling patients in follow-up. {len(non_rep)} have sent data and together registered {fn(non_total)} {plural(non_total, 'patient')}; {len(non) - len(non_rep)} have sent nothing.</p>"
           + (B.fig(chart_noncem(M["weeks"], non_w), 4, "Patients registered each week at non-CEM sites", "Form 1 registrations from all non-CEM sites together.") if non_total else "")
           + lay(f"Non-CEM sites show what SLDP would look like if it were rolled out widely, outside hospitals and polyclinics. If most of them stay silent, the pilot will have little evidence that SLDP can be given correctly in pharmacies and chemical shops, "
                 f"which is where many patients in Ghana first buy malaria treatment. The {len(non) - len(non_rep)} silent sites are named in the district reports; a short visit to check they have the forms and a trained person is usually enough."))

    # ================= 12 data quality
    cmp_ = lambda k, gu: "–" if not P or P.get(k) is None or snap.get(k) is None else arrow(P[k], snap[k], gu)
    top_dq = sorted(dq_by.items(), key=lambda x: -x[1])[:3]
    s12 = ('<h2><span class="num">12</span>Data quality</h2>'
           + table(["Measure", "Now", "Change since last report"],
                   [["Open data-quality issues", fn(n["dq"]), cmp_("dq", False)], ["of which critical", fn(n["dq_crit"]), cmp_("dq_crit", False)],
                    ["Records entered within a day of the visit", fp(timely, 0), cmp_("timely", True)], ["Day 0 CEM form within a day of primaquine", fp(d0t, 0), cmp_("d0t", True)]], right=(1, 2), cls="t sm")
           + (f"<p>Most open issues are at {andj([esc(lab.get(c, c)) + ' (' + str(k) + ')' for c, k in top_dq])}." if top_dq else "<p>") + ("" if P else " Changes will show from the second weekly report.") + "</p>"
           + lay(f"Data entered late, from paper, is where most errors and most missing Day 0 forms come from. Only {fp(d0t, 0)} of Day 0 forms are entered within a day of the dose. "
                 "Entering on the tablet or phone during the visit would fix the missing Day 0 forms (Section 5), the data errors and the follow-up schedule at the same time.")
           + '<p class="small">The detailed NMEP SLDP Pilot Monitoring Report, with every indicator and facility table, is attached to the same e-mail.</p>')

    css = B.CSS.replace("FONTS/", "file://" + B.FONTS + "/").replace("DATAASOF", esc(m.get("pulled_at") or "")).replace("SCOPETEXT", "All pilot facilities · Weekly progress")
    css = css.replace('content:"NMEP  ·  SLDP Pilot Monitoring Report"', 'content:"NMEP  ·  SLDP Pilot Weekly Progress Report"')
    css = css.replace("@page:first{margin:0;@top-left{content:none}@top-right{content:none}@bottom-left{content:none}@bottom-right{content:none}}", "")
    body = head + samp + glance + kpt + alert + decbox + s1 + s2 + s3 + s4 + s5 + s6 + s7 + s8 + s9 + s10 + s11 + s12
    return f"<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'><style>{css}{DR.EXTRA_CSS}{LAY_CSS}</style></head><body>{body}</body></html>"


if __name__ == "__main__":
    a = [x for x in sys.argv[1:] if not x.startswith("--")]
    if len(a) < 2: sys.exit(__doc__)
    for x in sys.argv:
        if x.startswith("--") and "=" in x: k, v = x[2:].split("=", 1); OPT[k] = v
    if OPT.get("history") and os.path.exists(OPT["history"]): HIST.update(json.load(open(OPT["history"])))
    D = json.load(open(a[0]))
    B.HTML(string=build(D, sample="--sample" in sys.argv), base_url=B.HERE).write_pdf(a[1]); print("wrote", a[1])
    if OPT.get("history-out"):
        h = json.load(open(OPT["history-out"])) if os.path.exists(OPT["history-out"]) else {"weeks": {}}
        wk_, snap = SNAP[0]; h.setdefault("weeks", {})[wk_] = snap
        os.makedirs(os.path.dirname(OPT["history-out"]) or ".", exist_ok=True); json.dump(h, open(OPT["history-out"], "w"), indent=1)
