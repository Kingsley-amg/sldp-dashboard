"""
NMEP SLDP pilot: Weekly Pilot Progress Report (PDF) for the programme leads.

    python3 tools/report/build_progress_report.py <dashboard.json> <out.pdf>
        [--sample] [--ratings=history/district_ratings.json]
        [--history=history/pilot_progress.json] [--history-out=history/pilot_progress.json]

Answers the questions that decide whether the pilot succeeds: what needs deciding this week,
what changed since last week, whether enrolment will reach the target, patient safety,
follow-up quality, which districts and facilities need escalation, and data quality.
Uses the published aggregates only (no names, phone numbers or Patient IDs).
--ratings reads the weekly facility ratings saved by the district reports (weeks flagged).
--history / --history-out keep a few pilot-level figures per week for the week-on-week trend.
"""
import datetime as dt, json, os, sys
from collections import defaultdict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import build_report as B
import build_district_report as DR
from build_report import rows, S, pct, fp, fn, d_, dlong, dshort, esc, plural, svg, table, plt, GOOD, WARN, BAD, NAVY, TEAL, GOLD, INK2

PREPARED_FOR = os.environ.get("SLDP_PREPARED_FOR", "Dr. Paul Boateng, Deputy Programme Manager, National Malaria Elimination Programme")
PREPARED_BY = os.environ.get("SLDP_PREPARED_BY", "Kingsley Amegah, Data Scientist, National Malaria Elimination Programme")
HIST = {"weeks": {}}
VISITS = [("d0", "Day 0"), ("d3", "Day 3"), ("d7", "Day 7"), ("d14", "Day 14"), ("d28", "Day 28")]
andj = lambda L: "" if not L else L[0] if len(L) == 1 else ", ".join(L[:-1]) + " and " + L[-1]


def arrow(a, b, good_up=True, unit=""):
    """Change from last-but-one week (a) to last week (b), coloured by whether it is good."""
    if a is None or b is None: return '<span class="small">–</span>'
    d = b - a
    if abs(d) < 1e-9: return '<span class="small">no change</span>'
    good = (d > 0) == good_up
    return f'<span style="color:{GOOD if good else BAD};font-weight:600">{"+" if d > 0 else "−"}{fn(round(abs(d)))}{unit}</span>'


def chart_projection(E, today):
    """Cumulative CEM enrolment against the target line, with the projection at the current rate."""
    start, end, T = E["start"], E["end"], E["T"]
    days = (end - start).days
    xs = [start + dt.timedelta(days=i) for i in range(0, days + 1, 7)] + [end]
    fig, ax = plt.subplots(figsize=(7.2, 2.5))
    ax.plot(xs, [min(T, E["tmonth"] * ((x - start).days + 1) / DR.MONTH_DAYS) for x in xs], ls="--", color=GOLD, lw=1.5, label=f"Target to date (reaches {fn(T)} on {end.day} {end:%b})")
    cx = sorted(E["daily"]); run = 0; px, py = [start], [0]
    for d in cx: run += E["daily"][d]; px.append(d); py.append(run)
    px.append(today); py.append(run)
    ax.step(px, py, where="post", color=NAVY, lw=2, label=f"Enrolled ({fn(run)})")
    if E["rate"] > 0:
        ax.plot([today, end], [run, run + E["rate"] * (end - today).days / 7], ls=":", color=TEAL, lw=1.8, label=f"At the current rate ({fn(round(E['rate']))} a week)")
    ax.axhline(T, color="#C9D1D9", lw=0.8, zorder=0)
    ax.set_ylim(0, T * 1.08); ax.set_xlim(start, end + dt.timedelta(days=3))
    import matplotlib.dates as mdates
    ax.xaxis.set_major_locator(mdates.MonthLocator()); ax.xaxis.set_major_formatter(mdates.DateFormatter("%b %Y"))
    ax.tick_params(labelsize=7.5)
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
    ax.grid(axis="y", color="#E6EAEE", lw=0.6)
    ax.legend(fontsize=7.5, frameon=False, loc="upper left")
    fig.tight_layout(); return svg(fig)


def chart_funnel(F):
    cats = [("Completed", GOOD), ("Due now", GOLD), ("Overdue", WARN), ("Missed", BAD), ("Upcoming", "#9DB7C4"), ("Not yet due", "#E1E7EC")]
    fig, ax = plt.subplots(figsize=(7.2, 1.9))
    labels = [lab for _, lab in VISITS]
    for i, (v, _) in enumerate(VISITS):
        left = 0
        for k, c in cats:
            val = F[v].get(k, 0)
            if val:
                ax.barh(i, val, left=left, color=c, height=0.62, zorder=3)
                if val >= 3: ax.text(left + val / 2, i, str(val), ha="center", va="center", fontsize=7, color="white" if k not in ("Not yet due", "Upcoming", "Due now") else INK2)
            left += val
    ax.set_yticks(range(len(labels))); ax.set_yticklabels(labels, fontsize=8); ax.invert_yaxis()
    ax.tick_params(axis="x", labelsize=7)
    for sp in ("top", "right", "left"): ax.spines[sp].set_visible(False)
    ax.grid(axis="x", color="#E6EAEE", lw=0.6, zorder=0)
    from matplotlib.patches import Patch
    ax.legend(handles=[Patch(color=c, label=k) for k, c in cats], fontsize=7, frameon=False, ncol=6, loc="upper center", bbox_to_anchor=(0.5, -0.18))
    fig.tight_layout(); return svg(fig)


def build(D, sample=False):
    rep = B.Report(D); n = rep.nums(); m = D["meta"]
    today = d_(m["today"]); w1, w0 = rep.w1, rep.w0; wk_end = (d_(w1) + dt.timedelta(days=6)).isoformat()
    a, b = rep.week(w0), rep.week(w1)
    gen = dt.datetime.now(dt.timezone.utc).strftime("%d %B %Y, %H:%M GMT")
    d_safety = DR.working_day(today, 3); d_week = DR.week_deadline(today)
    fac = [f for f in rows(D["facilities"]) if f["code"] != "unknown"]; lab = {f["code"]: f["label"] for f in fac}
    act = {r["f"]: r for r in rows(D.get("fac_activity"))}

    # ---- enrolment model (whole pilot)
    V_all = [{"f": f} for f in fac]
    M = DR.enrol_model(D, V_all, today)
    daily = defaultdict(int)
    for r in rows(D.get("enrol_day")): daily[d_(r["d"])] += r["n"]
    T = m["protocol"].get("sample_size") or n["tgt"]; enrolled = sum(daily.values())
    last14 = sum(v for d, v in daily.items() if (today - d).days < 14); rate = last14 / 2
    weeks_left = max(0.1, (M["end"] - today).days / 7); need = max(0, (T - enrolled) / weeks_left)
    due_now = sum(c["to_date"] for c in M["cem"])
    proj_date = (today + dt.timedelta(weeks=(T - enrolled) / rate)) if rate > 0 else None
    E = dict(start=M["start"], end=M["end"], T=T, tmonth=sum(c["f"]["target_month"] for c in M["cem"]), daily=daily, rate=rate)
    gaps = sorted(M["cem"], key=lambda c: -(c["to_date"] - c["total"]))
    last14_f = defaultdict(int)
    for r in rows(D.get("enrol_day")):
        if (today - d_(r["d"])).days < 14: last14_f[r["f"]] += r["n"]

    # ---- facility ratings, by district (same rules as the district reports)
    if RATINGS_FILE[0] and os.path.exists(RATINGS_FILE[0]): DR.HISTORY.update(json.load(open(RATINGS_FILE[0])))
    dists = sorted({f["district"] for f in fac if f["district"] != "Unknown"})
    V_by = {}
    for dn in dists:
        V = DR.facility_view(D, [], dn, today, w1, w0)
        for v in V: v["weeks"] = DR.weeks_flagged(DR.HISTORY, v["f"]["code"], v["rag"])
        V_by[dn] = V
    allV = [v for V in V_by.values() for v in V]
    prev_wk = max((w for w in DR.HISTORY.get("weeks", {}) if w < (today - dt.timedelta(days=today.weekday())).isoformat()), default=None)
    prev = DR.HISTORY["weeks"].get(prev_wk, {}) if prev_wk else {}
    rk = {"Green": 0, "Amber": 1, "Red": 2}
    better = [v for v in allV if v["f"]["code"] in prev and rk[v["rag"]] < rk[prev[v["f"]["code"]]]]
    worse = [v for v in allV if v["f"]["code"] in prev and rk[v["rag"]] > rk[prev[v["f"]["code"]]]]
    escal = [v for v in allV if (v.get("weeks") or 0) >= 4]

    # ---- safety
    hm, sf = rows(D.get("haem")), rows(D.get("safety"))
    ev = rows(D.get("ev")); sae = [r for r in ev if r["serious"]]
    hb_drop, hb_pairs = S(sf, "hb_drop"), S(sf, "hb_pairs"); signs = S(hm, "any_sign")
    sae_late = S(sae, f=lambda r: not r["on_time"]); deaths = S(ev, f=lambda r: r["death"]); hosp = S(ev, f=lambda r: r["hospitalised"])
    ev_new = S(ev, f=lambda r: r["w"] >= w1)

    # ---- follow-up funnel
    F = {v: defaultdict(int) for v, _ in VISITS}
    for r in rows(D.get("fu")):
        st = "Upcoming" if r["status"].startswith("Upcoming") else r["status"]
        if r["visit"] in F: F[r["visit"]][st] += r["n"]
    ltfu_f = defaultdict(int)
    for r in rows(D.get("exits")):
        if str(r["status"]).startswith("Meets LTFU"): ltfu_f[r["f"]] += r["n"]

    # ---- data quality
    lag = rows(D.get("entry_lag")); timely = pct(S(lag, f=lambda r: r["lag"] in ("Same day", "1 day")), S(lag))
    d0l = rows(D.get("d0lag")); d0t = pct(S(d0l, f=lambda r: r["lag"] in ("Same day", "1 day")), S(d0l, f=lambda r: r["lag"] != "No Day 0 date"))
    dq = rows(D.get("dq")); dq_by = defaultdict(int)
    for r in dq: dq_by[r["f"]] += r["n"]
    this_wk = (today - dt.timedelta(days=today.weekday())).isoformat()
    snap = dict(enrolled=enrolled, dq=n["dq"], dq_crit=n["dq_crit"], timely=timely, d0t=d0t, no_d0=n["no_d0"], overdue=n["overdue"], ltfu=n["ltfu"], reporting=n["rep_facs"])
    SNAP[0] = (this_wk, snap)
    ph = max((w for w in HIST.get("weeks", {}) if w < this_wk), default=None); P = HIST["weeks"].get(ph) if ph else None

    # ---- decisions for the programme this week
    dec = []
    if sae: dec.append((0, f"<b>Serious adverse events:</b> {len(sae)} reported{f', {sae_late} of them late' if sae_late else ''}. Review each case and its causality assessment with the safety team by <b>{d_safety:%A %d %B}</b>."))
    if hb_drop: dec.append((0, f"<b>Haemoglobin fall:</b> {hb_drop} CEM {plural(hb_drop, 'participant', 'participants')} had a fall of 2 g/dL or more after primaquine. The safety team should review {plural(hb_drop, 'the case', 'each case')} and confirm management by <b>{d_safety:%A %d %B}</b>."))
    if signs: dec.append((0, f"<b>Haemolysis warning signs</b> (dark urine, jaundice or pallor) recorded in {signs} {plural(signs, 'participant')}: confirm each was assessed and managed."))
    cem_never = [f for f in fac if f["cem_site"] and f["code"] not in act]
    if cem_never: dec.append((1, f"<b>CEM {plural(len(cem_never), 'site')} not reporting:</b> {andj([esc(f['label']) + ' (target ' + fn(f['target_total']) + ')' for f in cem_never])} {'has' if len(cem_never) == 1 else 'have'} not sent any data since the pilot started. A call from NMEP to {'the' if len(cem_never) == 1 else 'each'} in-charge is needed this week."))
    if enrolled < 0.8 * due_now:
        top3 = [c for c in gaps[:3] if c["to_date"] > c["total"]]
        dec.append((1, f"<b>Enrolment is behind:</b> {fn(enrolled)} enrolled against {fn(due_now)} due by now. "
                       + (f"At the current rate of {fn(round(rate))} a week the {fn(T)} target would be reached around {proj_date:%B %Y}, not by {dlong(M['end'].isoformat())}; " if proj_date else "No one was enrolled in the last two weeks; ")
                       + f"about {fn(round(need))} a week are needed from now. Agree a catch-up plan with {andj([esc(c['f']['label']) for c in top3])}, which hold the largest gaps."))
    if n["no_d0"]:
        by = defaultdict(int)
        for r in rows(D.get("consent")):
            if r["consent"] == "No Day 0 form yet": by[r["f"]] += r["n"]
        topf = sorted(by.items(), key=lambda x: -x[1])[:3]
        dec.append((1, f"<b>{n['no_d0']} CEM patients have no Day 0 form</b>, so no baseline haemoglobin ({andj([esc(lab.get(c, c)) + ' ' + str(k) for c, k in topf])}). The district reports ask for them by {d_safety:%A %d %B}; follow up if they are still missing next Monday."))
    if n["ltfu"]:
        topl = sorted(ltfu_f.items(), key=lambda x: -x[1])[:2]
        dec.append((2, f"<b>{n['ltfu']} {plural(n['ltfu'], 'participant meets', 'participants meet')} the lost-to-follow-up definition</b> ({andj([esc(lab.get(c, c)) + ' ' + str(k) for c, k in topl])}). Ask the CEM focal persons to trace them by phone and home visit before the Day 28 window closes."))
    if escal: dec.append((1, f"<b>Escalate to the Regional Health Directorate:</b> {andj([esc(v['f']['label']) for v in escal])} {'has' if len(escal) == 1 else 'have'} been red or amber for 4 weeks or more."))
    if b["dotp"] is not None and b["dotp"] < 95: dec.append((2, f"<b>Directly observed doses</b> were {fp(b['dotp'], 0)} last week (target above 95%)."))
    dec.sort(key=lambda x: x[0]); dec = dec[:5]

    # ---- page 1
    head = f"""<div class="head"><div class="org">Ghana Health Service · National Malaria Elimination Programme (NMEP)</div>
<h1>SLDP Pilot: Weekly Progress Report</h1>
<div class="sub">Week of {dlong(w1)} to {dlong(wk_end)}, with figures to {dlong(m['today'])}<br/>
Report generated {gen} · data as of {esc(m.get('pulled_at') or m.get('generated_at'))} · pilot start {dlong(m['pilot_start'])}</div></div>
<p class="small" style="margin:-4pt 0 8pt">Prepared for {esc(PREPARED_FOR)}.<br/>Prepared by {esc(PREPARED_BY)}.</p>"""
    samp = '<div class="sample"><b>SAMPLE FOR REVIEW.</b> All figures are the live data as of the time above.</div>' if sample else ""
    alert = ""
    if sae or hb_drop or signs or deaths:
        alert = (f'<div class="callout warn" style="border-left-color:#C0392B"><p style="font:700 10.5pt Inter;color:#A12A1F;margin-bottom:3pt">Patient safety</p><p style="margin:0">'
                 + f"{len(sae)} serious adverse {plural(len(sae), 'event')}{f' ({sae_late} reported late)' if sae_late else ''}; {hb_drop} {plural(hb_drop, 'participant')} with a haemoglobin fall of 2 g/dL or more (of {hb_pairs} with a Day 0 and Day 3 result); "
                 + f"{signs} with haemolysis warning signs; {hosp} hospitalised; {deaths} {plural(deaths, 'death')}. Section 3 has the detail.</p></div>")
    decbox = ('<div class="callout warn" style="margin-top:4pt"><p style="font:700 10.5pt Inter;color:#A12A1F;margin-bottom:4pt">Decisions and actions this week</p><ol style="margin:0 0 2pt 16pt;padding:0">'
              + "".join(f'<li style="margin:3pt 0;text-align:left">{t}</li>' for _, t in dec) + "</ol></div>") if dec else '<div class="callout"><p><b>No decision needed this week.</b> The pilot is on track.</p></div>'
    kp = [(f"{fn(enrolled)}", f"enrolled in CEM, of {fn(T)} ({fp(pct(enrolled, T), 0)})", "r" if enrolled < 0.8 * due_now else "g"),
          (fn(due_now), "due by now on the targets", ""),
          (fn(round(need)), f"a week needed to reach {fn(T)} (current {fn(round(rate))})", "r" if rate < need else "g"),
          (f"{n['rep_facs']}/{len(fac)}", "facilities that have sent data", "a" if n["rep_facs"] < len(fac) else "g"),
          (fn(n["overdue"] + n["due_now"]), "follow-up contacts due or overdue", "r" if n["overdue"] else "a"),
          (str(len(sae)), "serious adverse events", "r" if sae else "g")]
    kpt = '<table class="kp"><tr>' + "".join(f'<td class="{c}"><span class="v">{v}</span><span class="k">{esc(k)}</span></td>' for v, k, c in kp) + "</tr></table>"

    # ---- 1. what changed
    act_w = lambda w: len({r["f"] for r in rows(D.get("subs_week")) if r["w"] == w})
    ch = [("Patients registered", a["reg"], b["reg"], True, ""), ("SLDP doses given", a["giv"], b["giv"], True, ""),
          ("SLDP coverage of P. falciparum cases", a["cov"], b["cov"], True, "%"), ("Doses directly observed", a["dotp"], b["dotp"], True, "%"),
          ("Patients enrolled in CEM", a["enr"], b["enr"], True, ""), ("Follow-up contacts completed", a["contacts"], b["contacts"], True, ""),
          ("Facilities that sent data", act_w(w0), act_w(w1), True, ""), ("Forms submitted", a["subs"], b["subs"], True, ""),
          ("Adverse events reported", a["ev"], b["ev"], False, "")]
    show = lambda v, u: "–" if v is None else (fp(v, 0) if u == "%" else fn(v))
    ch_rows = [[esc(k), show(x, u), show(y, u), arrow(x, y, g, " pts" if u == "%" else "")] for k, x, y, g, u in ch]
    started = [f for f in fac if f["code"] in act and act[f["code"]].get("first") and act[f["code"]]["first"] >= w1]
    quiet = [f for f in fac if f["code"] in act and 7 <= (today - d_(act[f["code"]]["last"])).days < 14]
    s1 = (f'<h2><span class="num">1</span>What changed since last week</h2>'
          + f"<p>Last week ({dshort(w1)} to {dshort(wk_end)}) compared with the week before ({dshort(w0)} to {dshort((d_(w0) + dt.timedelta(days=6)).isoformat())}). "
          + (f"{andj([esc(f['label']) for f in started])} sent {'its' if len(started) == 1 else 'their'} first data. " if started else "No facility started reporting. ")
          + (f"{andj([esc(f['label']) for f in quiet])} {'has' if len(quiet) == 1 else 'have'} gone quiet (nothing for 7 to 13 days). " if quiet else "")
          + (f"Ratings improved at {andj([esc(v['f']['label']) for v in better])}. " if better else "")
          + (f"Ratings got worse at {andj([esc(v['f']['label']) for v in worse])}. " if worse else "")
          + ("" if prev else "Facility rating changes will show from the second weekly report.")
          + "</p>" + table(["Indicator", f"Week of {dshort(w0)}", f"Week of {dshort(w1)}", "Change"], ch_rows, right=(1, 2, 3), cls="t sm"))

    # ---- 2. target
    gap_rows = [[esc(c["f"]["label"]), esc(c["f"]["district"]), fn(c["f"]["target_total"]), fn(c["to_date"]), fn(c["total"]), fn(max(0, c["to_date"] - c["total"])),
                 fn(last14_f.get(c["f"]["code"], 0)), "Never reported" if c["f"]["code"] not in act else ""] for c in gaps]
    s2 = (f'<h2><span class="num">2</span>Will the pilot reach its enrolment target?</h2>'
          + f"<p>The target is <b>{fn(T)}</b> patients enrolled in cohort event monitoring by {dlong(M['end'].isoformat())}. <b>{fn(enrolled)}</b> have been enrolled ({fp(pct(enrolled, T), 0)}), against about {fn(due_now)} due by now ({fp(pct(enrolled, due_now), 0)} of the target to date). "
          + f"Over the last two weeks enrolment averaged {fn(round(rate))} a week; {fn(round(need))} a week are needed from now to reach the target on time. "
          + (f"At the current rate the target would be reached around <b>{proj_date:%B %Y}</b>." if proj_date else "") + "</p>"
          + B.fig(chart_projection(E, today), 1, "Cumulative CEM enrolment against target", "Solid: patients enrolled. Dashed: the monthly targets accumulated since the pilot start. Dotted: where enrolment ends if the last two weeks' rate continues.")
          + "<h3>CEM sites, largest gap first</h3>"
          + table(["CEM site", "District", "Overall target", "Due by now", "Enrolled", "Gap", "Last 2 weeks", "Note"], gap_rows, right=(2, 3, 4, 5, 6), cls="t sm")
          + f'<p class="small"><b>Table 1.</b> Gap: due by now minus enrolled. {esc(gaps[0]["f"]["label"])} carries {fp(pct(gaps[0]["f"]["target_total"], T), 0)} of the whole target, so its pace decides whether the pilot finishes on time.</p>')

    # ---- 3. safety
    sf_rows = [["Adverse events reported (CEM and spontaneous)", fn(len(ev) and S(ev)), fn(ev_new)],
               ["Serious adverse events", fn(S(sae)), fn(S(sae, f=lambda r: r["w"] >= w1))],
               ["Serious events reported within 7 days", f"{S(sae, f=lambda r: r['on_time'])} of {S(sae)}" if sae else "–", ""],
               ["Hospitalised after an adverse event", fn(hosp), ""], ["Deaths", fn(deaths), ""],
               ["Haemoglobin fall of 2 g/dL or more (Day 0 to Day 3)", f"{hb_drop} of {hb_pairs}", ""],
               ["Haemolysis warning signs (dark urine, jaundice, pallor)", fn(signs), ""],
               ["CEM participants with an adverse event, per 1,000", f"{1000 * n['ae'] / n['cohort']:.0f}" if n["cohort"] else "–", ""]]
    s3 = (f'<h2><span class="num">3</span>Patient safety</h2>'
          + f"<p>{fn(n['cohort'])} patients are in cohort event monitoring. {fn(S(ev))} adverse {plural(S(ev), 'event has', 'events have')} been reported, {fn(S(sae))} serious. "
          + (f"{hb_drop} {plural(hb_drop, 'participant')} had a fall in haemoglobin of 2 g/dL or more between Day 0 and Day 3, out of {hb_pairs} with both results; these need clinical review. " if hb_drop else f"No fall in haemoglobin of 2 g/dL or more among the {hb_pairs} participants with Day 0 and Day 3 results. ")
          + f"Only {hb_pairs} of {n['cohort']} participants have both Hb results, mostly because Day 0 forms are missing, so a fall in the rest cannot yet be seen.</p>"
          + table(["Indicator", "Since the pilot started", "Last week and this week"], sf_rows, right=(1, 2), cls="t sm"))

    # ---- 4. follow-up
    fu_rows = []
    for v, labl in VISITS:
        f = F[v]; due = f["Completed"] + f["Due now"] + f["Overdue"] + f["Missed"]
        fu_rows.append([labl, fn(due), fn(f["Completed"]), fp(pct(f["Completed"], due), 0), fn(f["Due now"]), fn(f["Overdue"]), fn(f["Missed"]), fn(f["Upcoming"] + f["Not yet due"])])
    tot_due = sum(F[v]["Completed"] + F[v]["Due now"] + F[v]["Overdue"] + F[v]["Missed"] for v, _ in VISITS); tot_done = sum(F[v]["Completed"] for v, _ in VISITS)
    s4 = (f'<h2><span class="num">4</span>Follow-up quality</h2>'
          + f"<p>Of {fn(tot_due)} follow-up contacts that have fallen due, {fn(tot_done)} were completed ({fp(pct(tot_done, tot_due), 0)}). "
          + f"Day 0 is the weakest point: {fn(F['d0']['Missed'])} Day 0 forms were never entered, which also leaves these patients without a baseline haemoglobin. "
          + (f"{n['ltfu']} {plural(n['ltfu'], 'participant meets', 'participants meet')} the lost-to-follow-up definition (2 missed contacts)." if n["ltfu"] else "") + "</p>"
          + B.fig(chart_funnel(F), 2, "Follow-up contacts by visit and status", "Missed: the visit window closed without a contact. Overdue: past the due date but still in the window.")
          + table(["Visit", "Fallen due", "Completed", "% completed", "Due now", "Overdue", "Missed", "Not yet due"], fu_rows, right=(1, 2, 3, 4, 5, 6, 7), cls="t sm"))

    # ---- 5. districts
    d_rows = []
    for dn, V in V_by.items():
        cem_c = [c for c in M["cem"] if c["f"]["district"] == dn]
        d_rows.append([esc(dn), f"{sum(v['status'] != 'Never reported' for v in V)} of {len(V)}", str(sum(v["rag"] == "Red" for v in V)), str(sum(v["rag"] == "Amber" for v in V)),
                       f"{fn(sum(c['total'] for c in cem_c))} of {fn(sum(c['to_date'] for c in cem_c))}", fn(sum(v["no_d0"] for v in V)), fn(sum(v["overdue"] for v in V)),
                       fn(sum(1 for v in V if (v.get("weeks") or 0) >= 2)), fn(sum(1 for v in V if (v.get("weeks") or 0) >= 4))])
    s5 = (f'<h2><span class="num">5</span>District accountability</h2>'
          + "<p>Each District Health Director receives their own district report every Monday, with the same ratings. This table is for the programme only: it shows where the Directors' support is most needed and which facilities are due for escalation.</p>"
          + table(["District", "Reporting", "Red", "Amber", "CEM enrolled of due", "No Day 0 form", "Overdue contacts", "Flagged 2+ wks", "Escalate"], d_rows, right=(1, 2, 3, 4, 5, 6, 7, 8), cls="t sm")
          + '<p class="small"><b>Table 2.</b> Ratings follow the district report rules. Reporting: facilities that have sent data. Flagged: consecutive weekly reports rated red or amber. Escalate: 4 weeks or more, to be raised with the Regional Health Directorate.</p>'
          + (f"<p>Due for escalation now: {andj([esc(v['f']['label']) + ' (' + esc(v['f']['district']) + ', ' + str(v['weeks']) + ' weeks)' for v in escal])}.</p>" if escal else "<p>No facility has yet been flagged for 4 weeks in a row.</p>"))

    # ---- 6. data quality
    cmp_ = lambda k, good_up: "" if not P or P.get(k) is None or snap.get(k) is None else " " + arrow(P[k], snap[k], good_up)
    top_dq = sorted(dq_by.items(), key=lambda x: -x[1])[:3]
    s6 = (f'<h2><span class="num">6</span>Data quality</h2>'
          + table(["Measure", "Now", "Change since last report"],
                  [["Open data-quality issues", fn(n["dq"]), cmp_("dq", False) or "–"], ["of which critical", fn(n["dq_crit"]), cmp_("dq_crit", False) or "–"],
                   ["Records entered within a day of the visit", fp(timely, 0), cmp_("timely", True) or "–"], ["Day 0 CEM form within a day of primaquine", fp(d0t, 0), cmp_("d0t", True) or "–"]],
                  right=(1, 2), cls="t sm")
          + f"<p>Most open issues are at {andj([esc(lab.get(c, c)) + ' (' + str(k) + ')' for c, k in top_dq])}. Late entry from paper is the main cause of missing Day 0 forms; entering on the device at the visit fixes both.</p>"
          + ("" if P else '<p class="small">Changes will show from the second weekly report.</p>')
          + '<p class="small">The detailed NMEP SLDP Pilot Monitoring Report, with every indicator and facility table, is attached to the same e-mail.</p>')

    css = B.CSS.replace("FONTS/", "file://" + B.FONTS + "/").replace("DATAASOF", esc(m.get("pulled_at") or "")).replace("SCOPETEXT", "All pilot facilities · Weekly progress")
    css = css.replace('content:"NMEP  ·  SLDP Pilot Monitoring Report"', 'content:"NMEP  ·  SLDP Pilot Weekly Progress Report"')
    css = css.replace("@page:first{margin:0;@top-left{content:none}@top-right{content:none}@bottom-left{content:none}@bottom-right{content:none}}", "")
    return f"<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'><style>{css}{DR.EXTRA_CSS}</style></head><body>{head}{samp}{alert}{decbox}{kpt}{s1}{s2}{s3}{s4}{s5}{s6}</body></html>"


RATINGS_FILE = [""]
SNAP = [None]

if __name__ == "__main__":
    a = [x for x in sys.argv[1:] if not x.startswith("--")]
    if len(a) < 2: sys.exit(__doc__)
    opt = lambda k: next((x.split("=", 1)[1] for x in sys.argv if x.startswith(f"--{k}=")), None)
    RATINGS_FILE[0] = opt("ratings") or ""
    if opt("history") and os.path.exists(opt("history")): HIST.update(json.load(open(opt("history"))))
    D = json.load(open(a[0]))
    B.HTML(string=build(D, sample="--sample" in sys.argv), base_url=B.HERE).write_pdf(a[1]); print("wrote", a[1])
    if opt("history-out"):
        h = json.load(open(opt("history-out"))) if os.path.exists(opt("history-out")) else {"weeks": {}}
        wk, snap = SNAP[0]; h.setdefault("weeks", {})[wk] = snap; json.dump(h, open(opt("history-out"), "w"), indent=1)
