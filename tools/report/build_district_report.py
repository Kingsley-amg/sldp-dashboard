"""
NMEP SLDP pilot: weekly District Monitoring Report (PDF) for one District Health Director.

    python3 tools/report/build_district_report.py <dashboard.json> <queue.json> "<District>" <out.pdf>
        [--baseline] [--sample] [--director="Dr. Name"] [--history=in.json] [--history-out=out.json]

Covers every pilot facility in the district, CEM and non-CEM: whether it is reporting, how it
is performing, a red/amber/green rating with the reasons, the patient follow-up list for action
(Patient ID, facility, what is due; no names or phone numbers), and the actions requested.
--baseline marks the first report (status as of the first run). --sample marks a preview.
"""
import datetime as dt, json, os, sys
from collections import defaultdict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import build_report as B   # shared fonts, palette, helpers and page style
from build_report import rows, S, pct, fp, fn, d_, dlong, dshort, esc, plural, svg, table, pill, plt, GOOD, WARN, BAD, NAVY, TEAL, GOLD, INK2, GREY

DASH = B.DASHBOARD_URL
HISTORY = {"weeks": {}}   # earlier weekly ratings: {"weeks": {"2026-12-14": {"GA0403": "Red", ...}}}
RATINGS = {}
CURRENT_WEEK = [""]               # this run's ratings, saved for next week's "weeks flagged"
SIGNER_NAME = os.environ.get("SLDP_SIGNER_NAME", "Dr. Paul Boateng")
SIGNER_TITLE = os.environ.get("SLDP_SIGNER_TITLE", "Deputy Programme Manager, National Malaria Elimination Programme")
DIRECTOR = [""]                   # --director="Dr. ..." puts the Director's name in the salutation
QUIET_DAYS, RED_DAYS = 7, 14
DOT_TARGET, COV_TARGET, TIMELY_TARGET = 95, 80, 70


def facility_view(D, Q, district, today, w1, w0):
    fac = [f for f in rows(D["facilities"]) if f.get("district") == district and f["code"] != "unknown"]
    codes = {f["code"] for f in fac}
    F = lambda k: [r for r in rows(D.get(k)) if r.get("f") in codes]
    act = {r["f"]: r for r in F("fac_activity")}
    reg, subs, lag, dq, cs, qc = F("reg"), F("subs_week"), F("entry_lag"), F("dq"), F("consent"), F("queue")
    q_by = defaultdict(list)
    for r in Q: q_by[r.get("facility")].append(r)
    out = []
    for f in fac:
        c = f["code"]; a = act.get(c); R = [r for r in reg if r["f"] == c]
        days = (today - d_(a["last"])).days if a else None
        status = "Never reported" if not a else ("Quiet" if days >= QUIET_DAYS else "Reporting")
        g = lambda k: S(R, k)
        L = [r for r in lag if r["f"] == c]; timely = pct(S(L, f=lambda r: r["lag"] in ("Same day", "1 day")), S(L))
        no_d0 = S(cs, f=lambda r: r["f"] == c and r["consent"] == "No Day 0 form yet")
        overdue = S(qc, f=lambda r: r["f"] == c and r["status"] == "Overdue"); due = S(qc, f=lambda r: r["f"] == c and r["status"] == "Due now")
        v = dict(f=f, status=status, last=a["last"] if a else None, days=days, wk=S(subs, f=lambda r: r["f"] == c and r["w"] == w1),
                 wk0=S(subs, f=lambda r: r["f"] == c and r["w"] == w0), total=a["n"] if a else 0, reg=g("registered"), pf=g("pf"), giv=g("given"),
                 dot=g("dot"), enr=g("enrolled"), cov=pct(g("given"), g("pf")), dotp=pct(g("dot"), g("given")), timely=timely,
                 issues=S(dq, f=lambda r: r["f"] == c), no_d0=no_d0, overdue=overdue, due=due, queue=len(q_by.get(f["label"], [])))
        red, amber = [], []
        if status == "Never reported": red.append("has not sent any data since the pilot started")
        elif days >= RED_DAYS: red.append(f"no data for {days} days")
        elif days >= QUIET_DAYS: amber.append(f"no data for {days} days")
        if no_d0: red.append(f"{no_d0} CEM {plural(no_d0, 'patient')} enrolled with no Day 0 CEM form")
        if overdue: red.append(f"{overdue} follow-up {plural(overdue, 'contact')} overdue")
        if v["giv"] and v["dotp"] is not None and v["dotp"] < DOT_TARGET: (red if v["dotp"] < 50 else amber).append(f"only {fp(v['dotp'], 0)} of doses directly observed (target above {DOT_TARGET}%)")
        if v["pf"] and v["cov"] is not None and v["cov"] < COV_TARGET: amber.append(f"SLDP given to {fp(v['cov'], 0)} of P. falciparum cases (target above {COV_TARGET}%)")
        if timely is not None and timely < TIMELY_TARGET: amber.append(f"only {fp(timely, 0)} of records entered within a day")
        if v["issues"]: amber.append(f"{v['issues']} open data-quality {plural(v['issues'], 'issue')}")
        v["rag"] = "Red" if red else ("Amber" if amber else "Green"); v["why"] = red + amber
        out.append(v)
    order = {"Red": 0, "Amber": 1, "Green": 2}
    out.sort(key=lambda v: (order[v["rag"]], not v["f"]["cem_site"], -v["reg"], v["f"]["label"]))
    return out


def weeks_flagged(history, code, rag):
    """Consecutive weekly reports (including this one) in which the facility was red or amber."""
    if rag == "Green": return 0
    n = 1
    this_wk = CURRENT_WEEK[0]
    for wk in sorted((w for w in history.get("weeks", {}) if w < this_wk), reverse=True):
        if history["weeks"][wk].get(code) in ("Red", "Amber"): n += 1
        else: break
    return n


# Ghana public holidays with fixed dates, plus Easter 2027 (Eid dates move each year; add them here when announced)
HOLIDAYS = {(1, 1), (1, 7), (3, 6), (5, 1), (7, 1), (8, 4), (9, 21), (12, 25), (12, 26)}
HOLIDAY_DATES = {dt.date(2026, 12, 4), dt.date(2027, 3, 26), dt.date(2027, 3, 29), dt.date(2027, 12, 3)}
is_work = lambda d: d.weekday() < 5 and (d.month, d.day) not in HOLIDAYS and d not in HOLIDAY_DATES


def working_day(d, n):
    while n > 0:
        d += dt.timedelta(days=1)
        if is_work(d): n -= 1
    return d


def week_deadline(today):
    """The last working day of this week (normally Friday), at least two working days away."""
    d = today + dt.timedelta(days=(4 - today.weekday()) % 7 or 7)
    while not is_work(d): d -= dt.timedelta(days=1)
    return max(d, working_day(today, 2))


def action_for(v, d_safety, d_week):
    f, A = v["f"], []; ds, dw = f"{d_safety:%A %d %B}", f"{d_week:%A %d %B}"
    if v["status"] == "Never reported":
        A.append(f"Confirm the facility has the Kobo form links, a working phone or tablet and a trained person, and that it starts reporting by {dw}. If it has seen no malaria cases, ask it to confirm that in writing.")
    elif v["status"] == "Quiet":
        A.append(f"Call the in-charge: confirm whether the facility has seen no malaria cases since {dshort(v['last'])} or has stopped entering data, and resolve the cause by {dw}.")
    if v["no_d0"]: A.append(f"Have the CEM focal person enter the {v['no_d0']} missing Day 0 CEM {plural(v['no_d0'], 'form')} by {ds}, using the Patient IDs in the list below.")
    if v["overdue"] or v["due"]: A.append(f"Complete the {v['overdue'] + v['due']} due or overdue follow-up {plural(v['overdue'] + v['due'], 'contact')} in the patient list below by {ds} and record each in Form 2.")
    if v["giv"] and v["dotp"] is not None and v["dotp"] < DOT_TARGET:
        A.append("Ensure the primaquine dose is swallowed in front of the officer, with the first ACT dose; provide water or a light snack at the dispensing point.")
    if v["pf"] and v["cov"] is not None and v["cov"] < COV_TARGET:
        A.append("Review why eligible P. falciparum patients are not given SLDP (stock, counselling, refusals) and report back.")
    if v["issues"]: A.append("Correct the flagged records in Kobo (see the Data quality tab on the dashboard).")
    if v["timely"] is not None and v["timely"] < TIMELY_TARGET: A.append("Enter forms on the day of the visit, on the device, rather than later from paper.")
    return A


def chart_status(V):
    if not V: return None
    n = {k: sum(1 for v in V if v["rag"] == k) for k in ("Red", "Amber", "Green")}
    st = {k: sum(1 for v in V if v["status"] == k) for k in ("Reporting", "Quiet", "Never reported")}
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(7.2, 1.25))
    for ax, data, cols, title in ((a1, st, [GOOD, GOLD, "#C9D1D9"], "Reporting status"), (a2, n, [BAD, WARN, GOOD], "Overall rating")):
        left = 0
        for (k, val), c in zip(data.items(), cols):
            if val:
                ax.barh(0, val, left=left, color=c, height=0.5, zorder=3)
                ax.text(left + val / 2, 0, f"{k}\n{val}", ha="center", va="center", fontsize=8, color="white" if c not in ("#C9D1D9",) else INK2, fontweight="semibold")
            left += val
        ax.set_xlim(0, max(1, left)); ax.set_yticks([]); ax.set_xticks([]); ax.set_title(title, fontsize=9, color=NAVY, loc="left")
        for s in ax.spines.values(): s.set_visible(False)
        ax.grid(False)
    fig.tight_layout(); return svg(fig)


# ---------------------------------------------------------------- enrolment against target
MONTH_DAYS = 30.4375


def enrol_model(D, V, today):
    """Weekly and monthly CEM enrolment against target for each CEM facility, and weekly
    registrations for each non-CEM facility. Targets: target_month per month from the pilot
    start, capped at target_total (the CEM enrolment targets in the facility list)."""
    start = d_(D["meta"]["pilot_start"]); months = (D["meta"].get("protocol") or {}).get("enrol_months") or 5
    end = (dt.date(start.year + (start.month - 1 + months) // 12, (start.month - 1 + months) % 12 + 1, 1) + dt.timedelta(days=start.day - 2))
    wk0 = start - dt.timedelta(days=start.weekday()); weeks = []
    while wk0 <= today: weeks.append(wk0); wk0 += dt.timedelta(days=7)
    day = defaultdict(lambda: defaultdict(int))
    for r in rows(D.get("enrol_day")): day[r["f"]][d_(r["d"])] += r["n"]
    regw = defaultdict(lambda: defaultdict(int))
    for r in rows(D.get("reg")): regw[r["f"]][r["w"]] += r.get("registered") or 0
    tgt_to = lambda f, t: 0 if t < start else min(f["target_total"], f["target_month"] * ((t - start).days + 1) / MONTH_DAYS)
    mons = []; m = dt.date(start.year, start.month, 1)
    while m <= today: mons.append(m); m = dt.date(m.year + m.month // 12, m.month % 12 + 1, 1)
    cem, non = [], []
    for v in V:
        f = v["f"]; c = f["code"]
        if f["cem_site"] and f.get("target_total"):
            wk_n = [sum(n for d, n in day[c].items() if w <= d < w + dt.timedelta(days=7) and d <= today) for w in weeks]
            ends = [min(w + dt.timedelta(days=6), today) for w in weeks]
            cum = [sum(n for d, n in day[c].items() if d <= e) for e in ends]
            mon = []
            for m in mons:
                nxt = dt.date(m.year + m.month // 12, m.month % 12 + 1, 1); dim = (nxt - m).days
                first = max(m, start); share = ((nxt - first).days) / dim       # the start month is pro-rated
                mon.append((m, sum(n for d, n in day[c].items() if m <= d < nxt), round(f["target_month"] * share)))
            cem.append(dict(f=f, wk=wk_n, cum=cum, tcum=[tgt_to(f, e) for e in ends], twk=f["target_month"] * 7 / MONTH_DAYS, mon=mon,
                            total=cum[-1] if cum else 0, to_date=round(tgt_to(f, today))))
        elif not f["cem_site"]:
            non.append(dict(f=f, wk=[regw[c].get(w.isoformat(), 0) for w in weeks]))
    return dict(start=start, end=end, weeks=weeks, mons=mons, cem=cem, non=non)


def _axes_style(ax, weeks):
    ax.set_xticks(range(len(weeks))); ax.set_xticklabels([f"{w.day} {w:%b}" for w in weeks], fontsize=7)
    ax.tick_params(axis="y", labelsize=7); ax.set_ylim(bottom=0)
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
    ax.grid(axis="y", color="#E6EAEE", lw=0.6, zorder=0)


def chart_enrolment(M, district):
    """One row per CEM facility (district total first): each week, and cumulative, against target."""
    if not M["cem"]: return None
    W = M["weeks"]; x = range(len(W))
    tot = dict(f={"label": f"{district} (all CEM sites)", "target_total": sum(c["f"]["target_total"] for c in M["cem"])},
               wk=[sum(c["wk"][i] for c in M["cem"]) for i in x], cum=[sum(c["cum"][i] for c in M["cem"]) for i in x],
               tcum=[sum(c["tcum"][i] for c in M["cem"]) for i in x], twk=sum(c["twk"] for c in M["cem"]))
    R = [tot] + M["cem"] if len(M["cem"]) > 1 else M["cem"]
    fig, axs = plt.subplots(len(R), 2, figsize=(7.2, 1.75 * len(R)), squeeze=False)
    for i, c in enumerate(R):
        a, b = axs[i]
        a.plot(x, [c["twk"]] * len(W), ls="--", color=GOLD, lw=1.4, label="Target", zorder=2)
        a.plot(x, c["wk"], marker="o", ms=3.5, color=NAVY if i or len(R) == 1 else TEAL, lw=1.8, label="Enrolled", zorder=3)
        a.set_title(f"{c['f']['label']}: enrolled each week", fontsize=8.2, color=NAVY, loc="left", fontweight="semibold")
        b.plot(x, c["tcum"], ls="--", color=GOLD, lw=1.4, label="Target to date", zorder=2)
        b.plot(x, c["cum"], marker="o", ms=3.5, color=NAVY if i or len(R) == 1 else TEAL, lw=1.8, label="Enrolled to date", zorder=3)
        b.set_title(f"Cumulative: {fn(c['cum'][-1])} of {fn(round(c['tcum'][-1]))} due by now; overall target {fn(c['f']['target_total'])}", fontsize=8.2, color=NAVY, loc="left", fontweight="semibold")
        _axes_style(a, W); _axes_style(b, W)
        a.set_ylim(top=max(max(c["wk"]), c["twk"]) * 1.25 + 0.5); b.set_ylim(top=max(max(c["cum"]), c["tcum"][-1]) * 1.2 + 0.5)
        if i == 0:
            a.legend(fontsize=7, frameon=False, loc="upper left", ncol=2); b.legend(fontsize=7, frameon=False, loc="upper left", ncol=2)
    fig.tight_layout(h_pad=1.2); return svg(fig)


def chart_noncem(M):
    N = [n for n in M["non"] if sum(n["wk"])]
    if not N: return None
    W = M["weeks"]; x = range(len(W)); cols = [TEAL, NAVY, GOLD, "#D1495B", "#6C8EAD", "#8A94A6", "#2E8B57"]
    fig, ax = plt.subplots(figsize=(7.2, 2.0))
    for k, n in enumerate(N): ax.plot(x, n["wk"], marker="o", ms=3.5, lw=1.6, color=cols[k % len(cols)], label=n["f"]["label"])
    _axes_style(ax, W); ax.set_ylabel("Patients registered", fontsize=7.5); ax.legend(fontsize=7, frameon=False, ncol=3, loc="upper left")
    ax.set_ylim(top=max(max(n["wk"]) for n in N) * 1.35 + 0.5)
    fig.tight_layout(); return svg(fig)


def enrolment_section(D, V, district, today):
    M = enrol_model(D, V, today); C = M["cem"]
    andj = lambda L: L[0] if len(L) == 1 else ", ".join(L[:-1]) + " and " + L[-1]
    if not C and not M["non"]: return ""
    T = sum(c["f"]["target_total"] for c in C); E = sum(c["total"] for c in C); TD = sum(c["to_date"] for c in C)
    end_txt = f"{M['end'].day} {M['end']:%B %Y}"
    behind = [c for c in C if c["to_date"] and c["total"] < 0.8 * c["to_date"]]
    txt = (f"<p>The {len(C)} CEM {plural(len(C), 'site')} in {esc(district)} {'has' if len(C) == 1 else 'have'} a combined target of <b>{fn(T)}</b> patients enrolled in follow-up by {end_txt}. "
           f"By today about {fn(TD)} should have been enrolled; <b>{fn(E)}</b> {plural(E, 'has', 'have')} been ({fp(pct(E, TD), 0)} of the target to date, {fp(pct(E, T), 0)} of the overall target). "
           + (f"{andj([esc(c['f']['label']) for c in behind])} {'is' if len(behind) == 1 else 'are'} below 80% of {'its' if len(behind) == 1 else 'their'} target to date." if behind else "Every CEM site is at or above 80% of its target to date.")
           + "</p>") if C else "<p>There is no CEM site in this district, so there are no enrolment targets.</p>"
    mh = [f"{m:%b}" + (" so far" if m.year == today.year and m.month == today.month else "") for m in M["mons"]]
    t_rows = []
    for c in C:
        t_rows.append([esc(c["f"]["label"])] + [f"{fn(n)} / {fn(t)}" for _, n, t in c["mon"]]
                      + [fn(c["total"]), fn(c["to_date"]), fp(pct(c["total"], c["to_date"]), 0), fn(c["f"]["target_total"]), fp(pct(c["total"], c["f"]["target_total"]), 0)])
    if len(C) > 1:
        t_rows.append(["<b>District total</b>"] + [f"<b>{fn(sum(c['mon'][i][1] for c in C))} / {fn(sum(c['mon'][i][2] for c in C))}</b>" for i in range(len(M["mons"]))]
                      + [f"<b>{fn(E)}</b>", f"<b>{fn(TD)}</b>", f"<b>{fp(pct(E, TD), 0)}</b>", f"<b>{fn(T)}</b>", f"<b>{fp(pct(E, T), 0)}</b>"])
    nm = len(M["mons"])
    tab = (table(["CEM site"] + mh + ["Enrolled to date", "Due by now", "% of due", "Overall target", "% of overall"],
                 t_rows, right=tuple(range(1, nm + 6)), cls="t sm")
           + f'<p class="small"><b>Table 1.</b> Month columns: enrolled / target for that month. Enrolment: patients consented into cohort event monitoring (CEM). Monthly target from the facility target list; the first month is pro-rated from the pilot start ({M["start"].day} {M["start"]:%B}), and the current month shows enrolment so far against the full month\'s target. Due by now: the monthly target accumulated day by day since the pilot start, capped at the overall target.</p>') if C else ""
    g1 = B.fig(chart_enrolment(M, district), 2, "CEM enrolment against target, by week", "Left: patients enrolled each week (solid) against the weekly share of the monthly target (dashed). Right: total enrolled so far against the target due by that week. Weeks start on Monday; the last week is the current one, so far.") if C else ""
    nonr = sum(sum(n["wk"]) for n in M["non"])
    g2 = (f"<h3>Non-CEM sites: patients registered each week</h3><p>Non-CEM sites give SLDP without enrolling patients in follow-up, so they have no enrolment target. "
          + (f"Together they have registered {fn(nonr)} {plural(nonr, 'patient')} since the pilot started.</p>" + B.fig(chart_noncem(M), 3, "Patients registered each week at non-CEM sites", "Form 1 registrations. Sites with none are not drawn.")
             if nonr else f"None of the {len(M['non'])} non-CEM {plural(len(M['non']), 'site')} in the district has registered a patient yet.</p>")) if M["non"] else ""
    return f'<h2><span class="num">2</span>Enrolment against target</h2>{txt}{tab}{g1}{g2}'


EXTRA_CSS = """
.rag{display:inline-block;padding:1pt 7pt;border-radius:8pt;font:700 7.4pt Inter;color:#fff}
.rag.Red{background:#C0392B}.rag.Amber{background:#D98E04}.rag.Green{background:#2E8B57}
.fbox{border:0.6pt solid #DDE3E8;border-left:3pt solid #0E7C7B;border-radius:0 3pt 3pt 0;padding:7pt 10pt;margin:0 0 8pt;break-inside:avoid}
.fbox.Red{border-left-color:#C0392B}.fbox.Amber{border-left-color:#D98E04}.fbox.Green{border-left-color:#2E8B57}
.fbox h4{font:600 10pt Inter;color:#0F2A44;margin:0 0 3pt}
.fbox .meta{font:400 7.8pt Inter;color:#4B5868;margin-bottom:3pt}
.fbox ul{margin:2pt 0 0 14pt;padding:0;font-size:9.4pt} .fbox li{margin:1pt 0;text-align:left}
.sample{background:#FFF4D6;border:1pt dashed #D98E04;padding:6pt 10pt;font:500 8.5pt Inter;color:#7A5A10;margin:0 0 10pt}
.head{background:linear-gradient(135deg,#0F2A44 0%,#124E66 55%,#0E7C7B 100%);color:#fff;padding:16pt 18pt 14pt;border-radius:4pt;margin-bottom:12pt}
.head .org{font:600 8pt Inter;letter-spacing:.12em;text-transform:uppercase;color:#E0A526}
.head h1{font:800 19pt/1.15 Inter;color:#fff;margin:5pt 0 3pt}
.head .sub{font:400 9pt/1.5 Inter;color:#D7E6EA}
.kp{width:100%;border-collapse:separate;border-spacing:4pt 0;margin:0 -4pt 10pt;table-layout:fixed}
.kp td{background:#F7F2E8;border-radius:3pt;padding:7pt 8pt;vertical-align:top;border-top:2.2pt solid #0E7C7B}
.kp td.r{border-top-color:#C0392B}.kp td.a{border-top-color:#D98E04}.kp td.g{border-top-color:#2E8B57}
.kp .v{font:800 16pt Inter;color:#0F2A44;display:block}.kp .k{font:500 7.4pt/1.35 Inter;color:#4B5868}
"""


def build(D, Q, district, baseline=False, sample=False):
    today = d_(D["meta"]["today"]); mon = today - dt.timedelta(days=today.weekday()); CURRENT_WEEK[0] = mon.isoformat()
    w1 = (mon - dt.timedelta(days=7)).isoformat(); w0 = (mon - dt.timedelta(days=14)).isoformat()
    Qd = [r for r in Q if r.get("district") == district]
    V = facility_view(D, Qd, district, today, w1, w0)
    for v in V: v["weeks"] = weeks_flagged(HISTORY, v["f"]["code"], v["rag"])
    RATINGS.update({v["f"]["code"]: v["rag"] for v in V})
    gen = dt.datetime.now(dt.timezone.utc).strftime("%d %B %Y, %H:%M GMT")
    nrep = sum(v["status"] != "Never reported" for v in V); nred = sum(v["rag"] == "Red" for v in V); namb = sum(v["rag"] == "Amber" for v in V)
    ncem = sum(v["f"]["cem_site"] for v in V); reg = sum(v["reg"] for v in V); giv = sum(v["giv"] for v in V); pf = sum(v["pf"] for v in V)
    dot = sum(v["dot"] for v in V); never = [v for v in V if v["status"] == "Never reported"]; quiet = [v for v in V if v["status"] == "Quiet"]
    cem_never = [v["f"]["label"] for v in never if v["f"]["cem_site"]]
    wk_end = (d_(w1) + dt.timedelta(days=6)).isoformat()

    note = f"""<div style="font-size:10pt;margin:0 0 10pt"><p>Dear {esc(DIRECTOR[0]) if DIRECTOR[0] else "District Health Director"},</p>
<p>This {'is the first' if baseline else 'is the weekly'} monitoring report for the single low-dose primaquine (SLDP) pilot in {esc(district)}. It shows which facilities in your district are and are not reporting, how they are performing, and the patients whose safety follow-up is due. We ask for your support in getting the facilities listed below to act this week, and for a short reply by {working_day(today, 2):%A %d %B} confirming they have been contacted.</p>
<p style="margin-bottom:0">{esc(SIGNER_NAME)}<br/><span class="small">{esc(SIGNER_TITLE)}</span></p></div>"""
    head = f"""<div class="head"><div class="org">Ghana Health Service · National Malaria Elimination Programme (NMEP)</div>
<h1>SLDP Pilot: District Monitoring Report<br/>{esc(district)}</h1>
<div class="sub">For the District Health Director · {'Baseline report: status of every pilot facility as of the first run' if baseline else f'Week of {dlong(w1)} to {dlong(wk_end)}'}<br/>
Report generated {gen} · data as of {esc(D['meta'].get('pulled_at') or D['meta'].get('generated_at'))} · pilot start {dlong(D['meta']['pilot_start'])}</div></div>"""
    samp = '<div class="sample"><b>SAMPLE FOR REVIEW.</b> Facility figures are the live data as of the time above. In the patient follow-up list, Patient IDs and due dates are placeholders in this sample; the live report lists the real ones.</div>' if sample else ""
    kp = [(f"{nrep}/{len(V)}", "facilities that have sent data", "g" if nrep == len(V) else "a"), (str(nred), "facilities rated red (action needed now)", "r" if nred else "g"),
          (str(namb), "facilities rated amber", "a" if namb else "g"), (fn(reg), "patients registered in the district", ""),
          (fp(pct(giv, pf), 0), "SLDP coverage of P. falciparum cases", "g" if (pct(giv, pf) or 0) >= COV_TARGET else "a"),
          (str(len(Qd)), "patients on the follow-up list for action", "r" if Qd else "g")]
    kpt = '<table class="kp"><tr>' + "".join(f'<td class="{c}"><span class="v">{v}</span><span class="k">{esc(k)}</span></td>' for v, k, c in kp) + "</tr></table>"

    # Summary
    s1 = f"""<h2><span class="num">1</span>Summary for the Director</h2>
<p>{esc(district)} has {len(V)} facilities in the SLDP pilot, {ncem} of them cohort event monitoring (CEM) sites and {len(V) - ncem} non-CEM sites (pharmacies, chemical shops and clinics that give SLDP without enrolling patients in follow-up). {('All of them have sent data. ' if nrep == len(V) else f'{nrep} have sent data at least once and <b>{len(V) - nrep} have not sent any data since the pilot started</b>' + (f', including the CEM {plural(len(cem_never), "site")} {", ".join(cem_never)}' if cem_never else '') + '. ')}{(f'{len(quiet)} {plural(len(quiet), "facility has", "facilities have")} gone quiet, with nothing sent for a week or more. ' if quiet else '')}Across the district {fn(reg)} {plural(reg, 'patient was', 'patients were')} registered and {fn(giv)} of {fn(pf)} confirmed P. falciparum cases received SLDP ({fp(pct(giv, pf), 0)}); {fp(pct(dot, giv), 0)} of doses were swallowed in front of the officer, against a target above {DOT_TARGET}%.</p>
<p>{nred} {plural(nred, 'facility is', 'facilities are')} rated <b>red</b> and {namb} <b>amber</b>. Section 2 compares enrolment with the targets, Section 5 lists what each facility needs to do, and Section 6 lists {len(Qd)} {plural(len(Qd), 'patient', 'patients')} whose follow-up is due, overdue or incomplete. {'This first report sets the baseline: from next week each report will also show whether each facility has improved since the previous one.' if baseline else ''}</p>
{B.fig(chart_status(V), 1, "Facilities by reporting status and overall rating", "Reporting: data received in the last 7 days. Quiet: data received before but nothing for 7 days or more. Red and amber ratings follow the rules in the Annex.")}"""

    # Reporting status table: every facility
    st_rows = [[esc(v["f"]["label"]), "CEM" if v["f"]["cem_site"] else "Non-CEM", pill(v["status"]), dshort(v["last"]) if v["last"] else "–",
                "–" if v["days"] is None else str(v["days"]), fn(v["wk"]), fn(v["wk0"]), f'<span class="rag {v["rag"]}">{v["rag"]}</span>', "–" if not v.get("weeks") else str(v["weeks"])] for v in V]
    s2 = f"""<h2><span class="num">3</span>Reporting status of every facility</h2>
<p>Every pilot facility in the district is listed, CEM and non-CEM, worst first. A facility that has not sent data cannot show whether it is giving SLDP correctly, so reporting is the first thing to enforce.</p>
""" + table(["Facility", "Type", "Status", "Last data", "Days since", f"Forms, wk of {dshort(w1)}", f"Forms, wk of {dshort(w0)}", "Rating", "Weeks flagged"],
            st_rows, right=(4, 5, 6, 8), cls="t sm") + '<p class="small"><b>Table 2.</b> Forms counted are all Form 1, 2 and 3 submissions from the facility. Weeks flagged: consecutive weekly reports in which the facility was red or amber' + (' (this baseline report counts as week 1)' if baseline else '') + '; after 4 weeks the facility is raised with the Regional Health Directorate.</p>'

    # How the district compares
    allf = [f for f in rows(D["facilities"]) if f["code"] != "unknown"]; acts = {r["f"] for r in rows(D.get("fac_activity"))}
    dists = sorted({f["district"] for f in allf})
    cmp = []
    for dn in dists:
        F_ = [f for f in allf if f["district"] == dn]; R_ = [r for r in rows(D["reg"]) if any(r["f"] == f["code"] for f in F_)]
        g_, p_, o_ = S(R_, "given"), S(R_, "pf"), S(R_, "dot")
        cmp.append((dn, sum(f["code"] in acts for f in F_), len(F_), S(R_, "registered"), pct(g_, p_), pct(o_, g_)))
    cmp.sort(key=lambda x: -(x[1] / x[2]))
    tot = (sum(c[1] for c in cmp), sum(c[2] for c in cmp))
    rank = [c[0] for c in cmp].index(district) + 1
    cmp_rows = [[("<b>" + esc(c[0]) + "</b>") if c[0] == district else esc(c[0]), f"{c[1]} of {c[2]}", fp(pct(c[1], c[2]), 0), fn(c[3]), fp(c[4], 0), fp(c[5], 0)] for c in cmp]
    s_cmp = f"""<h3>How {esc(district)} compares with the other pilot districts</h3>
<p>{esc(district)} ranks <b>{rank} of {len(cmp)}</b> districts on the share of facilities reporting ({nrep} of {len(V)}, against {tot[0]} of {tot[1]} across the pilot).</p>
""" + table(["District", "Facilities reporting", "Share", "Registered", "Coverage", "DOT"], cmp_rows, right=(1, 2, 3, 4, 5), cls="t sm")

    # Performance
    pr = [v for v in V if v["status"] != "Never reported"]
    p_rows = [[esc(v["f"]["label"]) + (' <span class="small">(CEM)</span>' if v["f"]["cem_site"] else ""), fn(v["reg"]), fn(v["giv"]), fp(v["cov"], 0), fp(v["dotp"], 0),
               fp(v["timely"], 0), "–" if not v["f"]["cem_site"] else fn(v["no_d0"]), "–" if not v["f"]["cem_site"] else fn(v["overdue"] + v["due"]), fn(v["issues"])] for v in pr]
    s3 = f"""<h2><span class="num">4</span>Performance of the facilities that report</h2>
<p>Coverage is SLDP given as a share of confirmed P. falciparum cases (target above {COV_TARGET}%). DOT is the share of doses swallowed in front of the officer (target above {DOT_TARGET}%). The last three columns show whether CEM sites are following up their patients and whether records need correcting.</p>
""" + (table(["Facility", "Registered", "Given SLDP", "Coverage", "DOT", "Entered in 1 day", "No Day 0 form", "Contacts due", "Data issues"], p_rows, right=tuple(range(1, 9)), cls="t sm")
       + '<p class="small"><b>Table 3.</b> Since the start of the pilot. "No Day 0 form" and "Contacts due" apply to CEM sites only (due now or overdue).</p>' if pr else '<p class="note">No facility in the district has sent data yet.</p>')

    # Deadlines: safety actions in 3 working days, the rest by Friday; the Director confirms by Wednesday
    d_safety = working_day(today, 3); d_week = week_deadline(today); d_reply = working_day(today, 2)

    # Top actions for page 1
    top = []
    for v in V:
        if v["no_d0"]: top.append((0, v, f"<b>{esc(v['f']['label'])}</b>: enter the {v['no_d0']} missing Day 0 CEM {plural(v['no_d0'], 'form')} by <b>{d_safety:%A %d %B}</b>. Without them these patients have no baseline haemoglobin, so a dangerous fall in Hb after primaquine cannot be detected."))
        if v["overdue"]: top.append((1, v, f"<b>{esc(v['f']['label'])}</b>: complete the {v['overdue']} overdue follow-up {plural(v['overdue'], 'contact')} by <b>{d_safety:%A %d %B}</b>; side effects of primaquine are picked up at these contacts."))
    cem_nev = [v for v in V if v["status"] == "Never reported" and v["f"]["cem_site"]]
    for v in cem_nev: top.append((2, v, f"<b>{esc(v['f']['label'])}</b> (CEM site) has not sent any data since the pilot started: it must start reporting by <b>{d_week:%A %d %B}</b>."))
    nev_other = [v for v in V if v["status"] == "Never reported" and not v["f"]["cem_site"]]
    if nev_other: top.append((3, None, f"<b>{len(nev_other)} non-CEM {plural(len(nev_other), 'facility has', 'facilities have')} never reported</b> ({', '.join(esc(v['f']['label']) for v in nev_other)}): each must confirm by <b>{d_week:%A %d %B}</b> that it has the forms and a trained person, or that it has seen no malaria cases."))
    for v in V:
        if v["status"] == "Quiet": top.append((4, v, f"<b>{esc(v['f']['label'])}</b> has sent nothing for {v['days']} days: confirm the reason by <b>{d_week:%A %d %B}</b>."))
        if v["giv"] and v["dotp"] is not None and v["dotp"] < 50: top.append((5, v, f"<b>{esc(v['f']['label'])}</b>: only {fp(v['dotp'], 0)} of primaquine doses were swallowed in front of the officer; every dose must be observed from this week."))
    top.sort(key=lambda x: x[0])
    topbox = ('<div class="callout warn" style="margin-top:4pt"><p style="font:700 10.5pt Inter;color:#A12A1F;margin-bottom:4pt">Actions needed this week</p><ol style="margin:0 0 4pt 16pt;padding:0">'
              + "".join(f'<li style="margin:3pt 0;text-align:left">{t}</li>' for _, _, t in top[:6]) + '</ol>'
              + f'<p style="font:500 8.8pt Inter;color:#1D2733">Please confirm by reply by <b>{d_reply:%A %d %B}</b> that the facilities above have been contacted.</p></div>') if top else \
             '<div class="callout"><p><b>No urgent action this week.</b> All facilities are reporting and on track.</p></div>'

    # Facility actions (never-reported non-CEM facilities share one box)
    boxes = []
    if nev_other:
        boxes.append(f"""<div class="fbox Red"><h4>{len(nev_other)} non-CEM {plural(len(nev_other), 'facility', 'facilities')} that have never reported <span class="rag Red">Red</span></h4>
<div class="meta">{', '.join(esc(v['f']['label']) for v in nev_other)}</div>
<ul><li>Confirm each has the Kobo form links, a working phone or tablet and a trained person, and that it starts reporting by {d_week:%A %d %B}. If a facility has seen no malaria cases, ask it to confirm that in writing.</li></ul></div>""")
    for v in V:
        if v in nev_other: continue
        A = action_for(v, d_safety, d_week)
        if v["rag"] == "Green" and not A: A = ["No action needed. Thank the team: this facility is reporting and meeting the targets."]
        boxes.append(f"""<div class="fbox {v['rag']}"><h4>{esc(v['f']['label'])} <span class="rag {v['rag']}">{v['rag']}</span></h4>
<div class="meta">{'CEM site' if v['f']['cem_site'] else 'Non-CEM site'} · {v['status']}{(' · last data ' + dshort(v['last'])) if v['last'] else ''}{(f" · flagged {v['weeks']} {plural(v['weeks'], 'week')} running") if v['weeks'] > 1 else ''}{(' · ' + '; '.join(v['why'])) if v['why'] else ''}</div>
<ul>{''.join(f'<li>{esc(a)}</li>' for a in A)}</ul></div>""")
    s4 = f"""<h2><span class="num">5</span>Actions requested, facility by facility</h2>
<p>Red facilities need the Director's intervention this week; amber facilities need a reminder; green facilities are on track. The actions are generated from the data and should be confirmed with the facility in-charge.</p>{''.join(boxes)}"""

    # Patient queue
    order = ["Overdue", "Overdue (call back)", "Due now", "Due now (call back)", "Open adverse event", "No Day 0 CEM form", "Meets LTFU definition", "Upcoming (7 days)"]
    Qs = sorted(Qd, key=lambda r: (r.get("facility") or "", order.index(r["category"]) if r.get("category") in order else 99, -(r.get("days_overdue") or 0)))
    q_rows = [[esc(r.get("facility") or ""), f'<b>{esc(r.get("patient_id") or "")}</b>', esc(r.get("category") or ""), esc(r.get("visit") or ""),
               esc(dshort(r["due"]) if r.get("due") else "–"), "–" if r.get("days_overdue") in (None, "") else fn(r["days_overdue"]),
               "–" if r.get("attempts") in (None, "") else fn(r["attempts"]), esc((r.get("flags") or "").rstrip("; "))] for r in Qs]
    cats = defaultdict(int)
    for r in Qd: cats[r.get("category", "").replace(" (call back)", "")] += 1
    s5 = f"""<h2><span class="num">6</span>Patient follow-up list for action</h2>
<p>These CEM participants in {esc(district)} need a visit, a call or a missing form now. {('By type: ' + '; '.join(f'{k[0].lower() + k[1:] if not k.startswith("No Day 0") else k}: {v}' for k, v in sorted(cats.items(), key=lambda x: order.index(x[0]) if x[0] in order else 99)) + '.') if cats else ''} Each row gives the Patient ID, so the facility can find the patient in its register. Names and phone numbers are not printed in this report to protect patients; the facility's CEM focal person sees them in the password-protected Patient queue on the dashboard.</p>
""" + (table(["Facility", "Patient ID", "Action needed", "Visit", "Due", "Days overdue", "Calls tried", "Flags"], q_rows, right=(5, 6), cls="t sm")
       + '<p class="small"><b>Table 4.</b> "Call back" means an earlier call did not reach the patient. Overdue: past the grace window for the visit.</p>' if q_rows else '<p class="note">No patient in the district needs follow-up action this week.</p>')

    annex = f"""<h2><span class="num">A</span>How facilities are rated</h2>
<dl class="defs">
<dt>Red: needs the Director's intervention</dt><dd>Never reported since the pilot started; or no data for {RED_DAYS} days or more; or any CEM patient enrolled without a Day 0 CEM form; or any follow-up contact overdue; or fewer than half of doses directly observed.</dd>
<dt>Amber: needs a reminder</dt><dd>No data for {QUIET_DAYS} to {RED_DAYS - 1} days; or DOT below {DOT_TARGET}%; or SLDP coverage below {COV_TARGET}% of P. falciparum cases; or fewer than {TIMELY_TARGET}% of records entered within a day; or open data-quality issues.</dd>
<dt>Green</dt><dd>Reporting and none of the above.</dd>
<dt>Escalation</dt><dd>Week 1 quiet: reminder to the facility. Week 2: on this report to the District Health Director. Week 4 without change: raised with the Regional Health Directorate and the NMEP.</dd>
<dt>Source</dt><dd>KoboToolbox Forms 1 to 3, refreshed hourly. The full dashboard is at {DASH}</dd></dl>"""

    css = B.CSS.replace("FONTS/", "file://" + B.FONTS + "/").replace("DATAASOF", esc(D["meta"].get("pulled_at") or "")).replace("SCOPETEXT", f"{district} · District report")
    css = css.replace('content:"NMEP  ·  SLDP Pilot Monitoring Report"', 'content:"NMEP  ·  SLDP District Monitoring Report"')
    css = css.replace("@page:first{margin:0;@top-left{content:none}@top-right{content:none}@bottom-left{content:none}@bottom-right{content:none}}", "")
    return f"<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'><style>{css}{EXTRA_CSS}</style></head><body>{head}{samp}{note}{topbox}{kpt}{s1}{s_cmp}{enrolment_section(D, V, district, today)}{s2}{s3}{s4}{s5}{annex}</body></html>"


if __name__ == "__main__":
    a = [x for x in sys.argv[1:] if not x.startswith("--")]
    if len(a) < 4: sys.exit(__doc__)
    D = json.load(open(a[0])); Q = json.load(open(a[1])).get("rows", []) if os.path.exists(a[1]) else []
    hist_in = next((x.split("=", 1)[1] for x in sys.argv if x.startswith("--history=")), None)
    if hist_in and os.path.exists(hist_in): HISTORY.update(json.load(open(hist_in)))
    DIRECTOR[0] = next((x.split("=", 1)[1] for x in sys.argv if x.startswith("--director=")), "")
    html = build(D, Q, a[2], baseline="--baseline" in sys.argv, sample="--sample" in sys.argv)
    B.HTML(string=html, base_url=B.HERE).write_pdf(a[3]); print("wrote", a[3])
    hist_out = next((x.split("=", 1)[1] for x in sys.argv if x.startswith("--history-out=")), None)
    if hist_out:   # add this week's ratings (keyed by the report's Monday) to the history file
        h = json.load(open(hist_out)) if os.path.exists(hist_out) else {"weeks": {}}
        today = d_(D["meta"]["today"]); wk = (today - dt.timedelta(days=today.weekday())).isoformat()
        h.setdefault("weeks", {}).setdefault(wk, {}).update(RATINGS); json.dump(h, open(hist_out, "w"), indent=1)
