"""
NMEP SLDP Pilot Monitoring Report (PDF), built from the public dashboard data.

    python3 tools/report/build_report.py <dashboard.json> <out.pdf> [FACILITY_CODE]

With no facility code the report covers the whole pilot (for the programme leads);
with a code it covers that facility only (for its data-entry staff). The input is the
aggregate dashboard.json, so the report never contains names, phone numbers or IDs.
Needs: weasyprint, matplotlib. Fonts (SIL Open Font License) are in tools/report/fonts.
"""
import base64, datetime as dt, io, json, math, os, sys
from collections import defaultdict

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import matplotlib.ticker
from matplotlib import font_manager
from weasyprint import HTML

HERE = os.path.dirname(os.path.abspath(__file__))
FONTS = os.path.join(HERE, "fonts")
DASHBOARD_URL = "https://kingsley-amg.github.io/sldp-dashboard/"

# ---------------------------------------------------------------- palette
NAVY, DEEP, TEAL, SEA, GOLD, CORAL, SKY, SAND, MIST, INK, INK2, GREY = (
    "#0F2A44", "#124E66", "#0E7C7B", "#5DB7A8", "#E0A526", "#D1495B", "#7FB7E0", "#F7F2E8", "#EAF3F2", "#1D2733", "#4B5868", "#A7B0BC")
GOOD, WARN, BAD, NEUTRAL = "#2E8B57", "#D98E04", "#C0392B", "#8A94A6"

for f in os.listdir(FONTS):
    if f.endswith(".ttf"):
        font_manager.fontManager.addfont(os.path.join(FONTS, f))
plt.rcParams.update({"font.family": "Inter", "font.size": 9, "axes.edgecolor": "#C9D1D9", "axes.labelcolor": INK2,
                     "xtick.color": INK2, "ytick.color": INK2, "axes.spines.top": False, "axes.spines.right": False,
                     "axes.grid": True, "grid.color": "#E6EAEE", "grid.linewidth": 0.7, "axes.axisbelow": True,
                     "svg.fonttype": "path", "legend.frameon": False, "legend.fontsize": 8.5})


# ---------------------------------------------------------------- data helpers
def rows(t):
    if not t:
        return []
    k = list(t.keys())
    if not isinstance(t[k[0]], list):
        return [dict(t)]
    return [{c: t[c][i] for c in k} for i in range(len(t[k[0]]))]

def S(a, k="n", f=lambda r: True):
    return sum((r.get(k) or 0) for r in a if f(r))

def pct(x, n):
    return 100.0 * x / n if n else None

def fp(v, d=1):
    if v is None:
        return "–"
    return f"{v:.0f}%" if v in (0, 100) or abs(v - round(v)) < 1e-9 else f"{v:.{d}f}%"

def fn(v):
    return "–" if v is None else f"{int(round(v)):,}"

def d_(iso):
    return dt.date.fromisoformat(iso)

def dlong(iso):
    x = d_(iso); return f"{x.day} {x.strftime('%B %Y')}"

def dshort(iso):
    x = d_(iso); return f"{x.day} {x.strftime('%b')}"

def esc(s):
    return str(s).replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")

def plural(n, one, many=None):
    return one if n == 1 else (many or one + "s")

def svg(fig):
    b = io.StringIO(); fig.savefig(b, format="svg", bbox_inches="tight", transparent=True); plt.close(fig)
    s = b.getvalue(); s = s[s.index("<svg"):]
    return "data:image/svg+xml;base64," + base64.b64encode(s.encode()).decode()


# ---------------------------------------------------------------- report model
class Report:
    def __init__(self, D, code=None):
        self.D, self.code = D, code
        fac = [f for f in rows(D["facilities"]) if f["code"] != "unknown"]
        self.fac_all = fac
        self.scope = {code} if code else {f["code"] for f in fac} | {"unknown"}
        self.facs = [f for f in fac if f["code"] in self.scope]
        self.F = lambda k: [r for r in rows(D.get(k)) if r.get("f") in self.scope]
        m = D["meta"]; self.m = m
        self.today = m["today"]; self.start = m["pilot_start"]
        t = d_(self.today); mon = t - dt.timedelta(days=t.weekday())
        self.w1 = (mon - dt.timedelta(days=7)).isoformat(); self.w0 = (mon - dt.timedelta(days=14)).isoformat()
        self.label = {f["code"]: f["label"] for f in fac}
        self.title_scope = self.label[code] if code else "All pilot facilities, Greater Accra"
        self.reg = self.F("reg"); self.act = {r["f"]: r for r in self.F("fac_activity")}

    # --- core numbers
    def nums(self):
        R = self.reg; g = lambda k: S(R, k)
        n = dict(reg=g("registered"), tested=g("tested"), pf=g("pf"), eli=g("eligible"), act=g("act"), acc=g("accepted"),
                 giv=g("given"), offered=g("cem_offered"), enr=g("enrolled"), dot=g("dot"), dot_no=g("dot_no"), dot_nr=g("dot_nr"),
                 scr=g("given_screened"), dose_ok=g("dose_ok"), dose_flag=g("dose_flag"), couns=g("counselled"))
        cs = self.F("consent"); n["cons_y"] = S(cs, f=lambda r: r["consent"] == "Consented"); n["cons_n"] = S(cs, f=lambda r: r["consent"] == "Declined at Day 0")
        n["no_d0"] = S(cs, f=lambda r: r["consent"] == "No Day 0 form yet"); n["cs_all"] = S(cs)
        sf = self.F("safety"); n.update(cohort=S(sf), d0=S(sf, "d0"), d3=S(sf, "d3_fbc"), ae=S(sf, "ae"), sae_p=S(sf, "sae"), hb_pairs=S(sf, "hb_pairs"), hb_drop=S(sf, "hb_drop"), hosp=S(sf, "hosp"))
        ev = self.F("ev"); n.update(ev=S(ev), ev_cem=S(ev, f=lambda r: r["src"] == "cem"), ev_sp=S(ev, f=lambda r: r["src"] == "spont"),
                                    sae=S(ev, f=lambda r: r["serious"]), ev_rep=S(ev, f=lambda r: r["reported"]), ev_ontime=S(ev, f=lambda r: r["on_time"]))
        n["expo"] = S(self.F("exposure"))
        q = self.F("queue"); n.update(overdue=S(q, f=lambda r: r["status"] == "Overdue"), due_now=S(q, f=lambda r: r["status"] == "Due now"), up7=S(q, f=lambda r: r["status"] == "Upcoming (7 days)"))
        fu = self.F("fu"); due = [r for r in fu if r["status"] in ("Completed", "Due now", "Overdue", "Missed")]
        n.update(fu_due=S(due), fu_done=S(due, f=lambda r: r["status"] == "Completed"), missed=S(fu, f=lambda r: r["status"] == "Missed"))
        ex = self.F("exits"); n["ltfu"] = S(ex, f=lambda r: str(r["status"]).startswith("Meets LTFU"))
        n["dq"] = S(self.F("dq")); n["dq_crit"] = S(self.F("dq"), f=lambda r: r["severity"] == "Critical")
        n["contacts"] = S(self.F("contacts_week"), f=lambda r: r["done"])
        n["rep_facs"] = sum(1 for f in self.facs if f["code"] in self.act)
        n["quiet"] = [f for f in self.facs if f["code"] in self.act and (d_(self.today) - d_(self.act[f["code"]]["last"])).days >= 7]
        n["never"] = [f for f in self.facs if f["code"] not in self.act]
        months = max(0.0, min(self.m["protocol"]["enrol_months"], (d_(self.today) - d_(self.start)).days / 30.4375))
        cem = [f for f in self.facs if f["cem_site"]]
        n["months"] = months; n["tgt"] = sum(f.get("target_total") or 0 for f in cem)
        n["expected"] = round(sum(min(f.get("target_total") or 0, (f.get("target_month") or 0) * months) for f in cem))
        return n

    def quality(self, n):
        R = self.reg; g = lambda k: S(R, k)
        hm, d3, d28, at, lg, sf = self.F("haem"), self.F("d3par"), self.F("d28"), self.F("attempts"), self.F("d0lag"), self.F("safety")
        sae = [r for r in self.F("ev") if r["serious"]]
        cov = lambda key, val: (S([r for r in R if r.get(key) == val], "given"), S([r for r in R if r.get(key) == val], "pf"))
        Q = [("Safety", "Haemolysis warning signs after primaquine", S(hm, "any_sign"), S(hm), None, "lt", f"{S(hm, 'hb_drop')} Hb fall, {S(hm, 'dark')} dark urine, {S(hm, 'jaund')} jaundice, {S(hm, 'pallor')} pallor"),
             ("Safety", "Participants with an adverse event (per 1,000)", S(sf, "ae"), S(sf), None, "per", "CEM participants with at least one event"),
             ("Safety", "Serious events reported within 7 days", S(sae, f=lambda r: r["on_time"]), S(sae), 100, "eq", ""),
             ("Dosing", "Primaquine taken with the first ACT dose", g("with_act"), g("with_act_n"), 95, "gt", "among observed doses"),
             ("Dosing", "Primaquine given on the day of diagnosis", g("same_day"), g("pq_dated"), 95, "gt", ""),
             ("Dosing", "Vomited within 30 minutes of the dose", g("vomit"), g("vomit_n"), None, "lt", ""),
             ("Dosing", "Vomited doses that were repeated", g("redosed"), g("vomit"), 100, "eq", ""),
             ("Equity", "SLDP coverage, children under 5", *cov("age", "Under 5"), 80, "gt", ""),
             ("Equity", "SLDP coverage, children 5 to 14", *cov("age", "5-14"), 80, "gt", ""),
             ("Equity", "SLDP coverage, females", *cov("sex", "female"), 80, "gt", ""),
             ("Equity", "SLDP coverage, males", *cov("sex", "male"), 80, "gt", ""),
             ("Follow-up", "Day 3 repeat test still P. falciparum positive", S(d3, "pos"), S(d3, "tested"), 10, "lt", ""),
             ("Follow-up", "Day 28 follow-up completed", S(d28, f=lambda r: r["outcome"] == "Completed Day 28"), S(d28), 90, "gt", "closed Day 28 windows"),
             ("Follow-up", "Lost to follow-up by Day 28", S(d28, f=lambda r: r["outcome"] == "Lost to follow-up"), S(d28), 10, "lt", ""),
             ("Follow-up", "Phone contacts reached on the first call", S(at, f=lambda r: r["tries"] == 1 and r["reached"]), S(at), 80, "gt", "Day 7, 14 and 28 calls"),
             ("Follow-up", "Day 0 CEM form within 1 day of primaquine", S(lg, f=lambda r: r["lag"] in ("Same day", "1 day")), S(lg, f=lambda r: r["lag"] != "No Day 0 date"), 90, "gt", ""),
             ("Follow-up", "CEM card issued to enrolled patients", g("card"), g("enrolled"), 100, "eq", "")]
        out = []
        for area, ind, x, N, b, kind, note in Q:
            v = pct(x, N)
            if v is None: st = "No data"
            elif b is None: st = "Monitor"
            elif N < 30 and not (kind == "eq" and x < N) and not (kind == "lt" and v >= b): st = "Too early"
            elif kind == "lt": st = "Met" if v < b else "Not met"
            elif kind == "eq": st = "Met" if v >= 100 else ("Close" if v >= 95 else "Not met")
            else: st = "Met" if v >= b else ("Close" if v >= b - 10 else "Not met")
            val = "–" if v is None else (f"{1000 * x / N:.0f}" if kind == "per" else fp(v))
            bench = "–" if b is None else ("below " if kind == "lt" else "" if kind == "eq" else "at least ") + f"{b}%"
            out.append(dict(area=area, ind=ind, x=x, N=N, v=v, val=val, bench=bench, st=st, note=note, b=b, kind=kind))
        return out

    def week(self, w):
        R = [r for r in self.reg if r.get("w") == w]; g = lambda k: S(R, k)
        cw = [r for r in self.F("contacts_week") if r.get("w") == w]; ev = [r for r in self.F("ev") if r.get("w") == w]
        sw = [r for r in self.F("subs_week") if r.get("w") == w]
        return dict(reg=g("registered"), giv=g("given"), pf=g("pf"), dot=g("dot"), enr=g("enrolled"), cov=pct(g("given"), g("pf")),
                    dotp=pct(g("dot"), g("given")), contacts=S(cw, f=lambda r: r["done"]), ev=S(ev), sae=S(ev, f=lambda r: r["serious"]), subs=S(sw))

    def targets(self, n):
        def st(v, ok, close, N, exc=False):
            if v is None: return "No data"
            if N < 30 and not exc: return "Too early"
            return "Met" if ok(v) else ("Close" if close(v) else "Not met")
        T = []
        def add(ind, tgt, x, N, kind, thr, note=""):
            v = pct(x, N)
            if kind == "gt": s = st(v, lambda z: z >= thr, lambda z: z >= thr - 10, N)
            elif kind == "lt": s = st(v, lambda z: z < thr, lambda z: z < 2 * thr, N, exc=x > 0)
            else: s = st(v, lambda z: z >= 100, lambda z: z >= 95, N, exc=x < N)
            T.append(dict(ind=ind, tgt=tgt, val=v, x=x, N=N, st=s, note=note, thr=thr, kind=kind))
        add("SLDP coverage of P. falciparum cases", "above 80%", n["giv"], n["pf"], "gt", 80, f"{fp(pct(n['giv'], n['eli']))} of eligible patients")
        add("Serious adverse event rate (CEM)", "below 0.5%", n["sae_p"], n["cohort"], "lt", 0.5)
        add("Pre-screening compliance", "100%", n["scr"], n["giv"], "eq", 100, f"{n['giv'] - n['scr']} exception(s)")
        add("DOT compliance", "above 95%", n["dot"], n["giv"], "gt", 95, f"{n['dot_no']} not observed, {n['dot_nr']} not recorded")
        add("ADR reporting", "100%", n["ev_rep"], n["ev"], "eq", 100, f"{n['ev_ontime']} of {n['ev']} on time")
        exp = n["expected"]
        for ind, x in (("CEM enrolment: Day 0 completed", n["d0"]), ("CEM enrolment: Day 3 FBC done", n["d3"])):
            s = "No data" if not exp else ("On track" if x >= 0.9 * exp else "Close" if x >= 0.7 * exp else "Behind")
            T.append(dict(ind=ind, tgt=f"{n['tgt']:,}" if n["tgt"] else "–", val=pct(x, n["tgt"]), x=x, N=n["tgt"], st=s, note=f"{exp:,} expected by today", kind="cnt", thr=None))
        add("Consent at Day 0 (enrolled for CEM)", "100%", n["cons_y"], n["cons_y"] + n["cons_n"], "eq", 100, f"{n['no_d0']} without a Day 0 form yet")
        return T


# ---------------------------------------------------------------- charts
def chart_quality(Q):
    P = [q for q in Q if q["v"] is not None and q["kind"] in ("gt", "eq", "lt") and q["b"] is not None]
    if not P: return None
    fig, ax = plt.subplots(figsize=(7.2, 0.45 + 0.42 * len(P)))
    col = {"Met": GOOD, "Close": WARN, "Not met": BAD, "Too early": SKY}
    for i, q in enumerate(P[::-1]):
        ax.barh(i, 100, color="#EEF1F4", height=0.56, zorder=2); ax.barh(i, q["v"], color=col.get(q["st"], NEUTRAL), height=0.56, zorder=3)
        ax.plot([q["b"], q["b"]], [i - 0.36, i + 0.36], color=INK, lw=1.6, zorder=4); ax.text(101.5, i, fp(q["v"]), va="center", fontsize=8, color=INK, fontweight="semibold")
    ax.set_yticks(range(len(P))); ax.set_yticklabels([q["ind"] for q in P[::-1]], fontsize=7.8); ax.set_xlim(0, 112)
    ax.set_xticks([0, 20, 40, 60, 80, 100]); ax.set_xticklabels(["0", "20", "40", "60", "80", "100%"]); ax.grid(axis="y", visible=False)
    return svg(fig)

def chart_cov_agesex(rep):
    R = rep.reg; ages = ["Under 5", "5-14", "15 and over"]
    if not S(R, "pf"): return None
    fig, ax = plt.subplots(figsize=(7.2, 2.3)); w = 0.36
    for j, (sx, lab, c) in enumerate((("female", "Female", "#8B5CC7"), ("male", "Male", TEAL))):
        vals = []
        for a in ages:
            X = [r for r in R if r.get("age") == a and r.get("sex") == sx]; vals.append(pct(S(X, "given"), S(X, "pf")))
        b = ax.bar([i + (j - 0.5) * w for i in range(3)], [v or 0 for v in vals], w, label=lab, color=c, zorder=3)
        ax.bar_label(b, labels=[fp(v, 0) if v is not None else "n/a" for v in vals], fontsize=7.5, color=INK2, padding=2)
    ax.axhline(80, ls="--", color=GREY, lw=1.2); ax.text(2.55, 81.5, "80% target", fontsize=7.5, color=INK2, ha="right")
    ax.set_xticks(range(3)); ax.set_xticklabels(["Under 5", "5 to 14", "15 and over"]); ax.set_ylim(0, 112); ax.set_yticks([0, 20, 40, 60, 80, 100])
    ax.set_yticklabels(["0", "20", "40", "60", "80", "100%"]); ax.legend(loc="upper left", ncol=2, bbox_to_anchor=(0, 1.18)); ax.grid(axis="x", visible=False)
    return svg(fig)

def chart_g6pd(rep):
    hm = rep.F("haem"); gs = [g for g in ("Normal", "Deficient", "Unknown / not tested", "Not recorded") if any(r["g6"] == g for r in hm)]
    if not gs: return None
    sig = [("any_sign", "Any warning sign", CORAL), ("hb_drop", "Hb fall of 2 g/dL or more", GOLD), ("dark", "Dark urine", "#8B5CC7"), ("jaund", "Jaundice", SEA), ("pallor", "Pallor", SKY)]
    fig, ax = plt.subplots(figsize=(7.2, 2.4)); w = 0.15
    for j, (k, lab, c) in enumerate(sig):
        vals = [pct(S([r for r in hm if r["g6"] == g], k), S([r for r in hm if r["g6"] == g])) or 0 for g in gs]
        ax.bar([i + (j - 2) * w for i in range(len(gs))], vals, w, label=lab, color=c, zorder=3)
    ax.set_xticks(range(len(gs))); ax.set_xticklabels([f"{g}\n(n = {S([r for r in hm if r['g6'] == g])})" for g in gs], fontsize=8)
    ax.yaxis.set_major_formatter(matplotlib.ticker.FuncFormatter(lambda v, _: f"{v:.0f}%")); ax.legend(loc="upper left", ncol=5, bbox_to_anchor=(0, 1.2), fontsize=7.3); ax.grid(axis="x", visible=False)
    return svg(fig)

def chart_weekly(rep):
    R = rep.reg; ws = sorted({r["w"] for r in R if r.get("w")})
    if not ws: return None
    fig, ax = plt.subplots(figsize=(7.2, 2.6)); x = range(len(ws)); w = 0.26
    for i, (k, lab, c) in enumerate((("registered", "Registered", GREY), ("given", "Primaquine given", TEAL), ("enrolled", "Enrolled in CEM", GOLD))):
        vals = [S([r for r in R if r["w"] == wk], k) for wk in ws]
        b = ax.bar([j + (i - 1) * w for j in x], vals, w, label=lab, color=c, zorder=3)
        ax.bar_label(b, labels=[str(v) if v else "" for v in vals], fontsize=7.5, color=INK2, padding=2)
    ax.set_xticks(list(x)); ax.set_xticklabels([f"Week of {dshort(wk)}" if len(ws) <= 4 else dshort(wk) for wk in ws], rotation=0 if len(ws) <= 8 else 45, ha="center" if len(ws) <= 8 else "right")
    if len(ws) > 4: ax.set_xlabel("Week starting (Monday)")
    ax.yaxis.get_major_locator().set_params(integer=True)
    ax.legend(loc="upper left", ncol=3, bbox_to_anchor=(0, 1.16)); ax.grid(axis="x", visible=False)
    return svg(fig)

def chart_cascade(n):
    steps = [("Registered", n["reg"]), ("Tested", n["tested"]), ("P. falciparum positive", n["pf"]), ("Passed eligibility screen", n["eli"]),
             ("ACT dispensed", n["act"]), ("Accepted primaquine", n["acc"]), ("Given primaquine", n["giv"]), ("Enrolled in CEM", n["enr"])]
    if not n["reg"]: return None
    fig, ax = plt.subplots(figsize=(7.2, 2.9)); labels = [s[0] for s in steps][::-1]; vals = [s[1] for s in steps][::-1]
    cols = [GOLD] + [TEAL] * 3 + [SEA] * 3 + [NAVY]
    b = ax.barh(labels, vals, color=cols, height=0.62, zorder=3)
    top = max(vals) or 1
    for bar, v in zip(b, vals):
        ax.text(bar.get_width() + top * 0.01, bar.get_y() + bar.get_height() / 2, f"{v}  ({fp(pct(v, n['reg']), 0)})", va="center", fontsize=8, color=INK2)
    ax.set_xlim(0, top * 1.22); ax.grid(axis="y", visible=False); ax.xaxis.get_major_locator().set_params(integer=True)
    return svg(fig)

def chart_targets(T):
    P = [t for t in T if t["kind"] in ("gt", "eq", "lt") and t["val"] is not None]
    if not P: return None
    fig, ax = plt.subplots(figsize=(7.2, 0.5 + 0.48 * len(P)))
    col = {"Met": GOOD, "Close": WARN, "Not met": BAD, "Too early": SKY, "No data": NEUTRAL}
    for i, t in enumerate(P[::-1]):
        tgt = t["thr"] if t["kind"] != "lt" else 100 - t["thr"]
        val = t["val"] if t["kind"] != "lt" else 100 - t["val"]
        ax.barh(i, 100, color="#EEF1F4", height=0.56, zorder=2)
        ax.barh(i, val, color=col.get(t["st"], NEUTRAL), height=0.56, zorder=3)
        ax.plot([tgt, tgt], [i - 0.36, i + 0.36], color=INK, lw=1.6, zorder=4)
        ax.text(101.5, i, f"{fp(t['val'])}", va="center", fontsize=8.5, color=INK, fontweight="semibold")
    ax.set_yticks(range(len(P))); ax.set_yticklabels([t["ind"] if t["kind"] != "lt" else t["ind"] + " (shown as 100% minus rate)" for t in P[::-1]], fontsize=8)
    ax.set_xlim(0, 112); ax.set_xticks([0, 20, 40, 60, 80, 100]); ax.set_xticklabels(["0", "20", "40", "60", "80", "100%"]); ax.grid(axis="y", visible=False)
    return svg(fig)

def chart_dot(rep, n):
    reasons = defaultdict(int)
    for r in rep.F("dot_reason"): reasons[r["reason"]] += r["n"]
    if not n["giv"]: return None
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(7.2, 2.5), gridspec_kw={"width_ratios": [1, 1.6]})
    parts = [(v, l, c) for v, l, c in ((n["dot"], "Observed", TEAL), (n["dot_no"], "Not observed", CORAL), (n["dot_nr"], "Not recorded", GREY)) if v]
    a1.pie([p[0] for p in parts], colors=[p[2] for p in parts], startangle=90, counterclock=False, wedgeprops=dict(width=0.38, edgecolor="white", linewidth=2))
    a1.text(0, 0, fp(pct(n["dot"], n["giv"]), 0), ha="center", va="center", fontsize=15, fontweight="bold", color=NAVY)
    a1.text(0, -0.28, "observed", ha="center", va="center", fontsize=7.5, color=INK2)
    a1.legend([f"{p[1]} ({p[0]})" for p in parts], loc="upper center", bbox_to_anchor=(0.5, 0.02), fontsize=7.5, ncol=1)
    a1.set_aspect("equal")
    if reasons:
        it = sorted(reasons.items(), key=lambda x: x[1]); a2.barh([k if len(k) < 38 else k[:36] + "…" for k, _ in it], [v for _, v in it], color=CORAL, height=0.55, zorder=3)
        for i, (_, v) in enumerate(it): a2.text(v + 0.05, i, str(v), va="center", fontsize=8, color=INK2)
        a2.set_title("Reasons given when not observed", fontsize=8.5, color=INK, loc="left"); a2.grid(axis="y", visible=False); a2.xaxis.get_major_locator().set_params(integer=True)
        a2.tick_params(axis="y", labelsize=7.8)
    else:
        a2.axis("off")
    fig.tight_layout(); return svg(fig)

def chart_followup(rep):
    fu = rep.F("fu"); vis = [("d0", "Day 0"), ("d3", "Day 3"), ("d7", "Day 7"), ("d14", "Day 14"), ("d28", "Day 28")]
    sts = [("Completed", GOOD), ("Due now", GOLD), ("Overdue", BAD), ("Missed", CORAL), ("Upcoming (7 days)", SKY), ("Not yet due", "#D5DBE1")]
    if not fu: return None
    fig, ax = plt.subplots(figsize=(7.2, 2.5)); left = [0] * len(vis)
    for s, c in sts:
        v = [S(fu, f=lambda r, vv=vv, s=s: r["visit"] == vv and r["status"] == s) for vv, _ in vis]
        if any(v):
            ax.barh([l for _, l in vis], v, left=left, color=c, label=s, height=0.58, zorder=3)
            left = [a + b for a, b in zip(left, v)]
    ax.invert_yaxis(); ax.legend(loc="upper left", ncol=6, bbox_to_anchor=(0, 1.2), fontsize=7.5); ax.grid(axis="y", visible=False)
    ax.xaxis.get_major_locator().set_params(integer=True); ax.set_xlabel("CEM participants")
    return svg(fig)

def chart_enrol(rep, n):
    ed = rep.F("enrol_day")
    if not n["tgt"]: return None
    start, today = d_(rep.start), d_(rep.today); end = start + dt.timedelta(days=round(rep.m["protocol"]["enrol_months"] * 30.4375))
    byd = defaultdict(int)
    for r in ed: byd[r["d"]] += r["n"]
    days, cum, c = [], [], 0
    t = start
    while t <= today:
        c += byd.get(t.isoformat(), 0); days.append(t); cum.append(c); t += dt.timedelta(days=1)
    fig, ax = plt.subplots(figsize=(7.2, 2.4))
    ax.plot([start, end], [0, n["tgt"]], ls="--", color=GREY, lw=1.3, label=f"Target path ({n['tgt']:,} in 5 months)")
    ax.fill_between(days, cum, color=TEAL, alpha=0.15); ax.plot(days, cum, color=TEAL, lw=2.2, label="Enrolled in CEM")
    ax.axvline(today, color=GOLD, lw=1); ax.text(today, n["tgt"] * 0.92, "  today", color=GOLD, fontsize=8)
    exp = n["expected"]; ax.scatter([today], [exp], color=NAVY, zorder=5, s=18); ax.text(today, exp, f"  expected by today: {exp:,}", fontsize=7.5, color=NAVY, va="bottom")
    ax.set_xlim(start, end); ax.legend(loc="upper left"); import matplotlib.dates as mdates
    ax.xaxis.set_major_formatter(mdates.DateFormatter("%d %b"))
    return svg(fig)

def chart_reporting(rep):
    by = defaultdict(lambda: [0, 0, 0])
    for f in rep.facs:
        a = rep.act.get(f["code"]); k = 2 if not a else (1 if (d_(rep.today) - d_(a["last"])).days >= 7 else 0)
        by[f["district"]][k] += 1
    if len(rep.facs) < 2: return None
    ds = sorted(by); fig, ax = plt.subplots(figsize=(7.2, 2.2)); left = [0] * len(ds)
    for k, (lab, c) in enumerate((("Reporting (last 7 days)", GOOD), ("Quiet (7 days or more)", GOLD), ("Never reported", "#C9D1D9"))):
        v = [by[d][k] for d in ds]; ax.barh(ds, v, left=left, color=c, label=lab, height=0.56, zorder=3)
        for i, (l, vv) in enumerate(zip(left, v)):
            if vv: ax.text(l + vv / 2, i, str(vv), ha="center", va="center", fontsize=8, color="white" if k < 2 else INK2, fontweight="semibold")
        left = [a + b for a, b in zip(left, v)]
    ax.invert_yaxis(); ax.legend(loc="upper left", ncol=3, bbox_to_anchor=(0, 1.22)); ax.grid(axis="y", visible=False); ax.set_xlabel("Facilities")
    return svg(fig)


# ---------------------------------------------------------------- narrative
def narrative(rep, n, T, w1, w0):
    P = {}
    scope = "the facility" if rep.code else "the pilot facilities"
    days = (d_(rep.today) - d_(rep.start)).days
    fac_txt = (f"{n['rep_facs']} of the {len(rep.facs)} pilot facilities have submitted data so far" if not rep.code
               else ("the facility has submitted data" if n["rep_facs"] else "the facility has not yet submitted any data"))
    cov = pct(n["giv"], n["pf"]); dotp = pct(n["dot"], n["giv"])
    P["summary"] = [
        f"This report covers the single low-dose primaquine (SLDP) pilot from its start on {dlong(rep.start)} to {dlong(rep.today)}, "
        f"a period of {days} {plural(days, 'day')}. Over this time {fac_txt}. A total of {fn(n['reg'])} {plural(n['reg'], 'patient')} "
        f"{'was' if n['reg'] == 1 else 'were'} registered, {fn(n['pf'])} with confirmed <i>P. falciparum</i> malaria. "
        f"Of these, {fn(n['eli'])} passed the eligibility screen and {fn(n['giv'])} received SLDP, a coverage of {fp(cov)} "
        f"against the target of more than 80% of P. falciparum cases.",
        (f"The weakest indicator is direct observation of the dose. Only {fn(n['dot'])} of the {fn(n['giv'])} doses ({fp(dotp)}) were swallowed in front of the officer, "
         f"well below the 95% target. Every one of the {fn(n['dot_no'])} unobserved doses had a reason recorded, so this is a practice issue rather than a recording gap; "
         f"the most common reason is set out in Section 4." if n["giv"] and dotp is not None and dotp < 95 and n["dot_no"] and not n["dot_nr"] else
         f"Direct observation of the dose is below target: {fn(n['dot'])} of {fn(n['giv'])} doses ({fp(dotp)}) were observed, {fn(n['dot_no'])} were not and {fn(n['dot_nr'])} {plural(n['dot_nr'], 'has', 'have')} no answer recorded." if n["giv"] and dotp is not None and dotp < 95 else
         f"Direct observation of the dose stands at {fp(dotp)} of doses given." if n["giv"] else
         "No primaquine doses have been recorded yet, so dosing indicators cannot be assessed."),
        f"Cohort event monitoring (CEM) has enrolled {fn(n['enr'])} {plural(n['enr'], 'patient')}. Only {fn(n['d0'])} {'has' if n['d0'] == 1 else 'have'} a completed Day 0 visit, "
        f"against {fn(n['expected'])} expected by today on the protocol schedule of {fn(n['tgt'])} participants over five months. "
        + (f"{fn(n['no_d0'])} enrolled {plural(n['no_d0'], 'patient')} still {'has' if n['no_d0'] == 1 else 'have'} no Day 0 CEM form, which is the most urgent follow-up gap. " if n["no_d0"] else "")
        + (f"No adverse events have been recorded so far, and there have been no serious events or falls in haemoglobin of 2 g/dL or more."
           if not n["ev"] and not n["hb_drop"] else
           f"{fn(n['ev'])} adverse {plural(n['ev'], 'event')} {'has' if n['ev'] == 1 else 'have'} been recorded, {fn(n['sae'])} of them serious, and {fn(n['hb_drop'])} "
           f"{plural(n['hb_drop'], 'participant')} had a fall in haemoglobin of 2 g/dL or more."),
    ]
    a, b = rep.week(w1), rep.week(w0)
    def chg(x, y, unit=""):
        if x is None or y is None: return "not comparable"
        d = x - y
        return "unchanged" if abs(d) < 1e-9 else (f"up {abs(d):.0f}{unit}" if d > 0 else f"down {abs(d):.0f}{unit}")
    P["week"] = (f"In the week of {dshort(w1)} to {dshort((d_(w1) + dt.timedelta(days=6)).isoformat())}, {fn(a['reg'])} {plural(a['reg'], 'patient was', 'patients were')} registered "
                 f"({chg(a['reg'], b['reg'])} on the week before) and {fn(a['giv'])} received primaquine. Weekly coverage was {fp(a['cov'])}, compared with {fp(b['cov'])} the week before, "
                 f"and {fp(a['dotp'])} of doses were directly observed ({fp(b['dotp'])} the week before). {fn(a['enr'])} {plural(a['enr'], 'patient was', 'patients were')} enrolled in CEM "
                 f"and {fn(a['contacts'])} CEM {plural(a['contacts'], 'contact was', 'contacts were')} completed. Facilities submitted {fn(a['subs'])} forms, against {fn(b['subs'])} the week before.")
    return P, a, b

def actions(rep, n, Q=()):
    A = []
    if n["no_d0"]:
        sites = sorted({rep.label.get(r["f"], r["f"]) for r in rep.F("consent") if r["consent"] == "No Day 0 form yet"})
        A.append(("Enrolled CEM patients with no Day 0 form", f"{n['no_d0']} {plural(n['no_d0'], 'patient')} at {', '.join(sites)}",
                  "Call the facility this week. Check whether the Day 0 forms were filled on paper but not entered, or whether the Patient ID in Form 2 differs from Form 1, and enter or correct them.", "CEM focal person"))
    if n["giv"] and n["dot_no"] and pct(n["dot"], n["giv"]) < 95:
        rs = defaultdict(int)
        for r in rep.F("dot_reason"): rs[r["reason"]] += r["n"]
        top = max(rs.items(), key=lambda x: x[1])[0] if rs else "not recorded"
        A.append(("Low direct observation of the dose", f"{fp(pct(n['dot'], n['giv']))} observed; most common reason: \"{top}\"",
                  "Brief dispensing staff to offer a light snack or water and observe the dose on site before the patient leaves, rather than sending it home.", "Facility in-charge"))
    if n["overdue"] or n["due_now"]:
        A.append(("Follow-up contacts due", f"{n['overdue']} overdue, {n['due_now']} due now",
                  "Work through the password-protected Patient queue on the dashboard and record each contact in Form 2 the same day.", "CEM team"))
    if n["missed"]:
        A.append(("Missed scheduled contacts", f"{n['missed']} {plural(n['missed'], 'contact')} missed",
                  "Try the alternative contact or caregiver; after two missed contacts confirm and record the loss to follow-up in Form 2.", "CEM team"))
    if n["quiet"]:
        A.append(("Facilities that have gone quiet", ", ".join(f"{f['label']} ({(d_(rep.today) - d_(rep.act[f['code']]['last'])).days} days)" for f in n["quiet"]),
                  "Phone the site to confirm whether they have had no malaria cases or have stopped entering data, and resolve any device or log-in problem.", "District focal person"))
    if n["never"] and not rep.code and len(n["never"]) < len(rep.facs):
        cem_never = [f["label"] for f in n["never"] if f["cem_site"]]
        A.append(("Facilities not yet reporting", f"{len(n['never'])} of {len(rep.facs)}" + (f", including CEM sites: {', '.join(cem_never)}" if cem_never else ""),
                  "Confirm each site has the form links, a working device and trained staff; prioritise the CEM sites because enrolment depends on them.", "Pilot coordinator"))
    if n["expected"] and n["d0"] < 0.7 * n["expected"]:
        A.append(("CEM enrolment behind schedule", f"{n['d0']} with Day 0 against {n['expected']} expected by today",
                  "Review with each CEM site why eligible patients given primaquine are not being enrolled, and agree a weekly enrolment number.", "Pilot coordinator"))
    if n["dq"]:
        A.append(("Open data-quality issues", f"{n['dq']} {plural(n['dq'], 'record')} flagged", "Open the Data quality tab, fix each record in Kobo and confirm the flag clears at the next hourly update.", "Data manager"))
    qa = {"Primaquine taken with the first ACT dose": ("Give primaquine with the first ACT dose", "Remind dispensers that SLDP is swallowed together with the first ACT dose, in front of the officer.", "Facility in-charge"),
          "Primaquine given on the day of diagnosis": ("Primaquine not given on the day of diagnosis", "Check stock and dispensing practice at the facilities concerned; SLDP should be given at the same visit as the ACT.", "Facility in-charge"),
          "Vomited doses that were repeated": ("Vomited doses not repeated", "Re-brief staff: if the patient vomits within 30 minutes, repeat the dose and record it in F7b.", "Facility in-charge"),
          "SLDP coverage, children under 5": ("Low coverage in children under 5", "Check that the paediatric tablet fraction is available and that caregivers are counselled on the benefit.", "District focal person"),
          "SLDP coverage, children 5 to 14": ("Low coverage in children 5 to 14", "Review refusal reasons for this age group with the facilities and adjust counselling.", "District focal person"),
          "Day 3 repeat test still P. falciparum positive": ("Day 3 parasite positivity above 10%", "Review each positive case for ACT adherence and dosing; report a possible treatment failure to the programme.", "Clinical lead"),
          "Day 28 follow-up completed": ("Day 28 completion below 90%", "Prioritise Day 28 calls in the Patient queue and use the alternative contact or caregiver numbers.", "CEM team"),
          "Lost to follow-up by Day 28": ("Loss to follow-up above 10%", "Check phone numbers at enrolment and record an alternative contact for every participant.", "CEM focal person"),
          "Phone contacts reached on the first call": ("Many calls needed to reach participants", "Confirm the phone number by calling it at enrolment, before the patient leaves.", "CEM team"),
          "Day 0 CEM form within 1 day of primaquine": ("Day 0 CEM forms entered late", "Complete the Day 0 CEM form at the same visit as primaquine, while the patient is still at the facility.", "CEM focal person"),
          "CEM card issued to enrolled patients": ("CEM cards not issued", "Write the SLDP ID on a CEM card for every enrolled patient and record it in G2e.", "Facility in-charge"),
          "Serious events reported within 7 days": ("Serious events reported late", "Report every serious adverse event to the CEM focal person within 7 days of onset, as the FDA requires.", "Clinical lead")}
    for q in Q:
        if q["st"] in ("Not met", "Close") and q["ind"] in qa:
            t, rec, who = qa[q["ind"]]; A.append((t, f"{q['val']} ({fn(q['x'])} of {fn(q['N'])}); benchmark {q['bench']}", rec, who))
    if not A:
        A.append(("No outstanding issues", "All indicators within expected ranges", "Continue routine supervision.", "All teams"))
    return A


# ---------------------------------------------------------------- HTML
CSS = """
@font-face{font-family:'Source Serif 4';src:url('FONTS/SourceSerif4-Regular.ttf');font-weight:400}
@font-face{font-family:'Source Serif 4';src:url('FONTS/SourceSerif4-Italic.ttf');font-style:italic}
@font-face{font-family:'Source Serif 4';src:url('FONTS/SourceSerif4-SemiBold.ttf');font-weight:600}
@font-face{font-family:'Source Serif 4';src:url('FONTS/SourceSerif4-Bold.ttf');font-weight:700}
@font-face{font-family:'Inter';src:url('FONTS/Inter-Regular.ttf');font-weight:400}
@font-face{font-family:'Inter';src:url('FONTS/Inter-Medium.ttf');font-weight:500}
@font-face{font-family:'Inter';src:url('FONTS/Inter-SemiBold.ttf');font-weight:600}
@font-face{font-family:'Inter';src:url('FONTS/Inter-Bold.ttf');font-weight:700}
@font-face{font-family:'Inter';src:url('FONTS/Inter-ExtraBold.ttf');font-weight:800}
@page{size:A4;margin:24mm 20mm 22mm 20mm;
  @top-left{content:"NMEP  ·  SLDP Pilot Monitoring Report";font:600 7.5pt Inter;color:#0E7C7B;letter-spacing:.06em;text-transform:uppercase;vertical-align:bottom;padding-bottom:4mm}
  @top-right{content:"SCOPETEXT";font:500 7.5pt Inter;color:#4B5868;vertical-align:bottom;padding-bottom:4mm}
  @bottom-left{content:"Data as of DATAASOF";font:400 7.5pt Inter;color:#8A94A6}
  @bottom-right{content:"Page " counter(page) " of " counter(pages);font:500 7.5pt Inter;color:#4B5868}}
@page:first{margin:0;@top-left{content:none}@top-right{content:none}@bottom-left{content:none}@bottom-right{content:none}}
html{font-family:'Source Serif 4',serif;font-size:10.5pt;line-height:1.5;color:#1D2733}
body{margin:0}
.scope{string-set:scope content()}
p{text-align:justify;hyphens:auto;margin:0 0 8pt}
h1,h2,h3,h4{font-family:Inter;color:#0F2A44;line-height:1.25}
h2{font-size:15pt;font-weight:700;margin:20pt 0 4pt;padding-bottom:5pt;border-bottom:2.2pt solid transparent;
   border-image:linear-gradient(90deg,#0E7C7B 0%,#5DB7A8 45%,#E0A526 100%) 1;break-after:avoid}
h2 .num{color:#E0A526;margin-right:6pt}
h3{font-size:11pt;font-weight:600;color:#124E66;margin:12pt 0 4pt;break-after:avoid}
.lead{font-size:11pt;color:#4B5868;font-style:italic;margin-bottom:10pt}
/* cover */
.cover{height:297mm;position:relative;background:linear-gradient(160deg,#0F2A44 0%,#124E66 48%,#0E7C7B 100%);color:#fff;page-break-after:always;overflow:hidden}
.cover .band{position:absolute;left:0;right:0;bottom:0;height:92mm;background:#F7F2E8}
.cover .ring{position:absolute;right:-40mm;top:-30mm;width:150mm;height:150mm;border-radius:50%;border:16mm solid rgba(255,255,255,.05)}
.cover .ring2{position:absolute;right:20mm;top:60mm;width:60mm;height:60mm;border-radius:50%;background:rgba(224,165,38,.12)}
.cover .inner{position:absolute;left:22mm;right:22mm;top:30mm}
.cover .org{font:600 10pt Inter;letter-spacing:.14em;text-transform:uppercase;color:#E0A526}
.cover .rule{width:34mm;height:2.4pt;background:#E0A526;margin:7mm 0 8mm}
.cover h1{font:800 31pt/1.08 Inter;color:#fff;margin:0}
.cover .sub{font:400 13pt/1.45 'Source Serif 4';color:#D7E6EA;margin-top:6mm;text-align:left}
.cover .meta{margin-top:14mm;font:400 9.5pt/1.7 Inter;color:#EAF3F2}
.cover .meta b{color:#fff;font-weight:600}
.cover .kpis{position:absolute;left:22mm;right:22mm;bottom:22mm}
.cover .kpis table{width:100%;border-collapse:separate;border-spacing:3.2mm 0;table-layout:fixed}
.cover .kpis td{background:#fff;border-radius:3mm;padding:4mm 3.5mm;vertical-align:top;border-top:1.6mm solid #0E7C7B;box-shadow:0 1mm 3mm rgba(15,42,68,.08)}
.cover .kpis td.g{border-top-color:#E0A526} .cover .kpis td.c{border-top-color:#D1495B} .cover .kpis td.n{border-top-color:#124E66}
.cover .kpis .v{font:800 19pt Inter;color:#0F2A44;display:block;line-height:1.1}
.cover .kpis .k{font:500 7.6pt/1.35 Inter;color:#4B5868;display:block;margin-top:1.5mm}
.cover .kt{font:600 8pt Inter;letter-spacing:.12em;text-transform:uppercase;color:#124E66;margin:0 0 4mm 3.2mm}
.cover .foot{position:absolute;left:22mm;right:22mm;bottom:9mm;font:400 7.5pt Inter;color:#8A94A6}
/* tables */
table.t{width:100%;border-collapse:collapse;font:400 8.4pt/1.4 Inter;margin:4pt 0 10pt;break-inside:auto}
table.t th{background:#0F2A44;color:#fff;font-weight:600;text-align:left;padding:5pt 6pt;font-size:8pt}
table.t th:first-child{border-top-left-radius:2.5pt} table.t th:last-child{border-top-right-radius:2.5pt}
table.t td{padding:4.5pt 6pt;border-bottom:.5pt solid #E3E8EC;vertical-align:top}
table.t tr:nth-child(even) td{background:#F7F9FA}
table.t td.r,table.t th.r{text-align:right;white-space:nowrap} table.t tr{break-inside:avoid}
table.t td:first-child{min-width:34mm}
table.t.sm{font-size:7.6pt} table.t.sm th{font-size:7.3pt;padding:4pt 4pt} table.t.sm td{padding:4pt 4pt} table.t.sm td:first-child{min-width:28mm}
table.t tr.tot td{font-weight:600;background:#EAF3F2;border-top:1pt solid #0E7C7B}
.pill{display:inline-block;padding:1pt 6pt;border-radius:8pt;font:600 7.4pt Inter;color:#fff;white-space:nowrap}
.Met,.On-track,.Reporting{background:#2E8B57}.Close,.Quiet{background:#D98E04}.Not-met,.Behind{background:#C0392B}.Too-early{background:#7FB7E0;color:#0F2A44}.No-data,.Never-reported{background:#C9D1D9;color:#1D2733}
.up{color:#2E8B57;font-weight:600}.down{color:#C0392B;font-weight:600}.flat{color:#8A94A6}
figure{margin:6pt 0 12pt;break-inside:avoid;text-align:center}
figure img{width:100%}
figcaption{font:400 8pt/1.45 Inter;color:#4B5868;text-align:left;margin-top:3pt;padding-left:7pt;border-left:2pt solid #E0A526}
figcaption b{color:#0F2A44}
.callout{background:linear-gradient(90deg,#EAF3F2,#F7F2E8);border-left:3pt solid #0E7C7B;border-radius:0 3pt 3pt 0;padding:8pt 11pt;margin:6pt 0 12pt;break-inside:avoid}
.callout p{margin:0}
.callout.warn{border-left-color:#D1495B;background:linear-gradient(90deg,#FBEDEE,#F7F2E8)}
.grid2{display:flex;gap:10pt}.grid2>div{flex:1}
.kv{font:400 8.6pt Inter}
.small{font:400 8pt/1.5 Inter;color:#4B5868;text-align:left}
.note{font:italic 8.6pt/1.5 'Source Serif 4';color:#4B5868}
dl.defs{font:400 8.6pt/1.5 Inter;margin:0} dl.defs dt{font-weight:600;color:#0F2A44;margin-top:6pt} dl.defs dd{margin:1pt 0 0;color:#4B5868;text-align:justify}
.pb{break-before:page}
"""

def pill(s):
    return f'<span class="pill {s.replace(" ", "-")}">{esc(s)}</span>'

def table(head, body, right=(), cls="t", total=None):
    h = "".join(f'<th class="{"r" if i in right else ""}">{esc(x)}</th>' for i, x in enumerate(head))
    def tr(r, c=""):
        return f'<tr class="{c}">' + "".join(f'<td class="{"r" if i in right else ""}">{x}</td>' for i, x in enumerate(r)) + "</tr>"
    return f'<table class="{cls}"><thead><tr>{h}</tr></thead><tbody>{"".join(tr(r) for r in body)}{tr(total, "tot") if total else ""}</tbody></table>'

def fig(src, num, title, text):
    return "" if not src else f'<figure><img src="{src}"/><figcaption><b>Figure {num}. {esc(title)}.</b> {text}</figcaption></figure>'


def build(D, code=None):
    rep = Report(D, code); n = rep.nums(); T = rep.targets(n); Q = rep.quality(n)
    P, wa, wb = narrative(rep, n, T, rep.w1, rep.w0); A = actions(rep, n, Q)
    gen = dt.datetime.now(dt.timezone.utc).strftime("%d %B %Y, %H:%M GMT")
    wk_end = (d_(rep.w1) + dt.timedelta(days=6)).isoformat()
    met = sum(t["st"] in ("Met", "On track") for t in T); behind = [t["ind"] for t in T if t["st"] in ("Not met", "Behind")]
    early = sum(t["st"] == "Too early" for t in T)

    kp = [(fn(n["reg"]), "patients registered", ""), (fp(pct(n["giv"], n["pf"])), "SLDP coverage of Pf cases (target above 80%)", "g"),
          (fp(pct(n["dot"], n["giv"])), "doses directly observed (target above 95%)", "c" if n["giv"] and (pct(n["dot"], n["giv"]) or 0) < 95 else ""),
          (fn(n["enr"]), "enrolled in CEM", "n"), (fn(n["sae"]), "serious adverse events", "c" if n["sae"] else ""),
          (f"{n['rep_facs']}/{len(rep.facs)}" if not code else ("Yes" if n["rep_facs"] else "No"), "facilities reporting" if not code else "facility reporting", "g")]
    cover = f"""
<div class="cover"><div class="ring"></div><div class="ring2"></div><div class="band"></div>
 <div class="inner">
  <div class="org">Ghana Health Service · National Malaria Elimination Programme</div>
  <div class="rule"></div>
  <h1>National Malaria Elimination Programme (NMEP)<br/>SLDP Pilot Monitoring Report</h1>
  <div class="sub">Single low-dose primaquine pilot and cohort event monitoring<br/>{esc(rep.title_scope)}</div>
  <div class="meta">Reporting week: <b>{dlong(rep.w1)} to {dlong(wk_end)}</b><br/>Period covered: <b>{dlong(rep.start)} to {dlong(rep.today)}</b><br/>
   Report generated: <b>{gen}</b><br/>Data as of: <b>{esc(rep.m.get('pulled_at') or rep.m.get('generated_at'))}</b> (KoboToolbox, Forms 1 to 3)</div>
 </div>
 <div class="kpis"><p class="kt">At a glance</p><table><tr>{''.join(f'<td class="{c}"><span class="v">{v}</span><span class="k">{esc(k)}</span></td>' for v, k, c in kp)}</tr></table></div>
 <div class="foot">Prepared automatically from the SLDP pilot monitoring dashboard ({DASHBOARD_URL}). Aggregate figures only; no patient names, phone numbers or identifiers.</div>
</div>"""

    # Section 1
    s1 = f"""<h2><span class="num">1</span>Executive summary</h2>
<p class="lead">{met} of {len(T)} pilot indicators are met or on track{f', {early} are too early to judge' if early else ''}{', and ' + str(len(behind)) + ' need attention' if behind else ''}. Of the {sum(q['b'] is not None for q in Q)} programme quality indicators with a benchmark, {sum(q['st'] == 'Met' for q in Q)} are met and {sum(q['st'] in ('Not met', 'Close') for q in Q)} are below it.</p>
{''.join(f'<p>{x}</p>' for x in P['summary'])}
<h3>The reporting week at a glance</h3><p>{P['week']}</p>
""" + table(["Measure", f"Week of {dshort(rep.w1)}", f"Week of {dshort(rep.w0)}", "Change"], [
        [lab, f(a), f(b), chg_html(a, b, good, perc)] for lab, a, b, f, good, perc in [
            ("Patients registered", wa["reg"], wb["reg"], fn, 1, 0), ("Primaquine given", wa["giv"], wb["giv"], fn, 1, 0),
            ("SLDP coverage of Pf cases", wa["cov"], wb["cov"], fp, 1, 1), ("Doses directly observed", wa["dotp"], wb["dotp"], fp, 1, 1),
            ("Enrolled in CEM", wa["enr"], wb["enr"], fn, 1, 0), ("CEM contacts completed", wa["contacts"], wb["contacts"], fn, 1, 0),
            ("Adverse events recorded", wa["ev"], wb["ev"], fn, 0, 0), ("Serious adverse events", wa["sae"], wb["sae"], fn, -1, 0),
            ("Forms submitted", wa["subs"], wb["subs"], fn, 1, 0)]], right=(1, 2, 3)) + '<p class="small"><b>Table 1.</b> The reporting week compared with the week before. Green marks a change for the better, red a change for the worse.</p>' + fig(chart_weekly(rep), 1, "Weekly registrations, treatment and CEM enrolment", "Patients registered, given primaquine and enrolled in CEM, by week of registration (weeks start on Monday).")

    # Section 2 targets
    s2 = f"""<h2><span class="num">2</span>Performance against the pilot targets</h2>
<p>The pilot set eight performance indicators. Table 2 gives each one with the number of patients behind it, so that a percentage based on a handful of patients is not read as a firm result. Where fewer than 30 patients sit in the denominator the status reads <i>Too early</i>, unless an exception or a serious event has already occurred. Figure 2 shows the proportion achieved against each target line.</p>
""" + table(["Indicator", "Target", "Achieved", "n / N", "Status", "Note"],
            [[esc(t["ind"]), esc(t["tgt"]), fp(t["val"]), f"{fn(t['x'])} / {fn(t['N'])}", pill(t["st"]), f'<span class="small">{esc(t["note"])}</span>'] for t in T], right=(1, 2, 3)) \
        + '<p class="small"><b>Table 2.</b> Pilot indicators since the start of the pilot. CEM enrolment is compared with the number expected by today: each CEM site\'s monthly target multiplied by the months elapsed.</p>' \
        + fig(chart_targets(T), 2, "Indicators against their targets", "Each bar shows the proportion achieved; the black tick marks the target. Colours follow the status in Table 2. The serious adverse event rate is drawn as 100% minus the rate so that a longer bar is always better.")

    # Section 3 programme quality indicators
    qnm = [q for q in Q if q["st"] in ("Not met", "Close")]
    s2q = f"""<h2><span class="num">3</span>Programme quality indicators</h2>
<p>Beyond the eight pilot targets, the dashboard tracks seventeen measures of dosing quality, equity of coverage, follow-up and safety. Their benchmarks are suggested for monitoring and are not official pilot targets. {('This week ' + str(len(qnm)) + ' of them fall below their benchmark: ' + '; '.join(q['ind'][0].lower() + q['ind'][1:] + ' (' + q['val'] + ')' for q in qnm[:5]) + ('.' if len(qnm) <= 5 else ', and others.')) if qnm else 'None of the indicators with a benchmark is currently below it.'} Indicators marked <i>Monitor</i> have no benchmark and are watched for change over time.</p>
""" + table(["Area", "Indicator", "Value", "n / N", "Benchmark", "Status", "Note"],
            [[esc(q["area"]), esc(q["ind"]), q["val"], f"{fn(q['x'])} / {fn(q['N'])}", esc(q["bench"]), pill(q["st"]), f'<span class="small">{esc(q["note"])}</span>'] for q in Q], right=(2, 3, 4)) \
        + '<p class="small"><b>Table 3.</b> Programme quality indicators since the start of the pilot. The adverse event value is per 1,000 CEM participants.</p>' \
        + fig(chart_quality(Q), 3, "Quality indicators against their benchmarks", "Bars show the proportion achieved and the black tick the suggested benchmark. For indicators where lower is better (Day 3 positivity, loss to follow-up) the bar should stay left of the tick.")

    # Section 4 enrolment and treatment
    rs = defaultdict(int)
    for r in rep.F("dot_reason"): rs[r["reason"]] += r["n"]
    ne = defaultdict(int)
    for r in rep.F("not_elig"): ne[r["reason"]] += r["n"]
    rf = defaultdict(int)
    for r in rep.F("refusal"): rf[r["reason"]] += r["n"]
    top_dot = sorted(rs.items(), key=lambda x: -x[1])
    qd = {q["ind"]: q for q in Q}
    n_q = {"with_act": (S(rep.reg, "with_act"), S(rep.reg, "with_act_n")), "same_day": (S(rep.reg, "same_day"), S(rep.reg, "pq_dated")),
           "vomit": (S(rep.reg, "vomit"), S(rep.reg, "vomit_n")), "redosed": (S(rep.reg, "redosed"), S(rep.reg, "vomit"))}
    s3 = f"""<h2><span class="num">4</span>Screening, treatment and dosing</h2>
<p>Figure 4 follows patients from registration to CEM enrolment. Of the {fn(n['reg'])} registered, {fn(n['tested'])} were tested and {fn(n['pf'])} were positive for <i>P. falciparum</i>. {fn(n['pf'] - n['eli'])} {plural(n['pf'] - n['eli'], 'patient was', 'patients were')} excluded at the eligibility screen{(' (' + ', '.join(f'{k.lower()}: {v}' for k, v in sorted(ne.items(), key=lambda x: -x[1])) + ')') if ne else ''}. Among the {fn(n['eli'])} eligible, {fn(n['act'])} received an ACT, {fn(n['acc'])} accepted primaquine and {fn(n['giv'])} were given it{(f'; {sum(rf.values())} declined, giving reasons such as ' + '; '.join(f'“{k}”' for k in list(rf)[:2])) if rf else ''}.</p>
{fig(chart_cascade(n), 4, "Treatment cascade", "Each bar is a subset of the bar above it; percentages are of all registered patients.")}
<p>Every dose given matched one of the two dosing tables ({fn(n['dose_ok'])} of {fn(n['giv'])}) and {fn(n['couns'])} {plural(n['couns'], 'patient was', 'patients were')} counselled. Direct observation is the gap. {fn(n['dot'])} of {fn(n['giv'])} doses ({fp(pct(n['dot'], n['giv']))}) were taken in front of the officer{(f', and the reason most often given for not observing the dose was “{top_dot[0][0].lower()}” ({top_dot[0][1]} of {n["dot_no"]})' if top_dot else '')}. Because the reasons are about timing and food rather than refusal, they can be addressed at the dispensing point. Among observed doses, {fn(n_q['with_act'][0])} of {fn(n_q['with_act'][1])} ({fp(pct(*n_q['with_act']))}) were swallowed with the first ACT dose, and {fn(n_q['same_day'][0])} of {fn(n_q['same_day'][1])} patients received primaquine on the day they were diagnosed. {fn(n_q['vomit'][0])} {plural(n_q['vomit'][0], 'patient', 'patients')} vomited within 30 minutes{(f", and the dose was repeated for {fn(n_q['redosed'][0])} of them" if n_q['vomit'][0] else '')}.</p>
<p>Coverage should not depend on who the patient is. Figure 5 compares coverage across age groups and between females and males; lower coverage among females of childbearing age is expected where pregnancy or breastfeeding excluded them, but a gap among children points to dosing or acceptance problems with the paediatric fraction.</p>
{fig(chart_cov_agesex(rep), 5, "SLDP coverage by age group and sex", "Patients given SLDP as a share of those with confirmed P. falciparum; dashed line: the 80% coverage target.")}
{fig(chart_dot(rep, n), 6, "Direct observation of the primaquine dose", "Left: share of doses observed, not observed and not recorded. Right: reasons recorded in Form 1 when the dose was not observed (more than one reason allowed).")}
"""
    # Section 4 CEM
    sites = [f for f in rep.facs if f["cem_site"]]
    en = defaultdict(int)
    for r in rep.F("enrol_day"): en[r["f"]] += r["n"]
    d28 = (d_(rep.today) - dt.timedelta(days=27)).isoformat(); remain = max(0, (rep.m["protocol"]["enrol_months"] - n["months"]) * 30.4375)
    last = defaultdict(int)
    for r in rep.F("enrol_day"):
        if r["d"] >= d28: last[r["f"]] += r["n"]
    cs = rep.F("consent")
    site_rows = []
    for f in sites:
        e = en[f["code"]]; exp = round(min(f.get("target_total") or 0, (f.get("target_month") or 0) * n["months"])); proj = round(e + last[f["code"]] / 28 * remain)
        d0 = S(cs, f=lambda r, c=f["code"]: r["f"] == c and r["consent"] != "No Day 0 form yet")
        site_rows.append([esc(f["label"]), fn(e), fn(d0), fn(exp), fp(pct(e, exp), 0), fn(f.get("target_total")), f"{fn(proj)}"])
    tot_e = sum(en[f["code"]] for f in sites)
    wl = rep.F("workload"); days7 = [(d_(rep.today) + dt.timedelta(days=i)).isoformat() for i in range(7)]
    wl_rows = [[esc(rep.label[c])] + [str(S(wl, f=lambda r, c=c, d=d: r["f"] == c and r["d"] == d) or "·") for d in ["overdue"] + days7]
               for c in sorted({r["f"] for r in wl}, key=lambda c: -S(wl, f=lambda r, c=c: r["f"] == c))]
    s4 = f"""<h2><span class="num">5</span>Cohort event monitoring and follow-up</h2>
<p>CEM participants are seen in person on Day 0 and Day 3 (Day 3 by phone when the patient cannot come, followed by a blood test where possible) and called on Days 7, 14 and 28. {fn(n['enr'])} {plural(n['enr'], 'patient has', 'patients have')} been enrolled in Form 1 so far. {fn(n['cons_y'])} {plural(n['cons_y'], 'has', 'have')} consented at a Day 0 visit{f' and {fn(n["no_d0"])} {plural(n["no_d0"], "has", "have")} no Day 0 form yet' if n['no_d0'] else ''}. Of the scheduled contacts that are now due, {fn(n['fu_done'])} of {fn(n['fu_due'])} ({fp(pct(n['fu_done'], n['fu_due']))}) have been completed. Today {fn(n['overdue'])} {plural(n['overdue'], 'contact is', 'contacts are')} overdue, {fn(n['due_now'])} {plural(n['due_now'], 'is', 'are')} due now and {fn(n['up7'])} fall due in the next seven days.</p>
{f'<div class="callout warn"><p><b>Follow-up gap.</b> {fn(n["no_d0"])} enrolled {plural(n["no_d0"], "patient has", "patients have")} no Day 0 CEM form. Until the Day 0 visit is recorded the patient cannot enter the follow-up schedule, and later safety events may go unrecorded.</p></div>' if n['no_d0'] else ''}
<p>Of the participants whose Day 28 window has closed, {qd['Day 28 follow-up completed']['val']} completed the Day 28 contact and {qd['Lost to follow-up by Day 28']['val']} were lost to follow-up. {qd['Phone contacts reached on the first call']['val']} of telephone contacts were reached on the first call, and {qd['Day 0 CEM form within 1 day of primaquine']['val']} of enrolled participants had their Day 0 CEM form within a day of primaquine. On the Day 3 repeat test, {qd['Day 3 repeat test still P. falciparum positive']['val']} were still positive for P. falciparum ({fn(qd['Day 3 repeat test still P. falciparum positive']['x'])} of {fn(qd['Day 3 repeat test still P. falciparum positive']['N'])}).</p>
{fig(chart_followup(rep), 7, "Status of every scheduled CEM contact", "One bar per visit; each participant appears once in each bar. Missed means the visit was not done before the next one fell due.")}
<h3>Enrolment against the protocol target</h3>
<p>The protocol plans {fn(n['tgt'])} participants across the CEM sites over five months. With {n['months']:.1f} months elapsed since the pilot started, {fn(n['expected'])} would be expected by today; {fn(tot_e)} {plural(tot_e, 'has', 'have')} been enrolled. Table 4 gives the position at each site and a projection that assumes each site keeps the pace of its last 28 days.</p>
{fig(chart_enrol(rep, n), 8, "Cumulative CEM enrolment against the target path", "The dashed line is the even pace needed to reach the target in five months; the dot marks the number expected by today.")}
""" + (table(["CEM site", "Enrolled", "Day 0 done", "Expected by today", "Of expected", "5-month target", "Projected at 5 months"], site_rows, right=(1, 2, 3, 4, 5, 6),
             total=["All CEM sites", fn(tot_e), fn(n["cons_y"] + n["cons_n"]), fn(n["expected"]), fp(pct(tot_e, n["expected"]), 0), fn(n["tgt"]), "–"] if len(sites) > 1 else None)
       + '<p class="small"><b>Table 4.</b> CEM enrolment by site.</p>' if sites else "") \
        + (("<h3>Contacts to make in the next seven days</h3><p>Table 5 counts the contacts each facility still has to make, by the day they fall due. Names and phone numbers are in the password-protected Patient queue on the dashboard.</p>"
            + table(["Facility", "Before today"] + [d_(d).strftime("%a ") + str(d_(d).day) for d in days7], wl_rows, right=tuple(range(1, 9)))
            + '<p class="small"><b>Table 5.</b> Follow-up workload by facility and due date.</p>') if wl_rows else "")

    # Section 5 safety
    s5 = f"""<h2><span class="num">6</span>Safety</h2>
<p>{('No adverse events have been recorded in CEM or reported through Form 3 since the pilot started. ' if not n['ev'] else f'{fn(n["ev_cem"])} adverse {plural(n["ev_cem"], "event has", "events have")} been recorded in CEM and {fn(n["ev_sp"])} reported through Form 3 for patients not enrolled in CEM; {fn(n["sae"])} {plural(n["sae"], "was", "were")} serious. ')}{fn(n['hb_pairs'])} {plural(n['hb_pairs'], 'participant has', 'participants have')} both a Day 0 and a Day 3 haemoglobin, and {('none' if not n['hb_drop'] else fn(n['hb_drop']))} {('showed' if not n['hb_drop'] else plural(n['hb_drop'], 'showed', 'showed'))} a fall of 2 g/dL or more, the protocol's signal for possible haemolysis. {('These numbers are still small, so the absence of events is reassuring but does not yet rule out uncommon reactions.' if not n['ev'] and not n['hb_drop'] else 'Each serious event and each fall in haemoglobin should be reviewed by the clinical lead and causality recorded in Form 2 or Form 3.')}</p>
""" + table(["Safety measure", "Count"], [["CEM participants followed", fn(n["cohort"])], ["Adverse events recorded in CEM (Form 2)", fn(n["ev_cem"])],
        ["Adverse events reported for patients not in CEM (Form 3)", fn(n["ev_sp"])], ["Serious adverse events", fn(n["sae"])],
        ["Participants with Day 0 and Day 3 Hb", fn(n["hb_pairs"])], ["Hb fall of 2 g/dL or more", fn(n["hb_drop"])],
        ["Hospitalised", fn(n["hosp"])], ["Inadvertent exposures (for example pregnancy found after treatment)", fn(n["expo"])]], right=(1,)) \
        + '<p class="small"><b>Table 6.</b> Safety summary since the start of the pilot.</p>' \
        + f"<h3>Haemolysis warning signs by G6PD status</h3><p>Primaquine can cause haemolysis in people with G6PD deficiency. Figure 9 shows, for each G6PD group, the share of CEM participants with any warning sign after primaquine: a fall in haemoglobin of 2 g/dL or more, or dark urine, jaundice or pallor at a follow-up contact. Overall {qd['Haemolysis warning signs after primaquine']['val']} of participants ({fn(qd['Haemolysis warning signs after primaquine']['x'])} of {fn(qd['Haemolysis warning signs after primaquine']['N'])}) had at least one sign. Each case should be reviewed clinically; most such signs are explained by malaria itself.</p>" \
        + fig(chart_g6pd(rep), 9, "Haemolysis warning signs by G6PD status", "Share of CEM participants in each G6PD group with each sign after primaquine. A participant can have more than one sign.") \
        + ae_rate_table(rep, n)

    # Section 6 facilities
    fr = []
    lg = rep.F("entry_lag"); dq = rep.F("dq"); q = rep.F("queue")
    for f in rep.facs:
        a = rep.act.get(f["code"]); st = "Never reported" if not a else ("Quiet" if (d_(rep.today) - d_(a["last"])).days >= 7 else "Reporting")
        R = [r for r in rep.reg if r["f"] == f["code"]]; giv = S(R, "given")
        fr.append((st, -S(R, "registered"), [esc(f["label"]) + (' <span class="small">(CEM)</span>' if f["cem_site"] else ""), esc(f["district"]), pill(st),
                   dshort(a["last"]) if a else "–", fn(S(R, "registered")), fp(pct(giv, S(R, "pf")), 0), fp(pct(S(R, "dot"), giv), 0),
                   fp(pct(S(lg, f=lambda r, c=f["code"]: r["f"] == c and r["lag"] in ("Same day", "1 day")), S(lg, f=lambda r, c=f["code"]: r["f"] == c)), 0),
                   fn(S(dq, f=lambda r, c=f["code"]: r["f"] == c))]))
    order = {"Quiet": 0, "Reporting": 1, "Never reported": 2}
    fr.sort(key=lambda x: (order[x[0]], x[1]))
    shown = [x[2] for x in fr if x[0] != "Never reported"]; never = [x for x in fr if x[0] == "Never reported"]
    s6 = f"""<h2><span class="num">7</span>Facility reporting and performance</h2>
<p>{(f'{n["rep_facs"]} of the {len(rep.facs)} facilities have sent data at least once' + (f', and {len(n["quiet"])} of them ' + ('has' if len(n['quiet']) == 1 else 'have') + ' sent nothing for seven days or more' if n['quiet'] else '') + '. ' + (f'{len(n["never"])} {plural(len(n["never"]), "facility has", "facilities have")} not reported yet. ' if n['never'] else '')) if not code else ''}Table 8 lists the facilities that have reported, quiet ones first, with the indicators supervisors use to decide where to visit. Data entry within one day of the contact is a sign that forms are being filled at the point of care rather than later from memory.</p>
{fig(chart_reporting(rep), 10, "Reporting status by district", "Reporting: data received in the last seven days. Quiet: data received before, but nothing for seven days or more. Never reported: no data yet.")}
""" + (table(["Facility", "District", "Status", "Last data", "Registered", "Coverage", "DOT", "Entered within 1 day", "Data issues"], shown, right=(3, 4, 5, 6, 7, 8), cls="t sm")
       + '<p class="small"><b>Table 8.</b> Facilities that have sent data.' + (f' Not yet reporting: {", ".join(x[2][0] for x in never)}.' if never else '') + '</p>' if shown else '<p class="note">No facility has sent data yet.</p>')

    # Section 7 actions
    s7 = f"""<h2><span class="num">8</span>Issues and recommended actions</h2>
<p>Each issue found in this week's data is listed with the recommended action and who should take it. The list is generated from the figures in this report and should be confirmed at the weekly review meeting.</p>
""" + table(["Issue", "Finding", "Recommended action", "Lead"], [[f"<b>{esc(a)}</b>", esc(b), esc(c), esc(d)] for a, b, c, d in A])

    # Annex
    s8 = f"""<h2 class="pb"><span class="num">A</span>Annex: definitions and data sources</h2>
<dl class="defs">
<dt>Data sources</dt><dd>Form 1 Patient Register, Form 2 CEM Form (Days 0, 3, 7, 14, 28) and Form 3 ADR/SAE Report for patients not enrolled in CEM, collected on KoboToolbox and refreshed hourly. Training records (first name TEST) are excluded.</dd>
<dt>Reporting week</dt><dd>The last complete week, Monday to Sunday, before the report date; it is compared with the week before.</dd>
<dt>SLDP coverage</dt><dd>Patients given single low-dose primaquine divided by patients with confirmed P. falciparum. Target above 80%.</dd>
<dt>Pre-screening compliance</dt><dd>Patients given SLDP who were P. falciparum positive and passed the eligibility screen, divided by all patients given SLDP. Target 100%.</dd>
<dt>DOT compliance</dt><dd>Doses swallowed in front of the officer divided by doses given. Target above 95%.</dd>
<dt>ADR reporting</dt><dd>Adverse events reported to the CEM focal person or through Form 3, divided by all adverse events. Target 100%.</dd>
<dt>Serious adverse event rate</dt><dd>CEM participants with a serious adverse event divided by CEM participants. Target below 0.5%.</dd>
<dt>CEM enrolment</dt><dd>Participants with a completed Day 0 visit and with a Day 3 full blood count, each against {fn(n['tgt'])} over five months; expected by today = each CEM site's monthly target multiplied by the months since the pilot start ({dlong(rep.start)}).</dd>
<dt>Consent</dt><dd>Patients enrolled for CEM in Form 1 who consented at the Day 0 visit, divided by those with a Day 0 consent answer. Target 100%.</dd>
<dt>Follow-up status</dt><dd>Each visit has a grace window (Day 0: 1 day, Day 3: 2, Day 7: 3, Day 14: 3, Day 28: 5). Overdue: past the window and not done. Missed: not done when the next visit fell due. Two missed contacts meet the protocol definition of loss to follow-up.</dd>
<dt>Programme quality indicators</dt><dd>Seventeen further measures (Section 3) with suggested benchmarks: primaquine with the first ACT dose and on the day of diagnosis (95%), vomited doses repeated (100%), coverage by age group and sex (80%), Day 3 repeat test still positive (below 10%), Day 28 follow-up completed (90%) and lost to follow-up (below 10%), phone contacts reached on the first call (80%), Day 0 CEM form within a day of primaquine (90%), CEM card issued (100%), serious events reported within 7 days (100%). Haemolysis warning signs, adverse events per 1,000 participants and vomiting within 30 minutes are monitored without a benchmark.</dd>
<dt>Haemolysis warning signs</dt><dd>A fall in haemoglobin of 2 g/dL or more between Day 0 and Day 3, or dark urine, jaundice or pallor reported at a Day 3 to Day 28 contact, or a haemolysis-type adverse event.</dd>
<dt>Too early</dt><dd>Fewer than 30 patients in the denominator; the figure is shown but not judged against the target.</dd>
<dt>Privacy</dt><dd>This report is built from aggregate counts. Patient names, phone numbers and identifiers are available only in the password-protected Patient queue on the dashboard: {DASHBOARD_URL}</dd>
</dl>"""

    html = f"<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'><style>{CSS.replace('FONTS/', 'file://' + FONTS + '/').replace('DATAASOF', esc(rep.m.get('pulled_at') or '')).replace('SCOPETEXT', rep.title_scope.replace('"', ''))}</style></head><body>{cover}{s1}{s2}{s2q}{s3}{s4}{s5}{s6}{s7}{s8}</body></html>"
    return html


def ae_rate_table(rep, n):
    sg = defaultdict(int)
    for r in rep.F("ev_signs"):
        if r.get("src") == "cem": sg[r["sign"]] += r["n"]
    N = n["cohort"]
    if not sg or not N:
        return '<p class="note">No adverse events have been recorded in CEM yet, so rates per 1,000 participants cannot be given.</p>'
    rows_ = [[esc(k), fn(v), f"{1000 * v / N:.1f}"] for k, v in sorted(sg.items(), key=lambda x: -x[1])[:12]]
    return "<h3>Adverse events per 1,000 CEM participants</h3>" + table(["Sign or symptom", "Events", "Per 1,000 participants"], rows_, right=(1, 2)) \
        + f'<p class="small"><b>Table 7.</b> Events with each sign per 1,000 CEM participants (N = {fn(N)}), for comparison with published SLDP safety studies.</p>'


def chg_html(a, b, good, perc):
    if a is None or b is None:
        return '<span class="flat">–</span>'
    d = a - b
    if abs(d) < 1e-9:
        return '<span class="flat">no change</span>'
    cls = "flat" if good == 0 else ("up" if (d > 0) == (good > 0) else "down")
    arrow = "↑" if d > 0 else "↓"
    return f'<span class="{cls}">{arrow} {abs(d):.1f} pts</span>' if perc else f'<span class="{cls}">{arrow} {abs(d):.0f}</span>'


if __name__ == "__main__":
    if len(sys.argv) < 3:
        sys.exit("usage: build_report.py <dashboard.json> <out.pdf> [FACILITY_CODE]")
    D = json.load(open(sys.argv[1]))
    code = sys.argv[3] if len(sys.argv) > 3 else None
    html = build(D, code)
    if os.environ.get("REPORT_HTML"):
        open(os.environ["REPORT_HTML"], "w").write(html)
    HTML(string=html, base_url=HERE).write_pdf(sys.argv[2])
    print("wrote", sys.argv[2])
