"""Verificación independiente (pandas/numpy/scipy) de las 30 métricas del E3.
Uso: python3 verificar.py <carpeta_datos> <RUT>"""
import sys, re, numpy as np, pandas as pd
from scipy import stats, optimize

D, RUT = sys.argv[1], sys.argv[2]
f = lambda x: f"{D}/{x}"
nr = lambda x: re.sub(r"[^0-9K]", "", x.upper())

car = pd.read_csv(f("carteras_E3.csv"), dtype=str)
car = car[car.rut.map(nr) == nr(RUT)].copy(); car["peso"] = car.peso.astype(float)
w = car.set_index("id").peso

mae = pd.read_csv(f("maestro_emisores.csv"), dtype=str)
mae["desde"] = pd.to_datetime(mae.desde); mae["hasta"] = pd.to_datetime(mae.hasta.str.replace("9999-12-31", "2262-04-01"))

scl = pd.read_csv(f("precios_SCL.csv"), sep=";", decimal=",", dtype={"ticker": str})
scl["fecha"] = pd.to_datetime(scl.fecha, format="%d/%m/%Y"); scl["bolsa"] = "SCL"
nyc = pd.read_csv(f("precios_NYC.csv")).rename(columns={"date": "fecha", "close": "cierre", "volume": "volumen"})
nyc["fecha"] = pd.to_datetime(nyc.fecha); nyc["bolsa"] = "NYC"
pr = pd.concat([scl, nyc], ignore_index=True)
dias = np.sort(pr.fecha.unique())
pr = pr.sort_values("version").drop_duplicates(["fecha", "ticker", "bolsa"], keep="last")
pr = pr.merge(mae, on=["ticker", "bolsa"])
pr = pr[(pr.fecha >= pr.desde) & (pr.fecha <= pr.hasta)]

sal = pd.read_csv(f("salidas_de_bolsa.csv"), sep=";", decimal=",")
sal["ultimo_dia"] = pd.to_datetime(sal.ultimo_dia)
pr = pr.merge(sal[["id", "ultimo_dia"]], on="id", how="left")
pr = pr[pr.ultimo_dia.isna() | (pr.fecha <= pr.ultimo_dia)]

tc = pd.read_csv(f("tipo_cambio.csv"), sep=";", decimal=",")
tc["fecha"] = pd.to_datetime(tc.fecha, format="%d-%m-%Y")
tcs = tc.set_index("fecha").clp_por_usd.sort_index()
tcd = tcs.reindex(dias, method="ffill").bfill()
pr["X"] = np.where(pr.moneda == "CLP", tcd.reindex(pr.fecha).values, 1.0)

ev = pd.read_csv(f("eventos_corporativos.csv")); ev["fecha"] = pd.to_datetime(ev.fecha)
ev = ev.merge(mae, on="ticker"); ev = ev[(ev.fecha >= ev.desde) & (ev.fecha <= ev.hasta)]
spl = ev[ev.tipo == "SPLIT"].groupby(["id", "fecha"]).valor.prod().rename("k")
div = ev[ev.tipo == "DIVIDENDO"].groupby(["id", "fecha"]).valor.sum().rename("Dv")
pr = pr.join(spl, on=["id", "fecha"]).join(div, on=["id", "fecha"])
pr["k"] = pr.k.fillna(1); pr["Dv"] = pr.Dv.fillna(0)
pr = pr.sort_values(["id", "fecha"])
prev = pr.groupby("id").cierre.shift() / pr.groupby("id").X.shift()
pr["rt"] = (pr.cierre * pr.k + pr.Dv) / pr.X / prev - 1
pr["rp"] = (pr.cierre * pr.k) / pr.X / prev - 1
pr["rd"] = (pr.Dv / pr.X) / prev
pr = pr[prev.notna()]
# salidas
didx = pd.DatetimeIndex(dias)
pos = np.searchsorted(dias, sal.ultimo_dia.values, side="right")
sal = sal[pos < len(dias)].copy(); sal["dia"] = dias[pos[pos < len(dias)]]
extra = pd.DataFrame({"id": sal.id, "fecha": sal.dia, "rt": sal.retorno_final, "rp": sal.retorno_final, "rd": 0.0})
allr = pd.concat([pr[["id", "fecha", "rt", "rp", "rd"]], extra])
mkt = allr.groupby("fecha").rt.mean().reindex(didx).fillna(0)
cr = allr[allr.id.isin(w.index)]
def port(col):
    m = cr.pivot_table(index="fecha", columns="id", values=col, aggfunc="sum").reindex(didx).fillna(0)
    return (m.reindex(columns=w.index).fillna(0) * w).sum(axis=1)
RT, RP, RD = port("rt"), port("rp"), port("rd")

out = {}
# ---------------- D4
p4 = pd.read_csv(f("parametros_riesgo.csv")).iloc[0]
a, v = float(p4.alfa), int(p4.ventana)
r = RT[RT.index >= p4.inicio].values; m = mkt[mkt.index >= p4.inicio].values; L = -r; n = len(r)
out["N_DIAS"] = n; out["RET_ACUM"] = np.prod(1 + r) - 1
q = np.quantile(L, a); out["VAR_HIST"] = q; out["ES_HIST"] = L[L >= q].mean()
z = stats.norm.ppf(a); s = r.std(ddof=1)
out["VAR_NORMAL"] = -r.mean() + s * z; out["ES_NORMAL"] = -r.mean() + s * stats.norm.pdf(z) / (1 - a)
I = np.array([L[t] > np.quantile(L[t - v:t], a) for t in range(v, n)]).astype(int)
out["BT_INCUMPL_HIST"] = I.sum()
def xl(x, y): return 0.0 if x == 0 else x * np.log(y)
T, x, p = len(I), I.sum(), 1 - a
LRuc = -2 * (xl(T - x, 1 - p) + xl(x, p) - xl(T - x, 1 - x / T) - xl(x, x / T))
out["KUPIEC_PVALOR"] = stats.chi2.sf(LRuc, 1)
A, B = I[:-1], I[1:]
n00, n01, n10, n11 = [((A == i) & (B == j)).sum() for i, j in [(0, 0), (0, 1), (1, 0), (1, 1)]]
pi = (n01 + n11) / (n00 + n01 + n10 + n11); p01 = n01 / (n00 + n01) if n00 + n01 else 0; p11 = n11 / (n10 + n11) if n10 + n11 else 0
LRind = -2 * (xl(n00 + n10, 1 - pi) + xl(n01 + n11, pi) - xl(n00, 1 - p01) - xl(n01, p01) - xl(n10, 1 - p11) - xl(n11, p11))
out["CHRIST_PVALOR_CC"] = stats.chi2.sf(LRuc + LRind, 2)
out["BETA_MERCADO"] = np.cov(r, m, ddof=1)[0, 1] / m.var(ddof=1)

# ---------------- D5
p5 = pd.read_csv(f("parametros_D5.csv")).iloc[0]
val = pd.Timestamp(p5.fecha_valoracion)
lines = [l for l in open(f("tasas_mercado.csv"), encoding="utf-8-sig") if not l.startswith("#") and l.strip()]
from io import StringIO
t = pd.read_csv(StringIO("".join(lines)))
t = t.reset_index().sort_values(["version", "index"]).drop_duplicates("instrumento", keep="last")
t = t[t.estado == "ok"]
mm = np.where(t.unidad == "dias", t.plazo / 365, np.where(t.unidad == "meses", t.plazo / 12, t.plazo))
i = np.where(t.tasa >= 1, t.tasa / 100, t.tasa)
zz = np.where(t.convencion == "continua", i, np.where(t.convencion == "efectiva_anual", np.log1p(i), 2 * np.log1p(i / 2)))
def basis(m, t1, t2):
    g = lambda m, tau: (1 - np.exp(-m / tau)) / (m / tau)
    return np.column_stack([np.ones_like(m), g(m, t1), g(m, t1) - np.exp(-m / t1), g(m, t2) - np.exp(-m / t2)])
best = None
for t1 in np.arange(0.25, 5.0001, 0.25):
    for t2 in np.arange(5.5, 20.0001, 0.5):
        X = basis(mm, t1, t2); b = np.linalg.lstsq(X, zz, rcond=None)[0]; ssr = ((zz - X @ b) ** 2).sum()
        if best is None or ssr < best[0] - 1e-18: best = (ssr, b, t1, t2)
_, bb, T1, T2 = best
zc = lambda m: basis(np.atleast_1d(np.asarray(m, float)), T1, T2) @ bb
Tm = float(p5["T"]); rT = zc(Tm)[0]; out["R_T"] = rT
sel = (RP.index >= p5.inicio) & (RP.index <= val)
rp, dp = RP[sel].values, RD[sel].values
v5 = int(p5.ventana)
q5 = np.log(1 + dp[-252:].sum()); out["Q_DIVIDENDOS"] = q5
out["SIGMA_HIST"] = rp[-v5:].std(ddof=1) * np.sqrt(252)
s2 = rp[:v5].var(ddof=1); om = (1 - p5.garch_alfa - p5.garch_beta) * s2; g = s2
for t_ in range(v5, len(rp)): g = om + p5.garch_alfa * rp[t_] ** 2 + p5.garch_beta * g
hs = [g]
for _ in range(int(p5.horizonte_dias) - 1): hs.append(om + (p5.garch_alfa + p5.garch_beta) * hs[-1])
sg = np.sqrt(np.mean(hs) * 252)
S0, K = float(p5.S0), float(p5.k_put) * float(p5.S0)
def bsp(K, call=False):
    d1 = (np.log(S0 / K) + (rT - q5 + sg ** 2 / 2) * Tm) / (sg * np.sqrt(Tm)); d2 = d1 - sg * np.sqrt(Tm)
    if call: return S0 * np.exp(-q5 * Tm) * stats.norm.cdf(d1) - K * np.exp(-rT * Tm) * stats.norm.cdf(d2)
    return K * np.exp(-rT * Tm) * stats.norm.cdf(-d2) - S0 * np.exp(-q5 * Tm) * stats.norm.cdf(-d1), d1
put, d1 = bsp(K); out["BS_PUT"] = put; out["PUT_DELTA"] = -np.exp(-q5 * Tm) * stats.norm.cdf(-d1)
out["COLLAR_K_CALL"] = optimize.brentq(lambda k: bsp(k, True) - put, S0 * 1.000001, S0 * 10, xtol=1e-12)
bo = pd.read_csv(f("bonos_fondo.csv")); bo["vencimiento"] = pd.to_datetime(bo.vencimiento); bo = bo[bo.vencimiento > val]
cfs = []
for _, b in bo.iterrows():
    k_ = 0; step = int(12 / b.frecuencia)
    while True:
        dt = b.vencimiento - pd.DateOffset(months=step * k_)
        if dt <= val: break
        c = b.nominal_usd_mm * b.cupon_anual_pct / 100 / b.frecuencia + (b.nominal_usd_mm if k_ == 0 else 0)
        cfs.append(((dt - val).days / 365, c)); k_ += 1
cfs = np.array(cfs)
V = lambda h: (cfs[:, 1] * np.exp(-(zc(cfs[:, 0]) + h) * cfs[:, 0])).sum()
V0, Vp, Vm = V(0), V(1e-4), V(-1e-4)
out["VALOR_BONOS"] = V0; out["DURACION_MOD"] = (Vm - Vp) / (2 * V0 * 1e-4)
out["CONVEXIDAD"] = (Vp + Vm - 2 * V0) / (V0 * 1e-8); out["CAMBIO_SHOCK_REAL"] = V(p5.shock_pb * 1e-4) / V0 - 1

# ---------------- D6
p6 = pd.read_csv(f("parametros_D6.csv")).iloc[0]
tb = pd.read_csv(f("tbill_3m.csv"), na_values=["."]); tb["DATE"] = pd.to_datetime(tb.DATE, format="%m/%d/%Y")
tb = tb.dropna().sort_values("DATE").set_index("DATE").DTB3
sel = RT.index >= p6.inicio
r6 = RT[sel]; m6 = mkt[sel]
rf = tb.reindex(tb.index.union(r6.index)).ffill().reindex(r6.index).bfill().values / 100 / 252
dm = (r6.index <= p6.fin_estimacion)
e = (r6.values - rf)[dm]; em = (m6.values - rf)[dm]; n = len(e)
out["T_CLASICO"] = e.mean() / (e.std(ddof=1) / np.sqrt(n))
import statsmodels.api as sm
Lg = int(np.floor(4 * (n / 100) ** (2 / 9)))
o1 = sm.OLS(e, np.ones(n)).fit(cov_type="HAC", cov_kwds={"maxlags": Lg, "use_correction": False})
out["T_NW"] = o1.tvalues[0]
o2 = sm.OLS(e, sm.add_constant(em)).fit(cov_type="HAC", cov_kwds={"maxlags": Lg, "use_correction": False})
out["ALFA_ANUAL"] = 252 * o2.params[0]; out["T_ALFA_NW"] = o2.tvalues[0]
ri = r6.values[dm]; s0 = ri.var(ddof=1)
def ll(a_, b_):
    h = s0; tot = 0
    om_ = (1 - a_ - b_) * s0
    for t_ in range(n):
        if t_ > 0: h = om_ + a_ * ri[t_ - 1] ** 2 + b_ * h
        tot += np.log(2 * np.pi) + np.log(h) + ri[t_] ** 2 / h
    return -0.5 * tot
bestg = max(((ll(a_ / 100, b_ / 100), -a_, -b_) for a_ in range(1, 31) for b_ in range(50, 99) if a_ + b_ < 99.5))
ga, gb = -bestg[1] / 100, -bestg[2] / 100
out["GARCH_ALFA"], out["GARCH_BETA"] = ga, gb
rr = r6.values; N = len(rr); lam = float(p6["lambda"]); W = int(p6.ventana)
hg = np.full(N, s0); hr = np.full(N, s0)
for t_ in range(1, N):
    hg[t_] = (1 - ga - gb) * s0 + ga * rr[t_ - 1] ** 2 + gb * hg[t_ - 1]
    hr[t_] = lam * hr[t_ - 1] + (1 - lam) * rr[t_ - 1] ** 2
oos = np.arange(n, N)
hh = np.array([rr[max(0, t_ - W):t_].var(ddof=1) for t_ in oos])
Q = lambda h: np.mean(np.log(h) + rr[oos] ** 2 / h)
out["QLIKE_HIST"], out["QLIKE_EWMA"], out["QLIKE_GARCH"] = Q(hh), Q(hr[oos]), Q(hg[oos])
out["MEJOR_MODELO"] = 1 + int(np.argmin([out["QLIKE_HIST"], out["QLIKE_EWMA"], out["QLIKE_GARCH"]]))

for k_, v_ in out.items(): print(f"{k_},{float(v_):.15g}")
