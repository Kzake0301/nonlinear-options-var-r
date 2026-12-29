from pathlib import Path

import numpy as np
from scipy.stats import norm

S0 = np.array([50.0, 20.0])
K = np.array([51.0, 19.0])
VOL = np.array([0.28, 0.25])
MAT = np.array([0.75, 1.0])
RATE, CORR, H = 0.06, 0.4, 10 / 252
PATHS, SEED = 1_000_000, 7005

OUT = Path("C:/Derivatives")
OUT.mkdir(parents=True, exist_ok=True)
log = []


def say(*rows):
    for row in rows:
        print(row)
        log.append(row)


def d_one(S, i, t):
    return (np.log(S / K[i]) + (RATE + VOL[i] ** 2 / 2) * t) / (VOL[i] * np.sqrt(t))


def price(S, i, t):
    d1 = d_one(S, i, t)
    d2 = d1 - VOL[i] * np.sqrt(t)
    sign = 1 if i == 0 else -1
    return sign * (S * norm.cdf(sign * d1) - K[i] * np.exp(-RATE * t) * norm.cdf(sign * d2))


def book(S1, S2, t1, t2):
    return -(price(S1, 0, t1) + price(S2, 1, t2))


def var_es(change):
    cut = np.quantile(change, 0.01)
    return -cut, -change[change <= cut].mean()


say(
    "Derivatives SPEFI7005, PS3, Problem 20.20",
    "",
    "SIMULATION AND HORIZON CONVENTIONS",
    "Short one call (stock 1) and one put (stock 2), one share each.",
    "252 trading days; the 10-day horizon is simulated directly in one step.",
    "10-day log returns: bivariate normal, mean 0, s.d. vol*sqrt(10/252), correlation 0.4.",
    "Full revaluation uses the remaining maturity T - 10/252 (time decay included).",
    f"{PATHS:,} scenarios, seed {SEED}. VaR = minus the 1st percentile of the value change.",
)

d1 = np.array([d_one(S0[i], i, MAT[i]) for i in range(2)])
delta = np.array([norm.cdf(d1[0]), norm.cdf(d1[1]) - 1])
gamma = norm.pdf(d1) / (S0 * VOL * np.sqrt(MAT))
value0 = book(S0[0], S0[1], MAT[0], MAT[1])
say("", "CURRENT POSITION")
for i, name in enumerate(["short call", "short put "]):
    say(f"{name}: value {-price(S0[i], i, MAT[i]):8.4f}  delta {-delta[i]:+.4f}  gamma {-gamma[i]:+.4f}")
say(f"total value: {value0:.4f}")

sd = VOL * np.sqrt(H)
cov = np.outer(sd, sd) * np.array([[1, CORR], [CORR, 1]])

exposure = -delta * S0
sd_book = np.sqrt(exposure @ cov @ exposure)
var_a = norm.ppf(0.99) * sd_book
es_a = sd_book * norm.pdf(norm.ppf(0.99)) / 0.01
say(
    "",
    "(a) DELTA ONLY",
    f"change = {exposure[0]:.4f} x1 + {exposure[1]:.4f} x2, where x is the stock return",
    f"s.d. = sqrt(a' C a) = {sd_book:.4f}",
    f"VaR = 2.3263 x s.d. = ${var_a:.4f}",
)

chol = np.linalg.cholesky(cov)
x = np.random.default_rng(SEED).standard_normal((PATHS, 2)) @ chol.T
S1 = S0 * np.exp(x)
dS = S1 - S0
say("", f"sample correlation of simulated returns: {np.corrcoef(x.T)[0, 1]:.4f}")

partial = -(dS @ delta + 0.5 * (dS ** 2) @ gamma)
var_b, es_b = var_es(partial)
say(
    "",
    "(b) PARTIAL SIMULATION",
    "change = -sum(delta*dS + 0.5*gamma*dS^2) for each scenario",
    f"VaR = ${var_b:.4f}",
)

full = book(S1[:, 0], S1[:, 1], MAT[0] - H, MAT[1] - H) - value0
var_c, es_c = var_es(full)
frozen = book(S1[:, 0], S1[:, 1], MAT[0], MAT[1]) - value0
say(
    "",
    "(c) FULL SIMULATION",
    "change = new Black-Scholes value of the book - current value",
    f"VaR = ${var_c:.4f}",
    "",
    "SUMMARY          VaR       ES",
    f"delta only     {var_a:7.4f}  {es_a:7.4f}",
    f"partial        {var_b:7.4f}  {es_b:7.4f}",
    f"full           {var_c:7.4f}  {es_c:7.4f}",
    "",
    f"Full simulation without time decay: ${var_es(frozen)[0]:.4f}",
    "Written options have negative gamma, so large moves cost more than delta predicts.",
    "Full revaluation is below partial mainly because time passing helps the writer.",
)

(OUT / "PS3_Q20_20_results.txt").write_text("\n".join(log) + "\n", encoding="utf-8")
