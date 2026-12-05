#!/usr/bin/env python3
"""Independent Python log-likelihood of the copula two-part model (cross-check of dem_twopart()).

Written from the model's formulas, not from the R code of AInferEcon. It evaluates the per-unit
log-likelihood ll_i of the copula two-part model,

    d = 0 :  ll = ln F_1(-z'gamma)
    d = 1 :  ll = ln f(y | x) + ln[1 - C_{1|2}(F_1(-z'gamma) | F(y | x); theta)]

for the 15 built-in copula families (independence, gaussian, frank, clayton, gumbel, joe and the 90/180/270
rotations of the last three, in DEM argument order: participation uniform first), the probit and logit
participation margins and the lognormal and gamma (log link) intensity margins. h-functions are evaluated
on "two-tailed uniforms" (log u, log(1 - u), normal score) so that ln(1 - h) stays accurate in the tails.

Usage:
    python dem_loglik.py data.csv cases.csv out.csv

data.csv  : columns row, x1, ln_P, z1, d, y  (y is NA for non-participants)
cases.csv : columns case, family, part_link, int_margin, theta, s, rows
            theta: copula parameter on the natural scale (NA for independence)
            s: sigma_u (lognormal) or the shape nu_gam (gamma)
            rows: "all" or row numbers separated by ";"
out.csv   : columns case, row, ll  (17 significant digits)

The coefficients are fixed at test values: beta = (13, -0.8, 0.5) on (1, ln_P, x1) and
gamma = (0.3, -0.6, 0.4, 0.8) on (1, ln_P, x1, z1). All values are test values (calibration); none is an estimate.
Requires numpy and scipy (scipy >= 1.10 for special.ndtri_exp and special.log_expit).
"""

import csv
import math
import sys

import numpy as np
from scipy import special

BETA = (13.0, -0.8, 0.5)
GAMMA = (0.3, -0.6, 0.4, 0.8)
LCLAMP = -700.0
ZCLAMP = 37.5
LOG2 = math.log(2.0)


# ---------------------------------------------------------------------------------------------------
# scalar helpers in log space
# ---------------------------------------------------------------------------------------------------
def log1mexp(a):
    """log(1 - exp(a)) for a <= 0."""
    if a == 0.0:
        return -math.inf
    if a > -LOG2:
        return math.log(-math.expm1(a))
    return math.log1p(-math.exp(a))


def softplus(x):
    """log(1 + exp(x))."""
    if x > 35.0:
        return x + math.log1p(math.exp(-x))
    return math.log1p(math.exp(x))


def log_softplus(x):
    """log(log(1 + exp(x)))."""
    if x < -35.0:
        e = math.exp(x)
        return x + math.log1p(-e / 2.0 + e * e / 3.0)
    return math.log(softplus(x))


def log_expm1(a):
    """log(exp(a) - 1) for a > 0."""
    if a > 35.0:
        return a + math.log1p(-math.exp(-a))
    if a < 1e-8:
        return math.log(a) + a / 2.0
    return math.log(math.expm1(a))


def logsumexp2(a, b):
    m = max(a, b)
    if m == -math.inf:
        return -math.inf
    return m + math.log1p(math.exp(-abs(a - b)))


def log_one_minus_from(A, logA):
    """Given A = -log h >= 0 and log A, return log(1 - h) = log(1 - exp(-A))."""
    if A == math.inf:
        return 0.0
    if logA < -25.0:
        # 1 - exp(-A) = A (1 - A/2 + A^2/6 - ...)
        Aa = math.exp(logA)
        return logA + math.log1p(-Aa / 2.0 + Aa * Aa / 6.0)
    return log1mexp(-math.exp(logA))


# ---------------------------------------------------------------------------------------------------
# gamma margin: log F and log(1 - F) of the regularised incomplete gamma function, accurate in both tails
# (the intensity uniform is pgamma(nu e^{y - x'beta}; nu, 1), taken in logs on both tails).
# log(P) is never formed from a P that rounds to 1, nor log(Q) from a Q that underflows.
# ---------------------------------------------------------------------------------------------------
TINY = 1e-290


def _log_gamma_p_series(a, x):
    """log P(a, x) from P = x^a e^{-x} / Gamma(a + 1) * sum_{n >= 0} x^n / ((a + 1) ... (a + n)).
    Used only where P underflows (x << a + 1), where the series converges in a few terms."""
    term, total = 1.0, 1.0
    for n in range(1, 100000):
        term *= x / (a + n)
        total += term
        if term < total * 1e-17:
            break
    return a * math.log(x) - x - math.lgamma(a + 1.0) + math.log(total)


def _log_gamma_q_cf(a, x):
    """log Q(a, x) from the continued fraction Q = e^{-x} x^a / Gamma(a) * 1/(x + 1 - a - 1(1 - a)/(x + 3 - a - ...)),
    evaluated by the modified Lentz method. Used only where Q underflows (x >> a + 1)."""
    tiny = 1e-300
    b = x + 1.0 - a
    c = 1.0 / tiny
    d = 1.0 / b
    h = d
    for i in range(1, 100000):
        an = -i * (i - a)
        b += 2.0
        d = an * d + b
        if abs(d) < tiny:
            d = tiny
        c = b + an / c
        if abs(c) < tiny:
            c = tiny
        d = 1.0 / d
        delta = d * c
        h *= delta
        if abs(delta - 1.0) < 1e-16:
            break
    return -x + a * math.log(x) - math.lgamma(a) + math.log(h)


def log_gamma_tails(a, x):
    """(log P(a, x), log Q(a, x)), Q = 1 - P: the larger tail by log1p of the smaller, the smaller directly,
    and an underflowing smaller tail by its series or continued fraction."""
    if x <= 0.0:
        return -math.inf, 0.0
    if x == math.inf:
        return 0.0, -math.inf
    P = float(special.gammainc(a, x))
    Q = float(special.gammaincc(a, x))
    if P <= Q:
        lP = math.log(P) if P >= TINY else _log_gamma_p_series(a, x)
        lQ = math.log1p(-P)
    else:
        lQ = math.log(Q) if Q >= TINY else _log_gamma_q_cf(a, x)
        lP = math.log1p(-Q)
    return lP, lQ


class TU:
    """Two-tailed uniform: lu = log u, ls = log(1 - u), z = normal score (or None)."""

    def __init__(self, lu, ls, z=None):
        if lu < LCLAMP:
            lu, ls = LCLAMP, log1mexp(LCLAMP)
        if ls < LCLAMP:
            ls, lu = LCLAMP, log1mexp(LCLAMP)
        self.lu, self.ls, self.z = lu, ls, z

    def flip(self):
        return TU(self.ls, self.lu, None if self.z is None else -self.z)

    def score(self):
        if self.z is not None:
            return self.z
        if self.lu < self.ls:
            return float(special.ndtri_exp(self.lu))
        return -float(special.ndtri_exp(self.ls))


def tu_from_score(z):
    z = min(max(z, -ZCLAMP), ZCLAMP)
    return TU(float(special.log_ndtr(z)), float(special.log_ndtr(-z)), z)


# ---------------------------------------------------------------------------------------------------
# base copulas: return (log h, log(1 - h)) with h = dC(u1, u2)/du2
# ---------------------------------------------------------------------------------------------------
def k_independence(a1, a2, th):
    return a1.lu, a1.ls


def k_gaussian(a1, a2, rho):
    m = (a1.score() - rho * a2.score()) / math.sqrt((1.0 - rho) * (1.0 + rho))
    return float(special.log_ndtr(m)), float(special.log_ndtr(-m))


def k_clayton(a1, a2, th):
    # h = (1 + u2^th (u1^-th - 1))^(-(1 + 1/th))
    if th < 1e-10:
        # first-order expansion in theta: h = u1 (1 + th log(u1) (1 + log(u2)))
        lh = a1.lu + math.log1p(th * a1.lu * (1.0 + a2.lu))
        if lh < math.log(0.5):
            return lh, log1mexp(lh)
        u1 = math.exp(a1.lu)
        r = 1.0 if a1.ls < -30.0 else -a1.lu / math.exp(a1.ls)
        return lh, a1.ls + math.log1p(th * u1 * r * (1.0 + a2.lu))
    t = th * a2.lu + log_expm1(-th * a1.lu)
    A = (1.0 + 1.0 / th) * softplus(t)
    logA = math.log1p(1.0 / th) + log_softplus(t)
    return -A, log_one_minus_from(A, logA)


def k_gumbel(a1, a2, th):
    # C = exp(-(x^th + y^th)^(1/th)), x = -log u1, y = -log u2
    th = max(th, 1.0)
    x, y = -a1.lu, -a2.lu
    lr = th * (math.log(x) - math.log(y))
    L = softplus(lr)
    lL = log_softplus(lr)
    am = (th - 1.0) / th
    A = y * math.expm1(L / th) + am * L
    v = math.exp(lL) / th
    term1 = math.log(y) + log_expm1(v) if v > 0 else -math.inf
    if v < 1e-8:
        term1 = math.log(y) + lL - math.log(th) + v / 2.0
    term2 = math.log(am) + lL if am > 0 else -math.inf
    logA = logsumexp2(term1, term2)
    return -A, log_one_minus_from(A, logA)


def k_frank_pos(a1, a2, th):
    u1, u2 = math.exp(a1.lu), math.exp(a2.lu)
    lp = log1mexp(-th * u1)                                  # log(1 - e^{-th u1})
    lt1 = -th * u1 + log1mexp(-th * math.exp(a1.ls))         # log(e^{-th u1} - e^{-th})
    D = lt1 - (lp - th * u2)
    return -softplus(D), -softplus(-D)


def k_frank(a1, a2, th):
    if abs(th) < 1e-8:
        u1, u2 = math.exp(a1.lu), math.exp(a2.lu)
        c = (th / 2.0) * ((1.0 - u2) - u2)
        return a1.lu + math.log1p(c * math.exp(a1.ls)), a1.ls + math.log1p(-c * u1)
    if th > 0:
        return k_frank_pos(a1, a2, th)
    lh, lhc = k_frank_pos(a1.flip(), a2, -th)                # C_{-t}(u1, u2) = u2 - C_t(1 - u1, u2)
    return lhc, lh


def k_joe(a1, a2, th):
    # C = 1 - (a + b - a b)^(1/th), a = (1 - u1)^th, b = (1 - u2)^th
    th = max(th, 1.0)
    b1, b2 = th * a1.ls, th * a2.ls
    al = (th - 1.0) / th
    lk = log_expm1(-b2)
    s = softplus(b1 + lk)
    A = -log1mexp(b1) + al * s
    t1 = b1 if b1 < -30.0 else math.log(-log1mexp(b1))
    t2 = math.log(al) + log_softplus(b1 + lk) if al > 0 else -math.inf
    logA = logsumexp2(t1, t2)
    return -A, log_one_minus_from(A, logA)


BASE = {"independence": k_independence, "gaussian": k_gaussian, "frank": k_frank,
        "clayton": k_clayton, "gumbel": k_gumbel, "joe": k_joe}


def hfun(a1, a2, family, theta):
    """(log h, log(1 - h)) of a registered DEM family, rotations in DEM order (spec 3.4)."""
    base, rot = family, 0
    for b in ("clayton", "gumbel", "joe"):
        if family.startswith(b) and family != b:
            base, rot = b, int(family[len(b):])
    f = BASE[base]
    if rot == 0:
        return f(a1, a2, theta)
    if rot == 90:
        lh, lhc = f(a1.flip(), a2, theta)
        return lhc, lh
    if rot == 180:
        lh, lhc = f(a1.flip(), a2.flip(), theta)
        return lhc, lh
    if rot == 270:
        return f(a1, a2.flip(), theta)
    raise ValueError("unknown rotation")


# ---------------------------------------------------------------------------------------------------
# margins and the per-unit log-likelihood (spec 2.2, 2.4)
# ---------------------------------------------------------------------------------------------------
def ll_unit(x1, lnP, z1, d, y, family, link, margin, theta, s):
    zg = GAMMA[0] + GAMMA[1] * lnP + GAMMA[2] * x1 + GAMMA[3] * z1
    if link == "probit":
        l0 = float(special.log_ndtr(-zg))                   # never clamped (spec 2.4)
        a1 = tu_from_score(-zg)                              # h-function argument, clamped (spec 3.3)
    else:
        l0 = float(special.log_expit(-zg))
        a1 = TU(l0, float(special.log_expit(zg)))
    if d == 0:
        return l0
    xb = BETA[0] + BETA[1] * lnP + BETA[2] * x1
    if margin == "lognormal":
        e2 = (y - xb) / s
        lf = -math.log(s) - 0.5 * math.log(2.0 * math.pi) - 0.5 * e2 * e2
        a2 = tu_from_score(e2)
    else:
        nu = s
        q = nu * math.exp(y - xb)
        lf = nu * math.log(nu) - math.lgamma(nu) + nu * (y - xb) - q
        a2 = TU(*log_gamma_tails(nu, q))                    # both tails in logs, clamped as in spec 3.3
    lh, lhc = hfun(a1, a2, family, theta)
    return lf + lhc


def read_csv(path):
    with open(path, newline="") as fh:
        return list(csv.DictReader(fh))


def num(v):
    return math.nan if v in ("NA", "", "NaN") else float(v)


def main(argv):
    if len(argv) != 4:
        sys.stderr.write("usage: python dem_loglik.py data.csv cases.csv out.csv\n")
        return 2
    data = read_csv(argv[1])
    cases = read_csv(argv[2])
    rows = {int(r["row"]): r for r in data}
    out = []
    for c in cases:
        fam, link, margin = c["family"], c["part_link"], c["int_margin"]
        theta, s = num(c["theta"]), num(c["s"])
        sel = sorted(rows) if c["rows"] == "all" else [int(v) for v in c["rows"].split(";")]
        for i in sel:
            r = rows[i]
            d = int(float(r["d"]))
            ll = ll_unit(num(r["x1"]), num(r["ln_P"]), num(r["z1"]), d, num(r["y"]), fam, link, margin, theta, s)
            out.append((c["case"], i, ll))
    with open(argv[3], "w", newline="") as fh:
        w = csv.writer(fh)
        w.writerow(["case", "row", "ll"])
        for case, i, ll in out:
            w.writerow([case, i, repr(float(np.float64(ll)))])
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
