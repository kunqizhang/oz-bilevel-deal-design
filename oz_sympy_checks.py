"""
Symbolic checks of the key algebra in
"Can Opportunity Zones help pay for transit?" (Online Appendix B).

Each check states the claim, computes both sides with SymPy, and asserts that
their difference simplifies to zero (or that the stated equivalence holds).
Run:  python3 oz_sympy_checks.py
"""
import sympy as sp

results = []


def check(label, expr, note=""):
    """Assert that expr simplifies to zero and record the result."""
    ok = sp.simplify(expr) == 0
    results.append((label, ok, note))
    print(f"[{'PASS' if ok else 'FAIL'}] {label}" + (f"  -- {note}" if note else ""))
    assert ok, label


# ---------------------------------------------------------------------------
# Common symbols
# ---------------------------------------------------------------------------
r, rd, tau_o, tau_g, tau_r = sp.symbols("r r_d tau_o tau_g tau_r", positive=True)
T, TL, d = sp.symbols("T T_L d", positive=True)
beta, lam, C, E = sp.symbols("beta lambda C E", positive=True)
delta = 1 / (1 + r)

print("=" * 78)
print("1. Discounting identity used in (B.32) and (B.16)")
print("=" * 78)
Tn = 10  # holding period used in the paper
annuity = sum(delta**t for t in range(1, Tn + 1))
check("sum_{t=1}^{T} delta^t = (1 - delta^T)/r   (T = 10)",
      annuity - (1 - delta**Tn) / r)

print("\n" + "=" * 78)
print("2. Payment costs and Proposition 2(i): equations (B.16) and (B.14)")
print("=" * 78)
A = sp.Symbol("A", positive=True)          # stands for sum_{t=1}^T delta^t
dT = sp.Symbol("deltaT", positive=True)    # stands for delta^T
aOZ = 1 - tau_o * A / TL
ac = aOZ - tau_g * (1 - T / TL) * dT
check("a_P^OZ - a_P^c = tau_g (1 - T/T_L) delta^T", (aOZ - ac) - tau_g * (1 - T / TL) * dT)
check("a_P^c = a_P^OZ when T_L = T", (aOZ - ac).subs(TL, T))

PiOZ, Pic = sp.symbols("Pi_OZ Pi_c", positive=True)
lhs = PiOZ / aOZ - Pic / ac                                   # P^OZ - P^c
rhs = (PiOZ - Pic) / aOZ - Pic * (aOZ - ac) / (aOZ * ac)      # decomposition (B.14)
check("P^OZ - P^c decomposition (B.14)", lhs - rhs)

print("\n" + "=" * 78)
print("3. Proposition 2(ii): posted payment with one privately informed investor")
print("=" * 78)
P, V0, Bbar = sp.symbols("P V_0 Bbar", positive=True)
psi = (V0 + Bbar - P) / Bbar                 # (B.17) acceptance probability
R = P * psi                                  # (B.18) expected revenue
Pstar = sp.solve(sp.diff(R, P), P)[0]
check("First-order condition gives P* = (V0 + Bbar)/2", Pstar - (V0 + Bbar) / 2)
check("Second derivative R''(P) = -2/Bbar < 0", sp.diff(R, P, 2) + 2 / Bbar)
check("psi(P*) = (V0 + Bbar)/(2 Bbar)", psi.subs(P, Pstar) - (V0 + Bbar) / (2 * Bbar))
Rstar = R.subs(P, Pstar)
check("R* = (V0 + Bbar)^2 / (4 Bbar)   (B.15)", Rstar - (V0 + Bbar)**2 / (4 * Bbar))
check("(R* - V0)/Bbar = ((Bbar - V0)/(2 Bbar))^2   (B.19)",
      (Rstar - V0) / Bbar - ((Bbar - V0) / (2 * Bbar))**2)
# P* lies in [V0, V0 + Bbar] iff Bbar >= V0
print("    P* - V0 =", sp.factor(Pstar - V0), " (nonnegative iff Bbar >= V0)")
# Narrower spread of tax positions (Section 5.2): z uniform on [a, 1]
a = sp.symbols("a", nonnegative=True)
psi_a = (V0 + Bbar - P) / ((1 - a) * Bbar)   # acceptance probability for P in [V0 + a Bbar, V0 + Bbar]
check("With z on [a, 1], the interior optimum is still (V0 + Bbar)/2",
      sp.solve(sp.diff(P * psi_a, P), P)[0] - (V0 + Bbar) / 2)
check("The interior optimum lies below V0 + a Bbar iff a > (Bbar - V0)/(2 Bbar)",
      ((V0 + a * Bbar) - (V0 + Bbar) / 2) - Bbar * (a - (Bbar - V0) / (2 * Bbar)))
check("Then the payment V0 + a Bbar is always accepted and captures the share a",
      ((V0 + a * Bbar) - V0) / Bbar - a)

print("\n" + "=" * 78)
print("4. Proposition 2(iii): expected second-highest of n uniform draws (B.20)")
print("=" * 78)
u = sp.Symbol("u", positive=True)
n = sp.Symbol("n", integer=True, positive=True)
integral = sp.integrate(n * (n - 1) * u**(n - 1) * (1 - u), (u, 0, 1), conds="none")
check("E[z_(n-1:n)] = (n-1)/(n+1) for general n", integral - (n - 1) / (n + 1))
for k in (2, 5, 10):
    val = sp.integrate(k * (k - 1) * u**(k - 2) * (1 - u) * u, (u, 0, 1))
    check(f"E[z_(n-1:n)] at n = {k} equals {sp.Rational(k-1, k+1)}", val - sp.Rational(k - 1, k + 1))
# density integrates to one
k = sp.Symbol("k", integer=True, nonnegative=True)   # n = k + 2 >= 2
dens = sp.integrate((k + 2) * (k + 1) * u**k * (1 - u), (u, 0, 1), conds="none")
check("Density n(n-1)u^(n-2)(1-u) integrates to 1 (n = k + 2 >= 2)", dens - 1)

print("\n" + "=" * 78)
print("5. Proposition 3: compliance limit (B.21) and which limit binds")
print("=" * 78)
KZ, KN, S, q, kappa, eta, K = sp.symbols("K_Z K_N S q kappa eta K", positive=True)
# Property test (B.22): K_Z + S - q k >= 0.7 (K_Z + K_N + S - q k + k)
prop_slack = (KZ + S - q * kappa) - sp.Rational(7, 10) * (KZ + KN + S - q * kappa + kappa)
kbarC = (sp.Rational(3, 10) * (KZ + S) - sp.Rational(7, 10) * KN) / (sp.Rational(7, 10) + sp.Rational(3, 10) * q)
check("Property test slack = (0.7 + 0.3q)(kbar_C - kappa)",
      prop_slack - (sp.Rational(7, 10) + sp.Rational(3, 10) * q) * (kbarC - kappa))
# q = 1: financial limit (kappa <= S) binds first iff S <= kbar_C  <=>  S <= 3K_Z/7 - K_N
diff_q1 = sp.simplify(kbarC.subs(q, 1) - S)
check("For q = 1, kbar_C - S = 0.7 (3K_Z/7 - K_N - S)",
      diff_q1 - sp.Rational(7, 10) * (sp.Rational(3, 7) * KZ - KN - S))
# Funding F(kappa) when the payment does not suffice (B.23)
F = kappa / (1 - eta) + S - q * kappa
check("dF/dkappa = 1/(1-eta) - q   (B.23)", sp.diff(F, kappa) - (1 / (1 - eta) - q))
print("    1/(1-eta) - q > 0 whenever eta > 0 and q <= 1, since 1/(1-eta) > 1.")

print("\n" + "=" * 78)
print("6. Proposition 4: dilution frontier (B.24)")
print("=" * 78)
L, zeta, ups, YZ = sp.symbols("L zeta upsilon Y_Z", positive=True)
# Property test with the segment (B.26): K_Z + L + zeta K >= 0.7 (K_Z + L + K)
slackP = (KZ + L + zeta * K) - sp.Rational(7, 10) * (KZ + L + K)
check("Property slack = 0.3(K_Z+L) - (0.7-zeta)K   (B.26)",
      slackP - (sp.Rational(3, 10) * (KZ + L) - (sp.Rational(7, 10) - zeta) * K))
KstarP = sp.solve(sp.Eq(slackP, 0), K)[0]
check("Property frontier K = 3(K_Z+L)/(7-10 zeta)", KstarP - 3 * (KZ + L) / (7 - 10 * zeta))
# Income test: Y_Z + zeta ups K >= 0.5 (Y_Z + ups K)
slackI = (YZ + zeta * ups * K) - sp.Rational(1, 2) * (YZ + ups * K)
KstarI = sp.solve(sp.Eq(slackI, 0), K)[0]
check("Income frontier K = Y_Z/((1-2 zeta) upsilon)", KstarI - YZ / ((1 - 2 * zeta) * ups))

print("\n" + "=" * 78)
print("7. Proposition 6: revenue shares, equations (B.28)-(B.31) and (B.27)")
print("=" * 78)
s, VT, AT, DT, G, NOIpv = sp.symbols("s V_T A_T D_T G NOIpv", positive=True)
Gs = (1 - s) * VT - AT
phi_above = tau_g * Gs + (tau_r - tau_g) * DT                 # phi for G > D_T
check("dB/ds = -tau_g delta^T V_T   (B.28)", sp.diff(dT * phi_above, s) + tau_g * dT * VT)
Xc = (1 - s) * VT - tau_r * DT - tau_g * (Gs - DT)            # (B.29)
check("dX^c/ds = -(1 - tau_g) V_T   (B.29)", sp.diff(Xc, s) + (1 - tau_g) * VT)
XOZ = (1 - s) * VT
check("dX^OZ/ds = -V_T", sp.diff(XOZ, s) + VT)
# Pi^c and Pi^OZ derivatives (B.30); NOIpv = sum delta^t NOI_t
dPic = -(1 - tau_o) * NOIpv - (1 - tau_g) * dT * VT
dPiOZ = dPic - tau_g * dT * VT
check("dPi^OZ/ds - dPi^c/ds = -tau_g delta^T V_T", dPiOZ - dPic + tau_g * dT * VT)
# (B.31) = (B.27): dW^OZ/ds - dW^c/ds with |dPi^c/ds| = -dPic
diffW = dPiOZ / aOZ - dPic / ac
form14 = -tau_g * dT * VT / aOZ + (1 / ac - 1 / aOZ) * (-dPic)
check("dW^OZ/ds - dW^c/ds equals the form in (B.27)", diffW - form14)
# Sign condition: (B.27) * a^OZ a^c / (tau_g delta^T) = -a^c V_T + (1 - T/T_L)|dPi^c/ds|
scaled = sp.simplify(form14 * aOZ * ac / (tau_g * dT))
check("Scaled (B.27) = -a_P^c V_T + (1 - T/T_L)|dPi^c/ds|",
      scaled - (-ac * VT + (1 - T / TL) * (-dPic)))
check("With T_L = T the scaled expression is -a_P^c V_T < 0",
      scaled.subs(TL, T) + ac.subs(TL, T) * VT)

print("\n" + "=" * 78)
print("8. Leverage, equation (B.32) (Section 4.6, Online Appendix B.9)")
print("=" * 78)
lhs15 = C * (1 - rd * (1 - tau_o) * (1 - dT) / r - dT)
rhs15 = C * (1 - dT) * (1 - rd * (1 - tau_o) / r)
check("C[1 - r_d(1-tau_o)(1-delta^T)/r - delta^T] = C(1-delta^T)[1 - r_d(1-tau_o)/r]",
      lhs15 - rhs15)
BD_lam = tau_g * (1 - lam) * C * (1 - (1 - beta) * dT)
check("dB_D/dlambda = -tau_g C [1 - (1-beta) delta^d]",
      sp.diff(BD_lam, lam) + tau_g * C * (1 - (1 - beta) * dT))
print("    (delta^d is written as deltaT here; the identity is the same.)")

print("\n" + "=" * 78)
print("9. Proposition 1: break-even yield decomposition (B.11)")
print("=" * 78)
y, yc, ay, BD, BX = sp.symbols("y y_c alpha_y B_D B_X", positive=True)
yOZ = sp.solve(sp.Eq(ay * (y - yc) + BD + BX, 0), y)[0]       # (B.13), with B_X at y^OZ
check("Delta y = y_c - y^OZ = B_D/alpha_y + B_X/alpha_y   (B.11)", (yc - yOZ) - (BD / ay + BX / ay))

print("\n" + "=" * 78)
print("10. Proposition 7: rural rules, equations (B.34)-(B.36)")
print("=" * 78)
dd = sp.Symbol("delta_d", positive=True)
BD_beta = tau_g * E * (1 - (1 - beta) * dd)
check("dB_D/dbeta = tau_g E delta^d   (B.34)", sp.diff(BD_beta, beta) - tau_g * E * dd)
bR, bU = sp.symbols("beta_R beta_U", positive=True)
check("B_D(beta_R) - B_D(beta_U) = tau_g E delta^d (beta_R - beta_U)",
      BD_beta.subs(beta, bR) - BD_beta.subs(beta, bU) - tau_g * E * dd * (bR - bU))

print("\n" + "=" * 78)
print("11. Lemma 2: quadratic bound (B.9)-(B.10)")
print("=" * 78)
M, Bc, dist = sp.symbols("M B_c dist", positive=True)
bound = Bc - M / 2 * dist**2
crit = sp.solve(sp.Eq(bound, 0), dist)
check("Bound B - (M/2)||dm||^2 = 0 at ||dm|| = sqrt(2B/M)", crit[0] - sp.sqrt(2 * Bc / M))

print("\n" + "=" * 78)
print("12. Numerical values of the payment costs (calibration: r=9%, tau_o=30%,")
print("    tau_g=23.8%, T=10, T_L=99)")
print("=" * 78)
vals = {r: sp.Rational(9, 100), tau_o: sp.Rational(3, 10), tau_g: sp.Rational(238, 1000), T: 10, TL: 99}
A_num = sum((1 / (1 + vals[r]))**t for t in range(1, 11))
aOZ_num = (1 - tau_o * A / TL).subs({A: A_num, **vals})
ac_num = (aOZ - tau_g * (1 - T / TL) * dT).subs({A: A_num, dT: (1 / (1 + vals[r]))**10, **vals})
a10_num = (1 - tau_o * A / 10).subs({A: A_num, **vals})
print(f"    a_P^OZ (T_L = 99) = {float(aOZ_num):.4f}   (paper: about 0.98)")
print(f"    a_P^c  (T_L = 99) = {float(ac_num):.4f}   (paper: about 0.89)")
print(f"    a_P    (T_L = 10) = {float(a10_num):.4f}   (paper: 0.81)")

print("\n" + "=" * 78)
n_pass = sum(ok for _, ok, _ in results)
print(f"Summary: {n_pass} of {len(results)} symbolic checks passed.")
print("=" * 78)
