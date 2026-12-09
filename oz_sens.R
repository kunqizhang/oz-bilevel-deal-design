suppressPackageStartupMessages({ library(ggplot2); library(data.table) })
source("oz_model.R")
U <- urban_assets; xA <- c(1,1,1,1,0,0); th <- theme_minimal(base_size = 11)
base <- function(p = par0, A = U) { L <- leader_eval(A, xA, p = p); Lc <- leader_eval(A, xA, p = p, oz_on = FALSE)
  c(cap = L$P0 - Lc$P0, W = L$W, Bpct = 100 * L$B / L$E) }
b0 <- base()
sens_spec <- list(
  list("Investor after-tax hurdle 8% / 10%", "r_a", c(0.08, 0.10)),
  list("Senior debt rate 5.5% / 7.5%", "r_d", c(0.055, 0.075)),
  list("Loan-to-cost 45% / 65%", "ltc", c(0.45, 0.65)),
  list("Operating tax rate 20% / 37%", "tau_o", c(0.20, 0.37)),
  list("Basis step-up 0% / 30%", "beta", c(0.0, 0.30)),
  list("Cost elasticity of scale 1.6 / 1.15", "psi", c(1.6, 1.15)))
rows <- rbindlist(lapply(sens_spec, function(sp) {
  v <- sapply(sp[[3]], function(val) { p <- par0; p[[sp[[2]]]] <- val; base(p)["cap"] })
  data.table(param = sp[[1]], low = v[1], high = v[2]) }))
asset_spec <- list(
  list("NOI growth -1pt / +1pt", function(A, d) { A$g <- A$g + d; A }, c(-0.01, 0.01)),
  list("Exit cap +50bp / -50bp", function(A, d) { A$cap <- A$cap + d; A }, c(0.005, -0.005)),
  list("Transit premium halved / +50%", function(A, d) { A$prem <- A$prem * d; A }, c(0.5, 1.5)))
rows2 <- rbindlist(lapply(asset_spec, function(sp) {
  v <- sapply(sp[[3]], function(val) base(A = sp[[2]](U, val))["cap"])
  data.table(param = sp[[1]], low = v[1], high = v[2]) }))
tor <- rbind(rows, rows2); tor[, base := b0["cap"]]; tor[, range := abs(high - low)]; setorder(tor, range)
tor[, param := factor(param, levels = param)]
print(b0); print(tor)
fwrite(tor, "out/tornado.csv")
p <- ggplot(tor) + geom_segment(aes(x = low, xend = high, y = param, yend = param), linewidth = 6, colour = "#2b6cb0") +
  geom_vline(xintercept = b0["cap"], linetype = 2) + th +
  labs(x = "OZ benefit capitalized into sponsor payment ($M, PV)", y = NULL,
       title = sprintf("Sensitivity of OZ capture (base $%.1fM), urban station district", b0["cap"]))
ggsave("out/fig_tornado.png", p, width = 8, height = 4, dpi = 160)
# exact dilution frontier K* for AP corridor bundling
corr_W <- function(K, z, p = par0) corridor_bundle(K, z, p)   # shared builder in oz_model.R
kstar <- function(z, p = par0) { lo <- 0; hi <- 400
  for (i in 1:25) { mid <- (lo + hi) / 2; if (corr_W(mid, z, p)$compliant) lo <- mid else hi <- mid }; lo }
pn <- par0; pn$lease_counts <- FALSE
ks <- data.table(inzone_share = c(0, 0.3, 0, 0.3), lease_counts = c(TRUE, TRUE, FALSE, FALSE))
ks[, Kstar := mapply(function(z, lc) kstar(z, if (lc) par0 else pn), inzone_share, lease_counts)]
nodeL <- leader_eval(U, c(1,1,0,0,0,0)); ks[, node_basis := nodeL$dev]; ks[, node_P0 := nodeL$P0]
ks[, gain_at_Kstar := mapply(function(K, z, lc) corr_W(K, z, if (lc) par0 else pn)$W - leader_eval(U, c(1,1,0,0,0,0), p = if (lc) par0 else pn)$W, Kstar, inzone_share, lease_counts)]
print(ks); fwrite(ks, "out/frontier_kstar.csv")
Lz <- leader_eval(U, xA); cat("Urban B/E:", Lz$B / Lz$E, " E:", Lz$E, " C:", Lz$C, "\n")

# ---- Investor type: who supplies the OZ equity ----
# Base: top-bracket individual (20% + 3.8% NIIT on gains; 25% + 3.8% on recapture; 30% effective on operating income).
# Corporate investor: flat 21% on gains, recapture and operating income, no NIIT.
# Individual in a state that follows the federal OZ rules, with a stylized 10% state income tax added to each rate.
# Mixed pool of individual and corporate equity (Section 5.4).
inv_spec <- list(
  list("Top-bracket individual (base)", list()),
  list("Corporate investor (21%)",      list(tau_g = 0.21,  tau_rec = 0.21,  tau_o = 0.21)),
  list("Individual + 10% state tax",    list(tau_g = 0.338, tau_rec = 0.388, tau_o = 0.40)),
  # Mixed pool: half the equity from base individuals and half from corporations. With tax items allocated
  # pro rata to equity, the pool behaves like one investor taxed at the equity-weighted average rates.
  list("Mixed pool (half individual, half corporate)", list(tau_g = (0.238 + 0.21) / 2, tau_rec = (0.288 + 0.21) / 2, tau_o = (0.30 + 0.21) / 2)))
inv <- rbindlist(lapply(inv_spec, function(sp) {
  p <- par0; for (nm in names(sp[[2]])) p[[nm]] <- sp[[2]][[nm]]
  L <- leader_eval(U, xA, p = p); Lc <- leader_eval(U, xA, p = p, oz_on = FALSE)
  data.table(investor = sp[[1]], tau_g = p$tau_g, tau_rec = p$tau_rec, tau_o = p$tau_o,
             P0_conv = Lc$P0, P0_oz = L$P0, capture = L$P0 - Lc$P0, B = L$B, B_pct_equity = 100 * L$B / L$E,
             B_defer = L$B_defer, B_excl = L$B_excl) }))
print(inv); fwrite(inv, "out/investor_type.csv")

# ---- Ground-lease term: deduct the prepaid ground rent over the lease term ----
# Base case deducts P0 over a 99-year lease; 10 years reproduces deduction over the hold. With a
# lease longer than the hold, the undeducted balance stays in basis, lowering the taxable gain at
# sale (worthless under OZ treatment, where the gain is excluded).
lt <- rbindlist(lapply(c(10, 30, 50, 99), function(term) {
  p <- par0; p$lease_term <- term
  L <- leader_eval(U, xA, p = p); Lc <- leader_eval(U, xA, p = p, oz_on = FALSE)
  data.table(lease_term = term, P0_oz = L$P0, P0_conv = Lc$P0, capture = L$P0 - Lc$P0,
             oz_share = (L$P0 - Lc$P0) / L$P0, B = L$B, B_excl = L$B_excl, B_defer = L$B_defer,
             a_P = 1 - p$tau_o * sum((1 + p$r_a)^(-(1:p$T))) / max(term, p$T)) }))
print(lt); fwrite(lt, "out/lease_term.csv")

# ---- External benefit omega: sponsor value, best revenue share (agency rate 4.5%) and best bundle ----
B <- as.matrix(expand.grid(rep(list(0:1), 6))); B <- B[rowSums(B) > 0, ]
out <- rbindlist(lapply(c(0, 0.05, 0.10), function(om) {
  p <- par0; p$omega <- om
  ss <- seq(0, 0.2, by = 0.005)
  w <- sapply(ss, function(s) { L <- leader_eval(U, xA, s = s, p = p); if (L$feasible) L$W else NA })
  wc <- sapply(ss, function(s) { L <- leader_eval(U, xA, s = s, p = p, oz_on = FALSE); if (L$feasible) L$W else NA })
  bw <- sapply(seq_len(nrow(B)), function(r) leader_eval(U, B[r, ], p = p)$W)
  L0 <- leader_eval(U, xA, p = p)
  data.table(omega = om, W0 = L0$W, P0 = L0$P0, s_best = ss[which.max(w)], gain_best = max(w, na.rm=TRUE) - w[1],
             s_best_conv = ss[which.max(wc)], best_bundle = paste(U$id[B[which.max(bw), ] == 1], collapse = "+"), W_bestbundle = max(bw))
})); print(out); fwrite(out, "out/omega_sens.csv")

# ---- Investor required return from 8% to 13% after investor tax ----
hr <- rbindlist(lapply(c(0.08, 0.09, 0.10, 0.11, 0.12, 0.13), function(r) { p <- par0; p$r_a <- r
  L <- leader_eval(U, xA, p = p); Lc <- leader_eval(U, xA, p = p, oz_on = FALSE)
  data.table(r_a = r, P_oz = L$P0, P_conv = Lc$P0, capture = L$P0 - Lc$P0, B_over_E = L$B / L$E) }))
print(hr); fwrite(hr, "out/hurdle_range.csv")

# ---- Deferral base: is the ground-lease payment P0 funded through the QOF? ----
# Base: P0 is paid outside the QOF, so the deferral applies to equity E only. Alternative: the investor rolls
# gains into the QOF to fund P0 as well, so the deferral applies to E + P0 (par0$defer_P0 = TRUE).
dfb <- rbindlist(lapply(c(FALSE, TRUE), function(flag) { p <- par0; p$defer_P0 <- flag
  L <- leader_eval(U, xA, p = p); Lc <- leader_eval(U, xA, p = p, oz_on = FALSE)
  data.table(deferral_on_P0 = flag, P0_oz = L$P0, P0_conv = Lc$P0, capture = L$P0 - Lc$P0,
             B = L$B, B_defer = L$B_defer, B_excl = L$B_excl, dev = L$dev) }))
print(dfb); fwrite(dfb, "out/deferral_base.csv")

# ---- Reserve payments with competing investors (Section 5.2, Online Appendix B.4) ----
# Types z ~ U[0,1], value V0 + z*Bbar. A second-price auction with reserve type r (payment V0 + r*Bbar) sells
# only if the highest type is at least r; the winner pays V0 + Bbar*max(z_(n-1:n), r). The optimal (Myerson)
# reserve sets the virtual value V0 + Bbar*(2r - 1) to zero: r* = (Bbar - V0)/(2 Bbar), the same cut-off as the
# single-investor posted payment. A failed sale returns nothing, so V0 is lost with probability r^n.
inc0 <- fread("out/incidence_full.csv"); V0 <- inc0$P0_conv; Bb <- inc0$P0_oz - inc0$P0_conv
rstar <- (Bb - V0) / (2 * Bb)
auc <- rbindlist(lapply(c(2, 5, 10), function(n) rbindlist(lapply(c(0, rstar), function(r) {
  ez <- r * n * (1 - r) * r^(n - 1) +
        integrate(function(u) u * n * (n - 1) * u^(n - 2) * (1 - u), r, 1)$value   # E[max(z2, r) 1{z1 >= r}]
  rev <- (1 - r^n) * V0 + Bb * ez
  data.table(bidders = n, reserve_type = r, prob_deal = 1 - r^n, exp_revenue = rev, capture = (rev - V0) / Bb) }))))
print(auc); fwrite(auc, "out/auction_reserve.csv")

# ---- Margin for cost growth at the dilution frontier (Section 5.3) ----
# The investor fixes its scale and the payment before construction. If the bundled segment then costs (1 + x)
# times its planned cost, the 70% test is checked with the realized segment cost at the planned node basis K_Z and
# lease value L. The largest planned segment that stays compliant satisfies
# (K_Z + L + z(1+x)K) / (K_Z + L + (1+x)K) >= 0.7; found by bisection with the design re-solved at each K.
still_ok <- function(K, z, x) { b <- corridor_bundle(K, z)
  KZ <- b$dev; L <- b$P0; Kx <- (1 + x) * K
  b$compliant && (KZ + L + z * Kx) / (KZ + L + Kx) >= 0.7 }
node_W <- leader_eval(U, c(1,1,0,0,0,0))$W
marg_cg <- rbindlist(lapply(c(0, 0.3), function(z) rbindlist(lapply(c(0, 0.2, 0.4), function(x) {
  lo <- 0; hi <- 400; for (i in 1:25) { mid <- (lo + hi) / 2; if (still_ok(mid, z, x)) lo <- mid else hi <- mid }
  data.table(inzone_share = z, cost_growth = x, K_max = lo, gain = corridor_bundle(lo, z)$W - node_W) }))))
print(marg_cg); fwrite(marg_cg, "out/frontier_cost_growth.csv")

# ---- External benefit at which the OZ and conventional best revenue shares coincide (Section 5.4) ----
# The payment and private development do not depend on omega, so W(omega) = W(base) + (omega - omega0) * dev.
ssg <- seq(0, 0.2, by = 0.005)
evs <- function(oz) lapply(ssg, function(s) leader_eval(U, xA, s = s, oz_on = oz))
Eo <- evs(TRUE); Ec <- evs(FALSE)
best_s <- function(E, om) { w <- sapply(E, function(L) if (L$feasible) L$W + (om - par0$omega) * L$dev else NA); ssg[which.max(w)] }
oms <- seq(0, 0.10, by = 0.0025)
omb <- data.table(omega = oms, s_best_oz = sapply(oms, function(o) best_s(Eo, o)), s_best_conv = sapply(oms, function(o) best_s(Ec, o)))
print(omb); fwrite(omb, "out/omega_breakeven.csv")
