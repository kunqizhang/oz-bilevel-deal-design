suppressPackageStartupMessages({ library(ggplot2); library(data.table) })
source("oz_model.R")
dir.create("out", showWarnings = FALSE)
set.seed(20261203)
res <- list()
U <- urban_assets
th <- theme_minimal(base_size = 11) + theme(legend.position = "bottom")

# ======================= A. Flip band (Prop 1) ===============================
# Single-asset SPVs normalized to $100M cost. Archetypes differ in appreciation.
arche <- data.frame(
  id = c("TOD","PARK","DEPOT","APB"),
  name = c("Station-area mixed use","Structured parking","Depot leased to agency",
           "Availability-payment bridge concession"),
  zone = 1, k = 100, land = 0,
  y    = c(0.068, 0.066, 0.068, 0.095),
  prem = c(0.12, 0.05, 0, 0),
  g    = c(0.030, 0.020, 0.020, 0.000),
  cap  = c(0.0550, 0.0675, 0.0625, 0.1400),   # APB: finite 25-yr term -> high implied cap
  margin = c(0.6, 0.7, 0.95, 0.95), scal = 0, ell = 0, stringsAsFactors = FALSE)
flip <- rbindlist(lapply(1:4, function(i) {
  a <- arche[i, , drop = FALSE]; ev <- deal_eval(a, 1)
  # break-even development yield with and without OZ
  f <- function(y, oz) { a2 <- a; a2$y <- y; deal_eval(a2, 1, oz_on = oz)$npv }
  y0 <- uniroot(function(y) f(y, FALSE), c(0.02, 0.25))$root
  y1 <- uniroot(function(y) f(y, TRUE),  c(0.02, 0.25))$root
  data.table(archetype = a$name, equity = ev$E, npv_conv = ev$npv_conv,
             B_excl = ev$B_excl, B_defer = ev$B_defer, B = ev$B_excl + ev$B_defer,
             B_pct_equity = 100 * (ev$B_excl + ev$B_defer) / ev$E,
             excl_share = ev$B_excl / (ev$B_excl + ev$B_defer),
             y_be_conv = 100 * y0, y_be_oz = 100 * y1, yield_relief_bps = 1e4 * (y0 - y1))
}))
res$flip <- flip
# B vs NOI growth for TOD and APB
gs <- seq(0, 0.05, by = 0.0025)
flipg <- rbindlist(lapply(c(1, 4), function(i) rbindlist(lapply(gs, function(g) {
  ev <- deal_eval(arche[i, , drop = FALSE], 1, g_override = g)
  data.table(archetype = arche$name[i], g = 100 * g,
             B_excl = 100 * ev$B_excl / ev$E, B_defer = 100 * ev$B_defer / ev$E)
}))))
res$flipg <- flipg
p1 <- ggplot(melt(flipg, id.vars = c("archetype","g")),
             aes(g, value, fill = variable)) + geom_area(alpha = .85) +
  facet_wrap(~archetype) + th +
  scale_fill_manual(values = c(B_excl = "#2b6cb0", B_defer = "#a0aec0"),
                    labels = c("Exclusion of appreciation (incl. recapture)", "Deferral + 10% step-up")) +
  labs(x = "Annual NOI growth (%)", y = "OZ benefit, % of equity (PV)", fill = NULL,
       title = "OZ benefit scales with appreciation, not with yield")
ggsave("out/fig1_benefit_vs_growth.png", p1, width = 8, height = 4, dpi = 160)

# ======================= B. Incidence (Prop 2) ===============================
xA <- c(1,1,1,1,0,0)
Loz <- leader_eval(U, xA); Lno <- leader_eval(U, xA, oz_on = FALSE)
res$incidence_full <- data.table(P0_oz = Loz$P0, P0_conv = Lno$P0,
  B_at_oz_design = Loz$B, captured = Loz$P0 - Lno$P0,
  m1_oz = Loz$m1, m2_oz = Loz$m2, m1_conv = Lno$m1, m2_conv = Lno$m2,
  dev_oz = Loz$dev, dev_conv = Lno$dev)
# Private tax position z ~ U(0,1) scales the benefit: v = V0 + z * Bmax
V0 <- Lno$P0; Bmax <- Loz$P0 - Lno$P0
post <- optimize(function(P) -(P * pmin(1, pmax(0, (V0 + Bmax - P) / Bmax))),
                 c(V0, V0 + Bmax))
inc_n <- rbindlist(lapply(c(1, 2, 3, 5, 10), function(n) {
  if (n == 1) { rev <- -post$objective; pdeal <- (V0 + Bmax - post$minimum) / Bmax }
  else { rev <- V0 + Bmax * (n - 1) / (n + 1); pdeal <- 1 }   # E[2nd order stat of U(0,1)]
  data.table(bidders = n, exp_revenue = rev, prob_deal = pdeal,
             capture_of_Bmax = (rev - V0) / Bmax, capture_of_expected_B = (rev - V0) / (0.5 * Bmax))
}))
res$incidence_private <- inc_n

# ======================= C. Corridor element without revenue (Prop 3) ========
Ks <- seq(0, 300, by = 10)
corr <- rbindlist(lapply(Ks, function(K) {
  # cash: agency builds K itself, SPV pays P0 (the node's payment, Loz, does not depend on K)
  cash <- min(K, Loz$P0)
  # in-kind: SPV builds whole element at (1-eta)K and owns it
  Li <- leader_eval(U, xA, kN = (1 - par0$eta) * K)
  inkind <- if (Li$feasible) K + Li$P0 else NA
  inkind_comp <- Li$compliant
  # optimal mix: SPV builds share; agency funds remainder from P0
  best <- -Inf; bk <- 0
  for (kk in seq(0, (1 - par0$eta) * K, length.out = 31)) {
    L <- leader_eval(U, xA, kN = kk)
    if (!L$feasible) next
    val <- kk / (1 - par0$eta) + min(K - kk / (1 - par0$eta), L$P0)
    if (val > best + 1e-9) { best <- val; bk <- kk }
  }
  data.table(K = K, cash_only = cash, inkind_only = pmin(K, inkind),
             inkind_compliant = inkind_comp, optimal_mix = best, kN_opt = bk)
}))
res$corridor <- corr
res$frontier_note <- data.table(inzone_basis = sum(U$k[3:4]) + U$k[1] * Loz$m1^par0$psi + U$k[2] * Loz$m2^par0$psi,
  lease_value = Loz$P0)
p3 <- ggplot(melt(corr[, .(K, `Cash only (agency builds)` = cash_only,
                          `In-kind only (SPV builds & owns)` = inkind_only,
                          `Optimal mix` = optimal_mix)], id.vars = "K"),
             aes(K, value, colour = variable)) + geom_line(linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = 3, colour = "grey50") + th +
  labs(x = "Corridor element required, public-delivery cost ($M)",
       y = "Corridor cost covered by the deal ($M)", colour = NULL,
       title = "Cross-subsidy capacity: financial vs compliance limits")
ggsave("out/fig3_corridor_regimes.png", p3, width = 7.5, height = 4.5, dpi = 160)

# ---- C2. Dilution frontier (Prop 4): bundling an AP corridor segment into the OZ SPV ----
Ln <- leader_eval(U, c(1,1,0,0,0,0))            # node A1 + A2 on its own (separate deals)
corr_ap <- function(K, inzone_share) {
  Lb <- corridor_bundle(K, inzone_share)          # shared builder in oz_model.R
  data.table(K = K, inzone_share = inzone_share, ap_yield = Lb$ap_yield, W_bundle = Lb$W, W_separate = Ln$W,
             gain_from_bundling = Lb$W - Ln$W, compliant = Lb$compliant, prop = Lb$prop_ratio,
             inc = Lb$inc_ratio, B_bundle = Lb$B, B_node = Ln$B)
}
cap <- rbindlist(lapply(c(0, 0.3), function(z) rbindlist(lapply(seq(0, 400, by = 20), function(K) corr_ap(K, z)))))
res$corridor_ap <- cap
p3b <- ggplot(cap, aes(K, gain_from_bundling, colour = factor(paste0(100 * inzone_share, "% of corridor in zone")))) +
  geom_hline(yintercept = 0, colour = "grey60") + geom_line(linewidth = 1) + geom_point(size = 1) + th +
  labs(x = "Corridor AP segment bundled into the SPV, capital cost ($M)",
       y = "Sponsor gain vs separate deals ($M)", colour = NULL,
       title = "The dilution frontier: bundling pays until the SPV breaks the 70% test")
ggsave("out/fig3b_dilution_frontier.png", p3b, width = 7.5, height = 4.5, dpi = 160)

# ======================= D. Bundle enumeration (Prop 5) ======================
B <- as.matrix(expand.grid(rep(list(0:1), 6))); colnames(B) <- U$id
B <- B[rowSums(B) > 0, ]
bund <- rbindlist(lapply(seq_len(nrow(B)), function(r) {
  x <- B[r, ]; L <- leader_eval(U, x); Lf <- leader_eval(U, x, oz_on = FALSE)
  data.table(bundle = paste(U$id[x == 1], collapse = "+"), n = sum(x),
             compliant = L$compliant, prop = L$prop_ratio, inc = L$inc_ratio,
             P0 = L$P0, W = L$W, W_conv = Lf$W, B = L$B)
}))
setorder(bund, -W); res$bundles <- bund
# marginal effect of adding B1, B2 or A4 to each bundle without it
marg <- rbindlist(lapply(c("B1","B2","A4"), function(a) {
  rbindlist(lapply(seq_len(nrow(B)), function(r) {
    x <- B[r, ]; j <- which(U$id == a); if (x[j] == 1) return(NULL)
    x2 <- x; x2[j] <- 1
    w1 <- bund[bundle == paste(U$id[x == 1], collapse = "+"), W]
    w2 <- bund[bundle == paste(U$id[x2 == 1], collapse = "+"), W]
    c1 <- bund[bundle == paste(U$id[x == 1], collapse = "+"), compliant]
    c2 <- bund[bundle == paste(U$id[x2 == 1], collapse = "+"), compliant]
    data.table(added = a, base = paste(U$id[x == 1], collapse = "+"),
               dW = w2 - w1, loses_oz = c1 & !c2, gains_oz = !c1 & c2)
  }))
}))
res$marginal <- marg

# ======================= E. Revenue share (Prop 6) ===========================
ss <- seq(0, 0.5, by = 0.05)
shr <- rbindlist(lapply(ss, function(s) {
  L <- leader_eval(U, xA, s = s); Lc <- leader_eval(U, xA, s = s, oz_on = FALSE)
  pp <- par0; pp$rho <- par0$r_a
  Lr <- leader_eval(U, xA, s = s, p = pp); Lrc <- leader_eval(U, xA, s = s, p = pp, oz_on = FALSE)
  data.table(s = s, W = L$W, B = L$B, B_excl = L$B_excl, dev = L$dev, W_conv = Lc$W,
             W_samerate = Lr$W, W_conv_samerate = Lrc$W, feasible = L$feasible)
}))
res$share <- shr
p5 <- ggplot(melt(shr[, .(s = 100 * s, `W with OZ, agency discounts at 4.5%` = W,
                          `W with OZ, agency discounts at 9%` = W_samerate,
                          `W without OZ, 9%` = W_conv_samerate, `OZ benefit B` = B)],
                  id.vars = "s"), aes(s, value, colour = variable)) +
  geom_line(linewidth = 1) + th +
  labs(x = "Revenue share s paid to agency (%)", y = "$M (PV)", colour = NULL,
       title = "Revenue shares erode the OZ benefit and density")
ggsave("out/fig5_revenue_share.png", p5, width = 7.5, height = 4.5, dpi = 160)

# ======================= F. Leverage and TIFIA (Section 4.6, Online Appendix B.9) ================
# TIFIA: priced at the Treasury rate of comparable maturity (30-year Treasury about 5.32%, Oct. 2026) and limited
# to 49% of eligible cost. At loan-to-cost l, TIFIA covers min(l, 49%) of cost and commercial debt at 6.5% the rest,
# so the blended rate depends on l (about 5.45% at the base 55%; 5.32% at or below 49%).
r_tifia_blend <- function(l) (min(l, 0.49) * 0.0532 + max(0, l - 0.49) * 0.065) / l
lev <- rbindlist(lapply(seq(0.30, 0.80, by = 0.05), function(l) rbindlist(lapply(
  c("Commercial 6.5%", "TIFIA-blended"), function(debt) {
    pp <- par0; pp$ltc <- l; pp$r_d <- if (debt == "Commercial 6.5%") 0.065 else r_tifia_blend(l)
    L <- leader_eval(U, xA, p = pp); Lc <- leader_eval(U, xA, p = pp, oz_on = FALSE)
    data.table(ltc = l, debt = debt, r_d = pp$r_d,
               P0_oz = L$P0, P0_conv = Lc$P0, B = L$B, B_defer = L$B_defer, B_excl = L$B_excl)
  }))))
res$leverage <- lev
p6 <- ggplot(lev, aes(100 * ltc)) +
  geom_line(aes(y = P0_oz, colour = debt, linetype = "With OZ"), linewidth = 1) +
  geom_line(aes(y = P0_conv, colour = debt, linetype = "Without OZ"), linewidth = 1) + th +
  labs(x = "Loan-to-cost (%)", y = "Sponsor's payment ($M)", colour = NULL,
       linetype = NULL, title = "Cheap debt raises the payment without reducing the OZ benefit")
ggsave("out/fig6_leverage.png", p6, width = 7.5, height = 4.5, dpi = 160)

# ======================= G. Rural freight node (Prop 7) ======================
rural_case <- function(beta, theta, rural_g = 0.02) {
  acq <- 30; acq_land <- 0.2 * acq; acq_bldg <- acq - acq_land  # warehouse purchase: 20% land, 80% building
  R <- data.frame(id = c("R1","R2","R3"),
    name = c("Intermodal terminal","Acquired warehouse (improved)","Truck parking & charging"),
    zone = 1, k = c(80, theta * acq_bldg, 25), land = c(0, acq_land, 0), bldg = c(0, acq_bldg, 0),
    y = c(0.075, (0.075 * acq + 0.06 * theta * acq_bldg) / (theta * acq_bldg), 0.08),
    prem = 0, g = c(rural_g, rural_g, 0.025), cap = c(0.07, 0.07, 0.075),
    margin = c(0.5, 0.8, 0.6), scal = 0, ell = c(4, 0, 1), stringsAsFactors = FALSE)
  pp <- par0; pp$beta <- beta
  L <- leader_eval(R, c(1,1,1), p = pp); Lc <- leader_eval(R, c(1,1,1), p = pp, oz_on = FALSE)
  e0 <- deal_eval(R, c(1,1,1), p = pp)
  data.table(beta = beta, theta = theta, npv_conv_noP0 = e0$npv_conv, C = L$C, E = L$E, B = L$B, B_defer = L$B_defer,
             B_excl = L$B_excl, B_pct_equity = 100 * L$B / L$E, P0_oz = L$P0, P0_conv = Lc$P0)
}
res$rural <- rbind(
  cbind(rule = "OZ 2.0 urban rules (10% step-up, 100% improvement)", rural_case(0.10, 1.0)),
  cbind(rule = "QROF rules (30% step-up, 50% improvement)", rural_case(0.30, 0.5)),
  cbind(rule = "QROF step-up only (30%, 100% improvement)", rural_case(0.30, 1.0)))
res$rural_vs_urban <- data.table(
  urban_B_pct_equity = 100 * Loz$B / Loz$E, rural_qrof_B_pct_equity = res$rural$B_pct_equity[2])

# ======================= H. Monte Carlo: appreciation risk ===================
# Exit value is scaled by a mean-one lognormal factor with annual volatility sigma. Each deal is evaluated at its
# design: the scale and payment the investor and sponsor choose without risk (the urban node at Loz; the bridge at
# its complete-information payment, zero because it is infeasible even with OZ treatment). The same standard-normal
# draws are used for every sigma (common random numbers), and the Monte Carlo standard error is reported.
Zmc <- rnorm(4000)
mc <- function(assets, x, sig, m, P0) {
  mult <- exp(-0.5 * sig^2 * par0$T + sig * sqrt(par0$T) * Zmc)
  out <- t(sapply(mult, function(v) { e <- deal_eval(assets, x, m, P0 = P0, VT_mult = v)
    c(e$B_excl, e$npv_conv, e$gain > 0) }))
  data.table(sigma = sig, P0 = P0, EB_excl = mean(out[, 1]), sd_B = sd(out[, 1]), mcse_B = sd(out[, 1]) / sqrt(nrow(out)),
             E_npv_conv = mean(out[, 2]), p_gain = mean(out[, 3]))
}
sigs <- c(0, 0.05, 0.10, 0.15, 0.20)
Lapb <- leader_eval(arche[4, ], 1)
res$mc_tod <- rbindlist(lapply(sigs, function(s) mc(U, xA, s, m = c(Loz$m1, Loz$m2, 1, 1, 1, 1), P0 = Loz$P0)))
res$mc_apb <- rbindlist(lapply(sigs, function(s) mc(arche[4, ], 1, s, m = 1, P0 = Lapb$P0)))

saveRDS(res, "out/results.rds")
for (nm in names(res)) fwrite(as.data.table(res[[nm]]), sprintf("out/%s.csv", nm))
print(res[c("flip","incidence_full","incidence_private","rural","mc_tod","mc_apb")])
print(head(res$bundles, 12)); print(tail(res$bundles, 8))
print(res$marginal[loses_oz | gains_oz])
print(res$share); print(res$corridor[K %% 50 == 0]); print(res$corridor_ap[K %% 40 == 0])
print(res$leverage[ltc %in% c(0.3, 0.55, 0.8)])
