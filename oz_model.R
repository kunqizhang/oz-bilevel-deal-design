# =============================================================================
# Bilevel model of Opportunity Zone (OZ) deal-boundary design for transportation
# Leader: public sponsor (bundle x, upfront ground-lease payment P0, revenue
#         share s, in-kind corridor element kN built and owned by the SPV)
# Follower: QOF investor (development scale m for scalable parcels; participation)
# All money in $ millions, nominal. Year 0 = investment date; exit at year T = 10.
# =============================================================================

# ---------------------------- Parameters -------------------------------------
par0 <- list(
  T        = 10,      # OZ hold to qualify for FMV basis step-up (IRC 1400Z-2(c))
  tau_g    = 0.238,   # federal LTCG 20% + 3.8% NIIT
  tau_rec  = 0.288,   # unrecaptured Sec. 1250 gain 25% + 3.8% NIIT
  tau_o    = 0.30,    # effective tax on operating taxable income (pass-through)
  beta     = 0.10,    # OZ 2.0 basis step-up on deferred gain at 5 yrs (0.30 rural QROF)
  d        = 5,       # OZ 2.0 rolling 5-year deferral
  r_a      = 0.09,    # investor after-tax required return (~13% before the 30% tax on project income)
  rho      = 0.045,   # public discount rate (muni)
  ltc      = 0.55,    # loan-to-cost
  r_d      = 0.065,   # senior debt rate
  dep_life = 39,      # nonresidential real property recovery period
  dep_life_res = 27.5, # residential rental property recovery period
  resid_ids = c("A2"), # assets depreciated as residential rental property
  sell     = 0.02,    # selling cost at exit
  omega    = 0.05,    # external public benefit per $ of private development
  eta      = 0.10,    # P3 delivery saving when SPV builds corridor element
  lease_counts = TRUE, # PV of lease payments on in-zone public land counts as in-zone tangible property
  lease_term = 99,    # years over which the prepaid ground rent P0 is deducted (base: 99-year ground lease)
  psi      = 1.25,    # elasticity of development cost in scale for scalable parcels: cost = k * m^psi
  defer_P0 = FALSE    # TRUE: the investor funds the ground-lease payment P0 through the QOF, so the
                      # deferral applies to E + P0; FALSE (base): P0 is paid outside the QOF, deferral on E only
)

# ---------------------------- Asset catalog ----------------------------------
# k: development cost (depreciable improvements unless noted); land: non-depreciable
# land cost the SPV buys; y: stabilized NOI yield on cost before access premium;
# prem: transit-access premium on NOI; g: NOI growth; cap: exit cap rate;
# margin: NOI / gross revenue (for the 50% gross income test); zone: in-zone flag;
# scal: 1 if follower chooses development scale; ell: agency land opportunity cost
urban_assets <- data.frame(
  id    = c("A1","A2","A3","A4","B1","B2"),
  name  = c("Station air-rights mixed use","TOD residential parcel",
            "Structured parking","ZEB bus depot (leased to agency)",
            "Park-and-ride (outer)","Outer-station retail pad"),
  zone  = c(1,1,1,1,0,0),
  k     = c(150,100,40,60,20,45),
  land  = c(0,0,0,0,0,8),
  y     = c(0.068,0.064,0.066,0.068,0.055,0.075),
  prem  = c(0.12,0.08,0.05,0.00,0.00,0.12),
  g     = c(0.030,0.030,0.020,0.020,0.015,0.025),
  cap   = c(0.0550,0.0525,0.0675,0.0625,0.0750,0.0650),
  margin= c(0.60,0.60,0.70,0.95,0.70,0.80),
  scal  = c(1,1,0,0,0,0),
  ell   = c(10,12,4,3,3,0),
  stringsAsFactors = FALSE
)

# ---------------------------- Cash-flow engine -------------------------------
# Returns investor NPVs (with and without OZ), OZ benefit decomposition,
# compliance ratios, agency receipts.
# Transportation infrastructure (corridor segments, the stand-alone bridge archetype) is excluded from the
# external-benefit term omega, which applies to private development only: the public benefits of the
# infrastructure arise however it is financed, so they do not enter comparisons of deal structures.
is_infra <- function(A) A$id %in% c("C_in", "C_out", "Ci", "Co", "APB")

deal_eval <- function(assets, x, m = rep(1, nrow(assets)), s = 0, P0 = 0, kN = 0,
                      p = par0, oz_on = TRUE, g_override = NULL, VT_mult = 1) {
  A <- assets[x == 1, , drop = FALSE]; mm <- m[x == 1]
  if (!is.null(g_override)) A$g <- g_override
  T <- p$T; yrs <- 0:T
  psi <- ifelse(A$scal == 1, p$psi, 1)                   # convex cost of added density
  cost_i <- A$k * mm^psi
  noi1_i <- A$y * A$k * (1 + A$prem) * mm                # stabilized NOI in year 3
  bldg <- if (!is.null(A$bldg)) A$bldg else rep(0, nrow(A))  # acquired existing buildings (depreciable, not scaled)
  life <- ifelse(A$id %in% p$resid_ids, p$dep_life_res, p$dep_life)
  C   <- sum(cost_i) + sum(A$land) + sum(bldg) + kN      # total project cost
  D   <- p$ltc * C; E <- C - D
  dep <- sum((cost_i + bldg) / life)                     # straight-line; land and kN not depreciated
  noi_t <- sapply(yrs, function(t) {
    if (t < 2) return(0)
    f <- if (t == 2) 0.5 else 1
    sum(noi1_i * (1 + A$g)^(t - 3) * f)
  })
  int_t <- c(0, rep(p$r_d * D, T))
  dep_t <- ifelse(yrs >= 2, dep, 0)
  LT <- max(p$lease_term, T)
  amortP <- c(0, rep(P0 / LT, T))                        # prepaid ground rent amortized over the lease term
  unamortP <- P0 * (1 - T / LT)                          # undeducted balance stays in basis at exit
  taxable <- (1 - s) * noi_t - int_t - dep_t - amortP
  tax_op  <- p$tau_o * taxable                           # losses offset other income
  cf_op   <- (1 - s) * noi_t - int_t - tax_op
  # exit
  noi_T1_i <- noi1_i * (1 + A$g)^(T + 1 - 3)
  VT <- VT_mult * sum(noi_T1_i / A$cap) * (1 - p$sell)       # each asset capped at its own rate
  # the corridor element kN has no resale value, so it adds nothing to VT
  sale_inv <- (1 - s) * VT
  basis_adj <- C - kN - dep * (T - 1) + unamortP         # kN written off (no value) at exit
  gain <- sale_inv - basis_adj - kN                      # kN loss realized at exit
  accdep <- dep * (T - 1)
  rec <- max(0, min(accdep, gain))
  tax_exit_conv <- if (gain > 0) p$tau_rec * rec + p$tau_g * (gain - rec) else p$tau_g * gain
  disc <- (1 + p$r_a)^(-yrs)
  npv_core <- -E - P0 + sum(cf_op * disc) + (sale_inv - D) * disc[T + 1]
  npv_conv <- npv_core - tax_exit_conv * disc[T + 1]
  # OZ: FMV step-up at exit (no gain, no recapture) if gain > 0; deferral on invested gain
  B_excl  <- if (gain > 0) tax_exit_conv * disc[T + 1] else 0
  defer_base <- E + if (isTRUE(p$defer_P0)) P0 else 0     # gain invested in the QOF and deferred
  B_defer <- p$tau_g * defer_base * (1 - (1 - p$beta) * (1 + p$r_a)^(-p$d))
  # compliance (stabilized year-3 values)
  lease_val <- if (p$lease_counts) P0 else 0
  inzone_prop <- sum(cost_i[A$zone == 1]) + sum(A$land[A$zone == 1]) + sum(bldg[A$zone == 1]) + lease_val
  total_prop  <- sum(cost_i) + sum(A$land) + sum(bldg) + kN + lease_val
  gross_i <- noi1_i / A$margin
  prop_ratio <- if (total_prop > 0) inzone_prop / total_prop else 0
  inc_ratio  <- if (sum(gross_i) > 0) sum(gross_i[A$zone == 1]) / sum(gross_i) else 0
  compliant  <- (prop_ratio >= 0.70) && (inc_ratio >= 0.50)
  oz_ok <- oz_on && compliant
  npv_oz <- npv_conv + if (oz_ok) B_excl + B_defer else 0
  # agency receipts (public discount rate)
  dpub <- (1 + p$rho)^(-yrs)
  rec_pub <- P0 + sum(s * noi_t * dpub) + s * VT * dpub[T + 1]
  list(C = C, E = E, D = D, VT = VT, gain = gain, npv_conv = npv_conv, npv = npv_oz,
       B_excl = B_excl, B_defer = B_defer, B = if (oz_ok) B_excl + B_defer else 0,
       prop_ratio = prop_ratio, inc_ratio = inc_ratio, compliant = compliant,
       rec_pub = rec_pub, dev = sum(cost_i * !is_infra(A)), ell = sum(A$ell), accdep = accdep)
}

# --------------------- Follower best response (scale m) ----------------------
best_response <- function(assets, x, s = 0, P0 = 0, kN = 0, p = par0, oz_on = TRUE, ...) {
  idx <- which(x == 1 & assets$scal == 1)
  m <- rep(1, nrow(assets))
  if (length(idx) == 0) return(m)
  f <- function(v) { mm <- m; mm[idx] <- v
    -deal_eval(assets, x, mm, s, P0, kN, p, oz_on, ...)$npv }
  # Compliance makes the follower's objective discontinuous in m, so a local
  # (KKT-style) search can miss the compliant optimum. Use a global grid first,
  # then refine locally from the best grid point and from the unconstrained start.
  grid <- as.matrix(expand.grid(rep(list(seq(0.5, 1.6, length.out = 12)), length(idx))))
  vals <- apply(grid, 1, f)
  starts <- list(grid[which.min(vals), ], rep(1, length(idx)))
  best <- NULL
  for (st in starts) {
    o <- optim(st, f, method = "L-BFGS-B", lower = rep(0.5, length(idx)), upper = rep(1.6, length(idx)))
    if (is.null(best) || o$value < best$value) best <- o
  }
  if (min(vals) < best$value) best <- list(par = grid[which.min(vals), ], value = min(vals))
  m[idx] <- best$par; m
}

# ------------- Leader: max extraction under complete information -------------
# Given bundle x, share s and in-kind kN, the sponsor sets P0 so the investor's
# participation constraint binds (NPV = 0). P0 enters the lease-value term of the
# 70% test, so solve by fixed-point iteration.
leader_eval <- function(assets, x, s = 0, kN = 0, p = par0, oz_on = TRUE, ...) {
  P0 <- 0
  for (it in 1:30) {
    m  <- best_response(assets, x, s, P0, kN, p, oz_on, ...)
    ev <- deal_eval(assets, x, m, s, P0, kN, p, oz_on, ...)
    # Newton step on the investor's NPV, which is linear in P0 at fixed scale and compliance status with
    # slope -a_P: the deduction over the lease term; without OZ treatment, the undeducted balance lowering
    # the taxable gain at exit (at the recapture rate while the gain is below accumulated depreciation);
    # with OZ treatment and defer_P0, the deferral on P0. The loop iterates because P0 also moves the 70% test.
    LT <- max(p$lease_term, p$T)
    exit_rate <- if (ev$B == 0 && ev$gain > 0) (if (ev$gain > ev$accdep) p$tau_g else p$tau_rec) else 0
    defer_rate <- if (ev$B > 0 && isTRUE(p$defer_P0)) p$tau_g * (1 - (1 - p$beta) * (1 + p$r_a)^(-p$d)) else 0
    a  <- 1 - p$tau_o * sum((1 + p$r_a)^(-(1:p$T))) / LT -
          exit_rate * (1 - p$T / LT) * (1 + p$r_a)^(-p$T) - defer_rate
    P0_new <- max(0, P0 + ev$npv / a)
    if (abs(P0_new - P0) < 1e-4) break
    P0 <- P0_new
  }
  m  <- best_response(assets, x, s, P0, kN, p, oz_on, ...)
  ev <- deal_eval(assets, x, m, s, P0, kN, p, oz_on, ...)
  # Near a compliance threshold the fixed point can overshoot: the lease value that keeps the SPV
  # compliant at P0 may leave the investor slightly below break-even. In that case find the largest
  # P0 in [0, P0] at which the investor still breaks even, by bisection.
  if (ev$npv < -1e-3 && P0 > 0) {
    npv_at <- function(q) { mq <- best_response(assets, x, s, q, kN, p, oz_on, ...)
                            deal_eval(assets, x, mq, s, q, kN, p, oz_on, ...)$npv }
    if (npv_at(0) > -1e-3) {
      lo <- 0; hi <- P0
      for (it in 1:30) { mid <- (lo + hi) / 2; if (npv_at(mid) > -1e-3) lo <- mid else hi <- mid }
      P0 <- lo
      m  <- best_response(assets, x, s, P0, kN, p, oz_on, ...)
      ev <- deal_eval(assets, x, m, s, P0, kN, p, oz_on, ...)
    }
  }
  feasible <- ev$npv > -1e-3
  # no deal if the investor cannot break even even at P0 = 0: sponsor keeps status quo (W = 0)
  W <- if (feasible) ev$rec_pub + kN / (1 - p$eta) + p$omega * ev$dev - ev$ell else 0
  c(ev[c("C","E","npv","npv_conv","B","B_excl","B_defer","prop_ratio","inc_ratio",
         "compliant","rec_pub","dev","ell")], list(P0 = P0, W = W, feasible = feasible,
         m1 = m[1], m2 = m[2]))
}

# ------------- Bundled self-financing corridor segment (Proposition 4) -------------
# Node A1 + A2 plus an availability-payment corridor segment of capital cost K, a share z of it in the zone.
# The segment's yield is calibrated so that, on its own and without OZ treatment, it earns exactly the
# investor's required return (a segment that pays for itself). Used by oz_analysis.R and oz_sens.R.
corridor_bundle <- function(K, z, p = par0, node = urban_assets[1:2, ]) {
  mk <- function(zz, kk, id) data.frame(id = id, name = "Corridor AP segment", zone = zz, k = kk, land = 0,
    y = 0.085, prem = 0, g = 0, cap = 0.14, margin = 0.95, scal = 0, ell = 0, stringsAsFactors = FALSE)
  cs <- rbind(mk(1, z * K + 1e-9, "C_in"), mk(0, (1 - z) * K + 1e-9, "C_out"))
  cs$y <- uniroot(function(y) { c2 <- cs; c2$y <- y; deal_eval(c2, c(1, 1), p = p, oz_on = FALSE)$npv },
                  c(0.03, 0.3), tol = 1e-10)$root
  A <- rbind(node[, names(cs)], cs)
  c(leader_eval(A, c(1, 1, 1, 1), p = p), list(ap_yield = cs$y[1]))
}
