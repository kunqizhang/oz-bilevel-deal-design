source("oz_model.R")
# rural exclusion slope wrt g and threshold
acq <- 30; acq_land <- 0.2*acq; acq_bldg <- acq - acq_land
mkR <- function(theta, g) data.frame(id=c("R1","R2","R3"), name="", zone=1, k=c(80, theta*acq_bldg, 25), land=c(0,acq_land,0), bldg=c(0,acq_bldg,0),
  y=c(0.075,(0.075*acq+0.06*theta*acq_bldg)/(theta*acq_bldg),0.08), prem=0, g=c(g,g,0.025), cap=c(0.07,0.07,0.075),
  margin=c(.5,.8,.6), scal=0, ell=c(4,0,1), stringsAsFactors=FALSE)
pp <- par0; pp$beta <- 0.3
e1 <- deal_eval(mkR(0.5,0.02), c(1,1,1), p=pp); e2 <- deal_eval(mkR(0.5,0.021), c(1,1,1), p=pp)
slope <- (e2$B_excl - e1$B_excl)/0.001
dBD <- par0$tau_g * e1$E * (1 + par0$r_a)^(-par0$d) * (0.3 - 0.1)
cat("rural E", e1$E, "B_excl", e1$B_excl, "slope per unit g", slope, "dB_D from beta", dBD, "ghat (pts)", 100*dBD/slope, "\n")
# exact threshold: the slower growth g_R at which the rural node under QROF rules (30% step-up) has the same OZ
# benefit as at g = 2% under the urban step-up (10%), holding the 50% improvement rule fixed (as in Eq. B.33)
Bof <- function(g, beta) { q <- par0; q$beta <- beta; e <- deal_eval(mkR(0.5, g), c(1,1,1), p = q); e$B_excl + e$B_defer }
gR <- uniroot(function(g) Bof(g, 0.3) - Bof(0.02, 0.1), c(-0.02, 0.02), tol = 1e-10)$root
cat("exact growth offset from the 30% step-up (pts):", 100 * (0.02 - gR), "\n")
# the full rural package also lowers the improvement requirement (theta = 0.5 vs 1), which shrinks equity and so the
# deferral; offset relative to the urban rules at theta = 1, in benefit dollars
B_urb <- { e <- deal_eval(mkR(1, 0.02), c(1,1,1), p = par0); e$B_excl + e$B_defer }
gR2 <- uniroot(function(g) Bof(g, 0.3) - B_urb, c(-0.05, 0.02), tol = 1e-10)$root
cat("exact growth offset, full rural package vs urban rules at 100% improvement (pts):", 100 * (0.02 - gR2), "\n")
# urban-like growth for the rural node: B_X at g=0.03
e3 <- deal_eval(mkR(0.5,0.03), c(1,1,1), p=par0)
cat("rural node at g=3%, beta=.1: B", e3$B_excl+e3$B_defer, "pct", (e3$B_excl+e3$B_defer)/e3$E, "\n")
cat("rural node at g=2%, beta=.3: B", e1$B_excl+e1$B_defer, "pct", (e1$B_excl+e1$B_defer)/e1$E, "\n")
# static frontier formula check
fk <- read.csv("out/frontier_kstar.csv"); Z <- fk$node_basis[1]; L <- fk$node_P0[1]
for (z in c(0,0.3)) cat("zeta",z,"Kbar_static", 3*(Z+L)/(7-10*z), "\n")
# posted price capture formula
inc <- read.csv("out/incidence_full.csv"); V0 <- inc$P0_conv; Bb <- inc$P0_oz - inc$P0_conv
cat("capture1", ((Bb-V0)/(2*Bb))^2, "R1", (V0+Bb)^2/(4*Bb), "\n")
cat("finance-binds test: payment S vs threshold 3K_Z/7:", inc$P0_oz, 3/7*inc$dev_oz, "\n")
dd <- (1 + par0$r_a)^(-par0$d); cat("delta^5", dd, " B_D/E", par0$tau_g * (1 - (1 - par0$beta) * dd), "\n")
# private information with one investor: sensitivity of the capture to the spread of tax positions
# (Section 5.2). The investor accepts P iff V0 + z*Bb >= P, with z uniform on [z0, 1]; z0 = 0 is the base case.
priv <- do.call(rbind, lapply(c(0, 0.25, 0.5), function(z0) {
  Pint <- (V0 + Bb) / 2                                  # interior optimum when z is uniform on [0, 1]
  P <- max(V0 + z0 * Bb, Pint)                            # corner: a payment every investor accepts
  prob <- min(1, (V0 + Bb - P) / ((1 - z0) * Bb))
  data.frame(z0 = z0, posted = P, prob_deal = prob, exp_revenue = P * prob, capture = (P * prob - V0) / Bb)
}))
print(priv); write.csv(priv, "out/private_support.csv", row.names = FALSE)
