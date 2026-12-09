# Publication figures for the TR Part A manuscript.
# Style matches Fig. 1: Arial-type sans-serif text, white panel with a black frame, light grey grid,
# boxed legend inside the panel, blue solid / red dashed / green dash-dot lines,
# and panel labels "(a) ...", "(b) ..." at the top left.
# Outputs (numbered as in the manuscript): Figure_n.pdf and Figure_n.eps (vector, for submission) and Figure_n.png (300 dpi).

suppressPackageStartupMessages({ library(ggplot2); library(data.table); library(patchwork) })

FONT <- "Liberation Sans"
COL  <- c("#0072B2", "#D55E00", "#009E73")            # Okabe-Ito blue, vermillion, green (colour-blind safe)
FILL <- c("#56B4E9", "#E69F00")                       # Okabe-Ito sky blue (deferral), orange (exclusion)
LTY  <- c("solid", "44", "6222")                       # solid, dashed, dash-dot (matplotlib-like)

theme_tra <- function(base_size = 9) {
  theme_bw(base_size = base_size, base_family = FONT) +
    theme(panel.border      = element_rect(colour = "black", fill = NA, linewidth = 0.5),
          panel.grid.major  = element_line(colour = "#D9D9D9", linewidth = 0.4),
          panel.grid.minor  = element_blank(),
          axis.text         = element_text(colour = "black"),
          axis.ticks        = element_line(colour = "black", linewidth = 0.4),
          axis.ticks.length = unit(2.5, "pt"),
          legend.position   = c(0.98, 0.98),
          legend.justification   = c(1, 1),
          legend.background = element_rect(fill = "white", colour = "#BFBFBF", linewidth = 0.4),
          legend.key        = element_blank(),
          legend.key.width  = unit(30, "pt"),
          legend.title      = element_blank(),
          legend.margin     = margin(2, 4, 2, 4),
          legend.spacing.y  = unit(0, "pt"),
          strip.placement   = "outside",
          strip.background  = element_blank(),
          strip.text        = element_text(size = base_size, family = FONT, margin = margin(6, 0, 2, 0)),
          panel.spacing     = unit(14, "pt"),
          plot.caption      = element_text(hjust = 0.5, size = base_size, family = FONT, margin = margin(8, 0, 0, 0)),
          plot.caption.position = "panel",
          plot.title        = element_text(size = base_size, hjust = 0, margin = margin(0, 0, 4, 0)),
          plot.title.position = "plot",
          plot.margin       = margin(4, 8, 4, 4))
}

save_fig <- function(p, n, w, h) {
  ggsave(sprintf("out/Figure_%d.pdf", n), p, width = w, height = h, device = cairo_pdf)
  ggsave(sprintf("out/Figure_%d.eps", n), p, width = w, height = h, device = cairo_ps)
  ggsave(sprintf("out/Figure_%d.png", n), p, width = w, height = h, dpi = 300)
}

## Manuscript Fig. 2 - OZ benefit by component and NOI growth, stacked (one panel per archetype)
fg <- fread("out/flipg.csv")
arch <- c("Station-area mixed use", "Availability-payment bridge concession")
ttl  <- c("(a) Station-area mixed use", "(b) Availability-payment bridge")
base_g <- c(3, 0)                                       # base-case growth in Table 4
m1 <- melt(fg[archetype %in% arch], id.vars = c("archetype", "g"), measure.vars = c("B_excl", "B_defer"))
m1[, variable := factor(variable, c("B_excl", "B_defer"), c("Exclusion of appreciation", "Deferral and step-up"))]
ymax <- max(fg[archetype %in% arch, B_excl + B_defer]) * 1.12
# Hatching so the two components differ in greyscale and for colour-blind readers:
# exclusion "/" lines, deferral "\" lines. Lines are clipped to the band lo(x) <= y <= hi(x).
HK <- 9.5; HSTEP <- 1.7                                   # slope (about 45 degrees on the page) and spacing
hatch <- function(x, lo, hi, dir, id) {
  xs <- seq(min(x), max(x), length.out = 1200)
  l <- approx(x, lo, xs)$y; h <- approx(x, hi, xs)$y
  cs <- seq(-HK * 6 - 50, 100, by = HSTEP)
  rbindlist(lapply(seq_along(cs), function(i) {
    y <- cs[i] + dir * HK * xs; ok <- y >= l & y <= h & h - l > 1e-6
    if (!any(ok)) return(NULL)
    run <- cumsum(c(1, diff(ok) != 0))
    data.table(x = xs, y = y, ok = ok, g = paste(id, i, run))[ok == TRUE]
  }))
}
HCOL <- "grey25"; HLW <- 0.25
panel1 <- function(k) {
  a <- arch[k]; f <- fg[archetype == a]; tot <- f[, .(g, total = B_excl + B_defer)]
  b0 <- tot[abs(g - base_g[k]) < 1e-9, total]
  hd <- hatch(f$g, rep(0, nrow(f)), f$B_defer, -1, "d")
  he <- hatch(f$g, f$B_defer, f$B_defer + f$B_excl, 1, "e")
  p <- ggplot(m1[archetype == a], aes(g, value, fill = variable)) +
    geom_area(position = "stack", colour = "white", linewidth = 0.3) +
    geom_path(data = hd, aes(x, y, group = g), inherit.aes = FALSE, colour = HCOL, linewidth = HLW) +
    geom_path(data = he, aes(x, y, group = g), inherit.aes = FALSE, colour = HCOL, linewidth = HLW) +
    scale_fill_manual(values = c(`Exclusion of appreciation` = FILL[2], `Deferral and step-up` = FILL[1]), guide = "none") +
    geom_vline(xintercept = base_g[k], linetype = "22", linewidth = 0.4) +
    annotate("point", x = base_g[k], y = b0, size = 1.4) +
    annotate("label", x = base_g[k] + ifelse(k == 1, -0.12, 0.12), y = b0 + 3, hjust = ifelse(k == 1, 1, 0), size = 2.9,
             family = FONT, label = sprintf("base case: %.0f%%", b0), label.size = 0, label.padding = unit(1.2, "pt"), fill = "white") +
    scale_y_continuous(limits = c(0, ymax), expand = expansion(mult = c(0, 0))) +
    scale_x_continuous(expand = expansion(mult = c(0.045, 0.02))) +
    labs(x = "Annual NOI growth (%)", y = if (k == 1) "OZ benefit (% of equity, PV)" else NULL, title = ttl[k]) +
    theme_tra()
  if (k == 2) {
    # legend drawn by hand so its keys carry the same hatching
    kx <- c(2.0, 2.35); ky <- list(c(37.2, 39.7), c(33.2, 35.7))
    keys <- rbind(hatch(kx, rep(ky[[1]][1], 2), rep(ky[[1]][2], 2), 1, "ke"),
                  hatch(kx, rep(ky[[2]][1], 2), rep(ky[[2]][2], 2), -1, "kd"))
    p <- p + annotate("rect", xmin = 1.85, xmax = 5.03, ymin = 31.6, ymax = 41.3, fill = "white", colour = "#BFBFBF", linewidth = 0.4) +
      annotate("rect", xmin = kx[1], xmax = kx[2], ymin = c(ky[[1]][1], ky[[2]][1]), ymax = c(ky[[1]][2], ky[[2]][2]),
               fill = c(FILL[2], FILL[1])) +
      geom_path(data = keys, aes(x, y, group = g), inherit.aes = FALSE, colour = HCOL, linewidth = HLW) +
      annotate("text", x = 2.47, y = c(mean(ky[[1]]), mean(ky[[2]])), hjust = 0, size = 2.9, family = FONT,
               label = c("Exclusion of appreciation", "Deferral and step-up")) +
      annotate("segment", x = 1.85, xend = 1.85, y = 19.5, yend = 10.8, linewidth = 0.3,
               arrow = arrow(length = unit(3, "pt"), type = "closed")) +
      annotate("text", x = 1.55, y = 23, hjust = 0, size = 2.9, family = FONT, lineheight = 0.9,
               label = "exclusion starts once the\nsale value exceeds the tax basis")
  }
  p
}
p1 <- panel1(1) + panel1(2) + plot_layout(nrow = 1)
save_fig(p1, 2, 6.5, 3.1)

## Manuscript Fig. 3a - dilution frontier for a bundled corridor segment
cap <- fread("out/corridor_ap.csv")
# draw the cliff as a vertical drop at the exact frontier K* (out/frontier_kstar.csv, lease counted)
ks <- fread("out/frontier_kstar.csv")[lease_counts == TRUE]
cap <- rbindlist(lapply(split(cap, cap$inzone_share), function(s) {
  k <- ks[abs(inzone_share - s$inzone_share[1]) < 1e-9]
  pre <- s[K < k$Kstar]; post <- s[K > k$Kstar]
  rbind(pre[, .(K, inzone_share, gain_from_bundling)],
        data.table(K = k$Kstar, inzone_share = k$inzone_share, gain_from_bundling = k$gain_at_Kstar),
        data.table(K = k$Kstar, inzone_share = k$inzone_share, gain_from_bundling = post$gain_from_bundling[1]),
        post[, .(K, inzone_share, gain_from_bundling)]) }))
cap[, series := factor(sprintf("%d%% in zone", round(100 * inzone_share)))]
loss <- cap[K == max(K), mean(gain_from_bundling)]
# the loss past the frontier dwarfs the gains, so the axis is compressed 8:1 below -4
YC <- -4; YF <- 8
sq <- scales::trans_new("sq", function(y) ifelse(y >= YC, y, YC + (y - YC) / YF), function(z) ifelse(z >= YC, z, YC + (z - YC) * YF))
p2 <- ggplot(cap, aes(K, gain_from_bundling, colour = series, linetype = series)) +
  annotate("rect", xmin = ks$Kstar[1], xmax = 400, ymin = -Inf, ymax = Inf, fill = COL[1], alpha = 0.06) +
  annotate("rect", xmin = ks$Kstar[2], xmax = 400, ymin = -Inf, ymax = Inf, fill = COL[2], alpha = 0.08) +
  geom_hline(yintercept = 0, colour = "black", linewidth = 0.3) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = COL[1:2]) + scale_linetype_manual(values = LTY[1:2]) +
  geom_point(data = ks, aes(Kstar, gain_at_Kstar), inherit.aes = FALSE, size = 1.3) +
  annotate("text", x = ks$Kstar + c(6, -5), y = c(5.2, ks$gain_at_Kstar[2] + 0.8), hjust = c(0, 1), vjust = 0, size = 2.9, family = FONT, lineheight = 0.9,
           label = sprintf("frontier $%.0fM\npeak gain $%.0fM", ks$Kstar, ks$gain_at_Kstar)) +
  annotate("text", x = ks$Kstar[1] + 6, y = 1.6, hjust = 0, size = 2.6, family = FONT, colour = COL[1],
           label = "past the 0% frontier") +
  annotate("text", x = (ks$Kstar[2] + 400) / 2, y = 3.2, size = 2.6, family = FONT, colour = "grey30", lineheight = 0.9,
           label = "past\nboth") +
  annotate("segment", x = 0, xend = 150, y = YC, yend = YC, linewidth = 0.3, linetype = "22", colour = "grey55") +
  annotate("text", x = 4, y = YC - 0.5, hjust = 0, vjust = 1, size = 2.4, family = FONT, colour = "grey40",
           label = "axis compressed below \u2212$4M") +
  annotate("text", x = 286, y = -2.9, size = 2.9, family = FONT, lineheight = 0.9,
           label = sprintf("whole node\u2019s\nbenefit lost:\nabout \u2212$%.0fM", -loss)) +
  scale_x_continuous(expand = expansion(mult = c(0.03, 0))) +
  scale_y_continuous(trans = sq, breaks = c(-40, -20, 0, 10, 20), limits = c(loss - 2, 29), expand = expansion(mult = c(0, 0))) +
  labs(x = "Bundled corridor segment, capital cost ($M)",
       y = "Agency gain from bundling ($M)") +
  theme_tra() + theme(legend.position = c(0.03, 0.98), legend.justification = c(0, 1), legend.key.width = unit(18, "pt"))
# margin for cost growth (Section 5.3): largest segment, 0% in zone, that stays compliant after 20% cost growth
cg <- fread("out/frontier_cost_growth.csv")[abs(inzone_share) < 1e-9 & abs(cost_growth - 0.2) < 1e-9]
p2 <- p2 +
  annotate("segment", x = cg$K_max, xend = cg$K_max, y = 0, yend = cg$gain, linewidth = 0.4, linetype = "22", colour = "grey25") +
  annotate("point", x = cg$K_max, y = cg$gain, shape = 21, size = 1.6, fill = "white", colour = "grey15") +
  annotate("text", x = cg$K_max - 4, y = cg$gain + 3.4, hjust = 1, size = 2.6, family = FONT, lineheight = 0.9,
           label = sprintf("sized for 20%%\ncost growth: $%.0fM", cg$K_max))
p2 <- p2 + labs(title = "(a) Bundling a corridor segment")

## Manuscript Fig. 3b - compliance cliff as out-of-zone retail is added; solid = passes the OZ tests, dotted = fails
d <- fread("out/fig4_data.csv")
cl <- fread("out/fig4_cliffs.csv")
nm <- function(v) ifelse(grepl("parking", v, ignore.case = TRUE), "Parking + depot node (A3, A4)", "TOD residential node (A2)")
d[, node := nm(node)]; cl[, node := nm(node)]
lv <- c("Parking + depot node (A3, A4)", "TOD residential node (A2)")
seg <- rbindlist(lapply(lv, function(nd) { s <- d[node == nd]; k <- cl[node == nd]
  list(rbind(s[retail_cost < k$retail_cost, .(node, x = retail_cost, W, part = "pass")],
             data.table(node = nd, x = k$retail_cost, W = k$W_before, part = "pass")),
       rbind(data.table(node = nd, x = k$retail_cost, W = k$W_after, part = "fail"),
             s[retail_cost > k$retail_cost, .(node, x = retail_cost, W, part = "fail")])) |> rbindlist() }))
seg[, grp := paste(node, part)]
drops <- cl[, .(node, x = retail_cost, y0 = W_before, y1 = W_after)]
p3 <- ggplot(seg, aes(x, W, colour = node, group = grp)) +
  geom_segment(data = drops, aes(x = x, xend = x, y = y0, yend = y1, colour = node), inherit.aes = FALSE,
               linewidth = 0.4, linetype = "22") +
  geom_line(data = seg[part == "pass"], linewidth = 0.9) +
  geom_line(data = seg[part == "fail"], linewidth = 0.5, linetype = "11") +
  scale_colour_manual(values = setNames(COL[1:2], lv), guide = "none") +
  annotate("text", x = cl$retail_cost + c(-3, 3), y = c(8.0, 21.0), hjust = c(1, 0), size = 2.9, family = FONT, lineheight = 0.9,
           label = c(sprintf("fails tests\nat $%.1fM", cl$retail_cost[1]),
                     sprintf("fails tests at $%.1fM\n(later: investor\noverbuilds in the zone)", cl$retail_cost[2]))) +
  annotate("text", x = c(4, 4), y = c(-2.6, 13.4), hjust = 0, size = 2.9, family = FONT,
           colour = COL[1:2], lineheight = 0.9, label = c(lv[1], "TOD residential\nnode (A2)")) +
  annotate("segment", x = c(118, 118), xend = c(132, 132), y = c(11.5, 9.3), yend = c(11.5, 9.3),
           linewidth = c(0.9, 0.5), linetype = c("solid", "11"), colour = "grey20") +
  annotate("text", x = 135, y = c(11.5, 9.3), hjust = 0, size = 2.9, family = FONT,
           label = c("passes OZ tests", "fails them")) +
  scale_x_continuous(expand = expansion(mult = c(0.03, 0.02))) +
  scale_y_continuous(limits = c(-4, NA)) +
  labs(x = "Out-of-zone retail added, cost ($M)", y = "Agency value ($M)") +
  theme_tra()
p3 <- p3 + labs(title = "(b) Adding out-of-zone retail")
## Manuscript Fig. 3 - both cliffs side by side
p23 <- p2 + p3 + plot_layout(nrow = 1)
save_fig(p23, 3, 6.5, 3.4)
