suppressPackageStartupMessages({ library(ggplot2); library(data.table) })
source("oz_model.R"); U <- urban_assets
th <- theme_minimal(base_size = 11) + theme(legend.position = "bottom")
scales <- seq(0, 4, by = 0.1)
run <- function(node_ids, label) rbindlist(lapply(scales, function(z) {
  A <- U; A$k[A$id == "B2"] <- 45 * z + 1e-9; A$land[A$id == "B2"] <- 8 * z
  x <- as.integer(A$id %in% c(node_ids, "B2"))
  L <- leader_eval(A, x)
  data.table(node = label, retail_cost = 53 * z, W = L$W, compliant = L$compliant,
             prop = L$prop_ratio, inc = L$inc_ratio, m2 = L$m2, B = L$B)
}))
d <- rbind(run(c("A3","A4"), "Fixed node: parking + depot (no density lever)"),
           run(c("A2"), "Scalable node: TOD residential parcel"))
fwrite(d, "out/fig4_data.csv")
p <- ggplot(d, aes(retail_cost, W, colour = node)) + geom_line(linewidth = 1) +
  geom_point(aes(shape = compliant), size = 1.6) + scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 4)) + th +
  labs(x = "Out-of-zone retail added to the SPV, cost ($M)", y = "Agency value W ($M)", colour = NULL,
       shape = "QOZB-compliant", title = "Bigger bundles can be worse: the compliance cliff") +
  guides(colour = guide_legend(nrow = 2))
ggsave("out/fig4_bundle_cliff.png", p, width = 7.5, height = 4.8, dpi = 160)
print(d[retail_cost %in% c(0, 53, 106, 159, 212)])
print(d[, .SD[which.max(W)], by = node])
print(d[, .(first_fail = min(retail_cost[!compliant])), by = node])

# exact cliff locations (retail cost at which the SPV first fails the tests), by bisection on the retail scale
cliff <- function(node_ids, label, lo, hi) {
  f <- function(z) { A <- U; A$k[A$id == "B2"] <- 45 * z + 1e-9; A$land[A$id == "B2"] <- 8 * z
    leader_eval(A, as.integer(A$id %in% c(node_ids, "B2"))) }
  stopifnot(f(lo)$compliant, !f(hi)$compliant)    # the bracket must contain the cliff
  for (i in 1:30) { mid <- (lo + hi) / 2; if (f(mid)$compliant) lo <- mid else hi <- mid }
  data.table(node = label, retail_cost = 53 * lo, W_before = f(lo)$W, W_after = f(hi)$W) }
cl <- rbind(cliff(c("A3","A4"), "Fixed node: parking + depot (no density lever)", 0.8, 0.9),
            cliff(c("A2"), "Scalable node: TOD residential parcel", 1.5, 1.6))
print(cl); fwrite(cl, "out/fig4_cliffs.csv")
