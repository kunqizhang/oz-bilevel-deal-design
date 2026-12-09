# Bilevel model of Opportunity Zone deal design for transportation infrastructure

This folder has the R code and output for the numerical application in

> Zhang, K., Shaheen, Q.H., Beydoun, O., Cui, Q. *Can Opportunity Zones help pay for transit?.* Manuscript submitted to *Transportation Research Part A: Policy and Practice*.

The paper's formal statements and proofs (Appendix B) and computational details (Appendix C) are in its Online Appendix; Appendix A (notation) is in the paper.

The model is a Stackelberg (leader–follower) game:

- **Leader:** a public sponsor. It chooses which assets to place in an OZ-eligible special-purpose vehicle (SPV), the upfront ground-lease payment, any revenue share, and any corridor element the SPV must build.
- **Follower:** a Qualified Opportunity Fund (QOF) investor. It chooses development scale and whether to take part.

The investor's OZ benefit applies only if the SPV passes the 70% tangible-property test and the 50% gross-income test. This makes the follower's payoff discontinuous, so the follower's problem is solved by global grid search followed by local refinement.

All money amounts are in millions of US dollars, in nominal terms. Year 0 is the investment date, and the investor exits at year *T* = 10.

## Requirements

- R 4.3 or later (tested on R 4.3.3)
- Packages: `data.table`, `ggplot2`, `patchwork`
- The Liberation Sans font, used by `oz_figures.R` and `fig_schematic.py`. If it is missing, change `FONT` at the top of `oz_figures.R` and `font.family` in `fig_schematic.py`.
- A Cairo-enabled R build, needed to write the PDF and EPS figures (`cairo_pdf`, `cairo_ps`).

```r
install.packages(c("data.table", "ggplot2", "patchwork"))
```

## Files

| Script | Purpose |
|---|---|
| `oz_model.R` | Core model: parameters (`par0`), candidate assets (`urban_assets`), the cash-flow engine and OZ benefit (`deal_eval`), the follower's best response, the leader's evaluation (`leader_eval`), and the bundled corridor segment used for the dilution frontier (`corridor_bundle`). Every other script sources this file. |
| `oz_analysis.R` | Main analysis: flip band (Proposition 1), incidence under complete and private information (Proposition 2), corridor cross-subsidy and dilution frontier (Propositions 3–4), bundle enumeration, revenue shares (Proposition 6), leverage and TIFIA (Section 4.6), rural rules (Proposition 7) and Monte Carlo appreciation risk. Writes `out/results.rds` and one CSV per result table. |
| `oz_fig4.R` | Compliance-cliff experiment (Proposition 5): adds out-of-zone retail to a fixed node and to a scalable node. Writes `out/fig4_data.csv`. |
| `oz_sens.R` | One-way sensitivity (tornado) analysis, including the cost elasticity of scale; dilution-frontier variants; external-benefit (ω) sensitivity; investor-type scenarios (corporate investor; individual with a 10% state tax; mixed individual–corporate pool); ground-lease term variants; the deferral base; reserve payments in auctions; the margin for cost growth at the dilution frontier; and the external benefit at which the best revenue shares coincide. Writes `out/tornado.csv`, `out/frontier_kstar.csv`, `out/omega_sens.csv`, `out/hurdle_range.csv`, `out/investor_type.csv`, `out/lease_term.csv`, `out/deferral_base.csv`, `out/auction_reserve.csv`, `out/frontier_cost_growth.csv`, and `out/omega_breakeven.csv`. |
| `checks.R` | Numerical checks used in the text, such as the rural growth threshold ĝ in Eq. (B.33) of the Online Appendix (first-order and exact), and the sensitivity of the single-investor capture to the spread of investors' tax positions (Section 5.2). Prints to the console and writes `out/private_support.csv`. |
| `fig_schematic.py` | Draws Fig. 1 of the manuscript, a schematic of the deal structure (Python, matplotlib). Writes `out/Figure_1.png`, `.pdf` and `.eps`. |
| `oz_sympy_checks.py` | Symbolic (SymPy) checks of the key algebra in Online Appendix B: the payment-cost decomposition, the posted-payment and auction results, the compliance limits and frontiers, the revenue-share condition, the leverage derivative (Eq. B.32), the break-even yield decomposition, and the rural-rules derivative. Output is in `out/oz_sympy_checks_output.txt`. |
| `oz_station_overlay.py` | Counts 2027 Opportunity Zone tracts within half a mile of a rail transit stop (Introduction), using Treasury's designation list, the BTS National Transit Map stops, and Census TIGERweb tract boundaries, all queried online. Writes `out/oz2_tracts_near_rail.csv`. Requires pandas, openpyxl and requests. |
| `oz_figures.R` | Builds Figs. 2–3 of the manuscript from the saved output, in the style of recent *TR Part A* papers. |

## How to reproduce

Run the scripts from this folder, in this order:

```sh
Rscript oz_analysis.R    # about 4-5 minutes on a desktop computer
Rscript oz_fig4.R
Rscript oz_sens.R
Rscript oz_figures.R     # needs the output of the three scripts above
Rscript checks.R         # optional
python3 oz_sympy_checks.py   # optional; needs Python 3 and SymPy (pip install sympy)
python3 fig_schematic.py     # optional; draws Fig. 1 (needs matplotlib)
```

The scripts create the `out/` folder if needed. The random seed is fixed (`set.seed(20261203)`), so the Monte Carlo results can be reproduced exactly.

## Output (`out/`)

| File | Contents |
|---|---|
| `results.rds` | Every result table as a named R list |
| `flip.csv`, `flipg.csv` | Flip band by archetype, and benefit components by NOI growth (Proposition 1, Table 4, Fig. 2) |
| `incidence_full.csv`, `incidence_private.csv` | Sponsor capture under complete information, one bidder and *n* bidders (Proposition 2, Section 5.2) |
| `private_support.csv` | Capture with one privately informed investor when the investor's value of the benefit is uniform on [z₀, 1] times the full value, for z₀ = 0 (base case), 0.25 and 0.5 (Section 5.2; Online Appendix B.4) |
| `corridor.csv`, `corridor_ap.csv`, `frontier_kstar.csv`, `frontier_note.csv` | Corridor element without revenue and dilution frontier (Propositions 3–4, Section 5.3, Fig. 3a) |
| `bundles.csv`, `marginal.csv` | All 63 bundles and the marginal value of each asset (Proposition 5, Section 5.3) |
| `fig4_data.csv` | Compliance cliff (Proposition 5, Fig. 3b) |
| `fig4_cliffs.csv` | Exact retail cost at which each node first fails the tests (Fig. 3b, Section 5.3) |
| `share.csv` | Revenue share and sponsor value (Proposition 6, Table 5) |
| `leverage.csv` | Leverage and public-credit results (Sections 4.6 and 5.4); the TIFIA rate blends TIFIA on up to 49% of cost with 6.5% commercial debt on the rest, so it varies with loan-to-cost |
| `rural.csv`, `rural_vs_urban.csv` | Rural node under urban, step-up-only and full rural rules (Proposition 7, Section 5.4) |
| `mc_tod.csv`, `mc_apb.csv` | Monte Carlo appreciation risk at each deal's design scale and payment, with common random numbers across volatilities and Monte Carlo standard errors (Section 5.4, Online Appendix B.11) |
| `deferral_base.csv` | Payments, OZ capture and benefit with the deferral on equity only (base) and on equity plus the ground-lease payment |
| `auction_reserve.csv` | Expected revenue and capture with 2, 5 and 10 bidders, without and with the optimal reserve (Section 5.2; Online Appendix B.4) |
| `frontier_cost_growth.csv` | Largest bundled segment that stays compliant after 0%, 20% or 40% cost growth, and the agency's gain there (Section 5.3) |
| `omega_breakeven.csv` | Best revenue share with and without OZ treatment for external benefit ω from 0 to 10% (Section 5.4) |
| `tornado.csv` | One-way sensitivity (Section 5.4) |
| `hurdle_range.csv` | Payments with and without OZ treatment for investor required returns of 8–13% (Section 5.4) |
| `omega_sens.csv` | Sponsor value, best revenue share and best bundle for external benefit ω = 0, 5% and 10% (Section 5.4) |
| `investor_type.csv` | OZ capture and benefit by investor type: base individual, corporate, individual with a 10% state tax, and a mixed pool with half individual and half corporate equity (Section 5.4) |
| `lease_term.csv` | Payments, OZ capture and a_P for 10-, 30-, 50- and 99-year (base) lease terms (Section 5.4) |
| `Figure_1.*`, `Figure_2.*`, `Figure_3.*` | Figs. 1–3 of the manuscript, numbered as in the paper: vector `.pdf` and `.eps` for submission and `.png` (Fig. 1 at 600 dpi, Figs. 2–3 at 300 dpi). Fig. 1 is drawn by `fig_schematic.py`, Figs. 2–3 by `oz_figures.R` |
| `fig*.png` | Working diagnostic plots from `oz_analysis.R`, `oz_fig4.R` and `oz_sens.R`. These are not in the paper. |
| `run_log.txt`, `sens_log.txt` | Console logs |

## Key parameters

The parameters are set in `par0` in `oz_model.R`:

- **Tax:** a 23.8% capital-gains rate (20% plus the 3.8% net investment income tax) and a 28.8% depreciation-recapture rate.
- **Depreciation:** straight-line over 39 years for nonresidential buildings and 27.5 years for the residential parcel (A2). In the rural case, 80% of the $30 million warehouse purchase is the building, which is depreciated; the substantial-improvement threshold applies to the building's basis.
- **OZ 2.0 rules:** a five-year rolling deferral; a 10% basis step-up, or 30% for qualified rural funds; and exclusion of appreciation after ten years.
- **Required returns:** the investor's after-tax required return is 9%, and the public discount rate is 4.5%.
- **Financing:** senior debt covers 55% of cost at 6.5%, or about 5.45% in the TIFIA-blended case (a TIFIA loan for 49% of cost at the 30-year Treasury rate of about 5.32%, the rest at 6.5%).
- **Market and costs:** exit cap rates are 5.25–7.5% by asset, and the P3 delivery saving is 10%.
- **Scale:** development cost of a scalable parcel rises as k·m^ψ with ψ = 1.25 (`psi`); `oz_sens.R` varies it from 1.15 to 1.6, spanning the height elasticities of construction cost estimated by Ahlfeldt and McMillen (2018) for low-rise and tall buildings.
- **Deferral base:** the ground-lease payment is paid outside the QOF, so the deferral applies to equity only (`defer_P0 = FALSE`); `oz_sens.R` reports the alternative in which it is funded through the QOF.

Section 5.1 of the manuscript gives the sources and reasons for each value.

## Notes

- The follower's problem is solved by a 12-point grid per scalable asset on [0.5, 1.6], followed by bounded L-BFGS-B refinement from both the best grid point and the unconstrained optimum. A purely local search misses compliant optima, because the compliance indicator makes the objective discontinuous.
- The ground-lease payment counts toward the 70% test, so the sponsor's complete-information payment is found by fixed-point iteration, with a tolerance of 1e-4 (bisection fallback described below).
- The dilution frontier is found by bisection on segment size, with 25 iterations. Both `oz_analysis.R` and `oz_sens.R` build the bundled segment with `corridor_bundle()` in `oz_model.R`.
- The compliance cliffs in `oz_fig4.R` are found by bisection inside fixed brackets; the script stops if a bracket does not contain the cliff.
- The external-benefit term ω applies to private development only. Corridor infrastructure (the bundled segment and the stand-alone bridge archetype) is excluded, because its public benefits arise however it is financed (`is_infra()` in `oz_model.R`).
- The prepaid ground-lease payment is deducted evenly over `lease_term` years (base case 99, a typical public ground lease; 10 reproduces deduction over the holding period). Because the lease outlasts the hold, the undeducted balance at exit is added to the investor's basis, which lowers the taxable gain without OZ treatment and has no value with it.
- If the fixed-point iteration for the payment overshoots near a compliance threshold, leaving the investor below break-even, the payment is reset by bisection to the largest value at which the investor still breaks even.
