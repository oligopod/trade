# trade 0.9.1.9025

- Require portfolio pricing that accounts for a binding quota on a sibling product.

# trade 0.9.1.9023

- Models now match named exit masks and policy changes to fitted labels.
  Check a proposed path before solving with `antitrust::validate_counterfactual()`.
  Use `antitrust::model_capabilities()` to distinguish standard, promoted
  accounting and competitive supply fits.

# trade 0.9.1.9022

- Logit and CES monopolistic competition now preserve observed sales when
  market elasticity identifies the outside share.

# trade 0.9.1.9020

- Armington accepts expenditure shares and total spending or quantities.
  Supply CES parameters with `specify()`, recover supply elasticities from
  gross margins, or use an explicit auxiliary CES pricing assumption to
  recover substitution from marginal-cost margins.
- Quantity-based Bertrand calibration returns `TariffCESALM` or
  `TariffLogitALM`. Both inherit the corresponding standard tariff class.
  Monopolistic competition inherits the same tariff slots and keeps its
  own pricing rules. Use `is()` for checks that include subclasses.
- Converting an all-inside CES monopolistic competition fit promoted from
  `antitrust` to Armington now accepts its missing outside-good coefficient.

# trade 0.9.1.9019

- BLP bargaining excludes withdrawn products from the payment equations.
  Bargaining fits accept a vector of bargaining powers in policy steps.
  Differentiated input comparisons report buyer surplus with the correct
  sign and distinguish input prices from output prices.

- Tariff AIDS now reports budget-share stationarity and price consistency
  checks for calibrated models, solved scenarios and paths.

- All four tariff BLP models support product and market comparisons and
  named quality shocks. Standard paths retain original demand for baseline
  comparisons. Auction and bargaining BLP welfare is unavailable when the
  installed antitrust version would apply a scalar Logit method.

- Cournot product exit now removes output at every plant, including on
  resumed paths. Plant-specific product masks and capacity limits can be
  set with counterfactual(). Log-linear demand rejects product shutdown
  because inverse demand is undefined at zero output.

# trade 0.9.1.9018

- Monopolistic competition determines the inside share from market totals.
  Rounding the sum of product shares could introduce a spurious outside
  good and change purchases after a switch to a second-score auction.
- CES bargaining with observed prices now explains why an outside-good
  normalization is unavailable before attempting to solve the model.

# trade 0.9.1.9017

- `respecify()` now switches between Armington and either standard CES
  monopolistic competition or Bertrand in fixed-spending markets without
  an outside good. Supply one elasticity per source when entering Armington.
  Buyer prices, quantities, tariffs and ownership carry over. Each model
  implies its own marginal costs.

# trade 0.9.1.9016

- `respecify()` preserves fitted purchases when changing conduct in
  CES markets without an outside good and in Logit auction and bargaining
  examples. Supply `insideSize` when fitting a market from shares.
- The transition list excludes promotion-only tariff games. Change
  conduct on the original fit before adding tariffs to those games.

# trade 0.9.1.9015

- Inspect Armington fits and policy outcomes with `getParms()`,
  `calcSlopes()`, `calcDiagnostics()`, `hhi()`, ownership readers and
  `plot()`. Baseline fits also support elasticities and diversion.
  Market totals are available for quantities and revenues.
- Armington revenue diversion now values diverted units at prevailing
  prices, consistent with CES in antitrust. Earlier versions included
  the price change on units still sold. Quantity diversion and simulated
  equilibria are unchanged.

# trade 0.9.1.9014

- Use `armington()` or `calibrate("ces", "armington", ...)` to compare
  source-specific constant-elasticity supply schedules with strategic pricing.
  Simulate duties, quotas, capacity limits, entry, exit, quality, mergers
  and efficiencies, individually or in sequence.
- Compare the Section 232 estimates over 2018–21 and see how much of
  an import duty buyers pay under alternative models in all four guides.

# trade 0.9.1.9013

- Add `section232Industries`, the annual purchases and production data
  for the 33 downstream industries in the USITC's Section 232 model.

# trade 0.9.1.9012

- Explain why fixed spending understates the steel output response and why
  two differences offset each other for aluminum in the Section 232 guide.

# trade 0.9.1.9011

- Compare fixed producer prices with upward-sloping supply in a worked
  Section 232 example using the USITC's steel and aluminum elasticities.
  The example leaves the package models unchanged.

# trade 0.9.1.9010

- Accept statutory ad valorem rates through `counterfactual(duty = ...)`
  and `add_step(..., duty = ...)`. The `tariff` argument still accepts
  fractions of the buyer price.
- Label product summary changes as relative changes in quantity or revenue
  shares, or as level changes when requested. Print detailed results to three
  decimal places by default.

# trade 0.9.1.9009

- Reject unknown standard-route simulation options. Merge partial solver
  controls with the fitted or class defaults. Require antitrust 1.0.1.9031
  for argument checking when resuming a counterfactual path.
- Require explicit zeroes for duty-free entries in supplied tariff vectors
  and matrices. Unlimited quotas still accept `Inf` or `NA`.
- Compare second-score auction and Logit and CES bargaining tariff results.
- Report baseline Cournot price and quantity discrepancies separately from
  solver convergence. Improve price-length errors and correct the calibration
  diagnostics example.

# trade 0.9.1.9008

- Include the rents from free quota licenses in producer surplus and policy
  welfare, using solved margins from antitrust 1.0.1.9030.

# trade 0.9.1.9007

- Use `pre = TRUE` for the state immediately before a counterfactual step and
  `pre = FALSE` for its outcome. Existing defaults are unchanged.

# trade 0.9.1.9005

- Require antitrust 1.0.1.9009 for CES Cournot simulations. Check the
  quantity incentives at each stage using the current expenditure shares.

# trade 0.9.1.9004

- Allow product repositioning alongside entry, exit, mergers and tariffs
  in ordinary fitted tariff games. Native role games remain excluded.

# trade 0.9.1.9003

- Require the corrected Logit Cournot solver for combined merger and tariff
  simulations. Explain the sensitivity to an inside reference product.

# trade 0.9.1.9002

- Preserve fit metadata across both tariff promotion routes.
- Remove the retired application files from `inst/trade_shiny`. The deprecated `trade_shiny()` still warns. Use `competitiontoolbox::ct_shiny()` for the interface.

# trade 0.9.1.9001

- Add `compare()` for final predictions and within-model counterfactual changes.

# trade 0.9.1

- Report verification and default-route capabilities. Check tariff Cournot plant conditions including binding capacity and zero output.
- Re-export `calibrate_model()` and `specify_model()` for specification-based dispatch. Saved update calls use `trade::calibrate()`.

- `as_trade_fit()` now defaults to `TariffGameFit` for supported output tariff games. Merge firms and change tariffs in one proposal. Nonzero baseline duties require explicit cost and margin bases. For differentiated Bertrand, `calcMC()` now reports physical costs. Use `route = "standard"` to retain the previous wrapper where available.
- `supportedModels()` lists available routes and counterfactual capabilities for default promotion.
- Re-export the antitrust proposal constructors directly. Convert statutory duties once with `tariff_rate()`.

- Clarify quota units and unlimited quotas. Verify consumer and total welfare for unit-elastic Cournot tariffs.
- `trade_shiny()` now warns without launching the GUI. Run `competitiontoolbox::ct_shiny()` directly. The graphical interface is installed separately.

- Product summaries now label revenue levels `revenuePre` and `revenuePost` when both `levels` and `revenue` are true. Quantity and share labels are unchanged.
- Calibrate multiproduct Cournot demand and plant costs with the supplied solver controls. Calibration now stops if the optimizer fails.
- Reuse unchanged baseline solutions and solve eligible monopolistic competition margin equations analytically.
- Reconcile producer profit and government receipts across tariff models. Cournot summaries report total profit changes even when joint plant costs prevent a domestic and foreign split.
- Accept missing or infinite quotas as unlimited and reject negative quotas. Report AIDS price changes in currency units when requested.
- Compare tariffs, quotas and Cournot competition on the antitrust beer market. The tariff guide also covers a strategic core and an importing fringe.
- Use calcPriceDelta() on TariffGameFit results, including step-specific baselines and quantity-weighted price indices.
- Check retained profits, tariff wedges and quota complementarity with `checkEquilibrium()` from antitrust 1.0.1.
- Carry CES expenditure shares through demand translation and verify them at the target outside price.
- Use retained revenue and effective costs for synthetic tariff residuals and distinguish failed checks from unavailable ones.

# trade 0.9.0

- Add a self-contained tariff accounting example and the shared compatible-cohort installer.
- Forward the deprecated trade_shiny() launcher to the optional compatible competitiontoolbox interface, with actionable installation help when unavailable.
- Separate fitted structural markets from tariff, quota and ownership counterfactuals.
- Represent tariff revenue retention separately from physical costs and correct imported/domestic summary classification.
- Reuse public coordination multipliers for Stackelberg synthetic markets.

# trade 0.8.9.9001

- Admit only standard output Logit `auction2nd` to the explicit
  `TariffGameFit` effective-cost/net-revenue contract.
- Translate proportional effective tariff changes to additive `kappa` shocks
  only for `Auction2ndLogit`; retain the existing proportional convention for
  Bertrand, Cournot, and MonCom.
- Correct the legacy `Tariff2ndLogit` recalc ordering so the converted level
  cost shock is stored before `mcPost` and post-price calculation.
- Retain physical-cost, quantity, margin, and public auction-CV accounting;
  no auction FOC is copied into mergerBayes.
