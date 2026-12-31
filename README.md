# trade

How much of a tariff do buyers pay? How much do sellers absorb, and what
happens to domestic competitors? Use `trade` with a market fitted in
[antitrust](https://oligopod.github.io/antitrust/) to compare tariffs,
import quotas, subsidies and mergers.

## Installation

Run this in a fresh R session.

```r
install.packages("trade", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

## Who pays a 25% tariff?

Suppose the two OTHER categories in a six-product beer market are
imports. Start with no duty and keep ownership fixed. Buyers can switch
beers, but total sales stay at 100 units.

A 25% duty on the seller’s price is 20% of the price the buyer pays.
Use `tariff_rate()` to convert the rate once. Then let all firms set
prices again.

```r
library(trade)
b <- antitrust::beer
imports <- b$product %in% c("OTHER-LITE", "OTHER-REG")
fit <- with(b, antitrust::calibrate("logit", "bertrand", prices = prices,
  shares = shares, margins = margins, ownerPre = ownerPre,
  labels = product, insideSize = 100))
duty <- as_trade_fit(fit)
taxed <- simulate(duty, tariffPost = tariff_rate(.25) * imports)
before <- tariff_accounts(taxed, pre = TRUE)
after <- tariff_accounts(taxed)
data.frame(product = after$product,
  buyerPricePct = round(100 * calcPriceDelta(taxed), 2),
  sellerNetPct = round(100 * ((1 - after$tau) * after$price / before$price - 1), 2),
  row.names = NULL)
```

Buyers pay **14.4% more** for OTHER-LITE and its seller receives **8.5%
less** per unit after duty. Those percentages use the original price.
The duty applies to the new seller price. As buyers switch to domestic
beers, Miller raises both prices by about 4%. When buyers can also
choose no beer, the example in `bertrand_tariff()` predicts only about
1% for Miller. That fit estimates that 40% of potential buyers initially
choose no beer.

[Follow prices, profits and government receipts](vignettes/Reference.Rmd)

## Compare with a real tariff

In 2018 the United States imposed duties of 25% on steel and 10% on
aluminum. The example predicts a 27.1% fall in covered steel imports.
The US International Trade Commission estimated 23.7%. Domestic prices
stay fixed in the example because producers charge a constant markup
over constant costs.

In the [Armington model](https://oligopod.github.io/trade/reference/armington.html),
buyers distinguish steel by origin, following [Armington (1969)](https://doi.org/10.2307/3866403).
We keep CES demand and give each source a constant-elasticity supply
schedule. The model predicts a 1.01% gain in domestic steel output.
Letting manufacturers adjust metal spending and using the Commission's
industry purchases raises it to 2.17%, matching the published estimate.

From the fitted 2018 market, cutting the steel duty from 25% to 10%
raises covered import quantities by 19.90% and reduces domestic
quantities by 0.90% with fixed producer prices. With the same demand and
the Commission's supply elasticities, Armington predicts a 17.94% increase
in covered imports and a 0.57% decline in domestic output.

These predictions use the supply response to producer prices. To measure
producer surplus, `trade` additionally assumes that sellers take prices
as given and that inverse supply measures marginal cost.

[Explore the Section 232 data and calculations](https://oligopod.github.io/trade/reference/section232.html)

[Explore purchases by 33 downstream industries](https://oligopod.github.io/trade/reference/section232Industries.html)

[Work through the steel duty cut](https://oligopod.github.io/trade/articles/Reference.html#lower-an-existing-steel-tariff)

[Compare both supply assumptions with the USITC estimates](https://oligopod.github.io/trade/articles/section232-supply.html)

## Check the results

Use `calcDiagnostics(fit)` to compare fitted and reported margins.
Run `checkEquilibrium(taxed, level = "full")` to check the pricing
conditions before and after the tariff. A solution can satisfy those
conditions even when the model fits observed margins poorly.

[Model equations](https://github.com/oligopod/trade/blob/master/doc/tariff_game_math.md) · [Reuse a fitted market](https://github.com/oligopod/trade/blob/master/doc/tariff_game_reuse.md)

## Explore further

- [Replace a tariff with an import quota](vignettes/quotas.Rmd)
- [Let firms choose quantities instead of prices](vignettes/cournot-tariffs.Rmd)
- [Explore a policy in the interactive app](https://oligopod.github.io/competitiontoolbox/)

[Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/trade/issues/new?template=bug_report.yml)
