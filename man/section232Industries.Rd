\name{section232Industries}
\alias{section232Industries}
\docType{data}
\title{Steel and aluminum purchases by 33 U.S. industries, 2018 to 2021}
\description{
How much of manufacturers' spending on steel and aluminum went to imports
covered by Section 232 tariffs? These are the downstream industries in the
U.S. International Trade Commission (USITC) model. Each industry can buy
domestic metal, covered imports and uncovered imports.
}
\usage{section232Industries}
\format{
A data frame with 132 rows and 10 columns. Each industry appears once per
year in the order used by the Commission. Monetary values are in thousands
of current U.S. dollars.
\describe{
  \item{industry}{Industry identifier in the USITC notebooks (Inames).
  Code 336300 combines NAICS 336330 and 336340.}
  \item{elasticity}{Elasticity of substitution between domestic and
  imported varieties of the industry's finished product (sigmad).}
  \item{steel_dom}{Purchases of domestic steel (vds0).}
  \item{steel_imp}{Purchases of imported steel before the split by
  tariff coverage (import vector in vis0).}
  \item{alum_dom}{Purchases of domestic aluminum (vda0).}
  \item{alum_imp}{Purchases of imported aluminum before the split by
  tariff coverage (import vector in via0).}
  \item{output}{Domestic production of the downstream product (vd0).}
  \item{exports}{Exports of the downstream product (vde0).}
  \item{imports}{Imports of the downstream product (vi0).}
  \item{Year}{Calendar year of the model inputs, 2018 through 2021.}
}}
\details{
The example divides covered import purchases by total purchases of each
metal in 2018. It uses the coverage fractions from \code{section232}.
The Commission allocates the same fraction of each industry's metal
imports to covered sources and treats those purchases as including duty.

Covered imports account for 9.42 percent of steel spending and 11.11
percent of aluminum spending in these industries. The national example
in \code{section232} gives covered imports more weight because it uses
national totals and treats import values as producer receipts.

For each downstream industry, domestic sales in the U.S. equal
\code{output - exports}. The elasticity describes competition for these
sales. The elasticities for switching among metal suppliers are separate.
}
\source{
\insertCite{USITC2023section232;textual}{trade}, Appendix F and the
\href{https://www.usitc.gov/data/index.htm}{March 2023 model release}.
See sections 2 through 4 of the annual notebooks in the
\code{232 model} folder and the
\href{https://www.usitc.gov/publications/332/other/code_and_release_data.pdf}{release notes}.
}
\seealso{
\code{\link{section232}} for national values in millions of dollars and
the \href{https://oligopod.github.io/vertical/articles/section232-industries.html}{33-industry example in vertical}
for the price and output calculations.
}
\references{\insertAllCited{}}
\examples{
data(section232Industries)
data(section232)
x <- subset(section232Industries, Year == 2018)
domestic <- c(Steel = sum(x$steel_dom), Aluminum = sum(x$alum_dom))
imported <- c(Steel = sum(x$steel_imp), Aluminum = sum(x$alum_imp))
coverage <- setNames(section232$covered, section232$metal)
covered <- imported * coverage[names(imported)]
round(100 * covered / (domestic + imported), 2)
}
\keyword{datasets}
