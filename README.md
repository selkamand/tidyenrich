
<!-- README.md is generated from README.Rmd. Please edit that file -->

# tidyenrich

<!-- badges: start -->

<!-- badges: end -->

The tidyenrich R package computes enrichments from the results of
dplyr::count, supporting grouping variables

## Installation

You can install the development version of tidyenrich like so:

``` r
if (!require("remotes"))
    install.packages("remotes")

remotes::install_github("selkamand/tidyenrich")
```

## Quick start

``` r
library(tidyenrich)

# Start with a tidy dataset
titanic <- load_titanic_data()

# Run Fisher Test
enrichments <- tidyenrich(data = titanic, col_group = "Survived", col_features = c("Age", "Sex"))
enrichments
#>   element      p.value odds_ratio conf_level conf.int.lower conf.int.upper
#> 1     Age 1.233820e-05 2.40914890       0.95     1.60553639      3.6219766
#> 2     Sex 2.690694e-96 0.09869816       0.95     0.07734453      0.1253659
#>   null.value alternative                              odds_ratio_explained
#> 1          1   two.sided  OR: The increase in odds of [Died] given [Adult]
#> 2          1   two.sided OR: The increase in odds of [Died] given [Female]
#>                                                                                                                                                                                                                                                                             p.value_explained
#> 1 Assuming there is no association between [Survived] and [Age] (odds ratio = 1), the p-value is the probability of obtaining, among contingency tables with the same row and column totals, a table at least as incompatible with no association as the observed table, in either direction.
#> 2 Assuming there is no association between [Survived] and [Sex] (odds ratio = 1), the p-value is the probability of obtaining, among contingency tables with the same row and column totals, a table at least as incompatible with no association as the observed table, in either direction.
#>            fdr    group n_missing_group n_missing_feature group_numerator
#> 1 1.233820e-05 Survived               0                 0            Died
#> 2 5.381387e-96 Survived               0                 0            Died
#>   group_denominator feature_numerator feature_denominator feature tally_a
#> 1          Survived             Adult               Child     Age    1438
#> 2          Survived            Female                Male     Sex     126
#>   tally_b tally_c tally_d             a            b                 c
#> 1      52     654      57  Died & Adult Died & Child  Survived & Adult
#> 2    1364     344     367 Died & Female  Died & Male Survived & Female
#>                  d
#> 1 Survived & Child
#> 2  Survived & Male

# Visualise as forest plot
plot_forest(enrichments)
```

<img src="man/figures/README-example-1.png" width="100%" />
