# Cell Suppression with Double Coding and Difference Cells

A wrapper for cell suppression when data contain two alternative
classifications of the same variable. The function supports simultaneous
protection of tables based on both classifications, with optional
prioritization and special handling of difference cells.

## Usage

``` r
suppress_double(
  data,
  formula,
  suppress_fun = SuppressDominantCells,
  double_vars = NULL,
  double_priority = 0,
  use_diff_groups = FALSE,
  remove_diff_vars = TRUE,
  total = "Total",
  suppressed_data = NULL,
  via_AdditionalSuppression = FALSE,
  ...,
  candidates = GetDefault(suppress_fun, "candidates"),
  output = "publish"
)
```

## Arguments

- data:

  The input data to be processed by `suppress_fun`.

- formula:

  A formula or a named list of formulas, as in
  [`GaussSuppressionFromData()`](https://statisticsnorway.github.io/ssb-gausssuppression/reference/GaussSuppressionFromData.md),
  but using the variable names defined in `double_vars` instead of the
  original classification variables.

- suppress_fun:

  The suppression function to be used. Defaults to
  [`SuppressDominantCells()`](https://statisticsnorway.github.io/ssb-gausssuppression/reference/SuppressDominantCells.md).

- double_vars:

  A named list specifying pairs of variables representing alternative
  classifications. For example,
  `list(nace_2 = c("nace_2_A", "nace_2_B"), nace_3 = c("nace_3_A", "nace_3_B"))`.
  The list names (`nace_2` and `nace_3`) are used in `formula`, while
  the corresponding variables must exist in `data`.

- double_priority:

  Controls prioritization between the two classifications and allows
  special processing modes. Possible values are:

  - `0`: Only difference cells are given lower priority.

  - `1`: The first classification is prioritized.

  - `2`: The second classification is prioritized.

  - `-1`: Process only the first classification.

  - `-2`: Process only the second classification.

  - `-9`: Process without prioritization, primarily for testing.

- use_diff_groups:

  Controls whether difference cells are generated and included in the
  suppression process. Possible values are:

  - `FALSE`: Do not generate difference cells.

  - `TRUE`: Generate basic difference cells.

  - `"extra"`: Also generate additional difference cells when found.

  Difference cells are generated using
  [`SSBtools::data_diff_groups()`](https://statisticsnorway.github.io/ssb-ssbtools/reference/data_diff_groups.html).
  The value `"extra"` corresponds to `diff_extra = TRUE` in that
  function.

- remove_diff_vars:

  Logical. If `TRUE` (the default), generated difference-group variables
  are removed from the ordinary data frame output. If `FALSE`, these
  variables are retained. Some difference-group variable names may
  appear unintuitive because different names for variables representing
  identical groupings are avoided.

- total:

  As the `total` parameter in
  [`SSBtools::ModelMatrix()`](https://statisticsnorway.github.io/ssb-ssbtools/reference/ModelMatrix.html).
  Included as a formal argument because new difference variables may be
  generated, inheriting total codes from corresponding existing
  variables.

- suppressed_data:

  Output containing previously suppressed cells. Intended for use when
  tables based on either the first or the second classification have
  already been published (see Details).

- via_AdditionalSuppression:

  Logical. Whether to use
  [`AdditionalSuppression()`](https://statisticsnorway.github.io/ssb-gausssuppression/reference/AdditionalSuppression.md)
  when `suppressed_data` is specified. The default is `FALSE`, meaning
  that a specialized internal function is used instead (see Details).

- ...:

  Additional arguments passed to `suppress_fun`.

- candidates:

  As the `candidates` parameter in
  [`GaussSuppressionFromData()`](https://statisticsnorway.github.io/ssb-gausssuppression/reference/GaussSuppressionFromData.md).
  Included as a formal argument because candidate ordering is modified
  according to `double_priority`.

- output:

  As the `output` parameter in
  [`GaussSuppressionFromData()`](https://statisticsnorway.github.io/ssb-gausssuppression/reference/GaussSuppressionFromData.md).
  In addition, `"double"` can be specified to return a list containing
  separate outputs for the two classifications, along with difference
  cells when `remove_diff_vars = FALSE`

## Value

The suppression result as specified by `output`.

## Details

The function was developed with Eurostat's requirements for double
reporting during the revision of the Statistical Classification of
Economic Activities (NACE) in mind.

**Handling previously suppressed cells**

The `suppressed_data` parameter corresponds to the `suppressedData`
parameter in
[`AdditionalSuppression()`](https://statisticsnorway.github.io/ssb-gausssuppression/reference/AdditionalSuppression.md).
The reason for not using
[`AdditionalSuppression()`](https://statisticsnorway.github.io/ssb-gausssuppression/reference/AdditionalSuppression.md)
by default is related to the singleton methods described in
[`SSBtools::NumSingleton()`](https://statisticsnorway.github.io/ssb-ssbtools/reference/NumSingleton.html).
When previously secondary suppressed cells are treated as primary
suppressed cells, unnecessary additional secondary suppressions may
occur. This is because protection may be applied to prevent a singleton
contributor from inferring a secondary cell that was only included to
protect that same contributor.

Instead, a specialized internal function is used, in which cells
suppressed in `suppressed_data` are treated as hidden cells in the
algorithm. Treating these cells as hidden is considered appropriate in
this context because the primary suppressed cells are identified again
through the usual calculations. This assumes that the input data and
parameter settings are exactly the same as those used to produce
`suppressed_data`.

Note that the internal use of `hidden` means that the `hidden` parameter
cannot be specified separately in `suppress_double()`.

The functionality associated with `suppressed_data` is considered
experimental. In particular, the `via_AdditionalSuppression` parameter
may be removed in a future version.

## Examples

``` r

# First, generate example data to be used below 
a <- SSBtoolsData("magnitude1")
k <- c("50.1", "50.2", "70.1", "70.2")
b <- data.frame(nace_3_A = c(k, k), nace_3_B = c(k, k))
b[5:8, 2] <- b[c(6, 5, 8, 5), 2]
b$nace_2_A <- substr(b[[1]], 1, 2)
b$nace_2_B <- substr(b[[2]], 1, 2)
set.seed(559)
d <- cbind(a, b[sample.int(8, 40, replace = TRUE, prob = 8:1), ])
d$id <- paste0("id_", 1:40)
rownames(d) <- NULL


# In this first example, no primary suppressed cells are visible in the output.
# Only difference cells are primary suppressed, but these are not shown
# in the default output (remove_diff_vars = TRUE).
suppress_double(d, numVar = "value", formula = ~nace_2 * eu + nace_3 + geo,
                contributorVar = "id", pPercent = 5,
                double_vars = list(nace_2 = c("nace_2_A", "nace_2_B"),
                                   nace_3 = c("nace_3_A", "nace_3_B")),
                double_priority = 1,
                use_diff_groups = TRUE)
#> [preAggregate 40*14->40*11]
#> [extraAggregate 40*11->18*11] Checking .....
#> GaussSuppression_numttHTT: ........................
#>    nace_3_A      geo nace_3_B freq value primary suppressed
#> 1     Total    Total    Total   40 924.6   FALSE      FALSE
#> 2        50    Total    Total   22 448.5   FALSE      FALSE
#> 3        70    Total    Total   18 476.1   FALSE      FALSE
#> 4     Total       EU    Total   32 850.4   FALSE      FALSE
#> 5     Total    nonEU    Total    8  74.2   FALSE      FALSE
#> 6      50.1    Total    Total   12 235.5   FALSE      FALSE
#> 7      50.2    Total    Total   10 213.0   FALSE      FALSE
#> 8      70.1    Total    Total    8 168.3   FALSE      FALSE
#> 9      70.2    Total    Total   10 307.8   FALSE      FALSE
#> 10    Total  Iceland    Total    8  74.2   FALSE      FALSE
#> 11    Total Portugal    Total   16 325.0   FALSE      FALSE
#> 12    Total    Spain    Total   16 525.4   FALSE      FALSE
#> 13    Total    Total       50   24 548.9   FALSE       TRUE
#> 14    Total    Total       70   16 375.7   FALSE       TRUE
#> 15    Total    Total     50.1   13 205.0   FALSE       TRUE
#> 16    Total    Total     50.2   11 343.9   FALSE      FALSE
#> 17    Total    Total     70.1    5  56.2   FALSE       TRUE
#> 18    Total    Total     70.2   11 319.5   FALSE      FALSE
#> 19       50       EU    Total   18 403.7   FALSE      FALSE
#> 20       50    nonEU    Total    4  44.8   FALSE      FALSE
#> 21       70       EU    Total   14 446.7   FALSE      FALSE
#> 22       70    nonEU    Total    4  29.4   FALSE      FALSE
#> 23    Total       EU       50   20 504.1   FALSE       TRUE
#> 24    Total       EU       70   12 346.3   FALSE       TRUE
#> 25    Total    nonEU       50    4  44.8   FALSE      FALSE
#> 26    Total    nonEU       70    4  29.4   FALSE      FALSE


# Define eight combinations of parameters
arg <- data.frame(
  use_diff_groups = I(rep(list(TRUE), 8)),
  double_priority = 1,
  remove_diff_vars = TRUE,
  output = "publish"
)

arg$output[4:5] <- "double"
arg$use_diff_groups[c(1, 6)] <- list(FALSE, FALSE)
arg$use_diff_groups[[3]] <- "extra"
arg$double_priority[5] <- 2
arg$remove_diff_vars[4:8] <- FALSE
arg$use_diff_groups[[8]] <- "extra"

# Run suppression with the different parameter combinations
output <- vector("list", nrow(arg))

for (i in seq_along(output)) {
  output[[i]] <- suppress_double(
    data = d,
    numVar = "value",
    formula = ~nace_2 * geo + nace_3 * eu,
    contributorVar = "company",
    k = c(80, 99),
    double_vars = list(
      nace_2 = c("nace_2_A", "nace_2_B"),
      nace_3 = c("nace_3_A", "nace_3_B")
    ),
    double_priority = arg$double_priority[i],
    remove_diff_vars = arg$remove_diff_vars[i],
    use_diff_groups = arg$use_diff_groups[[i]],
    output = arg$output[i]
  )
}
#> [preAggregate 40*11->31*9]
#> [extraAggregate 31*9->18*9] Checking .....
#> GaussSuppression_numttHTT: ..........::::::::::::::::
#> [preAggregate 40*14->31*11]
#> [extraAggregate 31*11->18*11] Checking .....
#> GaussSuppression_numttHTT: ..........::::::::::::::::
#> [preAggregate 40*16->31*13]
#> [extraAggregate 31*13->18*13] Checking .....
#> GaussSuppression_numttHTT: ..........::::::::::::::::
#> [preAggregate 40*14->31*11]
#> [extraAggregate 31*11->18*11] Checking .....
#> GaussSuppression_numttHTT: ..........::::::::::::::::
#> [preAggregate 40*14->31*11]
#> [extraAggregate 31*11->18*11] Checking .....
#> GaussSuppression_numttHTT: ...........:::::::::::::::
#> [preAggregate 40*11->31*9]
#> [extraAggregate 31*9->18*9] Checking .....
#> GaussSuppression_numttHTT: ..........::::::::::::::::
#> [preAggregate 40*14->31*11]
#> [extraAggregate 31*11->18*11] Checking .....
#> GaussSuppression_numttHTT: ..........::::::::::::::::
#> [preAggregate 40*16->31*13]
#> [extraAggregate 31*13->18*13] Checking .....
#> GaussSuppression_numttHTT: ..........::::::::::::::::

arg
#>   use_diff_groups double_priority remove_diff_vars  output
#> 1           FALSE               1             TRUE publish
#> 2            TRUE               1             TRUE publish
#> 3           extra               1             TRUE publish
#> 4            TRUE               1            FALSE  double
#> 5            TRUE               2            FALSE  double
#> 6           FALSE               1            FALSE publish
#> 7            TRUE               1            FALSE publish
#> 8           extra               1            FALSE publish

# Number of suppressed cells with use_diff_groups FALSE, TRUE and "extra"
sum(output[[1]]$suppressed)
#> [1] 26
sum(output[[2]]$suppressed)
#> [1] 28
sum(output[[3]]$suppressed)
#> [1] 30

# Effect of double_priority on the two classifications
sum(output[[4]]$a$suppressed)
#> [1] 14
sum(output[[4]]$b$suppressed)
#> [1] 14
sum(output[[5]]$a$suppressed)
#> [1] 16
sum(output[[5]]$b$suppressed)
#> [1] 11

# Difference cells returned when output = "double"
output[[5]]$diff
#>   nace_2_diff_1_2      geo nace_3_A nace_3_diff_1_2 nace_3_B freq value primary
#> 1         70_-_70    Total    Total           Total    Total    2 100.4    TRUE
#> 2           Total    Total    Total     70.1_-_70.1    Total    3 112.1    TRUE
#> 3         70_-_70 Portugal    Total           Total    Total    2 100.4    TRUE
#> 4           Total       EU    Total     70.1_-_70.1    Total    3 112.1    TRUE
#>   suppressed
#> 1       TRUE
#> 2       TRUE
#> 3       TRUE
#> 4       TRUE

# Output variables with remove_diff_vars = FALSE and
# use_diff_groups FALSE, TRUE and "extra"
# With avoidHierarchical = TRUE, variables are not combined
# as they are in output[[8]]
head(output[[6]])
#>        geo nace_3_A nace_3_B freq value primary suppressed
#> 1    Total    Total    Total   40 924.6   FALSE      FALSE
#> 2    Total       50    Total   22 448.5   FALSE      FALSE
#> 3    Total       70    Total   18 476.1   FALSE      FALSE
#> 4  Iceland    Total    Total    8  74.2   FALSE      FALSE
#> 5 Portugal    Total    Total   16 325.0   FALSE      FALSE
#> 6    Spain    Total    Total   16 525.4   FALSE      FALSE
head(output[[7]])
#>   nace_2_diff_1_2      geo nace_3_A nace_3_diff_1_2 nace_3_B freq value primary
#> 1           Total    Total    Total           Total    Total   40 924.6   FALSE
#> 2           Total    Total       50           Total    Total   22 448.5   FALSE
#> 3           Total    Total       70           Total    Total   18 476.1   FALSE
#> 4         70_-_70    Total    Total           Total    Total    2 100.4    TRUE
#> 5           Total  Iceland    Total           Total    Total    8  74.2   FALSE
#> 6           Total Portugal    Total           Total    Total   16 325.0   FALSE
#>   suppressed
#> 1      FALSE
#> 2      FALSE
#> 3      FALSE
#> 4       TRUE
#> 5      FALSE
#> 6      FALSE
head(output[[8]])
#>        geo nace_3_A nace_3_diff_1_2 nace_3_diff_2_1_001 nace_3_B freq value
#> 1    Total    Total           Total               Total    Total   40 924.6
#> 2    Total       50           Total               Total    Total   22 448.5
#> 3    Total       70           Total               Total    Total   18 476.1
#> 4    Total    Total           Total             70_-_70    Total    2 100.4
#> 5  Iceland    Total           Total               Total    Total    8  74.2
#> 6 Portugal    Total           Total               Total    Total   16 325.0
#>   primary suppressed
#> 1   FALSE      FALSE
#> 2   FALSE      FALSE
#> 3   FALSE      FALSE
#> 4    TRUE       TRUE
#> 5   FALSE      FALSE
#> 6   FALSE      FALSE


# Similar to the first example, but using tables_by_formulas()
tables_by_formulas(
  d,
  table_fun = suppress_double,
  numVar = "value",
  table_formulas = list(
    table_1 = ~nace_2 * eu,
    table_2 = ~nace_3 + geo
  ),
  contributorVar = "id",
  pPercent = 5,
  double_vars = list(
    nace_2 = c("nace_2_A", "nace_2_B"),
    nace_3 = c("nace_3_A", "nace_3_B")
  ),
  double_priority = 1,
  total = c(nace = "T", region = "Europe"),
  use_diff_groups = TRUE,
  collapse_vars = list(
    nace = c("nace_2", "nace_3"),
    region = c("geo", "eu")
  )
)
#> [preAggregate 40*14->40*11]
#> [extraAggregate 40*11->18*11] Checking .....
#> GaussSuppression_numttHTT: ........................
#>    nace   region freq value primary suppressed a_table_1 a_table_2 b_table_1
#> 1     T   Europe   40 924.6   FALSE      FALSE      TRUE      TRUE      TRUE
#> 2    50   Europe   22 448.5   FALSE      FALSE      TRUE     FALSE     FALSE
#> 3    70   Europe   18 476.1   FALSE      FALSE      TRUE     FALSE     FALSE
#> 4     T       EU   32 850.4   FALSE      FALSE      TRUE     FALSE      TRUE
#> 5     T    nonEU    8  74.2   FALSE      FALSE      TRUE     FALSE      TRUE
#> 6  50.1   Europe   12 235.5   FALSE      FALSE     FALSE      TRUE     FALSE
#> 7  50.2   Europe   10 213.0   FALSE      FALSE     FALSE      TRUE     FALSE
#> 8  70.1   Europe    8 168.3   FALSE      FALSE     FALSE      TRUE     FALSE
#> 9  70.2   Europe   10 307.8   FALSE      FALSE     FALSE      TRUE     FALSE
#> 10    T  Iceland    8  74.2   FALSE      FALSE     FALSE      TRUE     FALSE
#> 11    T Portugal   16 325.0   FALSE      FALSE     FALSE      TRUE     FALSE
#> 12    T    Spain   16 525.4   FALSE      FALSE     FALSE      TRUE     FALSE
#> 13   50   Europe   24 548.9   FALSE       TRUE     FALSE     FALSE      TRUE
#> 14   70   Europe   16 375.7   FALSE       TRUE     FALSE     FALSE      TRUE
#> 15 50.1   Europe   13 205.0   FALSE       TRUE     FALSE     FALSE     FALSE
#> 16 50.2   Europe   11 343.9   FALSE      FALSE     FALSE     FALSE     FALSE
#> 17 70.1   Europe    5  56.2   FALSE       TRUE     FALSE     FALSE     FALSE
#> 18 70.2   Europe   11 319.5   FALSE      FALSE     FALSE     FALSE     FALSE
#> 19   50       EU   18 403.7   FALSE      FALSE      TRUE     FALSE     FALSE
#> 20   50    nonEU    4  44.8   FALSE      FALSE      TRUE     FALSE     FALSE
#> 21   70       EU   14 446.7   FALSE      FALSE      TRUE     FALSE     FALSE
#> 22   70    nonEU    4  29.4   FALSE      FALSE      TRUE     FALSE     FALSE
#> 23   50       EU   20 504.1   FALSE       TRUE     FALSE     FALSE      TRUE
#> 24   70       EU   12 346.3   FALSE       TRUE     FALSE     FALSE      TRUE
#> 25   50    nonEU    4  44.8   FALSE      FALSE     FALSE     FALSE      TRUE
#> 26   70    nonEU    4  29.4   FALSE      FALSE     FALSE     FALSE      TRUE
#>    b_table_2
#> 1       TRUE
#> 2      FALSE
#> 3      FALSE
#> 4      FALSE
#> 5      FALSE
#> 6      FALSE
#> 7      FALSE
#> 8      FALSE
#> 9      FALSE
#> 10      TRUE
#> 11      TRUE
#> 12      TRUE
#> 13     FALSE
#> 14     FALSE
#> 15      TRUE
#> 16      TRUE
#> 17      TRUE
#> 18      TRUE
#> 19     FALSE
#> 20     FALSE
#> 21     FALSE
#> 22     FALSE
#> 23     FALSE
#> 24     FALSE
#> 25     FALSE
#> 26     FALSE


# Examples demonstrating the suppressed_data parameter

# Suppression based on the first classification only
out1 <- SuppressDominantCells(
  d, numVar = "value", formula = ~nace_2_A * geo + nace_3_A * eu,
  contributorVar = "company", pPercent = 1
)
#> [preAggregate 40*11->25*7]
#> [extraAggregate 25*7->12*7] Checking .....
#> GaussSuppression_numttHTT: ........::::::::::::

# Suppression of both classifications, taking previous suppression into account
out2 <- suppress_double(
  d, numVar = "value", formula = ~nace_2 * geo + nace_3 * eu,
  contributorVar = "company", pPercent = 1,
  double_vars = list(nace_2 = c("nace_2_A", "nace_2_B"),
                     nace_3 = c("nace_3_A", "nace_3_B")),
  use_diff_groups = TRUE,
  suppressed_data = out1,
  output = "double"
)
#> [preAggregate 40*14->31*11]
#> [extraAggregate 31*11->18*11] Checking .....
#> GaussSuppression_numttHTT: ...................:::::

# Display suppressed cells
out1[out1$suppressed, ]
#>         geo nace_3_A freq value primary suppressed
#> 13  Iceland       50    4  44.8    TRUE       TRUE
#> 14 Portugal       50    9 169.3   FALSE       TRUE
#> 16  Iceland       70    4  29.4   FALSE       TRUE
#> 17 Portugal       70    7 155.7   FALSE       TRUE
#> 19       EU     50.1   10 216.3   FALSE       TRUE
#> 20    nonEU     50.1    2  19.2    TRUE       TRUE
#> 21       EU     50.2    8 187.4   FALSE       TRUE
#> 22    nonEU     50.2    2  25.6    TRUE       TRUE
#> 23       EU     70.1    6 142.7   FALSE       TRUE
#> 24    nonEU     70.1    2  25.6    TRUE       TRUE
#> 25       EU     70.2    8 304.0   FALSE       TRUE
#> 26    nonEU     70.2    2   3.8    TRUE       TRUE
out2$a[out2$a$suppressed, ]  # Should match the suppressed cells in out1
#>         geo nace_3_A nace_3_B freq value primary forced unsafe suppressed
#> 13  Iceland       50    Total    4  44.8    TRUE  FALSE  FALSE       TRUE
#> 14 Portugal       50    Total    9 169.3   FALSE  FALSE  FALSE       TRUE
#> 16  Iceland       70    Total    4  29.4   FALSE  FALSE  FALSE       TRUE
#> 17 Portugal       70    Total    7 155.7   FALSE  FALSE  FALSE       TRUE
#> 19       EU     50.1    Total   10 216.3   FALSE  FALSE  FALSE       TRUE
#> 20    nonEU     50.1    Total    2  19.2    TRUE  FALSE  FALSE       TRUE
#> 21       EU     50.2    Total    8 187.4   FALSE  FALSE  FALSE       TRUE
#> 22    nonEU     50.2    Total    2  25.6    TRUE  FALSE  FALSE       TRUE
#> 23       EU     70.1    Total    6 142.7   FALSE  FALSE  FALSE       TRUE
#> 24    nonEU     70.1    Total    2  25.6    TRUE  FALSE  FALSE       TRUE
#> 25       EU     70.2    Total    8 304.0   FALSE  FALSE  FALSE       TRUE
#> 26    nonEU     70.2    Total    2   3.8    TRUE  FALSE  FALSE       TRUE
out2$b[out2$b$suppressed, ]
#>         geo nace_3_A nace_3_B freq value primary forced unsafe suppressed
#> 7     Total    Total       50   24 548.9   FALSE  FALSE  FALSE       TRUE
#> 8     Total    Total       70   16 375.7   FALSE  FALSE  FALSE       TRUE
#> 9     Total    Total     50.1   13 205.0   FALSE  FALSE  FALSE       TRUE
#> 11    Total    Total     70.1    5  56.2   FALSE  FALSE  FALSE       TRUE
#> 12    Total    Total     70.2   11 319.5   FALSE  FALSE  FALSE       TRUE
#> 13  Iceland    Total       50    4  44.8    TRUE  FALSE  FALSE       TRUE
#> 14  Iceland    Total       70    4  29.4   FALSE  FALSE  FALSE       TRUE
#> 15 Portugal    Total       50   11 269.7   FALSE  FALSE  FALSE       TRUE
#> 16 Portugal    Total       70    5  55.3    TRUE  FALSE  FALSE       TRUE
#> 19       EU    Total     50.1    9 160.2   FALSE  FALSE  FALSE       TRUE
#> 21       EU    Total     70.1    3  30.6   FALSE  FALSE  FALSE       TRUE
#> 23    nonEU    Total     50.1    4  44.8    TRUE  FALSE  FALSE       TRUE
#> 24    nonEU    Total     70.1    2  25.6    TRUE  FALSE  FALSE       TRUE
#> 25    nonEU    Total     70.2    2   3.8    TRUE  FALSE  FALSE       TRUE
```
