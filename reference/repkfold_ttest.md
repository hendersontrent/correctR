# Compute correlated t-statistic and p-value for repeated k-fold cross-validated results

Compute correlated t-statistic and p-value for repeated k-fold
cross-validated results

## Usage

``` r
repkfold_ttest(data, n1, n2, k, r, tailed = c("two", "one"), greater = NULL)
```

## Arguments

- data:

  `data.frame` of values for model A and model B over repeated k-fold
  cross-validation. Four named columns are expected: `"model"`,
  `"values"`, `"k"`, and `"r"`

- n1:

  `integer` denoting train set size

- n2:

  `integer` denoting test set size

- k:

  `integer` denoting number of folds used in k-fold

- r:

  `integer` denoting number of repeats of the k-fold procedure

- tailed:

  `character` denoting whether to perform a two-tailed or one-tailed
  test. Can be one of `"two"` or `"one"`. Defaults to `"two"`

- greater:

  value specifying which value in the `"model"` column is greater for
  the one-tailed test if `tailed = "one"`. Defaults to `NULL`

## Value

`data.frame` containing the test statistic and p-value

## Details

Values are paired across the two models within each combination of `"k"`
and `"r"`. For the two-tailed test, differences are taken as the first
minus the second model label in sorted order (factor level order for
factors), so the result does not depend on the row order of `data`.

## References

Nadeau, C., and Bengio, Y. Inference for the Generalization Error.
Machine Learning 52, (2003).

Bouckaert, R. R., and Frank, E. Evaluating the Replicability of
Significance Tests for Comparing Learning Algorithms. Advances in
Knowledge Discovery and Data Mining. PAKDD 2004. Lecture Notes in
Computer Science, 3056, (2004).

## Author

Trent Henderson

## Examples

``` r
# One value per model for each of 5 folds x 3 repeats
tmp <- data.frame(model = rep(c(1, 2), each = 15),
  values = c(stats::rnorm(15, mean = 0.6, sd = 0.1),
  stats::rnorm(15, mean = 0.4, sd = 0.1)),
  k = rep(rep(1:5, times = 3), times = 2),
  r = rep(rep(1:3, each = 5), times = 2))

repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 5, r = 3, tailed = "two")
#>   statistic     p.value
#> 1   3.04232 0.008782615
```
