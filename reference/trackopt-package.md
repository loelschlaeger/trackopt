# trackopt: Track Numerical Optimization

Tracks the path of a numerical optimizer, i.e., the parameter values,
function values, gradients, and Hessians on the way from the starting
values to the optimum. Any optimizer that is defined via the 'optimizeR'
package can be tracked, either via its iterations or via the evaluations
of the objective function. The path can be summarized and, for functions
of one or two parameters, visualized.

## See also

Useful links:

- <https://github.com/loelschlaeger/trackopt>

- Report bugs at <https://github.com/loelschlaeger/trackopt/issues>

## Author

**Maintainer**: Lennart Oelschläger <oelschlaeger.lennart@gmail.com>

Authors:

- Lennart Oelschläger <oelschlaeger.lennart@gmail.com>

## Examples

``` r
himmelblau <- function(x) {
  (x[1]^2 + x[2] - 11)^2 + (x[1] + x[2]^2 - 7)^2
}

# Example 1: Track the iterations of stats::nlminb() ------------------------

track <- trackopt(
  f = himmelblau,
  p = c(0, 0),
  optimizer = optimizeR::Optimizer$new("stats::nlminb")
)
summary(track)
#> Iterations: 9
#> Function improvement: 170 -> 1.534e-17
#> Computation time: 0.04933 seconds
#> Initial parameter: 0, 0
#> Final parameter: 3, 2
if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggplot2::autoplot(track)
}


# Example 2: Track the evaluations of the Nelder-Mead method ----------------

track <- trackopt(
  f = himmelblau,
  p = c(0, 0),
  optimizer = optimizeR::Optimizer$new("stats::optim"),
  track = "evaluations"
)
summary(track)
#> Iterations: 36
#> Evaluations: 83
#> Function improvement: 170 -> 2.984e-07
#> Computation time: 0.06082 seconds
#> Initial parameter: 0, 0
#> Final parameter: 3, 2
```
