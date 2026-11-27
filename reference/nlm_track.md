# Track nlm and optim iterations

- `nlm_track()`: track [`nlm`](https://rdrr.io/r/stats/nlm.html)
  iterations

- `optim_track()`: track [`optim`](https://rdrr.io/r/stats/optim.html)
  iterations

Any other optimizer can be tracked via
[`trackopt`](https://loelschlaeger.de/trackopt/reference/trackopt.md).

## Usage

``` r
nlm_track(
  f,
  p,
  target = NULL,
  npar = NULL,
  gradient = NULL,
  hessian = NULL,
  ...,
  iterations_max = 100,
  tolerance = 1e-06,
  typsize = rep(1, length(p)),
  fscale = 1,
  ndigit = 12,
  stepmax = max(1000 * sqrt(sum((p/typsize)^2)), 1000),
  steptol = 1e-06,
  minimize = TRUE,
  verbose = FALSE
)

optim_track(
  f,
  p,
  target = NULL,
  npar = NULL,
  gradient = NULL,
  ...,
  iterations_max = 100,
  tolerance = 1e-06,
  lower = NULL,
  upper = NULL,
  method = c("Nelder-Mead", "BFGS", "CG", "L-BFGS-B", "SANN", "Brent"),
  control = list(),
  minimize = TRUE,
  verbose = FALSE
)
```

## Arguments

- f:

  \[`function`\]  
  A `function` to optimize. It must return a single `numeric` value.

  By default, the first argument of `f` is optimized. That argument
  should be a `numeric` vector of the same length as `p`. Additional
  arguments can be supplied through `...`.

  Use `target` when `f` should be optimized over another argument or
  over multiple arguments.

- p:

  \[[`numeric()`](https://rdrr.io/r/base/numeric.html)\]  
  The starting parameter values for the target argument(s).

- target:

  \[[`character()`](https://rdrr.io/r/base/character.html) \| `NULL`\]  
  The names of the numeric argument(s) to optimize.

  If `NULL` (default), the first argument of `f` is used.

- npar:

  \[[`integer()`](https://rdrr.io/r/base/integer.html)\]  
  The length of each target argument.

  Specify `npar` when optimizing over multiple target arguments so `p`
  can be split correctly.

  If `target` contains a single argument and `npar` is `NULL`,
  `length(p)` is used.

- gradient:

  \[`function` \| `NULL`\]  
  Optionally a `function` that returns the gradient of `f`.

  Its arguments must match the arguments of `f`.

- hessian:

  \[`function` \| `NULL`\]  
  Optionally a `function` that returns the Hessian of `f`.

  Its arguments must match the arguments of `f`.

- ...:

  Additional arguments passed to `f`, and to `gradient` and `hessian`
  when they are specified.

- iterations_max:

  \[`integer(1)`\]  
  The largest iteration limit for the optimizer.

- tolerance:

  \[`numeric(1)`\]  
  Tracking stops when the absolute change in function value between two
  consecutive iterations is less than this value.

  Can be `0` for no value threshold.

- typsize, fscale, ndigit, stepmax, steptol:

  Arguments passed on to [`nlm`](https://rdrr.io/r/stats/nlm.html).

- minimize:

  \[`logical(1)`\]  
  If `TRUE`, minimize `f`; otherwise maximize it.

- verbose:

  \[`logical(1)`\]  
  If `TRUE`, print progress after each iteration.

- lower, upper:

  \[[`numeric()`](https://rdrr.io/r/base/numeric.html) \| `NULL`\]  
  Optional lower and upper parameter bounds. Scalars are recycled to the
  number of parameters.

- method, control:

  Arguments passed on to [`optim`](https://rdrr.io/r/stats/optim.html).

  Elements `trace` and `maxit` are ignored in `control` because
  `optim_track()` controls tracing and iteration limits directly.

## Value

A `tibble` of class `trackopt`, see
[`trackopt`](https://loelschlaeger.de/trackopt/reference/trackopt.md)
for its columns and methods. The column `gradient` is only available for
`nlm_track()`.

## Examples

``` r
himmelblau <- function(x) {
  (x[1]^2 + x[2] - 11)^2 + (x[1] + x[2]^2 - 7)^2
}
track <- nlm_track(f = himmelblau, p = c(0, 0))
summary(track)
#> Iterations: 8
#> Function improvement: 170 -> 1.755e-10
#> Computation time: 0.08031 seconds
#> Initial parameter: 0, 0
#> Final parameter: 3, 2
if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggplot2::autoplot(track)
}

optim_track(f = himmelblau, p = c(0, 0), method = "CG")
#> # A tibble: 13 × 6
#>    iteration         value          step parameter hessian       seconds
#>  *     <dbl>         <dbl>         <dbl> <list>    <list>          <dbl>
#>  1         0 170             0           <dbl [2]> <dbl [1]>     0      
#>  2         1 128.          -41.7         <dbl [2]> <dbl [2 × 2]> 0.0115 
#>  3         2  30.3         -97.9         <dbl [2]> <dbl [2 × 2]> 0.00784
#>  4         3   5.12        -25.2         <dbl [2]> <dbl [2 × 2]> 0.00931
#>  5         4   1.71         -3.41        <dbl [2]> <dbl [2 × 2]> 0.0110 
#>  6         5   0.138        -1.57        <dbl [2]> <dbl [2 × 2]> 0.0122 
#>  7         6   0.0100       -0.128       <dbl [2]> <dbl [2 × 2]> 0.0202 
#>  8         7   0.00115      -0.00888     <dbl [2]> <dbl [2 × 2]> 0.0154 
#>  9         8   0.0000771    -0.00107     <dbl [2]> <dbl [2 × 2]> 0.0179 
#> 10         9   0.0000119    -0.0000651   <dbl [2]> <dbl [2 × 2]> 0.0186 
#> 11        10   0.00000273   -0.00000920  <dbl [2]> <dbl [2 × 2]> 0.0201 
#> 12        11   0.000000724  -0.00000201  <dbl [2]> <dbl [2 × 2]> 0.0211 
#> 13        12   0.000000131  -0.000000593 <dbl [2]> <dbl [2 × 2]> 0.0245 
```
