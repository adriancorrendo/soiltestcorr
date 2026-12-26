# Average CSTV across models

![](../reference/figures/soiltestcorr_logo.png)

### Description

Different models fitted to the same data usually result in different
critical soil test values (CSTV), even when they fit the data about
equally well. Instead of selecting a single model,
[`average_cstv()`](https://adriancorrendo.github.io/soiltestcorr/reference/average_cstv.md)
fits the linear-plateau (`"LP"`), quadratic-plateau (`"QP"`), and
Mitscherlich (`"MITS"`) models, and returns a weighted average of their
CSTVs.

By default, the weights are based on the corrected Akaike Information
Criterion (AICc), so models with more support from the data count more
(Burnham & Anderson, 2002):

``` math
w_i = \frac{exp(-\Delta_i / 2)}{\sum exp(-\Delta / 2)}, \quad CSTV = \sum w_i \ CSTV_i
```

where  
`Δ` represents the difference in AICc between each model and the best
one,  
`w` the weight of each model.

Two things to keep in mind:

- **All the CSTVs are estimated at the same relative yield `target`**
  (95% by default). For the plateau models, this is the `STVt` of
  [`linear_plateau()`](https://adriancorrendo.github.io/soiltestcorr/reference/linear_plateau.md)
  and
  [`quadratic_plateau()`](https://adriancorrendo.github.io/soiltestcorr/reference/quadratic_plateau.md),
  not the join point. Averaging the join point of one model with the 95%
  of another would mix two different definitions of CSTV.

- [`mod_alcc()`](https://adriancorrendo.github.io/soiltestcorr/reference/mod_alcc.md)
  is not included. It models soil test value as a function of relative
  yield, so its AICc cannot be compared with the AICc of the models
  above.

## Tutorial

``` r

library(soiltestcorr)
#> Registered S3 methods overwritten by 'ggpp':
#>   method                  from   
#>   heightDetails.titleGrob ggplot2
#>   widthDetails.titleGrob  ggplot2
```

Suggested packages

``` r

# Install if needed 
library(ggplot2) # Plots
library(dplyr) # Data wrangling
```

### 1. Average CSTV

``` r

average_cstv(freitas1966, stv = STK, ry = RY, target = 90)
#> # A tibble: 1 × 9
#>   target weights  CSTV CSTV_LP CSTV_QP CSTV_MITS weight_LP weight_QP weight_MITS
#>    <dbl> <chr>   <dbl>   <dbl>   <dbl>     <dbl>     <dbl>     <dbl>       <dbl>
#> 1     90 AICc     66.4    67.5    64.4      67.9     0.236     0.391       0.374
```

Use `tidy = FALSE` to obtain a list with the results by model, including
their goodness of fit.

``` r

average_cstv(freitas1966, stv = STK, ry = RY, target = 90, tidy = FALSE)$models
#> # A tibble: 3 × 10
#>   model  CSTV maximum   AIC  AICc   BIC    R2  RMSE  delta weight
#>   <chr> <dbl>   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>  <dbl>
#> 1 LP     67.5    95.6  188.  190.  193.  0.66  10.4 1.01    0.236
#> 2 QP     64.4    95.3  187.  189.  192.  0.68  10.1 0       0.391
#> 3 MITS   67.9    96.4  187.  189.  192.  0.67  10.2 0.0900  0.374
```

### 2. Options

#### 2.1. Weights

The `weights` could be based on `"AICc"`, `"AIC"`, or `"BIC"`. Use
`"equal"` for a simple average.

``` r

average_cstv(freitas1966, stv = STK, ry = RY, target = 90, weights = "equal")
#> # A tibble: 1 × 9
#>   target weights  CSTV CSTV_LP CSTV_QP CSTV_MITS weight_LP weight_QP weight_MITS
#>    <dbl> <chr>   <dbl>   <dbl>   <dbl>     <dbl>     <dbl>     <dbl>       <dbl>
#> 1     90 equal    66.6    67.5    64.4      67.9     0.333     0.333       0.333
```

#### 2.2. Models

Any combination of two or more models could be used. With only the
plateau models, `target = NULL` averages their join points.

``` r

average_cstv(freitas1966, stv = STK, ry = RY, models = c("LP", "QP"), target = NULL)
#> # A tibble: 1 × 7
#>   target weights  CSTV CSTV_LP CSTV_QP weight_LP weight_QP
#>    <dbl> <chr>   <dbl>   <dbl>   <dbl>     <dbl>     <dbl>
#> 1     NA AICc     82.0    75.0    86.2     0.376     0.624
```

### 3. Targets close to the maximum yield

Mitscherlich approaches its asymptote slowly, so its CSTV increases
rapidly as the `target` gets close to it. Check the CSTV of each model
before using the average.

If the `target` is above the maximum of a model, the plateau models use
their join point, and Mitscherlich is left out of the average. In both
cases there is a warning.

``` r

average_cstv(freitas1966, stv = STK, ry = RY, target = 97)
#> Warning: LP: the target is above the plateau (95.6%), so the join point is used
#> as CSTV.
#> Warning: QP: the target is above the plateau (95.3%), so the join point is used
#> as CSTV.
#> Warning: MITS was left out of the average: the target is not below the
#> asymptote (96.4%).
#> # A tibble: 1 × 9
#>   target weights  CSTV CSTV_LP CSTV_QP CSTV_MITS weight_LP weight_QP weight_MITS
#>    <dbl> <chr>   <dbl>   <dbl>   <dbl>     <dbl>     <dbl>     <dbl>       <dbl>
#> 1     97 AICc     82.0    75.0    86.2        NA     0.376     0.624          NA
```

### 4. Bootstrapping

The function does not return a confidence interval for the average. We
recommend
[`boot_average_cstv()`](https://adriancorrendo.github.io/soiltestcorr/reference/average_cstv.md),
which fits and weights the models again for each resample, so the
interval also reflects the uncertainty about which model is best.
Grouping variables can be added as additional arguments.

``` r

set.seed(123)

boot_avg <- boot_average_cstv(freitas1966, stv = STK, ry = RY, target = 90, 
                              n = 200) # only 200 for sake of speed

# CSTV Confidence Interval
quantile(boot_avg$CSTV, probs = c(0.025, 0.5, 0.975))
#>     2.5%      50%    97.5% 
#> 46.58633 63.89430 92.46134
```

### 5. Plot

``` r

average_cstv(freitas1966, stv = STK, ry = RY, target = 90, plot = TRUE)
```

![](average_cstv_tutorial_files/figure-html/unnamed-chunk-9-1.png)

##### References

*Burnham, K.P., and Anderson, D.R. (2002). Model Selection and
Multimodel Inference: A Practical Information-Theoretic Approach. 2nd
ed. Springer, New York. 10.1007/b97636*

*Miguez, F.E., and Poffenbarger, H. (2022). How can we estimate optimum
fertilizer rates with accuracy and precision? Agric. Environ. Lett., 7,
e20075. 10.1002/ael2.20075*
