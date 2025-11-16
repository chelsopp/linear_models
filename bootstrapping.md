Bootstrapping
================
2025-11-13

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.1.4     ✔ readr     2.1.5
    ## ✔ forcats   1.0.0     ✔ stringr   1.5.1
    ## ✔ ggplot2   3.5.2     ✔ tibble    3.3.0
    ## ✔ lubridate 1.9.4     ✔ tidyr     1.3.1
    ## ✔ purrr     1.1.0     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(p8105.datasets)
library(modelr)
```

\#simulate two datasets

dataset with constant variation

``` r
set.seed(1)

n_samp = 250

simu_df_const = 
  tibble(
    x =rnorm(n_samp, 1, 1),
    error = rnorm(n_samp, 0, 1),
    y = 2 + 3 * x + error
    )
```

look at these data

``` r
simu_df_const %>% 
  ggplot(aes(x = x, y = y)) +
  geom_point()
```

![](bootstrapping_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

dataset with nonconstant variation

``` r
simu_df_nonconst =
  simu_df_const %>% 
  mutate(
    error = .75 * error * x,
    y = 2 + 3 * x + error
  )
```

look at these data

``` r
simu_df_nonconst %>% 
  ggplot(aes(x = x, y = y)) +
  geom_point()
```

![](bootstrapping_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

what

``` r
simu_df_const %>% 
  lm(y ~ x, data = .) %>% 
  broom::tidy() %>% 
  knitr::kable(digits = 3)
```

| term        | estimate | std.error | statistic | p.value |
|:------------|---------:|----------:|----------:|--------:|
| (Intercept) |    1.977 |     0.098 |    20.157 |       0 |
| x           |    3.045 |     0.070 |    43.537 |       0 |

``` r
simu_df_nonconst %>% 
  lm(y ~ x, data = .) %>% 
  broom::tidy() %>% 
  knitr::kable(digits = 3)
```

| term        | estimate | std.error | statistic | p.value |
|:------------|---------:|----------:|----------:|--------:|
| (Intercept) |    1.934 |     0.105 |    18.456 |       0 |
| x           |    3.112 |     0.075 |    41.661 |       0 |

write a function to draw a bootstrap sample

``` r
boot_sample = function(df) {
  
  sample_frac(df, size = 1, replace = TRUE)
}
```

does this work?

``` r
simu_df_nonconst %>% 
  boot_sample() %>% 
  ggplot(aes(x = x, y = y)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  xlim(c(-2,4)) +
  ylim(c(-5,16))
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](bootstrapping_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

so I want to formalize this a bit and extract results

``` r
boot_straps = 
  tibble(
    iter = 1:5000
  ) %>% 
  mutate(
    bootstrap_sample = map(iter, \(i) boot_sample(df = simu_df_nonconst))
  )
```

sanity check - note: you change number in `nth`

``` r
boot_straps %>% 
  pull(bootstrap_sample) %>% 
  nth(3) %>% 
  ggplot(aes(x = x, y = y)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  xlim(c(-2,4)) +
  ylim(c(-5,16))
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](bootstrapping_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

actually run my analyses

``` r
bootstrap_results = 
  boot_straps %>% 
  mutate(
    fits = map(bootstrap_sample, \(df) lm(y ~ x, data = df)),
    results = map(fits, broom::tidy)
  )
```

look at results

``` r
bootstrap_results %>% 
  select(iter, results) %>% 
  unnest(results) %>% 
  group_by(term) %>% 
  summarize(
    mean = mean(estimate),
    se = sd(estimate)
  )
```

    ## # A tibble: 2 × 3
    ##   term         mean     se
    ##   <chr>       <dbl>  <dbl>
    ## 1 (Intercept)  1.93 0.0762
    ## 2 x            3.11 0.103

loot at these first

``` r
bootstrap_results %>% 
  select(iter, results) %>% 
  unnest(results) %>% 
  filter(term == "x") %>% 
  ggplot(aes(x = estimate)) +
  geom_density()
```

![](bootstrapping_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

``` r
bootstrap_results %>% 
  select(iter, results) %>% 
  unnest(results) %>% 
  group_by(term) %>% 
 summarise(
   cis_lower = quantile(estimate, 0.025),
   cis_upper = quantile(estimate, 0.975),
 )
```

    ## # A tibble: 2 × 3
    ##   term        cis_lower cis_upper
    ##   <chr>           <dbl>     <dbl>
    ## 1 (Intercept)      1.78      2.09
    ## 2 x                2.91      3.32
