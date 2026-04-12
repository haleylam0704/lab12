Lab 12 - Smoking during pregnancy
================
Haley Lam
April 11, 2026

### Load packages and data

``` r
library(tidyverse) 
library(tidymodels)
```

    ## Warning: package 'infer' was built under R version 4.5.2

    ## Warning: package 'parsnip' was built under R version 4.5.2

    ## Warning: package 'rsample' was built under R version 4.5.2

``` r
library(openintro)
library(infer)

set.seed(471) 
```

### Exercise 1

``` r
data(ncbirths)
glimpse(ncbirths)
```

    ## Rows: 1,000
    ## Columns: 13
    ## $ fage           <int> NA, NA, 19, 21, NA, NA, 18, 17, NA, 20, 30, NA, NA, NA,…
    ## $ mage           <int> 13, 14, 15, 15, 15, 15, 15, 15, 16, 16, 16, 16, 16, 16,…
    ## $ mature         <fct> younger mom, younger mom, younger mom, younger mom, you…
    ## $ weeks          <int> 39, 42, 37, 41, 39, 38, 37, 35, 38, 37, 45, 42, 40, 38,…
    ## $ premie         <fct> full term, full term, full term, full term, full term, …
    ## $ visits         <int> 10, 15, 11, 6, 9, 19, 12, 5, 9, 13, 9, 8, 4, 12, 15, 7,…
    ## $ marital        <fct> not married, not married, not married, not married, not…
    ## $ gained         <int> 38, 20, 38, 34, 27, 22, 76, 15, NA, 52, 28, 34, 12, 30,…
    ## $ weight         <dbl> 7.63, 7.88, 6.63, 8.00, 6.38, 5.38, 8.44, 4.69, 8.81, 6…
    ## $ lowbirthweight <fct> not low, not low, not low, not low, not low, low, not l…
    ## $ gender         <fct> male, male, female, male, female, male, male, male, mal…
    ## $ habit          <fct> nonsmoker, nonsmoker, nonsmoker, nonsmoker, nonsmoker, …
    ## $ whitemom       <fct> not white, not white, white, white, not white, not whit…

Variables fage, mage, weeks, visits, gained, and weight are numeric.
Let’s look at their box plots!

``` r
ncbirths %>%
  select(fage, mage, weeks, visits, gained, weight) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>%
  drop_na(value) %>% 
  ggplot(aes(x = value)) +
  geom_boxplot() +
  facet_wrap(~ variable, scales = "free")
```

![](lab-12_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

Looking at these simple box plots, it seems like there are many
statistical outliers. There are two outliers for father’s age (above the
age of 50 while median is at 30), one for mother’s age (at 50 while
median is below 30), a few for weight gained (over 60 while median is at
30), many for visits (on both positive and negative sides), many for
weeks (mostly pre-mature deliveries), and many for weight (low-weight
babies).

### Exercise 2

``` r
ncbirths_white <- ncbirths %>%
  filter(whitemom == "white")

sample_mean <- ncbirths_white %>%
  summarize(observed_mean = mean(weight, na.rm = TRUE))
```

The sample mean is 7.25.

### Exercise 3

Are there independent observations? Yes, I think so. This is a subset of
NC birth records, and it seems reasonable to assume that each
observation (i.e., birth) does not affect the others.

Is sample size large enough? Yes, there are 714 observations in our new
‘white moms’ dataset.

Does the shape of the distribution pose any concerns? The box plot
revealed some negative outliers (suggesting left-skew). Here’s a
histogram:

``` r
ggplot(ncbirths_white, aes(x = weight)) +
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab-12_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

Looking at the hisogram, the skew doesn’t seem “extreme” visually.

### Exercise 4

``` r
# 4a & 4b
null_dist <- ncbirths_white %>%
  specify(response = weight) %>%
  hypothesize(null = "point", mu = 7.43) %>% 
  generate(reps = 1000, type = "bootstrap") %>%
  calculate(stat = "mean")
```

``` r
# 4c
visualize(null_dist) +
  shade_p_value(obs_stat = 7.250462, direction = "both")
```

![](lab-12_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
# 4d
null_dist %>%
  filter(abs(stat - 7.43) >= abs(7.25 - 7.43)) %>%
  summarize(p_value = n() / nrow(null_dist))
```

    ## # A tibble: 1 × 1
    ##   p_value
    ##     <dbl>
    ## 1   0.001

The manually calculated p-value is .001, which suggests we should reject
the null! The average weight of White babies in this sample (around 7.25
lbs) is significantly different from the 1995 benchmark of 7.43 lbs.

### Exercise 5

``` r
ggplot(ncbirths, aes(x = habit, y = weight)) +
  geom_boxplot()
```

![](lab-12_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

The median line for smokers is slightly below the line for nonsmokers.
There seems to also be more outliers for non-smokers, which I assume is
due to there being many more observations in the non-smoker group.

### Exercise 6

``` r
ncbirths_clean <- ncbirths %>%
  drop_na(habit, weight)
```

Removing the NA values makes sure R doesn’t get confused when
calculating the mean.

### Exercise 7

``` r
ncbirths_clean %>%
  group_by(habit) %>%
  summarize(mean_weight = mean(weight))
```

    ## # A tibble: 2 × 2
    ##   habit     mean_weight
    ##   <fct>           <dbl>
    ## 1 nonsmoker        7.14
    ## 2 smoker           6.83

Mean for nonsmoker = 7.14. Mean for smoker = 6.83. Difference = 0.31

### Exercise 8

Null Hypothesis: There’s no difference in average birth weight of babies
born to mothers who smoke versus babies born to mothers who don’t smoke.

$H_0: \mu_{nonsmoker} - \mu_{smoker} = 0$

Alternative Hypothesis: There is a difference in average birth weight of
babies born to mothers who smoke versus babies born to mothers who don’t
smoke.

$H_A: \mu_{nonsmoker} - \mu_{smoker} \neq 0$

### Exercise 9

I think both the bootstrapping and permutation methods work here, as
long as we shift the boostrapping distribution to 0. Mike actually
taught us the permutation method in stats, I believe. Here, I’ll use the
permutation method, since it forces the distribution to center at 0, so
makes a little more conceptual sense?

``` r
# difference in means = 0.3155425
null_dist_permute <- ncbirths_clean %>%
  specify(weight ~ habit) %>%
  hypothesize(null = "independence") %>% # hypothesize that the 2 groups are unrelated
  generate(reps = 1000, type = "permute") %>% 
  calculate(stat = "diff in means", order = c("nonsmoker", "smoker"))

visualize(null_dist_permute) +
  shade_p_value(obs_stat = 0.3155425, direction = "both")
```

![](lab-12_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

``` r
null_dist_permute %>%
  filter(abs(stat - 0) >= abs(0.3155425 - 0)) %>%
  summarize(p_value = n() / nrow(null_dist_permute))
```

    ## # A tibble: 1 × 1
    ##   p_value
    ##     <dbl>
    ## 1   0.025

p = 0.026, so we reject the null! There’s evidence that smoking is
related to birth weight differences. Babies born to mothers that smoke
have less average birth weight than babiers born to mothers that don’t
smoke.

### Exercise 10

Confidence interval with boostrapped distribution

``` r
# This is a boostrapped distribution, not centered at 0.
boot_dist <- ncbirths_clean %>%
  specify(weight ~ habit) %>%
  generate(reps = 1000, type = "bootstrap") %>%
  calculate(stat = "diff in means", order = c("nonsmoker", "smoker"))

percentile_ci <- boot_dist %>%
  get_confidence_interval(level = 0.95, type = "percentile")
percentile_ci
```

    ## # A tibble: 1 × 2
    ##   lower_ci upper_ci
    ##      <dbl>    <dbl>
    ## 1   0.0565    0.586

The confidence interval is from 0.0533 to 0.615. We can be 95% confident
that the average weight of babies born to nonsmokers are 0.05 to 0.62
pounds heavier than babies born to smokers.

### Exercise 11

What’s the cutoff for a mature vs. younger mom?

``` r
ncbirths_clean %>%
  group_by(mature) %>%
  summarize(
    min_age = min(mage),
    max_age = max(mage)
  )
```

    ## # A tibble: 2 × 3
    ##   mature      min_age max_age
    ##   <fct>         <int>   <int>
    ## 1 mature mom       35      50
    ## 2 younger mom      13      34

35 and older are mature moms, while 34 and younger are younger moms.

### Exercise 12

Is the proportion of low birth weight babies higher for mature mothers
than for younger mothers?

Null Hypothesis: There’s no difference in the proportion of low birth
weight babies between mature and younger mothers.
$p_{mature} - p_{younger} = 0$

Alternative Hypothesis: There is a difference in the proportion of low
birth weight babies between mature and younger mothers.
$p_{mature} - p_{younger} \neq 0$

``` r
# We can find descriptively the difference in proportions.
ncbirths_clean %>%
  group_by(mature) %>%
  summarize(
    total_babies = n(),
    low_weight = sum(lowbirthweight == "low"),
    proportion_low = low_weight / total_babies
  )
```

    ## # A tibble: 2 × 4
    ##   mature      total_babies low_weight proportion_low
    ##   <fct>              <int>      <int>          <dbl>
    ## 1 mature mom           132         17          0.129
    ## 2 younger mom          867         93          0.107

``` r
# Difference in proportion = 0.129-0.107 = 0.022

null_dist_props <- ncbirths_clean %>%
  specify(lowbirthweight ~ mature, success = "low") %>%
  hypothesize(null = "independence") %>%
  generate(reps = 1000, type = "permute") %>%
  calculate(stat = "diff in props", order = c("mature mom", "younger mom"))

visualize(null_dist_props) +
  shade_p_value(obs_stat = 0.022, direction = "both")
```

![](lab-12_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

``` r
null_dist_props %>%
  filter(abs(stat - 0) >= abs(0.022 - 0)) %>%
  summarize(p_value = n() / nrow(null_dist_props))
```

    ## # A tibble: 1 × 1
    ##   p_value
    ##     <dbl>
    ## 1   0.431

p = .465. We fail to reject the null. There’s not enough evidence that
the proportion of low weight babies differs for mothers who are older
vs. younger.

### Exercise 13

``` r
boot_dist_props <- ncbirths_clean %>%
  specify(lowbirthweight ~ mature, success = "low") %>%
  calculate(stat = "diff in props", order = c("mature mom", "younger mom"))

ci_props <- boot_dist_props %>%
  get_confidence_interval(level = 0.95, type = "percentile")

ci_props
```

    ## # A tibble: 1 × 2
    ##   lower_ci upper_ci
    ##      <dbl>    <dbl>
    ## 1   0.0215   0.0215

We can be 95% confident that the difference in proportion of low birth
weight babies between mature and younger mothers is between -0.035 and
0.089. 0 is in the interval, so we fail to reject the null.
