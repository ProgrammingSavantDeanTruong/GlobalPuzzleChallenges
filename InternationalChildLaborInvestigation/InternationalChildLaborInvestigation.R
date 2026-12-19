> library(readr)
> child_labor_with_foreign_aid_2 <- read_csv("Downloads/child_labor_with_foreign_aid 2.csv")
Rows: 100 Columns: 60                                                                                                                
── Column specification ───────────────────────────────────────────────────────────────────────────────────────────────────────────────
Delimiter: ","
chr (11): country, country_code, child_labor_survey_source, colonial_historical_export_examples, poverty_indicator_code, poverty_me...
dbl (49): child_labor_pct, male_child_labor_pct, female_child_labor_pct, child_labor_survey_year, child_labor_outside_reference_per...

ℹ Use `spec()` to retrieve the full column specification for this data.
ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
> View(child_labor_with_foreign_aid_2)
> library(readr)
> 
  > df <- read_csv("Downloads/child_labor_with_foreign_aid 2.csv")
Rows: 100 Columns: 60                                                                                                                
── Column specification ───────────────────────────────────────────────────────────────────────────────────────────────────────────────
Delimiter: ","
chr (11): country, country_code, child_labor_survey_source, colonial_historical_export_examples, poverty_indicator_code, poverty_me...
dbl (49): child_labor_pct, male_child_labor_pct, female_child_labor_pct, child_labor_survey_year, child_labor_outside_reference_per...

ℹ Use `spec()` to retrieve the full column specification for this data.
ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
> 
  > median_gdp <- median(
    +     df$gdp_per_capita_usd_survey_year,
    +     na.rm = TRUE
    + )
> 
  > df$above_median_gdp <- ifelse(
    +     is.na(df$gdp_per_capita_usd_survey_year),
    +     NA_integer_,
    +     as.integer(df$gdp_per_capita_usd_survey_year > median_gdp)
    + )
> 
  > df$aid_per_100 <- df$aid_per_capita_usd / 100
> 
  > # Child labor regression
  > model1 <- lm(
    +     child_labor_pct ~
      +         above_median_gdp +
      +         poverty_rate_pct +
      +         gdp_growth_pct_survey_year +
      +         aid_per_100 +
      +         colonial_resource_export_dummy,
    +     data = df
    + )
> 
  > print(summary(model1))

Call:
  lm(formula = child_labor_pct ~ above_median_gdp + poverty_rate_pct + 
       gdp_growth_pct_survey_year + aid_per_100 + colonial_resource_export_dummy, 
     data = df)

Residuals:
  Min      1Q  Median      3Q     Max 
-14.731  -4.414  -1.643   3.582  22.839 

Coefficients:
  Estimate Std. Error t value Pr(>|t|)    
(Intercept)                     17.763307   2.656668   6.686 2.02e-09 ***
  above_median_gdp               -11.720114   2.212134  -5.298 8.56e-07 ***
  poverty_rate_pct                 0.134774   0.049251   2.737  0.00751 ** 
  gdp_growth_pct_survey_year      -0.006968   0.150691  -0.046  0.96322    
aid_per_100                      0.060938   0.174204   0.350  0.72732    
colonial_resource_export_dummy  -0.697209   1.970862  -0.354  0.72437    
---
  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 7.854 on 88 degrees of freedom
(6 observations deleted due to missingness)
Multiple R-squared:  0.5303,	Adjusted R-squared:  0.5036 
F-statistic: 19.87 on 5 and 88 DF,  p-value: 3.306e-13

> 
  > # Infant mortality regression
  > model2 <- lm(
    +     infant_mortality_per_1000_survey_year ~
      +         above_median_gdp +
      +         poverty_rate_pct +
      +         gdp_growth_pct_survey_year +
      +         aid_per_100 +
      +         colonial_resource_export_dummy,
    +     data = df
    + )
> 
  > print(summary(model2))

Call:
  lm(formula = infant_mortality_per_1000_survey_year ~ above_median_gdp + 
       poverty_rate_pct + gdp_growth_pct_survey_year + aid_per_100 + 
       colonial_resource_export_dummy, data = df)

Residuals:
  Min      1Q  Median      3Q     Max 
-27.581  -7.221  -1.156   5.470  69.660 

Coefficients:
  Estimate Std. Error t value Pr(>|t|)    
(Intercept)                     29.83431    4.66955   6.389 7.69e-09 ***
  above_median_gdp               -18.26847    3.88820  -4.698 9.61e-06 ***
  poverty_rate_pct                 0.37233    0.08657   4.301 4.38e-05 ***
  gdp_growth_pct_survey_year       0.07125    0.26486   0.269    0.789    
aid_per_100                      0.05203    0.30619   0.170    0.865    
colonial_resource_export_dummy   2.44390    3.46413   0.705    0.482    
---
  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 13.81 on 88 degrees of freedom
(6 observations deleted due to missingness)
Multiple R-squared:  0.5977,	Adjusted R-squared:  0.5749 
F-statistic: 26.15 on 5 and 88 DF,  p-value: 4.293e-16

> 
  > cat("Child Labor Observations:", nobs(model1), "\n")
Child Labor Observations: 94 
> cat("Infant Mortality Observations:", nobs(model2), "\n")
Infant Mortality Observations: 94 
> 
  > print(coef(summary(model1)))
Estimate Std. Error     t value     Pr(>|t|)
(Intercept)                     17.763307184 2.65666849  6.68630929 2.021317e-09
above_median_gdp               -11.720113767 2.21213382 -5.29810342 8.555828e-07
poverty_rate_pct                 0.134774459 0.04925055  2.73650650 7.511448e-03
gdp_growth_pct_survey_year      -0.006968122 0.15069060 -0.04624125 9.632227e-01
aid_per_100                      0.060937703 0.17420369  0.34980719 7.273192e-01
colonial_resource_export_dummy  -0.697208519 1.97086219 -0.35375813 7.243663e-01
> print(coef(summary(model2)))
Estimate Std. Error    t value     Pr(>|t|)
(Intercept)                     29.83430549  4.6695506  6.3891171 7.691541e-09
above_median_gdp               -18.26846645  3.8882047 -4.6984323 9.610506e-06
poverty_rate_pct                 0.37233015  0.0865663  4.3010983 4.384915e-05
gdp_growth_pct_survey_year       0.07124898  0.2648646  0.2690015 7.885582e-01
aid_per_100                      0.05203458  0.3061929  0.1699405 8.654470e-01
colonial_resource_export_dummy   2.44389775  3.4641284  0.7054871 4.823705e-01