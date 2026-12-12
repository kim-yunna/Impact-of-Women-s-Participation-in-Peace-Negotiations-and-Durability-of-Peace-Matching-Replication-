Impact of Women’s Participation in Peace Negotiations and Durability of
Peace \[Matching Replication\]
================

## Initial Data Preparation

``` r
raw_data <- read.csv("https://tinyurl.com/4736xjmw")

library(dplyr)
```

    ## Warning: package 'dplyr' was built under R version 4.5.2

    ## 
    ## Attaching package: 'dplyr'

    ## The following objects are masked from 'package:stats':
    ## 
    ##     filter, lag

    ## The following objects are masked from 'package:base':
    ## 
    ##     intersect, setdiff, setequal, union

``` r
# Collapse the dataset to one observation per agreement (cas_id)
# We keep the row with the latest 'year' to capture the final outcome.
data <- raw_data %>%
  group_by(cas_id) %>%
  slice_max(order_by = year, n = 1) %>% # Selects the row with the highest year
  ungroup()

# ============ PREP VARIABLES IN ORIGINAL DATA =================
data$start_date_obj <- as.Date(data$strt_pa)
data$end_date_obj   <- as.Date(data$nd_pa)
data$start_date_num <- as.numeric(data$start_date_obj)
data$weeks_of_peace <- as.numeric(difftime(data$end_date_obj, data$start_date_obj, units = "weeks"))
data$days_of_peace  <- as.numeric(data$end_date_obj - data$start_date_obj)

# Check the new dimensions
str(data)
```

    ## tibble [79 × 37] (S3: tbl_df/tbl/data.frame)
    ##  $ PAID          : num [1:79] 7.0e+12 7.0e+12 7.0e+12 5.4e+12 5.4e+12 ...
    ##  $ cas_id        : int [1:79] 1 2 3 4 5 6 7 8 9 10 ...
    ##  $ new_con_id    : int [1:79] 333 333 333 387 327 327 322 398 389 287 ...
    ##  $ iso3c         : chr [1:79] "AFG" "AFG" "AFG" "AGO" ...
    ##  $ year          : int [1:79] 1993 1993 1996 2007 1998 2011 2011 2011 2011 2000 ...
    ##  $ pa_name       : chr [1:79] "Islamabad accord" "Jalalabad agreement" "Mahipar agreement" "Memorandum of Understanding on Peace and National Reconciliation in Cabinda province" ...
    ##  $ strt_pa       : chr [1:79] "1993-03-07" "1993-05-20" "1996-05-24" "2006-08-01" ...
    ##  $ nd_pa         : chr [1:79] "1993-04-13" "1993-08-22" "1996-05-30" "2007-12-31" ...
    ##  $ pc_nd         : int [1:79] 1 1 1 1 1 0 0 0 0 1 ...
    ##  $ nd_pa_src     : chr [1:79] "GED" "GED" "GED" "ACD" ...
    ##  $ strt_sgmnt    : chr [1:79] "1993-03-07" "1993-05-20" "1996-05-24" "2007-01-01" ...
    ##  $ nd_sgmnt      : chr [1:79] "1993-04-13" "1993-08-22" "1996-05-30" "2007-12-31" ...
    ##  $ fem_sig       : int [1:79] 0 0 0 0 0 0 0 0 0 0 ...
    ##  $ con_dur       : int [1:79] 16 16 19 14 20 28 17 2 4 36 ...
    ##  $ con_dur2      : int [1:79] 16 16 19 7 20 26 17 2 4 10 ...
    ##  $ con_int       : num [1:79] 1 1 1 0 0.95 ...
    ##  $ con_int2      : num [1:79] 1 1 1 0 0.95 ...
    ##  $ con_int_bin   : int [1:79] 1 1 1 0 1 1 0 1 1 1 ...
    ##  $ war_par       : int [1:79] 12 13 14 3 3 3 2 3 3 7 ...
    ##  $ pow_sha       : int [1:79] 2 2 2 1 3 2 1 3 2 2 ...
    ##  $ dem           : int [1:79] 0 0 0 0 0 0 1 0 0 0 ...
    ##  $ gdp           : num [1:79] NA NA NA 3.31 2.7 ...
    ##  $ hum_rig       : int [1:79] NA NA 3 5 3 4 7 6 6 5 ...
    ##  $ cpa           : int [1:79] 0 0 0 0 1 0 1 0 1 0 ...
    ##  $ con_iss       : int [1:79] 1 1 1 0 1 1 0 0 0 1 ...
    ##  $ pea           : int [1:79] 0 0 0 0 1 0 0 0 0 0 ...
    ##  $ fem_leg       : int [1:79] NA NA NA 2 2 3 2 2 2 1 ...
    ##  $ fem_com       : int [1:79] 1 1 1 0 3 3 0 1 1 2 ...
    ##  $ quo           : int [1:79] 0 0 0 0 0 0 1 0 0 1 ...
    ##  $ lef_ide       : int [1:79] 0 0 0 0 0 0 0 0 0 0 ...
    ##  $ civ_soc       : int [1:79] 0 0 0 0 0 0 1 0 1 1 ...
    ##  $ un_pea_con    : num [1:79] 0 0 0 0 1216 ...
    ##  $ start_date_obj: Date[1:79], format: "1993-03-07" "1993-05-20" ...
    ##  $ end_date_obj  : Date[1:79], format: "1993-04-13" "1993-08-22" ...
    ##  $ start_date_num: num [1:79] 8466 8540 9640 13361 9089 ...
    ##  $ weeks_of_peace: num [1:79] 5.286 13.429 0.857 73.857 179.857 ...
    ##  $ days_of_peace : num [1:79] 37 94 6 517 1259 ...

## Hypothesis 1: Women participation impacts peace durability

``` r
# ===== CLEANING: Remove NAs from ALL necessary variables ====

# Define variables of interest

pretreatment_covariates <- c("con_dur", "con_int", "con_iss", "war_par", "gdp", "dem", "hum_rig", "fem_com", "lef_ide", "fem_leg", "start_date_num")

treatnent_var <- c("fem_sig")
outcome_vars <- c("days_of_peace", "pc_nd")

cleaning_vars <- c(treatnent_var, outcome_vars, pretreatment_covariates) # This list includes Y, Tr, and X. We use it ONLY for na.omit.

# Check which columns contain missing values
colSums(is.na(data[, cleaning_vars])) 
```

    ##        fem_sig  days_of_peace          pc_nd        con_dur        con_int 
    ##              0              0              0              0              0 
    ##        con_iss        war_par            gdp            dem        hum_rig 
    ##              0              0              9              0              9 
    ##        fem_com        lef_ide        fem_leg start_date_num 
    ##              9              2              9              0

``` r
# Clean the data to enable genetic matching (cannot have NAs)
df_clean_H1 <- na.omit(data[, c("cas_id", cleaning_vars)])
df_clean_H1
```

    ## # A tibble: 56 × 15
    ##    cas_id fem_sig days_of_peace pc_nd con_dur con_int con_iss war_par   gdp
    ##     <int>   <int>         <dbl> <int>   <int>   <dbl>   <int>   <int> <dbl>
    ##  1      4       0           517     1      14  0            0       3  3.31
    ##  2      5       0          1259     1      20  0.95         1       3  2.70
    ##  3      6       0          3558     0      28  0.821        1       3  3.55
    ##  4      7       0          5142     0      17  0            0       2  2.88
    ##  5      8       0          6514     0       2  0.5          0       3  3.66
    ##  6      9       0          5861     0       4  1            0       3  3.66
    ##  7     10       0             2     1      36  0.0278       1       7  2.11
    ##  8     11       0           114     1      38  0.0789       1       7  2.09
    ##  9     12       0            54     1      39  0.0769       1       7  2.09
    ## 10     13       0            29     1      39  0.0769       1       7  2.09
    ## # ℹ 46 more rows
    ## # ℹ 6 more variables: dem <int>, hum_rig <int>, fem_com <int>, lef_ide <int>,
    ## #   fem_leg <int>, start_date_num <dbl>

``` r
cat("Number of control/treatment units in sample (before cleaning):")
```

    ## Number of control/treatment units in sample (before cleaning):

``` r
table(data$fem_sig)
```

    ## 
    ##  0  1 
    ## 73  6

``` r
cat("Number of control/treatment units in sample (after cleaning):")
```

    ## Number of control/treatment units in sample (after cleaning):

``` r
table(df_clean_H1$fem_sig)
```

    ## 
    ##  0  1 
    ## 50  6

``` r
library(rgenoud)
```

    ## ##  rgenoud (Version 5.9-0.11, Build Date: 2024-10-03)
    ## ##  See http://sekhon.berkeley.edu/rgenoud for additional documentation.
    ## ##  Please cite software as:
    ## ##   Walter Mebane, Jr. and Jasjeet S. Sekhon. 2011.
    ## ##   ``Genetic Optimization Using Derivatives: The rgenoud package for R.''
    ## ##   Journal of Statistical Software, 42(11): 1-26. 
    ## ##

``` r
library(Matching)
```

    ## Loading required package: MASS

    ## Warning: package 'MASS' was built under R version 4.5.2

    ## 
    ## Attaching package: 'MASS'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     select

    ## ## 
    ## ##  Matching (Version 4.10-15, Build Date: 2024-10-14)
    ## ##  See https://www.jsekhon.com for additional documentation.
    ## ##  Please cite software as:
    ## ##   Jasjeet S. Sekhon. 2011. ``Multivariate and Propensity Score Matching
    ## ##   Software with Automated Balance Optimization: The Matching package for R.''
    ## ##   Journal of Statistical Software, 42(7): 1-52. 
    ## ##

``` r
set.seed(123)

# ====== DEFINE MATCHING OBJECTS ======

# Treatment 
Tr <- df_clean_H1$fem_sig

# Matching Matrix (X): ONLY contains pre-treatment covariates.
matching_vars <- pretreatment_covariates
X <- df_clean_H1[, matching_vars]
# Do not use outcome observations until matching is complete


# PREPARE CALIPER (for start_date_num)
# Calculate caliper value for start_date_num
desired_window_days <- 180
sd_date <- sd(df_clean_H1$start_date_num)
caliper_value <- desired_window_days / sd_date

# Create Caliper Vector
# We need a vector of Infs matching the number of columns in X
caliper_vec <- rep(Inf, ncol(X))

# Apply restriction ONLY to the start date column
date_index <- which(colnames(X) == "start_date_num")
caliper_vec[date_index] <- caliper_value

# ========== RUN GENMATCH ==============
genout_H1 <- GenMatch(Tr = Tr, X = X, BalanceMatrix = X, 
                   caliper = caliper_vec,
                   estimand = "ATT", pop.size = 5000, 
                   print.level = 0)

# ========== RUN MATCH ==============

m_out_H1 <- Match(Tr = Tr, X = X, Weight.matrix = genout_H1, 
               caliper = caliper_vec, 
               estimand = "ATT")

# ===== Report on matching summary ======

# Count how many times each treated unit appears in the match list
matches_per_treated <- table(m_out_H1$index.treated)

# Check the distribution (e.g., how many got 1 match, how many got 2, etc.)
table(matches_per_treated)
```

    ## matches_per_treated
    ## 1 
    ## 6

``` r
# Total treated units in original data
total_treated <- sum(Tr)

# Total treated units that successfully found a match
matched_treated <- length(unique(m_out_H1$index.treated))

cat("Original Treated:", total_treated, "\n")
```

    ## Original Treated: 6

``` r
cat("Matched Treated: ", matched_treated, "\n")
```

    ## Matched Treated:  6

``` r
cat("Dropped:         ", total_treated - matched_treated, "\n")
```

    ## Dropped:          0

``` r
# ===== Report Balance and Lowest P-Value ======
set.seed(123)
# treatment indicator is the dependent variable, check balance for all covariates
mb_formula_H1 <- fem_sig ~ con_dur + con_int + con_iss +  war_par + gdp + dem + hum_rig + fem_leg + fem_com + lef_ide + start_date_num

MatchBalance(mb_formula_H1, data = df_clean_H1, match.out = m_out_H1, nboots = 500)
```

    ## 
    ## ***** (V1) con_dur *****
    ##                        Before Matching        After Matching
    ## mean treatment........     27.333             27.333 
    ## mean control..........      20.68               19.5 
    ## std mean diff.........      47.54             55.971 
    ## 
    ## mean raw eQQ diff.....          6             7.8333 
    ## med  raw eQQ diff.....        3.5                6.5 
    ## max  raw eQQ diff.....         16                 19 
    ## 
    ## mean eCDF diff........    0.14162            0.13636 
    ## med  eCDF diff........    0.12667            0.16667 
    ## max  eCDF diff........    0.35333            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.84093            0.76302 
    ## T-test p-value........    0.31464            0.15974 
    ## KS Bootstrap p-value..      0.382              0.826 
    ## KS Naive p-value......    0.39891            0.93074 
    ## KS Statistic..........    0.35333            0.33333 
    ## 
    ## 
    ## ***** (V2) con_int *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.11265            0.11265 
    ## mean control..........    0.26814           0.082458 
    ## std mean diff.........    -86.378              16.77 
    ## 
    ## mean raw eQQ diff.....    0.19184           0.040991 
    ## med  raw eQQ diff.....    0.14263           0.016204 
    ## max  raw eQQ diff.....       0.55            0.10729 
    ## 
    ## mean eCDF diff........    0.18784           0.071429 
    ## med  eCDF diff........    0.18333                  0 
    ## max  eCDF diff........    0.38667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     0.3793             1.8253 
    ## T-test p-value........   0.099899            0.72072 
    ## KS Bootstrap p-value..      0.244              0.998 
    ## KS Naive p-value......    0.30081                  1 
    ## KS Statistic..........    0.38667            0.16667 
    ## 
    ## 
    ## ***** (V3) con_iss *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.66667            0.66667 
    ## mean control..........       0.78                0.5 
    ## std mean diff.........    -21.947             32.275 
    ## 
    ## mean raw eQQ diff.....          0            0.16667 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          0                  1 
    ## 
    ## mean eCDF diff........   0.056667           0.083333 
    ## med  eCDF diff........   0.056667           0.083333 
    ## max  eCDF diff........    0.11333            0.16667 
    ## 
    ## var ratio (Tr/Co).....     1.5229            0.88889 
    ## T-test p-value........    0.62384            0.57831 
    ## 
    ## 
    ## ***** (V4) war_par *****
    ##                        Before Matching        After Matching
    ## mean treatment........          5                  5 
    ## mean control..........       6.86             6.1667 
    ## std mean diff.........    -73.523            -46.117 
    ## 
    ## mean raw eQQ diff.....          3             2.1667 
    ## med  raw eQQ diff.....        0.5                0.5 
    ## max  raw eQQ diff.....         15                 10 
    ## 
    ## mean eCDF diff........   0.086061           0.071429 
    ## med  eCDF diff........        0.1                  0 
    ## max  eCDF diff........       0.18            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.16592            0.17128 
    ## T-test p-value........    0.19153            0.56147 
    ## KS Bootstrap p-value..      0.858              0.994 
    ## KS Naive p-value......    0.85647                  1 
    ## KS Statistic..........       0.18            0.16667 
    ## 
    ## 
    ## ***** (V5) gdp *****
    ##                        Before Matching        After Matching
    ## mean treatment........     3.2898             3.2898 
    ## mean control..........     2.7526             2.7601 
    ## std mean diff.........     66.288             65.373 
    ## 
    ## mean raw eQQ diff.....    0.51179             0.5297 
    ## med  raw eQQ diff.....    0.52796             0.5241 
    ## max  raw eQQ diff.....    0.82098            0.93254 
    ## 
    ## mean eCDF diff........    0.20213            0.19444 
    ## med  eCDF diff........    0.18667            0.16667 
    ## max  eCDF diff........    0.46667                0.5 
    ## 
    ## var ratio (Tr/Co).....     2.2964             2.0773 
    ## T-test p-value........    0.16866            0.11621 
    ## KS Bootstrap p-value..      0.128              0.354 
    ## KS Naive p-value......    0.13832            0.47403 
    ## KS Statistic..........    0.46667                0.5 
    ## 
    ## 
    ## ***** (V6) dem *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.83333            0.83333 
    ## mean control..........       0.32            0.66667 
    ## std mean diff.........     68.192              22.14 
    ## 
    ## mean raw eQQ diff.....        0.5            0.16667 
    ## med  raw eQQ diff.....        0.5                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........    0.17111           0.055556 
    ## med  eCDF diff........    0.16667                  0 
    ## max  eCDF diff........    0.34667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     2.5521              2.125 
    ## T-test p-value........    0.15838            0.57831 
    ## KS Bootstrap p-value..      0.112              0.902 
    ## KS Naive p-value......    0.17238                  1 
    ## KS Statistic..........    0.34667            0.16667 
    ## 
    ## 
    ## ***** (V7) hum_rig *****
    ##                        Before Matching        After Matching
    ## mean treatment........     10.167             10.167 
    ## mean control..........       6.32             8.8333 
    ## std mean diff.........     106.82             37.028 
    ## 
    ## mean raw eQQ diff.....     3.8333                  2 
    ## med  raw eQQ diff.....          4                1.5 
    ## max  raw eQQ diff.....          6                  4 
    ## 
    ## mean eCDF diff........        0.3            0.16667 
    ## med  eCDF diff........    0.27333            0.16667 
    ## max  eCDF diff........    0.73333                0.5 
    ## 
    ## var ratio (Tr/Co).....     1.6682             1.4461 
    ## T-test p-value........   0.046585            0.31494 
    ## KS Bootstrap p-value.. < 2.22e-16               0.27 
    ## KS Naive p-value......  0.0012302            0.35065 
    ## KS Statistic..........    0.73333                0.5 
    ## 
    ## 
    ## ***** (V8) fem_leg *****
    ##                        Before Matching        After Matching
    ## mean treatment........     1.1667             1.1667 
    ## mean control..........       1.46             1.6667 
    ## std mean diff.........    -38.967            -66.421 
    ## 
    ## mean raw eQQ diff.....    0.33333                0.5 
    ## med  raw eQQ diff.....          0                0.5 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........       0.08              0.125 
    ## med  eCDF diff........       0.08           0.083333 
    ## max  eCDF diff........       0.16            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.59816            0.53125 
    ## T-test p-value........    0.41188            0.45135 
    ## KS Bootstrap p-value..      0.762              0.536 
    ## KS Naive p-value......    0.87781            0.74026 
    ## KS Statistic..........       0.16            0.33333 
    ## 
    ## 
    ## ***** (V9) fem_com *****
    ##                        Before Matching        After Matching
    ## mean treatment........     1.8333             1.8333 
    ## mean control..........       1.12            0.83333 
    ## std mean diff.........     61.018              85.54 
    ## 
    ## mean raw eQQ diff.....    0.83333                  1 
    ## med  raw eQQ diff.....          1                  1 
    ## max  raw eQQ diff.....          2                  2 
    ## 
    ## mean eCDF diff........    0.17833               0.25 
    ## med  eCDF diff........    0.22333            0.33333 
    ## max  eCDF diff........    0.26667            0.33333 
    ## 
    ## var ratio (Tr/Co).....     1.1691             1.4138 
    ## T-test p-value........    0.20391            0.11626 
    ## KS Bootstrap p-value..       0.39              0.648 
    ## KS Naive p-value......    0.45736            0.84416 
    ## KS Statistic..........    0.26667            0.33333 
    ## 
    ## 
    ## ***** (V10) lef_ide *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.33333            0.33333 
    ## mean control..........       0.04                  0 
    ## std mean diff.........     56.804              64.55 
    ## 
    ## mean raw eQQ diff.....    0.16667            0.33333 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........    0.14667            0.16667 
    ## med  eCDF diff........    0.14667            0.16667 
    ## max  eCDF diff........    0.29333            0.33333 
    ## 
    ## var ratio (Tr/Co).....     6.8056                Inf 
    ## T-test p-value........    0.22441            0.14381 
    ## 
    ## 
    ## ***** (V11) start_date_num *****
    ##                        Before Matching        After Matching
    ## mean treatment........      10704              10704 
    ## mean control..........      11066              10666 
    ## std mean diff.........    -22.292             2.3179 
    ## 
    ## mean raw eQQ diff.....     647.83             83.333 
    ## med  raw eQQ diff.....      432.5               92.5 
    ## max  raw eQQ diff.....       1935                129 
    ## 
    ## mean eCDF diff........        0.1           0.083333 
    ## med  eCDF diff........   0.076667           0.083333 
    ## max  eCDF diff........       0.34            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.82872             1.0209 
    ## T-test p-value........    0.62658            0.32108 
    ## KS Bootstrap p-value..      0.436                  1 
    ## KS Naive p-value......    0.46919                  1 
    ## KS Statistic..........       0.34            0.16667 
    ## 
    ## 
    ## Before Matching Minimum p.value: < 2.22e-16 
    ## Variable Name(s): hum_rig  Number(s): 7 
    ## 
    ## After Matching Minimum p.value: 0.11621 
    ## Variable Name(s): gdp  Number(s): 5

``` r
#install.packages("cobalt")
library(cobalt)
```

    ## Warning: package 'cobalt' was built under R version 4.5.2

    ##  cobalt (Version 5.1.0, Build Date: 2026-11-24)

``` r
love.plot(mb_formula_H1, 
          data = df_clean_H1, 
          weights = m_out_H1, # Use the match object as the source of weights
          binary = "std",
          thresholds = c(m = .25),
          alpha = 0.7,
          title = "Covariate Balance (SMD)",
          grid = TRUE)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20H1:%20Love%20Plots-1.png)<!-- -->

``` r
love.plot(mb_formula_H1, 
          data = df_clean_H1, 
          weights = m_out_H1, # Use the match object as the source of weights
          stats = "ks.statistics", # Change to KS statistics
          binary = "std",
          thresholds = c(ks = 0.1), 
          alpha = 0.7,
          grid = TRUE,
          title = "Covariate Balance (KS Statistics)")
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20H1:%20Love%20Plots-2.png)<!-- -->

``` r
library(ggplot2)
```

    ## Warning: package 'ggplot2' was built under R version 4.5.2

``` r
library(gridExtra) # Required for arranging plots
```

    ## Warning: package 'gridExtra' was built under R version 4.5.2

    ## 
    ## Attaching package: 'gridExtra'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     combine

``` r
# Panel A: Good Balance (Continuous - ECDF)
p1 <- bal.plot(m_out_H1, treat = Tr, covs = X, 
               var.name = "start_date_num", type = "ecdf") + 
      ggtitle("A. Good Balance: Start Date")

# Panel B: Poor Balance (Continuous - ECDF)
p2 <- bal.plot(m_out_H1, treat = Tr, covs = X, 
               var.name = "gdp", type = "ecdf") + 
      ggtitle("B. Poor Balance: GDP")

# Panel C: Good Balance (Discrete - Histogram)
p3 <- bal.plot(m_out_H1, treat = Tr, covs = X, 
               var.name = "dem", type = "histogram") + 
      ggtitle("C. Good Balance: Democracy")

# Panel D: Poor Balance (Discrete - Histogram)
p4 <- bal.plot(m_out_H1, treat = Tr, covs = X, 
               var.name = "hum_rig", type = "histogram") + 
      ggtitle("D. Poor Balance: Human Rights")

# Arrange plots into a 2x2 grid
grid.arrange(p1, p2, p3, p4, nrow = 2)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20H1:%20Covariate%20Distributional%20Balance-1.png)<!-- -->

``` r
bal.tab(mb_formula_H1, 
        data = df_clean_H1, 
        weights = m_out_H1, # Use the match object as the source of weights
        estimand = "ATT",
        binary = "std",      # <--- Forces binary vars to use SMD
        continuous = "std",  # <--- Forces continuous vars (default) to use SMD
        un = TRUE,
        stats = c("m", "v", "ks"),   # Mean diffs, Variance ratios, KS stats
        thresholds = c(m = 0.25, ks = 0.1))
```

    ## Balance Measures
    ##                   Type Diff.Un V.Ratio.Un  KS.Un Diff.Adj         M.Threshold
    ## con_dur        Contin.  0.4754     0.8409 0.3533   0.5597 Not Balanced, >0.25
    ## con_int        Contin. -0.8638     0.3793 0.3867   0.1677     Balanced, <0.25
    ## con_iss         Binary -0.2404          . 0.1133   0.3536 Not Balanced, >0.25
    ## war_par        Contin. -0.7352     0.1659 0.1800  -0.4612 Not Balanced, >0.25
    ## gdp            Contin.  0.6629     2.2964 0.4667   0.6537 Not Balanced, >0.25
    ## dem            Contin.  0.6819     2.5521 0.3467   0.2214     Balanced, <0.25
    ## hum_rig        Contin.  1.0682     1.6682 0.7333   0.3703 Not Balanced, >0.25
    ## fem_leg        Contin. -0.3897     0.5982 0.1600  -0.6642 Not Balanced, >0.25
    ## fem_com        Contin.  0.6102     1.1691 0.2667   0.8554 Not Balanced, >0.25
    ## lef_ide         Binary  0.6223          . 0.2933   0.7071 Not Balanced, >0.25
    ## start_date_num Contin. -0.2229     0.8287 0.3400   0.0232     Balanced, <0.25
    ##                V.Ratio.Adj KS.Adj       KS.Threshold
    ## con_dur             0.7630 0.3333 Not Balanced, >0.1
    ## con_int             1.8253 0.1667 Not Balanced, >0.1
    ## con_iss                  . 0.1667 Not Balanced, >0.1
    ## war_par             0.1713 0.1667 Not Balanced, >0.1
    ## gdp                 2.0773 0.5000 Not Balanced, >0.1
    ## dem                 2.1250 0.1667 Not Balanced, >0.1
    ## hum_rig             1.4461 0.5000 Not Balanced, >0.1
    ## fem_leg             0.5312 0.3333 Not Balanced, >0.1
    ## fem_com             1.4138 0.3333 Not Balanced, >0.1
    ## lef_ide                  . 0.3333 Not Balanced, >0.1
    ## start_date_num      1.0209 0.1667 Not Balanced, >0.1
    ## 
    ## Balance tally for mean differences
    ##                     count
    ## Balanced, <0.25         3
    ## Not Balanced, >0.25     8
    ## 
    ## Variable with the greatest mean difference
    ##  Variable Diff.Adj         M.Threshold
    ##   fem_com   0.8554 Not Balanced, >0.25
    ## 
    ## Balance tally for KS statistics
    ##                    count
    ## Balanced, <0.1         0
    ## Not Balanced, >0.1    11
    ## 
    ## Variable with the greatest KS statistic
    ##  Variable KS.Adj       KS.Threshold
    ##       gdp    0.5 Not Balanced, >0.1
    ## 
    ## Effective sample sizes
    ##            Control Treated
    ## Unadjusted      50       6
    ## Adjusted         6       6

``` r
library(Matching)

get_balance_table <- function(formula, data, match_out, nboots = 500) {
  
  # 1. Run MatchBalance
  mb <- MatchBalance(formula, data = data, match.out = match_out, nboots = nboots, print.level = 0)
  
  # 2. Define the "Nested" Null Coalescing Operator 
  #    (This allows us to chain checks: "Try A, if NULL try B, if NULL try C")
  `%||%` <- function(a, b) if (is.null(a)) b else a

  # 3. Define the Extractors
  #    T-Test: Simple check
  get_tt <- function(x) x$tt$p.value %||% NA
  
  #    KS-Test: The "Nested" Approach
  #    1. Try nested bootstrap (x$ks$ks.boot.pvalue) <--- PRIORITY
  #    2. Try top-level bootstrap (x$ks.boot.pvalue)
  #    3. Try standard KS (x$ks$p.value)
  get_ks <- function(x) x$ks$ks.boot.pvalue %||% x$ks.boot.pvalue %||% x$ks$p.value %||% NA

  # 4. Extract efficiently with sapply
  idx <- seq_along(mb$AfterMatching)
  vars <- all.vars(formula)[-1]
  final_names <- if(length(vars) == length(idx)) vars else paste0("Var_", idx)

  df <- data.frame(
    Variable  = final_names,
    Pre_T_P   = round(sapply(idx, function(i) get_tt(mb$BeforeMatching[[i]])), 3),
    Post_T_P  = round(sapply(idx, function(i) get_tt(mb$AfterMatching[[i]])), 3),
    Pre_KS_P  = round(sapply(idx, function(i) get_ks(mb$BeforeMatching[[i]])), 3),
    Post_KS_P = round(sapply(idx, function(i) get_ks(mb$AfterMatching[[i]])), 3)
  )
  
  # 5. Status: Pass if (KS is NA or >0.05) AND (T-test > 0.05)
  df$Status <- ifelse((is.na(df$Post_KS_P) | df$Post_KS_P > 0.1) & df$Post_T_P > 0.1, "PASS", "FAIL")
  
  return(df)
}
```

``` r
set.seed(123)
# --- Call Function ---
balance_table_H1 <- get_balance_table(
  formula = mb_formula_H1, 
  data = df_clean_H1, 
  match_out = m_out_H1, 
  nboots = 500
)

balance_table_H1
```

    ##          Variable Pre_T_P Post_T_P Pre_KS_P Post_KS_P Status
    ## 1         con_dur   0.315    0.160    0.382     0.826   PASS
    ## 2         con_int   0.100    0.721    0.244     0.998   PASS
    ## 3         con_iss   0.624    0.578       NA        NA   PASS
    ## 4         war_par   0.192    0.561    0.858     0.994   PASS
    ## 5             gdp   0.169    0.116    0.128     0.354   PASS
    ## 6             dem   0.158    0.578    0.112     0.902   PASS
    ## 7         hum_rig   0.047    0.315    0.000     0.270   PASS
    ## 8         fem_leg   0.412    0.451    0.762     0.536   PASS
    ## 9         fem_com   0.204    0.116    0.390     0.648   PASS
    ## 10        lef_ide   0.224    0.144       NA        NA   PASS
    ## 11 start_date_num   0.627    0.321    0.436     1.000   PASS

### Hypothesis 1A: fem-sig on days_of_peace (peace duration)

``` r
# Include outcome variable for effect estimate
Y  <- df_clean_H1$days_of_peace
m_out_H1A <- Match(Y = Y, Tr = Tr, X = X, Weight.matrix = genout_H1, 
               caliper = caliper_vec, 
               estimand = "ATT")

# ===== Estimate Treatment Effect, SE, and CI ======
summary(m_out_H1A)
```

    ## 
    ## Estimate...  2624.2 
    ## AI SE......  1031.8 
    ## T-stat.....  2.5433 
    ## p.val......  0.01098 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6 
    ## 
    ## Caliper (SDs)........................................   Inf Inf Inf Inf Inf Inf Inf Inf Inf Inf 0.1023685 
    ## Number of obs dropped by 'exact' or 'caliper'  0

``` r
ATT_est <- m_out_H1A$est
ATT_se <- m_out_H1A$se

#----- Get Confidence Intervals ------
# CI bounds given by point estimate +/- margin of error
# CV for 95% interval is 1.96
ci_lower95 <- ATT_est - 1.96 * ATT_se
ci_upper95 <- ATT_est + 1.96 * ATT_se
# CV for 99% interval is 2.576
ci_lower99 <- ATT_est - 2.576 * ATT_se
ci_upper99 <- ATT_est + 2.576 * ATT_se

print(paste("Estimated ATT:", round(ATT_est, 2)))
```

    ## [1] "Estimated ATT: 2624.17"

``` r
print(paste("Standard Error:", round(ATT_se, 2)))
```

    ## [1] "Standard Error: 1031.78"

``` r
print(paste("95% CI: [", round(ci_lower95, 3), ",", round(ci_upper95, 3), "]"))
```

    ## [1] "95% CI: [ 601.876 , 4646.458 ]"

``` r
print(paste("99% CI: [", round(ci_lower99, 3), ",", round(ci_upper99, 3), "]"))
```

    ## [1] "99% CI: [ -33.701 , 5282.035 ]"

### Hypothesis 1B: fem-sig on pc_nd (peace ends and conflict resumes)

``` r
# Outcome
Y  <- df_clean_H1$pc_nd
m_out_H1B <- Match(Y = Y, Tr = Tr, X = X, Weight.matrix = genout_H1, 
               caliper = caliper_vec, 
               estimand = "ATT")

# ===== Estimate Treatment Effect, SE, and CI ======

summary(m_out_H1B)
```

    ## 
    ## Estimate...  -0.5 
    ## AI SE......  0.20412 
    ## T-stat.....  -2.4495 
    ## p.val......  0.014306 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6 
    ## 
    ## Caliper (SDs)........................................   Inf Inf Inf Inf Inf Inf Inf Inf Inf Inf 0.1023685 
    ## Number of obs dropped by 'exact' or 'caliper'  0

``` r
ATT_est <- m_out_H1B$est
ATT_se <- m_out_H1B$se

#----- Get Confidence Intervals ------
# CI bounds given by point estimate +/- margin of error
# CV for 95% interval is 1.96
ci_lower95 <- ATT_est - 1.96 * ATT_se
ci_upper95 <- ATT_est + 1.96 * ATT_se
# CV for 99% interval is 2.576
ci_lower99 <- ATT_est - 2.576 * ATT_se
ci_upper99 <- ATT_est + 2.576 * ATT_se

print(paste("Estimated ATT:", round(ATT_est, 2)))
```

    ## [1] "Estimated ATT: -0.5"

``` r
print(paste("Standard Error:", round(ATT_se, 2)))
```

    ## [1] "Standard Error: 0.2"

``` r
print(paste("95% CI: [", round(ci_lower95, 3), ",", round(ci_upper95, 3), "]"))
```

    ## [1] "95% CI: [ -0.9 , -0.1 ]"

``` r
print(paste("99% CI: [", round(ci_lower99, 3), ",", round(ci_upper99, 3), "]"))
```

    ## [1] "99% CI: [ -1.026 , 0.026 ]"

### Model H1: Rosenbaum Bounds Sensitivity Analysis

``` r
# Run Sensitivity Analysis on Durability (Days of Peace)
#install.packages("rbounds")
library(rbounds)

# Obtain indexes for matched treatment and control units
treated_indices <- m_out_H1$index.treated
control_indices <- m_out_H1$index.control

# Extract 'Days of Peace' for both groups
days_Tr <- as.numeric(df_clean_H1$days_of_peace[m_out_H1$index.treated])
days_Co <- as.numeric(df_clean_H1$days_of_peace[m_out_H1$index.control])

# P-Value
psens_H1A <- psens(x = days_Tr, 
                   y = days_Co, 
                   Gamma = 3, # We check up to a "tripling" of the odds of hidden bias
                   GammaInc = 0.5) # We move in steps of 0.5
# The probability of assignment to treatment under hidden bias Gamma
# For Upper Bound (worst case), we assume bias helps the observed effect

# Hodges-Lehmann Estimate (non-parametric)
hlsens_H1A <- hlsens(x = days_Tr, 
                   y = days_Co, 
                   pr = 0.5,
                   Gamma = 10, 
                   GammaInc = 1) 
```

    ## Warning in wilcox.test.default(trt, ctrl, paired = TRUE, conf.int = TRUE, :
    ## requested conf.level not achievable

``` r
psens_H1A
```

    ## 
    ##  Rosenbaum Sensitivity Test for Wilcoxon Signed Rank P-Value 
    ##  
    ## Unconfounded estimate ....  0.0579 
    ## 
    ##  Gamma Lower bound Upper bound
    ##    1.0      0.0579      0.0579
    ##    1.5      0.0200      0.1239
    ##    2.0      0.0072      0.1869
    ##    2.5      0.0027      0.2432
    ##    3.0      0.0010      0.2930
    ## 
    ##  Note: Gamma is Odds of Differential Assignment To
    ##  Treatment Due to Unobserved Factors 
    ## 

``` r
# result is only "marginally significant" (p=0.06) assuming no hidden bias
# statistical significance disappears with even a tiny amount of hidden bias
hlsens_H1A
```

    ## 
    ##  Rosenbaum Sensitivity Test for Hodges-Lehmann Point Estimate 
    ##  
    ## Unconfounded estimate ....  2661 
    ## 
    ##  Gamma Lower bound Upper bound
    ##      1      2661.0      2661.0
    ##      2      1492.5      3183.0
    ##      3      1165.5      3774.5
    ##      4       574.0      4171.0
    ##      5       518.0      4693.0
    ##      6       518.0      4693.0
    ##      7       -17.5      5339.0
    ##      8       -17.5      5339.0
    ##      9       -17.5      5339.0
    ##     10       -73.5      5861.0
    ## 
    ##  Note: Gamma is Odds of Differential Assignment To
    ##  Treatment Due to Unobserved Factors 
    ## 

``` r
# magnitude of the effect point estimate is quite robust
#it would take a massive amount of unobserved bias (Gamma = 7) to reduce the estimated effect to zero
# even if unobserved factors caused massive selection bias, the underlying signal still suggests a positive effect on duration
```

``` r
# Run Sensitivity Analysis on Durability (Peace Ended)

# Obtain indexes for matched treatment and control units
treated_indices <- m_out_H1$index.treated
control_indices <- m_out_H1$index.control

# 2. Extract 'Peace Ended' for both groups
pc_Tr <- as.numeric(df_clean_H1$pc_nd[m_out_H1$index.treated])
pc_Co <- as.numeric(df_clean_H1$pc_nd[m_out_H1$index.control])

dis_T1_C0 <- sum(pc_Tr == 1 & pc_Co == 0)
dis_T0_C1 <- sum(pc_Tr == 0 & pc_Co == 1)

cat("Discordant Pairs (Treat=1, Cont=0):", dis_T1_C0, "\n")
```

    ## Discordant Pairs (Treat=1, Cont=0): 0

``` r
cat("Discordant Pairs (Treat=0, Cont=1):", dis_T0_C1, "\n")
```

    ## Discordant Pairs (Treat=0, Cont=1): 3

``` r
# Use binarysens with the counts
# Gamma 3, step 0.1
binarysens(dis_T1_C0, dis_T0_C1, Gamma=3, GammaInc=0.5)
```

    ## 
    ##  Rosenbaum Sensitivity Test 
    ##  
    ## Unconfounded estimate ....  0 
    ## 
    ##  Gamma Lower bound Upper bound
    ##    1.0           0           0
    ##    1.5           0           0
    ##    2.0           0           0
    ##    2.5           0           0
    ##    3.0           0           0
    ## 
    ##  Note: Gamma is Odds of Differential Assignment To
    ##  Treatment Due to Unobserved Factors 
    ## 

``` r
# underpowered due to small number of discordant pairs
```

### H1: Robustness check

``` r
# ============== Remove NAs from ALL necessary variables==================

# Specify variables of interest
pretreatment_covariates <- c("con_dur", "con_int", "con_iss", "war_par", "gdp", "dem", "hum_rig", "fem_com", "lef_ide", "fem_leg", "start_date_num")
treatnent_var <- c("fem_sig")
outcome_vars <- c("days_of_peace", "pc_nd")

# additional covariates for matching (used as controls by Krause et al.)
add_covariates <- c("pow_sha", "quo", "un_pea_con") 

cleaning_vars <- c(treatnent_var, outcome_vars, pretreatment_covariates, add_covariates)

# Check which columns contain missing values
colSums(is.na(data[, cleaning_vars])) 
```

    ##        fem_sig  days_of_peace          pc_nd        con_dur        con_int 
    ##              0              0              0              0              0 
    ##        con_iss        war_par            gdp            dem        hum_rig 
    ##              0              0              9              0              9 
    ##        fem_com        lef_ide        fem_leg start_date_num        pow_sha 
    ##              9              2              9              0              0 
    ##            quo     un_pea_con 
    ##              0              0

``` r
# Clean the data to enable genetic matching (cannot have NAs)
df_clean_rb1 <- na.omit(data[, c("cas_id", cleaning_vars)])
df_clean_rb1
```

    ## # A tibble: 56 × 18
    ##    cas_id fem_sig days_of_peace pc_nd con_dur con_int con_iss war_par   gdp
    ##     <int>   <int>         <dbl> <int>   <int>   <dbl>   <int>   <int> <dbl>
    ##  1      4       0           517     1      14  0            0       3  3.31
    ##  2      5       0          1259     1      20  0.95         1       3  2.70
    ##  3      6       0          3558     0      28  0.821        1       3  3.55
    ##  4      7       0          5142     0      17  0            0       2  2.88
    ##  5      8       0          6514     0       2  0.5          0       3  3.66
    ##  6      9       0          5861     0       4  1            0       3  3.66
    ##  7     10       0             2     1      36  0.0278       1       7  2.11
    ##  8     11       0           114     1      38  0.0789       1       7  2.09
    ##  9     12       0            54     1      39  0.0769       1       7  2.09
    ## 10     13       0            29     1      39  0.0769       1       7  2.09
    ## # ℹ 46 more rows
    ## # ℹ 9 more variables: dem <int>, hum_rig <int>, fem_com <int>, lef_ide <int>,
    ## #   fem_leg <int>, start_date_num <dbl>, pow_sha <int>, quo <int>,
    ## #   un_pea_con <dbl>

``` r
# Check for dropped units
cat("Number of control/treatment units in sample (before cleaning):")
```

    ## Number of control/treatment units in sample (before cleaning):

``` r
table(data$fem_sig)
```

    ## 
    ##  0  1 
    ## 73  6

``` r
cat("Number of control/treatment units in sample (after cleaning):")
```

    ## Number of control/treatment units in sample (after cleaning):

``` r
table(df_clean_rb1$fem_sig)
```

    ## 
    ##  0  1 
    ## 50  6

``` r
set.seed(123)
# ============ DEFINE MATCHING OBJECTS ================

# Treatment 
Tr <- df_clean_rb1$fem_sig

# Matching Matrix (X)
matching_vars <- c(pretreatment_covariates, add_covariates) #include additional covariates
X <- df_clean_rb1[, matching_vars]


# PREPARE CALIPER (For start_date_num)
desired_window_days <- 180 #90 causes treatment units to be dropped
sd_date <- sd(df_clean_rb1$start_date_num)
caliper_value <- desired_window_days / sd_date

# Create Caliper Vector
# We need a vector of Infs matching the number of columns in X
caliper_vec <- rep(Inf, ncol(X))

# Apply restriction ONLY to the date column
date_index <- which(colnames(X) == "start_date_num")
caliper_vec[date_index] <- caliper_value

# ================ RUN GENMATCH ===============
genout_rb1 <- GenMatch(Tr = Tr, X = X, BalanceMatrix = X,
                   caliper = caliper_vec,
                   estimand = "ATT", pop.size = 5000, 
                   print.level = 0)

# ================ RUN MATCH ===================
m_out_rb1 <- Match(Tr = Tr, X = X, Weight.matrix = genout_rb1, 
               caliper = caliper_vec, 
               estimand = "ATT")

# ===== Report Summary of Matching Results ======
# Count how many times each treated unit appears in the match list
matches_per_treated <- table(m_out_rb1$index.treated)
# Check the distribution (e.g., how many got 1 match, how many got 2, etc.)
table(matches_per_treated)
```

    ## matches_per_treated
    ## 1 
    ## 6

``` r
# Total treated units in original data
total_treated <- sum(Tr)

# Total treated units that successfully found a match
matched_treated <- length(unique(m_out_rb1$index.treated))

cat("Original Treated:", total_treated, "\n")
```

    ## Original Treated: 6

``` r
cat("Matched Treated: ", matched_treated, "\n")
```

    ## Matched Treated:  6

``` r
cat("Dropped:         ", total_treated - matched_treated, "\n")
```

    ## Dropped:          0

``` r
# ===== Report Balance and Lowest P-Value ======
set.seed(123)
# treatment indicator is the dependent variable, check balance for all covariates
mb_formula_rb1 <- fem_sig ~ con_dur + con_int + con_iss +  war_par + gdp + dem + hum_rig + fem_leg + fem_com + lef_ide + start_date_num + pow_sha + quo + un_pea_con

MatchBalance(mb_formula_rb1, data = df_clean_rb1, match.out = m_out_rb1, nboots = 500)
```

    ## 
    ## ***** (V1) con_dur *****
    ##                        Before Matching        After Matching
    ## mean treatment........     27.333             27.333 
    ## mean control..........      20.68               19.5 
    ## std mean diff.........      47.54             55.971 
    ## 
    ## mean raw eQQ diff.....          6             7.8333 
    ## med  raw eQQ diff.....        3.5                6.5 
    ## max  raw eQQ diff.....         16                 19 
    ## 
    ## mean eCDF diff........    0.14162            0.13636 
    ## med  eCDF diff........    0.12667            0.16667 
    ## max  eCDF diff........    0.35333            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.84093            0.76302 
    ## T-test p-value........    0.31464            0.15974 
    ## KS Bootstrap p-value..      0.382              0.826 
    ## KS Naive p-value......    0.39891            0.93074 
    ## KS Statistic..........    0.35333            0.33333 
    ## 
    ## 
    ## ***** (V2) con_int *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.11265            0.11265 
    ## mean control..........    0.26814           0.082458 
    ## std mean diff.........    -86.378              16.77 
    ## 
    ## mean raw eQQ diff.....    0.19184           0.040991 
    ## med  raw eQQ diff.....    0.14263           0.016204 
    ## max  raw eQQ diff.....       0.55            0.10729 
    ## 
    ## mean eCDF diff........    0.18784           0.071429 
    ## med  eCDF diff........    0.18333                  0 
    ## max  eCDF diff........    0.38667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     0.3793             1.8253 
    ## T-test p-value........   0.099899            0.72072 
    ## KS Bootstrap p-value..      0.244              0.998 
    ## KS Naive p-value......    0.30081                  1 
    ## KS Statistic..........    0.38667            0.16667 
    ## 
    ## 
    ## ***** (V3) con_iss *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.66667            0.66667 
    ## mean control..........       0.78                0.5 
    ## std mean diff.........    -21.947             32.275 
    ## 
    ## mean raw eQQ diff.....          0            0.16667 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          0                  1 
    ## 
    ## mean eCDF diff........   0.056667           0.083333 
    ## med  eCDF diff........   0.056667           0.083333 
    ## max  eCDF diff........    0.11333            0.16667 
    ## 
    ## var ratio (Tr/Co).....     1.5229            0.88889 
    ## T-test p-value........    0.62384            0.57831 
    ## 
    ## 
    ## ***** (V4) war_par *****
    ##                        Before Matching        After Matching
    ## mean treatment........          5                  5 
    ## mean control..........       6.86             6.1667 
    ## std mean diff.........    -73.523            -46.117 
    ## 
    ## mean raw eQQ diff.....          3             2.1667 
    ## med  raw eQQ diff.....        0.5                0.5 
    ## max  raw eQQ diff.....         15                 10 
    ## 
    ## mean eCDF diff........   0.086061           0.071429 
    ## med  eCDF diff........        0.1                  0 
    ## max  eCDF diff........       0.18            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.16592            0.17128 
    ## T-test p-value........    0.19153            0.56147 
    ## KS Bootstrap p-value..      0.858              0.994 
    ## KS Naive p-value......    0.85647                  1 
    ## KS Statistic..........       0.18            0.16667 
    ## 
    ## 
    ## ***** (V5) gdp *****
    ##                        Before Matching        After Matching
    ## mean treatment........     3.2898             3.2898 
    ## mean control..........     2.7526             2.7601 
    ## std mean diff.........     66.288             65.373 
    ## 
    ## mean raw eQQ diff.....    0.51179             0.5297 
    ## med  raw eQQ diff.....    0.52796             0.5241 
    ## max  raw eQQ diff.....    0.82098            0.93254 
    ## 
    ## mean eCDF diff........    0.20213            0.19444 
    ## med  eCDF diff........    0.18667            0.16667 
    ## max  eCDF diff........    0.46667                0.5 
    ## 
    ## var ratio (Tr/Co).....     2.2964             2.0773 
    ## T-test p-value........    0.16866            0.11621 
    ## KS Bootstrap p-value..      0.128              0.354 
    ## KS Naive p-value......    0.13832            0.47403 
    ## KS Statistic..........    0.46667                0.5 
    ## 
    ## 
    ## ***** (V6) dem *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.83333            0.83333 
    ## mean control..........       0.32            0.66667 
    ## std mean diff.........     68.192              22.14 
    ## 
    ## mean raw eQQ diff.....        0.5            0.16667 
    ## med  raw eQQ diff.....        0.5                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........    0.17111           0.055556 
    ## med  eCDF diff........    0.16667                  0 
    ## max  eCDF diff........    0.34667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     2.5521              2.125 
    ## T-test p-value........    0.15838            0.57831 
    ## KS Bootstrap p-value..      0.112              0.902 
    ## KS Naive p-value......    0.17238                  1 
    ## KS Statistic..........    0.34667            0.16667 
    ## 
    ## 
    ## ***** (V7) hum_rig *****
    ##                        Before Matching        After Matching
    ## mean treatment........     10.167             10.167 
    ## mean control..........       6.32             8.8333 
    ## std mean diff.........     106.82             37.028 
    ## 
    ## mean raw eQQ diff.....     3.8333                  2 
    ## med  raw eQQ diff.....          4                1.5 
    ## max  raw eQQ diff.....          6                  4 
    ## 
    ## mean eCDF diff........        0.3            0.16667 
    ## med  eCDF diff........    0.27333            0.16667 
    ## max  eCDF diff........    0.73333                0.5 
    ## 
    ## var ratio (Tr/Co).....     1.6682             1.4461 
    ## T-test p-value........   0.046585            0.31494 
    ## KS Bootstrap p-value.. < 2.22e-16               0.27 
    ## KS Naive p-value......  0.0012302            0.35065 
    ## KS Statistic..........    0.73333                0.5 
    ## 
    ## 
    ## ***** (V8) fem_leg *****
    ##                        Before Matching        After Matching
    ## mean treatment........     1.1667             1.1667 
    ## mean control..........       1.46             1.6667 
    ## std mean diff.........    -38.967            -66.421 
    ## 
    ## mean raw eQQ diff.....    0.33333                0.5 
    ## med  raw eQQ diff.....          0                0.5 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........       0.08              0.125 
    ## med  eCDF diff........       0.08           0.083333 
    ## max  eCDF diff........       0.16            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.59816            0.53125 
    ## T-test p-value........    0.41188            0.45135 
    ## KS Bootstrap p-value..      0.762              0.536 
    ## KS Naive p-value......    0.87781            0.74026 
    ## KS Statistic..........       0.16            0.33333 
    ## 
    ## 
    ## ***** (V9) fem_com *****
    ##                        Before Matching        After Matching
    ## mean treatment........     1.8333             1.8333 
    ## mean control..........       1.12            0.83333 
    ## std mean diff.........     61.018              85.54 
    ## 
    ## mean raw eQQ diff.....    0.83333                  1 
    ## med  raw eQQ diff.....          1                  1 
    ## max  raw eQQ diff.....          2                  2 
    ## 
    ## mean eCDF diff........    0.17833               0.25 
    ## med  eCDF diff........    0.22333            0.33333 
    ## max  eCDF diff........    0.26667            0.33333 
    ## 
    ## var ratio (Tr/Co).....     1.1691             1.4138 
    ## T-test p-value........    0.20391            0.11626 
    ## KS Bootstrap p-value..       0.39              0.648 
    ## KS Naive p-value......    0.45736            0.84416 
    ## KS Statistic..........    0.26667            0.33333 
    ## 
    ## 
    ## ***** (V10) lef_ide *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.33333            0.33333 
    ## mean control..........       0.04                  0 
    ## std mean diff.........     56.804              64.55 
    ## 
    ## mean raw eQQ diff.....    0.16667            0.33333 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........    0.14667            0.16667 
    ## med  eCDF diff........    0.14667            0.16667 
    ## max  eCDF diff........    0.29333            0.33333 
    ## 
    ## var ratio (Tr/Co).....     6.8056                Inf 
    ## T-test p-value........    0.22441            0.14381 
    ## 
    ## 
    ## ***** (V11) start_date_num *****
    ##                        Before Matching        After Matching
    ## mean treatment........      10704              10704 
    ## mean control..........      11066              10666 
    ## std mean diff.........    -22.292             2.3179 
    ## 
    ## mean raw eQQ diff.....     647.83             83.333 
    ## med  raw eQQ diff.....      432.5               92.5 
    ## max  raw eQQ diff.....       1935                129 
    ## 
    ## mean eCDF diff........        0.1           0.083333 
    ## med  eCDF diff........   0.076667           0.083333 
    ## max  eCDF diff........       0.34            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.82872             1.0209 
    ## T-test p-value........    0.62658            0.32108 
    ## KS Bootstrap p-value..      0.436                  1 
    ## KS Naive p-value......    0.46919                  1 
    ## KS Statistic..........       0.34            0.16667 
    ## 
    ## 
    ## ***** (V12) pow_sha *****
    ##                        Before Matching        After Matching
    ## mean treatment........        1.5                1.5 
    ## mean control..........       1.84                  2 
    ## std mean diff.........    -62.075            -91.287 
    ## 
    ## mean raw eQQ diff.....        0.5                0.5 
    ## med  raw eQQ diff.....        0.5                0.5 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........      0.095            0.16667 
    ## med  eCDF diff........       0.09            0.16667 
    ## max  eCDF diff........        0.2            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.59466               0.75 
    ## T-test p-value........    0.20691            0.16971 
    ## KS Bootstrap p-value..      0.462              0.444 
    ## KS Naive p-value......    0.51726            0.54545 
    ## KS Statistic..........        0.2            0.33333 
    ## 
    ## 
    ## ***** (V13) quo *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.33333            0.33333 
    ## mean control..........       0.06            0.16667 
    ## std mean diff.........     52.931             32.275 
    ## 
    ## mean raw eQQ diff.....    0.16667            0.16667 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........    0.13667           0.083333 
    ## med  eCDF diff........    0.13667           0.083333 
    ## max  eCDF diff........    0.27333            0.16667 
    ## 
    ## var ratio (Tr/Co).....     4.6336                1.6 
    ## T-test p-value........    0.25405            0.57831 
    ## 
    ## 
    ## ***** (V14) un_pea_con *****
    ##                        Before Matching        After Matching
    ## mean treatment........       4504               4504 
    ## mean control..........     690.39                  0 
    ## std mean diff.........     50.952             60.176 
    ## 
    ## mean raw eQQ diff.....     2821.9               4504 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....     9194.8              17794 
    ## 
    ## mean eCDF diff........    0.13378            0.16667 
    ## med  eCDF diff........    0.12667            0.16667 
    ## max  eCDF diff........    0.27333            0.33333 
    ## 
    ## var ratio (Tr/Co).....     9.9881                Inf 
    ## T-test p-value........    0.26855             0.1673 
    ## KS Bootstrap p-value..      0.314              0.256 
    ## KS Naive p-value......     0.3661            0.45455 
    ## KS Statistic..........    0.27333            0.33333 
    ## 
    ## 
    ## Before Matching Minimum p.value: < 2.22e-16 
    ## Variable Name(s): hum_rig  Number(s): 7 
    ## 
    ## After Matching Minimum p.value: 0.11621 
    ## Variable Name(s): gdp  Number(s): 5

``` r
#install.packages("cobalt")
library(cobalt)

love.plot(mb_formula_rb1, 
          data = df_clean_rb1, 
          weights = m_out_rb1, # Use the match object as the source of weights
          binary = "std",
          thresholds = c(m = .25),
          alpha = 0.7,
          title = "Covariate Balance (SMD)",
          grid = TRUE)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20R1:%20Love%20Plots-1.png)<!-- -->

``` r
love.plot(mb_formula_rb1, 
          data = df_clean_rb1, 
          weights = m_out_rb1, # Use the match object as the source of weights
          stats = "ks.statistics", # Change to KS statistics
          binary = "std",
          thresholds = c(ks = 0.1), 
          alpha = 0.7,
          grid = TRUE,
          title = "Covariate Balance (KS Statistics)")
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20R1:%20Love%20Plots-2.png)<!-- -->

``` r
bal.tab(mb_formula_rb1, 
        data = df_clean_rb1, 
        weights = m_out_rb1, # Use the match object as the source of weights
        estimand = "ATT",
        binary = "std",      # <--- Forces binary vars to use SMD
        continuous = "std",  # <--- Forces continuous vars (default) to use SMD
        un = TRUE,
        stats = c("m", "v", "ks"),   # Mean diffs, Variance ratios, KS stats
        thresholds = c(m = 0.25, ks = 0.1))
```

    ## Balance Measures
    ##                   Type Diff.Un V.Ratio.Un  KS.Un Diff.Adj         M.Threshold
    ## con_dur        Contin.  0.4754     0.8409 0.3533   0.5597 Not Balanced, >0.25
    ## con_int        Contin. -0.8638     0.3793 0.3867   0.1677     Balanced, <0.25
    ## con_iss         Binary -0.2404          . 0.1133   0.3536 Not Balanced, >0.25
    ## war_par        Contin. -0.7352     0.1659 0.1800  -0.4612 Not Balanced, >0.25
    ## gdp            Contin.  0.6629     2.2964 0.4667   0.6537 Not Balanced, >0.25
    ## dem            Contin.  0.6819     2.5521 0.3467   0.2214     Balanced, <0.25
    ## hum_rig        Contin.  1.0682     1.6682 0.7333   0.3703 Not Balanced, >0.25
    ## fem_leg        Contin. -0.3897     0.5982 0.1600  -0.6642 Not Balanced, >0.25
    ## fem_com        Contin.  0.6102     1.1691 0.2667   0.8554 Not Balanced, >0.25
    ## lef_ide         Binary  0.6223          . 0.2933   0.7071 Not Balanced, >0.25
    ## start_date_num Contin. -0.2229     0.8287 0.3400   0.0232     Balanced, <0.25
    ## pow_sha        Contin. -0.6208     0.5947 0.2000  -0.9129 Not Balanced, >0.25
    ## quo             Binary  0.5798          . 0.2733   0.3536 Not Balanced, >0.25
    ## un_pea_con     Contin.  0.5095     9.9881 0.2733   0.6018 Not Balanced, >0.25
    ##                V.Ratio.Adj KS.Adj       KS.Threshold
    ## con_dur             0.7630 0.3333 Not Balanced, >0.1
    ## con_int             1.8253 0.1667 Not Balanced, >0.1
    ## con_iss                  . 0.1667 Not Balanced, >0.1
    ## war_par             0.1713 0.1667 Not Balanced, >0.1
    ## gdp                 2.0773 0.5000 Not Balanced, >0.1
    ## dem                 2.1250 0.1667 Not Balanced, >0.1
    ## hum_rig             1.4461 0.5000 Not Balanced, >0.1
    ## fem_leg             0.5312 0.3333 Not Balanced, >0.1
    ## fem_com             1.4138 0.3333 Not Balanced, >0.1
    ## lef_ide                  . 0.3333 Not Balanced, >0.1
    ## start_date_num      1.0209 0.1667 Not Balanced, >0.1
    ## pow_sha             0.7500 0.3333 Not Balanced, >0.1
    ## quo                      . 0.1667 Not Balanced, >0.1
    ## un_pea_con             N/A 0.3333 Not Balanced, >0.1
    ## 
    ## Balance tally for mean differences
    ##                     count
    ## Balanced, <0.25         3
    ## Not Balanced, >0.25    11
    ## 
    ## Variable with the greatest mean difference
    ##  Variable Diff.Adj         M.Threshold
    ##   pow_sha  -0.9129 Not Balanced, >0.25
    ## 
    ## Balance tally for KS statistics
    ##                    count
    ## Balanced, <0.1         0
    ## Not Balanced, >0.1    14
    ## 
    ## Variable with the greatest KS statistic
    ##  Variable KS.Adj       KS.Threshold
    ##       gdp    0.5 Not Balanced, >0.1
    ## 
    ## Effective sample sizes
    ##            Control Treated
    ## Unadjusted      50       6
    ## Adjusted         6       6

``` r
set.seed(123)
# --- Call Function ---
balance_table_rb1 <- get_balance_table(
  formula = mb_formula_rb1, 
  data = df_clean_rb1, 
  match_out = m_out_rb1, 
  nboots = 500
)

balance_table_rb1
```

    ##          Variable Pre_T_P Post_T_P Pre_KS_P Post_KS_P Status
    ## 1         con_dur   0.315    0.160    0.382     0.826   PASS
    ## 2         con_int   0.100    0.721    0.244     0.998   PASS
    ## 3         con_iss   0.624    0.578       NA        NA   PASS
    ## 4         war_par   0.192    0.561    0.858     0.994   PASS
    ## 5             gdp   0.169    0.116    0.128     0.354   PASS
    ## 6             dem   0.158    0.578    0.112     0.902   PASS
    ## 7         hum_rig   0.047    0.315    0.000     0.270   PASS
    ## 8         fem_leg   0.412    0.451    0.762     0.536   PASS
    ## 9         fem_com   0.204    0.116    0.390     0.648   PASS
    ## 10        lef_ide   0.224    0.144       NA        NA   PASS
    ## 11 start_date_num   0.627    0.321    0.436     1.000   PASS
    ## 12        pow_sha   0.207    0.170    0.462     0.444   PASS
    ## 13            quo   0.254    0.578       NA        NA   PASS
    ## 14     un_pea_con   0.269    0.167    0.314     0.256   PASS

#### H1 vs R1: Comparison of Matching Results

``` r
matched_data_H1 <- rbind(
  df_clean_H1[m_out_H1$index.treated, ],
  df_clean_H1[m_out_H1$index.control, ]
)
n_pairs <- length(m_out_H1$index.treated)
matched_data_H1$pair_id <- c(1:n_pairs, 1:n_pairs)

matched_data_rb1 <- rbind(
  df_clean_rb1[m_out_rb1$index.treated, ],
  df_clean_rb1[m_out_rb1$index.control, ]
)
n_pairs <- length(m_out_rb1$index.treated)
matched_data_rb1$pair_id <- c(1:n_pairs, 1:n_pairs)

matches <- cbind(Pair_ID = matched_data_H1$pair_id, 
                 Treated = matched_data_H1$cas_id[matched_data_H1$fem_sig == 1], 
                 ModelH1_Matches = matched_data_H1$cas_id[matched_data_H1$fem_sig == 0], 
                 ModelR1_Matches = matched_data_rb1$cas_id[matched_data_rb1$fem_sig == 0])
matches[1:6, ]
```

    ##      Pair_ID Treated ModelH1_Matches ModelR1_Matches
    ## [1,]       1      34              79              79
    ## [2,]       2      36              49              49
    ## [3,]       3      38              57              57
    ## [4,]       4      47              12              12
    ## [5,]       5      56              48              48
    ## [6,]       6      81               7               7

``` r
# Compare outcome observations of matched units
matchcomp_days <- cbind(Pair_ID = matched_data_H1$pair_id,
                        cas_id = matched_data_H1$cas_id,
                        fem_sig = matched_data_H1$fem_sig,
                        days_of_peace_H1 = matched_data_H1$days_of_peace,
                        days_of_peace_rb1 = matched_data_rb1$days_of_peace)
matchcomp_pc <- cbind(Pair_ID = matched_data_H1$pair_id,
                      cas_id = matched_data_H1$cas_id,
                      fem_sig = matched_data_H1$fem_sig,
                      pc_nd_H1 = matched_data_H1$pc_nd,
                      pc_nd_rb1 = matched_data_rb1$pc_nd)
matchcomp_days
```

    ##       Pair_ID cas_id fem_sig days_of_peace_H1 days_of_peace_rb1
    ##  [1,]       1     34       1             1336              1336
    ##  [2,]       2     36       1             7289              7289
    ##  [3,]       3     38       1             5480              5480
    ##  [4,]       4     47       1             3057              3057
    ##  [5,]       5     56       1             3775              3775
    ##  [6,]       6     81       1             5013              5013
    ##  [7,]       1     79       0              170               170
    ##  [8,]       2     49       0              906               906
    ##  [9,]       3     57       0              141               141
    ## [10,]       4     12       0               54                54
    ## [11,]       5     48       0             3792              3792
    ## [12,]       6      7       0             5142              5142

``` r
matchcomp_pc
```

    ##       Pair_ID cas_id fem_sig pc_nd_H1 pc_nd_rb1
    ##  [1,]       1     34       1        1         1
    ##  [2,]       2     36       1        0         0
    ##  [3,]       3     38       1        0         0
    ##  [4,]       4     47       1        0         0
    ##  [5,]       5     56       1        0         0
    ##  [6,]       6     81       1        0         0
    ##  [7,]       1     79       0        1         1
    ##  [8,]       2     49       0        1         1
    ##  [9,]       3     57       0        1         1
    ## [10,]       4     12       0        1         1
    ## [11,]       5     48       0        0         0
    ## [12,]       6      7       0        0         0

#### H1 vs R1: Comparison of Treatment Effect Estimates

``` r
# ======== Run Match() with outcome variable =======

# Outcome
Y  <- df_clean_rb1$days_of_peace
m_out_rb1A <- Match(Y = Y, Tr = Tr, X = X, Weight.matrix = genout_rb1, 
               caliper = caliper_vec, 
               estimand = "ATT")

# ===== Estimate Treatment Effect, SE, and CI ======

summary(m_out_rb1A)
```

    ## 
    ## Estimate...  2624.2 
    ## AI SE......  1031.8 
    ## T-stat.....  2.5433 
    ## p.val......  0.01098 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6 
    ## 
    ## Caliper (SDs)........................................   Inf Inf Inf Inf Inf Inf Inf Inf Inf Inf 0.1023685 Inf Inf Inf 
    ## Number of obs dropped by 'exact' or 'caliper'  0

``` r
ATT_est <- m_out_rb1A$est
ATT_se <- m_out_rb1A$se

#----- Get Confidence Intervals ------
# CI bounds given by point estimate +/- margin of error
# CV for 95% interval is 1.96
ci_lower95 <- ATT_est - 1.96 * ATT_se
ci_upper95 <- ATT_est + 1.96 * ATT_se
# CV for 99% interval is 2.576
ci_lower99 <- ATT_est - 2.576 * ATT_se
ci_upper99 <- ATT_est + 2.576 * ATT_se

print(paste("Estimated ATT:", round(ATT_est, 4)))
```

    ## [1] "Estimated ATT: 2624.1667"

``` r
print(paste("Standard Error:", round(ATT_se, 4)))
```

    ## [1] "Standard Error: 1031.7811"

``` r
print(paste("95% CI: [", round(ci_lower95, 3), ",", round(ci_upper95, 3), "]"))
```

    ## [1] "95% CI: [ 601.876 , 4646.458 ]"

``` r
print(paste("99% CI: [", round(ci_lower99, 3), ",", round(ci_upper99, 3), "]"))
```

    ## [1] "99% CI: [ -33.701 , 5282.035 ]"

``` r
# ======== Run Match() with outcome variable =======
# Outcome
Y  <- df_clean_rb1$pc_nd
m_out_rb1B <- Match(Y = Y, Tr = Tr, X = X, Weight.matrix = genout_rb1, 
               caliper = caliper_vec, 
               estimand = "ATT")

# ===== Estimate Treatment Effect, SE, and CI ====

summary(m_out_rb1B)
```

    ## 
    ## Estimate...  -0.5 
    ## AI SE......  0.20412 
    ## T-stat.....  -2.4495 
    ## p.val......  0.014306 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6 
    ## 
    ## Caliper (SDs)........................................   Inf Inf Inf Inf Inf Inf Inf Inf Inf Inf 0.1023685 Inf Inf Inf 
    ## Number of obs dropped by 'exact' or 'caliper'  0

``` r
ATT_est <- m_out_rb1B$est
ATT_se <- m_out_rb1B$se

#----- Get Confidence Intervals ------
# CI bounds given by point estimate +/- margin of error
# CV for 95% interval is 1.96
ci_lower95 <- ATT_est - 1.96 * ATT_se
ci_upper95 <- ATT_est + 1.96 * ATT_se
# CV for 99% interval is 2.576
ci_lower99 <- ATT_est - 2.576 * ATT_se
ci_upper99 <- ATT_est + 2.576 * ATT_se

print(paste("Estimated ATT:", round(ATT_est, 4)))
```

    ## [1] "Estimated ATT: -0.5"

``` r
print(paste("Standard Error:", round(ATT_se, 4)))
```

    ## [1] "Standard Error: 0.2041"

``` r
print(paste("95% CI: [", round(ci_lower95, 3), ",", round(ci_upper95, 3), "]"))
```

    ## [1] "95% CI: [ -0.9 , -0.1 ]"

``` r
print(paste("99% CI: [", round(ci_lower99, 3), ",", round(ci_upper99, 3), "]"))
```

    ## [1] "99% CI: [ -1.026 , 0.026 ]"

``` r
print ("H1A vs. R1A")
```

    ## [1] "H1A vs. R1A"

``` r
summary(m_out_H1A)
```

    ## 
    ## Estimate...  2624.2 
    ## AI SE......  1031.8 
    ## T-stat.....  2.5433 
    ## p.val......  0.01098 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6 
    ## 
    ## Caliper (SDs)........................................   Inf Inf Inf Inf Inf Inf Inf Inf Inf Inf 0.1023685 
    ## Number of obs dropped by 'exact' or 'caliper'  0

``` r
summary(m_out_rb1A)
```

    ## 
    ## Estimate...  2624.2 
    ## AI SE......  1031.8 
    ## T-stat.....  2.5433 
    ## p.val......  0.01098 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6 
    ## 
    ## Caliper (SDs)........................................   Inf Inf Inf Inf Inf Inf Inf Inf Inf Inf 0.1023685 Inf Inf Inf 
    ## Number of obs dropped by 'exact' or 'caliper'  0

``` r
print ("H1B vs. R1B")
```

    ## [1] "H1B vs. R1B"

``` r
summary(m_out_H1B)
```

    ## 
    ## Estimate...  -0.5 
    ## AI SE......  0.20412 
    ## T-stat.....  -2.4495 
    ## p.val......  0.014306 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6 
    ## 
    ## Caliper (SDs)........................................   Inf Inf Inf Inf Inf Inf Inf Inf Inf Inf 0.1023685 
    ## Number of obs dropped by 'exact' or 'caliper'  0

``` r
summary(m_out_rb1B)
```

    ## 
    ## Estimate...  -0.5 
    ## AI SE......  0.20412 
    ## T-stat.....  -2.4495 
    ## p.val......  0.014306 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6 
    ## 
    ## Caliper (SDs)........................................   Inf Inf Inf Inf Inf Inf Inf Inf Inf Inf 0.1023685 Inf Inf Inf 
    ## Number of obs dropped by 'exact' or 'caliper'  0

### Hypothesis 1: Survival Analysis

``` r
#install.packages("survival", "survminer")

library(survival)
```

    ## Warning: package 'survival' was built under R version 4.5.2

``` r
library(survminer)
```

    ## Warning: package 'survminer' was built under R version 4.5.2

    ## Loading required package: ggpubr

    ## Warning: package 'ggpubr' was built under R version 4.5.2

    ## 
    ## Attaching package: 'survminer'

    ## The following object is masked from 'package:survival':
    ## 
    ##     myeloma

``` r
# 1. Extract indices from the Match object
# index.treated contains the row numbers of treated units
# index.control contains the row numbers of the matched control units
matches_tr <- df_clean_H1[m_out_H1$index.treated, ]
matches_co <- df_clean_H1[m_out_H1$index.control, ]

# 2. Combine them into a new matched dataframe
matched_data <- rbind(matches_tr, matches_co)

# 3. Create a "pair_id" to handle clustering
# This helps the model understand which treated unit goes with which control unit
matched_data$pair_id <- rep(1:length(m_out_H1$index.treated), 2)
```

``` r
# Convert the tibble to a standard data frame
matched_data <- as.data.frame(matched_data)

matched_data$fem_sig <- as.factor(matched_data$fem_sig)

# 3. Fit the model with the Surv() call INSIDE the formula
# Do not use an external 's_obj'. Put the variables directly here.
s_fit <- survfit(Surv(days_of_peace, pc_nd) ~ fem_sig, data = matched_data)

# Kaplan-Meier Curve
ggsurvplot(
  s_fit,
  data = matched_data,
  pval = TRUE,
  conf.int = TRUE, 
  palette = c("#E7B800", "#2E9FDF"),
  legend.labs = c("Control", "Treated"),
  title = "Effect of Fem_Sig on Durability of Peace",
  xlab = "Days of Peace",
  ylab = "Survival Probability"
)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
# Treated curve (Blue) stays nearly flat at the top (indicating high survival/peace duration), # Control curve (Yellow) drops steeply
```

``` r
# Log-Rank Test
survdiff(Surv(days_of_peace, pc_nd) ~ fem_sig, data = matched_data)
```

    ## Call:
    ## survdiff(formula = Surv(days_of_peace, pc_nd) ~ fem_sig, data = matched_data)
    ## 
    ##           N Observed Expected (O-E)^2/E (O-E)^2/V
    ## fem_sig=0 6        4     1.94      2.19      3.71
    ## fem_sig=1 6        1     3.06      1.39      3.71
    ## 
    ##  Chisq= 3.7  on 1 degrees of freedom, p= 0.05

``` r
# Control Group (No Females): observe 4 peace failures, but expected is 1.94. Peace collapsed twice as often as expected.

#Treated Group (Females): observe only 1 peace failure, but expected 3.06. Peace collapsed much less often than expected.
```

``` r
# Fit the Cox model
# We cluster by 'pair_id' because the treated and control units are linked by the match
cox_model <- coxph(Surv(days_of_peace, pc_nd) ~ fem_sig, 
                   data = matched_data, 
                   cluster = pair_id) 

# View the results
summary(cox_model)
```

    ## Call:
    ## coxph(formula = Surv(days_of_peace, pc_nd) ~ fem_sig, data = matched_data, 
    ##     cluster = pair_id)
    ## 
    ##   n= 12, number of events= 5 
    ## 
    ##             coef exp(coef) se(coef) robust se      z Pr(>|z|)  
    ## fem_sig1 -1.9070    0.1485   1.1325    0.8130 -2.346    0.019 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ##          exp(coef) exp(-coef) lower .95 upper .95
    ## fem_sig1    0.1485      6.733   0.03018    0.7308
    ## 
    ## Concordance= 0.744  (se = 0.06 )
    ## Likelihood ratio test= 3.69  on 1 df,   p=0.05
    ## Wald test            = 5.5  on 1 df,   p=0.02
    ## Score (logrank) test = 3.71  on 1 df,   p=0.05,   Robust = 2.99  p=0.08
    ## 
    ##   (Note: the likelihood ratio and score tests assume independence of
    ##      observations within a cluster, the Wald and robust score tests do not).

``` r
# The presence of female signatories is associated with a reduced risk of peace failure.
# Hazard ratio: 0.1485: Including female signatories reduces the risk of the peace agreement collapsing by approximately 85% (1 - 0.1485 = 0.8515)

# p = 0.019 (statistically significant results according to the cox model)
```

``` r
# ===== Check validity of model ======
# Test for Proportional Hazards assumption
test_ph <- cox.zph(cox_model)
print(test_ph)
```

    ##         chisq df    p
    ## fem_sig   1.6  1 0.21
    ## GLOBAL    1.6  1 0.21

``` r
# Schoenfeld Residuals test: correlation between time and the residuals
# Null Hyp: hazards are proportional and effect is constant
# large p value indicates no evidence that assumptions are violated


# Plot the Schoenfeld residuals
ggcoxzph(test_ph)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

``` r
# check that effect of the treatment is constant over time
# Effect size remains relatively stable over time
```

#### sensmaker Sensitivity Test for Survival Analysis

``` r
library(sensemakr)
```

    ## See details in:

    ## Carlos Cinelli and Chad Hazlett (2020). Making Sense of Sensitivity: Extending Omitted Variable Bias. Journal of the Royal Statistical Society, Series B (Statistical Methodology).

``` r
# 1. Fit a simple linear model on the matched data
# (Regressing Outcome ~ Treatment)
days_model <- lm(days_of_peace ~ fem_sig, data = df_clean_H1)

# 2. Run Sensemakr
# Checks how strong hidden bias must be to explain away the effect size
sensitivity <- sensemakr(model = days_model, 
                         treatment = "fem_sig",
                         kd = 1:3) # Check bias 1x, 2x, 3x as strong

# 3. Plot and Summary
plot(sensitivity)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
summary(sensitivity)
```

    ## Sensitivity Analysis to Unobserved Confounding
    ## 
    ## Model Formula: days_of_peace ~ fem_sig
    ## 
    ## Null hypothesis: q = 1 and reduce = TRUE 
    ## -- This means we are considering biases that reduce the absolute value of the current estimate.
    ## -- The null hypothesis deemed problematic is H0:tau = 0 
    ## 
    ## Unadjusted Estimates of 'fem_sig': 
    ##   Coef. estimate: 2612.36 
    ##   Standard Error: 942.9683 
    ##   t-value (H0:tau = 0): 2.7704 
    ## 
    ## Sensitivity Statistics:
    ##   Partial R2 of treatment with outcome: 0.1244 
    ##   Robustness Value, q = 1: 0.3126 
    ##   Robustness Value, q = 1, alpha = 0.05: 0.0965 
    ## 
    ## Verbal interpretation of sensitivity statistics:
    ## 
    ## -- Partial R2 of the treatment with the outcome: an extreme confounder (orthogonal to the covariates) that explains 100% of the residual variance of the outcome, would need to explain at least 12.44% of the residual variance of the treatment to fully account for the observed estimated effect.
    ## 
    ## -- Robustness Value, q = 1: unobserved confounders (orthogonal to the covariates) that explain more than 31.26% of the residual variance of both the treatment and the outcome are strong enough to bring the point estimate to 0 (a bias of 100% of the original estimate). Conversely, unobserved confounders that do not explain more than 31.26% of the residual variance of both the treatment and the outcome are not strong enough to bring the point estimate to 0.
    ## 
    ## -- Robustness Value, q = 1, alpha = 0.05: unobserved confounders (orthogonal to the covariates) that explain more than 9.65% of the residual variance of both the treatment and the outcome are strong enough to bring the estimate to a range where it is no longer 'statistically different' from 0 (a bias of 100% of the original estimate), at the significance level of alpha = 0.05. Conversely, unobserved confounders that do not explain more than 9.65% of the residual variance of both the treatment and the outcome are not strong enough to bring the estimate to a range where it is no longer 'statistically different' from 0, at the significance level of alpha = 0.05.

``` r
library(sensemakr)
# 1. Fit a simple linear model on the matched data
# (Regressing Outcome ~ Treatment)
pc_model <- lm(pc_nd ~ fem_sig, data = df_clean_H1)

# 2. Run Sensemakr
# Checks how strong hidden bias must be to explain away the effect size
sensitivity <- sensemakr(model = pc_model, 
                         treatment = "fem_sig",
                         kd = 1:3) # Check bias 1x, 2x, 3x as strong

# 3. Plot and Summary
plot(sensitivity)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

``` r
summary(sensitivity)
```

    ## Sensitivity Analysis to Unobserved Confounding
    ## 
    ## Model Formula: pc_nd ~ fem_sig
    ## 
    ## Null hypothesis: q = 1 and reduce = TRUE 
    ## -- This means we are considering biases that reduce the absolute value of the current estimate.
    ## -- The null hypothesis deemed problematic is H0:tau = 0 
    ## 
    ## Unadjusted Estimates of 'fem_sig': 
    ##   Coef. estimate: -0.5333 
    ##   Standard Error: 0.1979 
    ##   t-value (H0:tau = 0): -2.6945 
    ## 
    ## Sensitivity Statistics:
    ##   Partial R2 of treatment with outcome: 0.1185 
    ##   Robustness Value, q = 1: 0.3056 
    ##   Robustness Value, q = 1, alpha = 0.05: 0.0871 
    ## 
    ## Verbal interpretation of sensitivity statistics:
    ## 
    ## -- Partial R2 of the treatment with the outcome: an extreme confounder (orthogonal to the covariates) that explains 100% of the residual variance of the outcome, would need to explain at least 11.85% of the residual variance of the treatment to fully account for the observed estimated effect.
    ## 
    ## -- Robustness Value, q = 1: unobserved confounders (orthogonal to the covariates) that explain more than 30.56% of the residual variance of both the treatment and the outcome are strong enough to bring the point estimate to 0 (a bias of 100% of the original estimate). Conversely, unobserved confounders that do not explain more than 30.56% of the residual variance of both the treatment and the outcome are not strong enough to bring the point estimate to 0.
    ## 
    ## -- Robustness Value, q = 1, alpha = 0.05: unobserved confounders (orthogonal to the covariates) that explain more than 8.71% of the residual variance of both the treatment and the outcome are strong enough to bring the estimate to a range where it is no longer 'statistically different' from 0 (a bias of 100% of the original estimate), at the significance level of alpha = 0.05. Conversely, unobserved confounders that do not explain more than 8.71% of the residual variance of both the treatment and the outcome are not strong enough to bring the estimate to a range where it is no longer 'statistically different' from 0, at the significance level of alpha = 0.05.

## Hypothesis 2: Women participation and quality of peace agreement (content)

``` r
# ============ Remove NAs from ALL necessary variables =============

treatnent_var <- c("fem_sig")
outcome_vars <- c("cpa", "civ_soc")
pretreatment_covariates <- c("con_dur", "con_int", "con_iss", "war_par", "gdp", "dem", "hum_rig", "fem_com", "lef_ide", "fem_leg", "start_date_num") 

cleaning_vars <- c(treatnent_var, outcome_vars, pretreatment_covariates)

# Check which columns contain missing values
colSums(is.na(data[, cleaning_vars])) 
```

    ##        fem_sig            cpa        civ_soc        con_dur        con_int 
    ##              0              0              0              0              0 
    ##        con_iss        war_par            gdp            dem        hum_rig 
    ##              0              0              9              0              9 
    ##        fem_com        lef_ide        fem_leg start_date_num 
    ##              9              2              9              0

``` r
# Clean the data to enable genetic matching (cannot have NAs)
df_clean_H2 <- na.omit(data[, c("cas_id", cleaning_vars)])
df_clean_H2
```

    ## # A tibble: 56 × 15
    ##    cas_id fem_sig   cpa civ_soc con_dur con_int con_iss war_par   gdp   dem
    ##     <int>   <int> <int>   <int>   <int>   <dbl>   <int>   <int> <dbl> <int>
    ##  1      4       0     0       0      14  0            0       3  3.31     0
    ##  2      5       0     1       0      20  0.95         1       3  2.70     0
    ##  3      6       0     0       0      28  0.821        1       3  3.55     0
    ##  4      7       0     1       1      17  0            0       2  2.88     1
    ##  5      8       0     0       0       2  0.5          0       3  3.66     0
    ##  6      9       0     1       1       4  1            0       3  3.66     0
    ##  7     10       0     0       1      36  0.0278       1       7  2.11     0
    ##  8     11       0     0       0      38  0.0789       1       7  2.09     0
    ##  9     12       0     0       0      39  0.0769       1       7  2.09     0
    ## 10     13       0     1       0      39  0.0769       1       7  2.09     0
    ## # ℹ 46 more rows
    ## # ℹ 5 more variables: hum_rig <int>, fem_com <int>, lef_ide <int>,
    ## #   fem_leg <int>, start_date_num <dbl>

``` r
#Check how many rows have been dropped
cat("Number of control/treatment units in sample (before cleaning):")
```

    ## Number of control/treatment units in sample (before cleaning):

``` r
table(data$fem_sig)
```

    ## 
    ##  0  1 
    ## 73  6

``` r
cat("Number of control/treatment units in sample (after cleaning):")
```

    ## Number of control/treatment units in sample (after cleaning):

``` r
table(df_clean_H2$fem_sig)
```

    ## 
    ##  0  1 
    ## 50  6

``` r
set.seed(123)

# ============== DEFINE MATCHING OBJECTS =============
# Treatment 
Tr <- df_clean_H2$fem_sig

# Matching Matrix (X)
matching_vars <- pretreatment_covariates
X <- df_clean_H2[, matching_vars]
# do not include outcomes

# ============= RUN GENMATCH ===============

genout_H2 <- GenMatch(Tr = Tr, X = X, BalanceMatrix = X, 
                   estimand = "ATT", pop.size = 5000, 
                   replace=FALSE,
                   print.level = 0)

# ============= RUN MATCH ===============

m_out_H2 <- Match(Tr = Tr, X = X, Weight.matrix = genout_H2, 
                  estimand = "ATT",
                  replace=FALSE)


# ===== Report on matching summary ======

# Count how many times each treated unit appears in the match list
matches_per_treated <- table(m_out_H2$index.treated)
# Check the distribution (e.g., how many got 1 match, how many got 2, etc.)
table(matches_per_treated)
```

    ## matches_per_treated
    ## 1 
    ## 6

``` r
# Total treated units in original data
total_treated <- sum(Tr)

# Total treated units that successfully found a match
matched_treated <- length(unique(m_out_H2$index.treated)) #all treated units have been matched

cat("Original Treated:", total_treated, "\n")
```

    ## Original Treated: 6

``` r
cat("Matched Treated: ", matched_treated, "\n")
```

    ## Matched Treated:  6

``` r
cat("Dropped:         ", total_treated - matched_treated, "\n")
```

    ## Dropped:          0

``` r
# ===== Report Balance and Lowest P-Value ======
set.seed(123)
# treatment indicator is the dependent variable, check balance for all covariates
mb_formula_H2 <- fem_sig ~ con_dur + con_int + con_iss +  war_par + gdp + dem + hum_rig + fem_leg + fem_com + lef_ide + start_date_num

MatchBalance(mb_formula_H2, data = df_clean_H2, match.out = m_out_H2, nboots = 500)
```

    ## 
    ## ***** (V1) con_dur *****
    ##                        Before Matching        After Matching
    ## mean treatment........     27.333             27.333 
    ## mean control..........      20.68             23.167 
    ## std mean diff.........      47.54             29.772 
    ## 
    ## mean raw eQQ diff.....          6             5.1667 
    ## med  raw eQQ diff.....        3.5                3.5 
    ## max  raw eQQ diff.....         16                 13 
    ## 
    ## mean eCDF diff........    0.14162            0.11667 
    ## med  eCDF diff........    0.12667            0.16667 
    ## max  eCDF diff........    0.35333            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.84093            0.59252 
    ## T-test p-value........    0.31464            0.48091 
    ## KS Bootstrap p-value..      0.382               0.82 
    ## KS Naive p-value......    0.39891             0.8961 
    ## KS Statistic..........    0.35333            0.33333 
    ## 
    ## 
    ## ***** (V2) con_int *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.11265            0.11265 
    ## mean control..........    0.26814           0.098539 
    ## std mean diff.........    -86.378             7.8363 
    ## 
    ## mean raw eQQ diff.....    0.19184           0.053278 
    ## med  raw eQQ diff.....    0.14263           0.040654 
    ## max  raw eQQ diff.....       0.55            0.16429 
    ## 
    ## mean eCDF diff........    0.18784              0.125 
    ## med  eCDF diff........    0.18333            0.16667 
    ## max  eCDF diff........    0.38667            0.33333 
    ## 
    ## var ratio (Tr/Co).....     0.3793             2.8171 
    ## T-test p-value........   0.099899             0.8781 
    ## KS Bootstrap p-value..      0.244              0.722 
    ## KS Naive p-value......    0.30081            0.82684 
    ## KS Statistic..........    0.38667            0.33333 
    ## 
    ## 
    ## ***** (V3) con_iss *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.66667            0.66667 
    ## mean control..........       0.78            0.66667 
    ## std mean diff.........    -21.947                  0 
    ## 
    ## mean raw eQQ diff.....          0                  0 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          0                  0 
    ## 
    ## mean eCDF diff........   0.056667                  0 
    ## med  eCDF diff........   0.056667                  0 
    ## max  eCDF diff........    0.11333                  0 
    ## 
    ## var ratio (Tr/Co).....     1.5229                  1 
    ## T-test p-value........    0.62384                  1 
    ## 
    ## 
    ## ***** (V4) war_par *****
    ##                        Before Matching        After Matching
    ## mean treatment........          5                  5 
    ## mean control..........       6.86                  7 
    ## std mean diff.........    -73.523            -79.057 
    ## 
    ## mean raw eQQ diff.....          3             3.3333 
    ## med  raw eQQ diff.....        0.5                  1 
    ## max  raw eQQ diff.....         15                 15 
    ## 
    ## mean eCDF diff........   0.086061              0.125 
    ## med  eCDF diff........        0.1            0.16667 
    ## max  eCDF diff........       0.18            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.16592            0.10191 
    ## T-test p-value........    0.19153            0.50538 
    ## KS Bootstrap p-value..      0.858              0.762 
    ## KS Naive p-value......    0.85647            0.84416 
    ## KS Statistic..........       0.18            0.33333 
    ## 
    ## 
    ## ***** (V5) gdp *****
    ##                        Before Matching        After Matching
    ## mean treatment........     3.2898             3.2898 
    ## mean control..........     2.7526             3.0275 
    ## std mean diff.........     66.288             32.366 
    ## 
    ## mean raw eQQ diff.....    0.51179             0.4341 
    ## med  raw eQQ diff.....    0.52796            0.46303 
    ## max  raw eQQ diff.....    0.82098            0.63758 
    ## 
    ## mean eCDF diff........    0.20213            0.19444 
    ## med  eCDF diff........    0.18667            0.16667 
    ## max  eCDF diff........    0.46667                0.5 
    ## 
    ## var ratio (Tr/Co).....     2.2964             2.8611 
    ## T-test p-value........    0.16866            0.49938 
    ## KS Bootstrap p-value..      0.128               0.37 
    ## KS Naive p-value......    0.13832            0.47403 
    ## KS Statistic..........    0.46667                0.5 
    ## 
    ## 
    ## ***** (V6) dem *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.83333            0.83333 
    ## mean control..........       0.32            0.66667 
    ## std mean diff.........     68.192              22.14 
    ## 
    ## mean raw eQQ diff.....        0.5            0.16667 
    ## med  raw eQQ diff.....        0.5                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........    0.17111           0.055556 
    ## med  eCDF diff........    0.16667                  0 
    ## max  eCDF diff........    0.34667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     2.5521              2.125 
    ## T-test p-value........    0.15838            0.57831 
    ## KS Bootstrap p-value..      0.112              0.902 
    ## KS Naive p-value......    0.17238                  1 
    ## KS Statistic..........    0.34667            0.16667 
    ## 
    ## 
    ## ***** (V7) hum_rig *****
    ##                        Before Matching        After Matching
    ## mean treatment........     10.167             10.167 
    ## mean control..........       6.32             9.6667 
    ## std mean diff.........     106.82             13.885 
    ## 
    ## mean raw eQQ diff.....     3.8333            0.83333 
    ## med  raw eQQ diff.....          4                0.5 
    ## max  raw eQQ diff.....          6                  3 
    ## 
    ## mean eCDF diff........        0.3           0.095238 
    ## med  eCDF diff........    0.27333                  0 
    ## max  eCDF diff........    0.73333            0.33333 
    ## 
    ## var ratio (Tr/Co).....     1.6682             1.2156 
    ## T-test p-value........   0.046585            0.50538 
    ## KS Bootstrap p-value.. < 2.22e-16               0.71 
    ## KS Naive p-value......  0.0012302             0.8961 
    ## KS Statistic..........    0.73333            0.33333 
    ## 
    ## 
    ## ***** (V8) fem_leg *****
    ##                        Before Matching        After Matching
    ## mean treatment........     1.1667             1.1667 
    ## mean control..........       1.46                1.5 
    ## std mean diff.........    -38.967            -44.281 
    ## 
    ## mean raw eQQ diff.....    0.33333            0.33333 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........       0.08           0.083333 
    ## med  eCDF diff........       0.08           0.083333 
    ## max  eCDF diff........       0.16            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.59816            0.80952 
    ## T-test p-value........    0.41188            0.42607 
    ## KS Bootstrap p-value..      0.762              0.948 
    ## KS Naive p-value......    0.87781                  1 
    ## KS Statistic..........       0.16            0.16667 
    ## 
    ## 
    ## ***** (V9) fem_com *****
    ##                        Before Matching        After Matching
    ## mean treatment........     1.8333             1.8333 
    ## mean control..........       1.12                1.5 
    ## std mean diff.........     61.018             28.513 
    ## 
    ## mean raw eQQ diff.....    0.83333            0.33333 
    ## med  raw eQQ diff.....          1                  0 
    ## max  raw eQQ diff.....          2                  1 
    ## 
    ## mean eCDF diff........    0.17833           0.083333 
    ## med  eCDF diff........    0.22333           0.083333 
    ## max  eCDF diff........    0.26667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     1.1691             0.7193 
    ## T-test p-value........    0.20391            0.65123 
    ## KS Bootstrap p-value..       0.39              0.974 
    ## KS Naive p-value......    0.45736                  1 
    ## KS Statistic..........    0.26667            0.16667 
    ## 
    ## 
    ## ***** (V10) lef_ide *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.33333            0.33333 
    ## mean control..........       0.04            0.33333 
    ## std mean diff.........     56.804                  0 
    ## 
    ## mean raw eQQ diff.....    0.16667                  0 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          1                  0 
    ## 
    ## mean eCDF diff........    0.14667                  0 
    ## med  eCDF diff........    0.14667                  0 
    ## max  eCDF diff........    0.29333                  0 
    ## 
    ## var ratio (Tr/Co).....     6.8056                  1 
    ## T-test p-value........    0.22441                  1 
    ## 
    ## 
    ## ***** (V11) start_date_num *****
    ##                        Before Matching        After Matching
    ## mean treatment........      10704              10704 
    ## mean control..........      11066              10975 
    ## std mean diff.........    -22.292            -16.676 
    ## 
    ## mean raw eQQ diff.....     647.83                775 
    ## med  raw eQQ diff.....      432.5              597.5 
    ## max  raw eQQ diff.....       1935               1329 
    ## 
    ## mean eCDF diff........        0.1            0.13889 
    ## med  eCDF diff........   0.076667            0.16667 
    ## max  eCDF diff........       0.34            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.82872            0.60852 
    ## T-test p-value........    0.62658            0.75655 
    ## KS Bootstrap p-value..      0.436               0.85 
    ## KS Naive p-value......    0.46919            0.93074 
    ## KS Statistic..........       0.34            0.33333 
    ## 
    ## 
    ## Before Matching Minimum p.value: < 2.22e-16 
    ## Variable Name(s): hum_rig  Number(s): 7 
    ## 
    ## After Matching Minimum p.value: 0.37 
    ## Variable Name(s): gdp  Number(s): 5

``` r
#install.packages("cobalt")
library(cobalt)

love.plot(mb_formula_H2, 
          data = df_clean_H2, 
          weights = m_out_H2, # Use the match object as the source of weights
          binary = "std",
          thresholds = c(m = .25),
          alpha = 0.7,
          title = "H2 (SMD)",
          grid = TRUE)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20H2:%20Love%20Plots-1.png)<!-- -->

``` r
love.plot(mb_formula_H2, 
          data = df_clean_H2, 
          weights = m_out_H2, # Use the match object as the source of weights
          stats = "ks.statistics", # Change to KS statistics
          binary = "std",
          thresholds = c(ks = 0.1), 
          alpha = 0.7,
          grid = TRUE,
          title = "H2 (KS)")
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20H2:%20Love%20Plots-2.png)<!-- -->

``` r
bal.tab(mb_formula_H2, 
        data = df_clean_H2, 
        weights = m_out_H2, # Use the match object as the source of weights
        estimand = "ATT",
        binary = "std",      # <--- Forces binary vars to use SMD
        continuous = "std",  # <--- Forces continuous vars (default) to use SMD
        un = TRUE,
        stats = c("m", "v", "ks"),   # Mean diffs, Variance ratios, KS stats
        thresholds = c(m = 0.25, ks = 0.1))
```

    ## Balance Measures
    ##                   Type Diff.Un V.Ratio.Un  KS.Un Diff.Adj         M.Threshold
    ## con_dur        Contin.  0.4754     0.8409 0.3533   0.2977 Not Balanced, >0.25
    ## con_int        Contin. -0.8638     0.3793 0.3867   0.0784     Balanced, <0.25
    ## con_iss         Binary -0.2404          . 0.1133   0.0000     Balanced, <0.25
    ## war_par        Contin. -0.7352     0.1659 0.1800  -0.7906 Not Balanced, >0.25
    ## gdp            Contin.  0.6629     2.2964 0.4667   0.3237 Not Balanced, >0.25
    ## dem            Contin.  0.6819     2.5521 0.3467   0.2214     Balanced, <0.25
    ## hum_rig        Contin.  1.0682     1.6682 0.7333   0.1389     Balanced, <0.25
    ## fem_leg        Contin. -0.3897     0.5982 0.1600  -0.4428 Not Balanced, >0.25
    ## fem_com        Contin.  0.6102     1.1691 0.2667   0.2851 Not Balanced, >0.25
    ## lef_ide         Binary  0.6223          . 0.2933   0.0000     Balanced, <0.25
    ## start_date_num Contin. -0.2229     0.8287 0.3400  -0.1668     Balanced, <0.25
    ##                V.Ratio.Adj KS.Adj       KS.Threshold
    ## con_dur             0.5925 0.3333 Not Balanced, >0.1
    ## con_int             2.8171 0.3333 Not Balanced, >0.1
    ## con_iss                  . 0.0000     Balanced, <0.1
    ## war_par             0.1019 0.3333 Not Balanced, >0.1
    ## gdp                 2.8611 0.5000 Not Balanced, >0.1
    ## dem                 2.1250 0.1667 Not Balanced, >0.1
    ## hum_rig             1.2156 0.3333 Not Balanced, >0.1
    ## fem_leg             0.8095 0.1667 Not Balanced, >0.1
    ## fem_com             0.7193 0.1667 Not Balanced, >0.1
    ## lef_ide                  . 0.0000     Balanced, <0.1
    ## start_date_num      0.6085 0.3333 Not Balanced, >0.1
    ## 
    ## Balance tally for mean differences
    ##                     count
    ## Balanced, <0.25         6
    ## Not Balanced, >0.25     5
    ## 
    ## Variable with the greatest mean difference
    ##  Variable Diff.Adj         M.Threshold
    ##   war_par  -0.7906 Not Balanced, >0.25
    ## 
    ## Balance tally for KS statistics
    ##                    count
    ## Balanced, <0.1         2
    ## Not Balanced, >0.1     9
    ## 
    ## Variable with the greatest KS statistic
    ##  Variable KS.Adj       KS.Threshold
    ##       gdp    0.5 Not Balanced, >0.1
    ## 
    ## Effective sample sizes
    ##            Control Treated
    ## Unadjusted      50       6
    ## Adjusted         6       6

``` r
set.seed(123)
# --- Call Function ---
balance_table_H2 <- get_balance_table(
  formula = mb_formula_H2, 
  data = df_clean_H2, 
  match_out = m_out_H2, 
  nboots = 500
)

balance_table_H2
```

    ##          Variable Pre_T_P Post_T_P Pre_KS_P Post_KS_P Status
    ## 1         con_dur   0.315    0.481    0.382     0.820   PASS
    ## 2         con_int   0.100    0.878    0.244     0.722   PASS
    ## 3         con_iss   0.624    1.000       NA        NA   PASS
    ## 4         war_par   0.192    0.505    0.858     0.762   PASS
    ## 5             gdp   0.169    0.499    0.128     0.370   PASS
    ## 6             dem   0.158    0.578    0.112     0.902   PASS
    ## 7         hum_rig   0.047    0.505    0.000     0.710   PASS
    ## 8         fem_leg   0.412    0.426    0.762     0.948   PASS
    ## 9         fem_com   0.204    0.651    0.390     0.974   PASS
    ## 10        lef_ide   0.224    1.000       NA        NA   PASS
    ## 11 start_date_num   0.627    0.757    0.436     0.850   PASS

### Hypothesis 2A: fem_sig on cpa

``` r
set.seed(123)

# ========== Run Match() with outcome variable =======

Y  <- df_clean_H2$cpa # Outcome
m_out_H2A <- Match(Y = Y, Tr = Tr, X = X, Weight.matrix = genout_H2, estimand = "ATT")

# ===== Estimate Treatment Effect, SE, and CI ======
summary(m_out_H2A)
```

    ## 
    ## Estimate...  0.33333 
    ## AI SE......  0.22222 
    ## T-stat.....  1.5 
    ## p.val......  0.13361 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6

``` r
ATT_est <- m_out_H2A$est
ATT_se <- m_out_H2A$se

#----- Get Confidence Intervals ------
# CI bounds given by point estimate +/- margin of error
# CV for 95% interval is 1.96
ci_lower95 <- ATT_est - 1.96 * ATT_se
ci_upper95 <- ATT_est + 1.96 * ATT_se
# CV for 99% interval is 2.576
ci_lower99 <- ATT_est - 2.576 * ATT_se
ci_upper99 <- ATT_est + 2.576 * ATT_se

print(paste("Estimated ATT:", round(ATT_est, 4)))
```

    ## [1] "Estimated ATT: 0.3333"

``` r
print(paste("Standard Error:", round(ATT_se, 4)))
```

    ## [1] "Standard Error: 0.2222"

``` r
print(paste("95% CI: [", round(ci_lower95, 3), ",", round(ci_upper95, 3), "]"))
```

    ## [1] "95% CI: [ -0.102 , 0.769 ]"

``` r
print(paste("99% CI: [", round(ci_lower99, 3), ",", round(ci_upper99, 3), "]"))
```

    ## [1] "99% CI: [ -0.239 , 0.906 ]"

### Hypothesis 2B: fem_sig on civ_soc

``` r
set.seed(123)
# ========== Run Match() with outcome variable =======

Y  <- df_clean_H2$civ_soc # Outcome
m_out_H2B <- Match(Y = Y, Tr = Tr, X = X, Weight.matrix = genout_H2, estimand = "ATT")


# ===== Estimate Treatment Effect, SE, and CI ======
summary(m_out_H2B)
```

    ## 
    ## Estimate...  0.16667 
    ## AI SE......  0.17568 
    ## T-stat.....  0.94868 
    ## p.val......  0.34278 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6

``` r
ATT_est <- m_out_H2B$est
ATT_se <- m_out_H2B$se

#----- Get Confidence Intervals ------
# CI bounds given by point estimate +/- margin of error
# CV for 95% interval is 1.96
ci_lower95 <- ATT_est - 1.96 * ATT_se
ci_upper95 <- ATT_est + 1.96 * ATT_se
# CV for 99% interval is 2.576
ci_lower99 <- ATT_est - 2.576 * ATT_se
ci_upper99 <- ATT_est + 2.576 * ATT_se

print(paste("Estimated ATT:", round(ATT_est, 2)))
```

    ## [1] "Estimated ATT: 0.17"

``` r
print(paste("Standard Error:", round(ATT_se, 2)))
```

    ## [1] "Standard Error: 0.18"

``` r
print(paste("95% CI: [", round(ci_lower95, 3), ",", round(ci_upper95, 3), "]"))
```

    ## [1] "95% CI: [ -0.178 , 0.511 ]"

``` r
print(paste("99% CI: [", round(ci_lower99, 3), ",", round(ci_upper99, 3), "]"))
```

    ## [1] "99% CI: [ -0.286 , 0.619 ]"

### Model H2: Rosenbaum Bounds Sensitivity Analysis

``` r
# Run Sensitivity Analysis on Agreement Quality (cpa)

# Obtain indexes for matched treatment and control units
treated_indices <- m_out_H2$index.treated
control_indices <- m_out_H2$index.control

# 2. Extract 'Peace Ended' for both groups
cpa_Tr <- as.numeric(df_clean_H2$cpa[m_out_H2$index.treated])
cpa_Co <- as.numeric(df_clean_H2$cpa[m_out_H2$index.control])

dis_T1_C0 <- sum(cpa_Tr == 1 & cpa_Co == 0)
dis_T0_C1 <- sum(cpa_Tr == 0 & cpa_Co == 1)

cat("Discordant Pairs (Treat=1, Cont=0):", dis_T1_C0, "\n")
```

    ## Discordant Pairs (Treat=1, Cont=0): 2

``` r
cat("Discordant Pairs (Treat=0, Cont=1):", dis_T0_C1, "\n")
```

    ## Discordant Pairs (Treat=0, Cont=1): 0

``` r
# Use binarysens with the counts
# Gamma 3, step 0.1
binarysens(dis_T1_C0, dis_T0_C1, Gamma=3, GammaInc=0.5)
```

    ## 
    ##  Rosenbaum Sensitivity Test 
    ##  
    ## Unconfounded estimate ....  0 
    ## 
    ##  Gamma Lower bound Upper bound
    ##    1.0           0           0
    ##    1.5           0           0
    ##    2.0           0           0
    ##    2.5           0           0
    ##    3.0           0           0
    ## 
    ##  Note: Gamma is Odds of Differential Assignment To
    ##  Treatment Due to Unobserved Factors 
    ## 

``` r
# underpowered due to small number of discordant pairs
# many matches and small sample size
```

``` r
# Run Sensitivity Analysis on Agreement Quality (civ_soc)

# Obtain indexes for matched treatment and control units
treated_indices <- m_out_H2$index.treated
control_indices <- m_out_H2$index.control

# 2. Extract 'Peace Ended' for both groups
civ_soc_Tr <- as.numeric(df_clean_H2$civ_soc[m_out_H2$index.treated])
civ_soc_Co <- as.numeric(df_clean_H2$civ_soc[m_out_H2$index.control])

dis_T1_C0 <- sum(civ_soc_Tr == 1 & civ_soc_Co == 0)
dis_T0_C1 <- sum(civ_soc_Tr == 0 & civ_soc_Co == 1)

cat("Discordant Pairs (Treat=1, Cont=0):", dis_T1_C0, "\n")
```

    ## Discordant Pairs (Treat=1, Cont=0): 2

``` r
cat("Discordant Pairs (Treat=0, Cont=1):", dis_T0_C1, "\n")
```

    ## Discordant Pairs (Treat=0, Cont=1): 0

``` r
# Use binarysens with the counts
# Gamma 3, step 0.1
binarysens(dis_T1_C0, dis_T0_C1, Gamma=3, GammaInc=0.5)
```

    ## 
    ##  Rosenbaum Sensitivity Test 
    ##  
    ## Unconfounded estimate ....  0 
    ## 
    ##  Gamma Lower bound Upper bound
    ##    1.0           0           0
    ##    1.5           0           0
    ##    2.0           0           0
    ##    2.5           0           0
    ##    3.0           0           0
    ## 
    ##  Note: Gamma is Odds of Differential Assignment To
    ##  Treatment Due to Unobserved Factors 
    ## 

``` r
# underpowered due to small number of discordant pairs
# many matches and small sample size
```

### Robustness Check

``` r
# ============ Remove NAs from ALL necessary variables =============

# Check which columns contain missing values
colSums(is.na(data[, cleaning_vars])) 
```

    ##        fem_sig            cpa        civ_soc        con_dur        con_int 
    ##              0              0              0              0              0 
    ##        con_iss        war_par            gdp            dem        hum_rig 
    ##              0              0              9              0              9 
    ##        fem_com        lef_ide        fem_leg start_date_num 
    ##              9              2              9              0

``` r
# Clean the data to enable genetic matching (cannot have NAs)
pretreatment_covariates <- c("con_dur", "con_int", "con_iss", "war_par", "gdp", "dem", "hum_rig", "fem_com", "lef_ide", "fem_leg", "start_date_num")
treatnent_var <- c("fem_sig")
outcome_vars <- c("cpa", "civ_soc")

add_covariates <- c("pow_sha", "quo", "un_pea_con") # additional covariates

# This list includes Y, Tr, and X. We use it ONLY for na.omit.
cleaning_vars <- c(treatnent_var, outcome_vars, pretreatment_covariates, add_covariates)

df_clean_rb2 <- na.omit(data[, c("cas_id", cleaning_vars)])
df_clean_rb2
```

    ## # A tibble: 56 × 18
    ##    cas_id fem_sig   cpa civ_soc con_dur con_int con_iss war_par   gdp   dem
    ##     <int>   <int> <int>   <int>   <int>   <dbl>   <int>   <int> <dbl> <int>
    ##  1      4       0     0       0      14  0            0       3  3.31     0
    ##  2      5       0     1       0      20  0.95         1       3  2.70     0
    ##  3      6       0     0       0      28  0.821        1       3  3.55     0
    ##  4      7       0     1       1      17  0            0       2  2.88     1
    ##  5      8       0     0       0       2  0.5          0       3  3.66     0
    ##  6      9       0     1       1       4  1            0       3  3.66     0
    ##  7     10       0     0       1      36  0.0278       1       7  2.11     0
    ##  8     11       0     0       0      38  0.0789       1       7  2.09     0
    ##  9     12       0     0       0      39  0.0769       1       7  2.09     0
    ## 10     13       0     1       0      39  0.0769       1       7  2.09     0
    ## # ℹ 46 more rows
    ## # ℹ 8 more variables: hum_rig <int>, fem_com <int>, lef_ide <int>,
    ## #   fem_leg <int>, start_date_num <dbl>, pow_sha <int>, quo <int>,
    ## #   un_pea_con <dbl>

``` r
# Check how many rows have been dropped
cat("Number of control/treatment units in sample (before cleaning):")
```

    ## Number of control/treatment units in sample (before cleaning):

``` r
table(data$fem_sig)
```

    ## 
    ##  0  1 
    ## 73  6

``` r
cat("Number of control/treatment units in sample (after cleaning):")
```

    ## Number of control/treatment units in sample (after cleaning):

``` r
table(df_clean_rb2$fem_sig)
```

    ## 
    ##  0  1 
    ## 50  6

``` r
# ========== DEFINE MATCHING OBJECTS ===============

set.seed(123)

# Treatment 
Tr <- df_clean_rb2$fem_sig

# Matching Matrix (X)
matching_vars <- c(pretreatment_covariates, add_covariates) # include additional covariates
X <- df_clean_rb2[, matching_vars]

# =========== RUN GENMATCH =================

genout_rb2 <- GenMatch(Tr = Tr, X = X, BalanceMatrix = X,
                   replace=FALSE, 
                   estimand = "ATT", pop.size = 5000, 
                   print.level = 0)

# =============== RUN MATCH ===============

m_out_rb2 <- Match(Tr = Tr, X = X, Weight.matrix = genout_rb2, estimand = "ATT", replace=FALSE)


# ========== Report on matching summary =========
# Count how many times each treated unit appears in the match list
matches_per_treated <- table(m_out_rb2 $index.treated)
# Check the distribution (e.g., how many got 1 match, how many got 2, etc.)
table(matches_per_treated)
```

    ## matches_per_treated
    ## 1 
    ## 6

``` r
# Total treated units in original data
total_treated <- sum(Tr)

# Total treated units that successfully found a match
matched_treated <- length(unique(m_out_rb2 $index.treated)) #all treated units have been matched

cat("Original Treated:", total_treated, "\n")
```

    ## Original Treated: 6

``` r
cat("Matched Treated: ", matched_treated, "\n")
```

    ## Matched Treated:  6

``` r
cat("Dropped:         ", total_treated - matched_treated, "\n")
```

    ## Dropped:          0

``` r
set.seed(123)
# ===== Report Balance and Lowest P-Value ======

# treatment indicator is the dependent variable, check balance for all covariates
mb_formula_rb2 <- fem_sig ~ con_dur + con_int + con_iss +  war_par + gdp + dem + hum_rig + fem_leg + fem_com + lef_ide + pow_sha + quo + un_pea_con + start_date_num

MatchBalance(mb_formula_rb2, data = df_clean_rb2, match.out = m_out_rb2, nboots = 500)
```

    ## 
    ## ***** (V1) con_dur *****
    ##                        Before Matching        After Matching
    ## mean treatment........     27.333             27.333 
    ## mean control..........      20.68             27.167 
    ## std mean diff.........      47.54             1.1909 
    ## 
    ## mean raw eQQ diff.....          6             3.8333 
    ## med  raw eQQ diff.....        3.5                3.5 
    ## max  raw eQQ diff.....         16                  8 
    ## 
    ## mean eCDF diff........    0.14162           0.083333 
    ## med  eCDF diff........    0.12667           0.083333 
    ## max  eCDF diff........    0.35333            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.84093            0.74939 
    ## T-test p-value........    0.31464            0.97638 
    ## KS Bootstrap p-value..      0.382                  1 
    ## KS Naive p-value......    0.39891                  1 
    ## KS Statistic..........    0.35333            0.16667 
    ## 
    ## 
    ## ***** (V2) con_int *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.11265            0.11265 
    ## mean control..........    0.26814            0.12838 
    ## std mean diff.........    -86.378            -8.7411 
    ## 
    ## mean raw eQQ diff.....    0.19184            0.04877 
    ## med  raw eQQ diff.....    0.14263           0.030093 
    ## max  raw eQQ diff.....       0.55            0.13333 
    ## 
    ## mean eCDF diff........    0.18784           0.083333 
    ## med  eCDF diff........    0.18333           0.083333 
    ## max  eCDF diff........    0.38667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     0.3793            0.63571 
    ## T-test p-value........   0.099899            0.90202 
    ## KS Bootstrap p-value..      0.244                  1 
    ## KS Naive p-value......    0.30081                  1 
    ## KS Statistic..........    0.38667            0.16667 
    ## 
    ## 
    ## ***** (V3) con_iss *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.66667            0.66667 
    ## mean control..........       0.78            0.66667 
    ## std mean diff.........    -21.947                  0 
    ## 
    ## mean raw eQQ diff.....          0                  0 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          0                  0 
    ## 
    ## mean eCDF diff........   0.056667                  0 
    ## med  eCDF diff........   0.056667                  0 
    ## max  eCDF diff........    0.11333                  0 
    ## 
    ## var ratio (Tr/Co).....     1.5229                  1 
    ## T-test p-value........    0.62384                  1 
    ## 
    ## 
    ## ***** (V4) war_par *****
    ##                        Before Matching        After Matching
    ## mean treatment........          5                  5 
    ## mean control..........       6.86             4.8333 
    ## std mean diff.........    -73.523             6.5881 
    ## 
    ## mean raw eQQ diff.....          3                0.5 
    ## med  raw eQQ diff.....        0.5                0.5 
    ## max  raw eQQ diff.....         15                  1 
    ## 
    ## mean eCDF diff........   0.086061           0.071429 
    ## med  eCDF diff........        0.1                  0 
    ## max  eCDF diff........       0.18            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.16592             1.1925 
    ## T-test p-value........    0.19153            0.89393 
    ## KS Bootstrap p-value..      0.858                  1 
    ## KS Naive p-value......    0.85647                  1 
    ## KS Statistic..........       0.18            0.16667 
    ## 
    ## 
    ## ***** (V5) gdp *****
    ##                        Before Matching        After Matching
    ## mean treatment........     3.2898             3.2898 
    ## mean control..........     2.7526             2.8881 
    ## std mean diff.........     66.288             49.569 
    ## 
    ## mean raw eQQ diff.....    0.51179            0.42918 
    ## med  raw eQQ diff.....    0.52796             0.5031 
    ## max  raw eQQ diff.....    0.82098            0.63758 
    ## 
    ## mean eCDF diff........    0.20213            0.16667 
    ## med  eCDF diff........    0.18667            0.16667 
    ## max  eCDF diff........    0.46667                0.5 
    ## 
    ## var ratio (Tr/Co).....     2.2964              1.755 
    ## T-test p-value........    0.16866            0.27352 
    ## KS Bootstrap p-value..      0.128              0.366 
    ## KS Naive p-value......    0.13832            0.47403 
    ## KS Statistic..........    0.46667                0.5 
    ## 
    ## 
    ## ***** (V6) dem *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.83333            0.83333 
    ## mean control..........       0.32            0.66667 
    ## std mean diff.........     68.192              22.14 
    ## 
    ## mean raw eQQ diff.....        0.5            0.16667 
    ## med  raw eQQ diff.....        0.5                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........    0.17111           0.055556 
    ## med  eCDF diff........    0.16667                  0 
    ## max  eCDF diff........    0.34667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     2.5521              2.125 
    ## T-test p-value........    0.15838            0.57831 
    ## KS Bootstrap p-value..      0.112              0.902 
    ## KS Naive p-value......    0.17238                  1 
    ## KS Statistic..........    0.34667            0.16667 
    ## 
    ## 
    ## ***** (V7) hum_rig *****
    ##                        Before Matching        After Matching
    ## mean treatment........     10.167             10.167 
    ## mean control..........       6.32             8.1667 
    ## std mean diff.........     106.82             55.541 
    ## 
    ## mean raw eQQ diff.....     3.8333                  2 
    ## med  raw eQQ diff.....          4                1.5 
    ## max  raw eQQ diff.....          6                  6 
    ## 
    ## mean eCDF diff........        0.3            0.14583 
    ## med  eCDF diff........    0.27333           0.083333 
    ## max  eCDF diff........    0.73333                0.5 
    ## 
    ## var ratio (Tr/Co).....     1.6682            0.63047 
    ## T-test p-value........   0.046585            0.27959 
    ## KS Bootstrap p-value.. < 2.22e-16              0.302 
    ## KS Naive p-value......  0.0012302            0.33766 
    ## KS Statistic..........    0.73333                0.5 
    ## 
    ## 
    ## ***** (V8) fem_leg *****
    ##                        Before Matching        After Matching
    ## mean treatment........     1.1667             1.1667 
    ## mean control..........       1.46             1.6667 
    ## std mean diff.........    -38.967            -66.421 
    ## 
    ## mean raw eQQ diff.....    0.33333                0.5 
    ## med  raw eQQ diff.....          0                0.5 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........       0.08              0.125 
    ## med  eCDF diff........       0.08            0.16667 
    ## max  eCDF diff........       0.16            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.59816               0.85 
    ## T-test p-value........    0.41188            0.25697 
    ## KS Bootstrap p-value..      0.762              0.952 
    ## KS Naive p-value......    0.87781                  1 
    ## KS Statistic..........       0.16            0.16667 
    ## 
    ## 
    ## ***** (V9) fem_com *****
    ##                        Before Matching        After Matching
    ## mean treatment........     1.8333             1.8333 
    ## mean control..........       1.12             1.6667 
    ## std mean diff.........     61.018             14.257 
    ## 
    ## mean raw eQQ diff.....    0.83333            0.16667 
    ## med  raw eQQ diff.....          1                  0 
    ## max  raw eQQ diff.....          2                  1 
    ## 
    ## mean eCDF diff........    0.17833           0.041667 
    ## med  eCDF diff........    0.22333                  0 
    ## max  eCDF diff........    0.26667            0.16667 
    ## 
    ## var ratio (Tr/Co).....     1.1691            0.73214 
    ## T-test p-value........    0.20391            0.82689 
    ## KS Bootstrap p-value..       0.39              0.968 
    ## KS Naive p-value......    0.45736                  1 
    ## KS Statistic..........    0.26667            0.16667 
    ## 
    ## 
    ## ***** (V10) lef_ide *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.33333            0.33333 
    ## mean control..........       0.04            0.33333 
    ## std mean diff.........     56.804                  0 
    ## 
    ## mean raw eQQ diff.....    0.16667                  0 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          1                  0 
    ## 
    ## mean eCDF diff........    0.14667                  0 
    ## med  eCDF diff........    0.14667                  0 
    ## max  eCDF diff........    0.29333                  0 
    ## 
    ## var ratio (Tr/Co).....     6.8056                  1 
    ## T-test p-value........    0.22441                  1 
    ## 
    ## 
    ## ***** (V11) pow_sha *****
    ##                        Before Matching        After Matching
    ## mean treatment........        1.5                1.5 
    ## mean control..........       1.84             1.6667 
    ## std mean diff.........    -62.075            -30.429 
    ## 
    ## mean raw eQQ diff.....        0.5            0.16667 
    ## med  raw eQQ diff.....        0.5                  0 
    ## max  raw eQQ diff.....          1                  1 
    ## 
    ## mean eCDF diff........      0.095           0.055556 
    ## med  eCDF diff........       0.09                  0 
    ## max  eCDF diff........        0.2            0.16667 
    ## 
    ## var ratio (Tr/Co).....    0.59466               0.45 
    ## T-test p-value........    0.20691            0.32326 
    ## KS Bootstrap p-value..      0.462              0.918 
    ## KS Naive p-value......    0.51726                  1 
    ## KS Statistic..........        0.2            0.16667 
    ## 
    ## 
    ## ***** (V12) quo *****
    ##                        Before Matching        After Matching
    ## mean treatment........    0.33333            0.33333 
    ## mean control..........       0.06            0.33333 
    ## std mean diff.........     52.931                  0 
    ## 
    ## mean raw eQQ diff.....    0.16667                  0 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....          1                  0 
    ## 
    ## mean eCDF diff........    0.13667                  0 
    ## med  eCDF diff........    0.13667                  0 
    ## max  eCDF diff........    0.27333                  0 
    ## 
    ## var ratio (Tr/Co).....     4.6336                  1 
    ## T-test p-value........    0.25405                  1 
    ## 
    ## 
    ## ***** (V13) un_pea_con *****
    ##                        Before Matching        After Matching
    ## mean treatment........       4504               4504 
    ## mean control..........     690.39             1579.6 
    ## std mean diff.........     50.952             39.072 
    ## 
    ## mean raw eQQ diff.....     2821.9             2924.4 
    ## med  raw eQQ diff.....          0                  0 
    ## max  raw eQQ diff.....     9194.8             9186.2 
    ## 
    ## mean eCDF diff........    0.13378           0.066667 
    ## med  eCDF diff........    0.12667                  0 
    ## max  eCDF diff........    0.27333            0.16667 
    ## 
    ## var ratio (Tr/Co).....     9.9881             3.7838 
    ## T-test p-value........    0.26855            0.33061 
    ## KS Bootstrap p-value..      0.314               0.96 
    ## KS Naive p-value......     0.3661                  1 
    ## KS Statistic..........    0.27333            0.16667 
    ## 
    ## 
    ## ***** (V14) start_date_num *****
    ##                        Before Matching        After Matching
    ## mean treatment........      10704              10704 
    ## mean control..........      11066              10977 
    ## std mean diff.........    -22.292            -16.779 
    ## 
    ## mean raw eQQ diff.....     647.83             695.67 
    ## med  raw eQQ diff.....      432.5                585 
    ## max  raw eQQ diff.....       1935               1191 
    ## 
    ## mean eCDF diff........        0.1            0.13889 
    ## med  eCDF diff........   0.076667            0.16667 
    ## max  eCDF diff........       0.34            0.33333 
    ## 
    ## var ratio (Tr/Co).....    0.82872            0.64029 
    ## T-test p-value........    0.62658            0.74636 
    ## KS Bootstrap p-value..      0.436              0.848 
    ## KS Naive p-value......    0.46919            0.93074 
    ## KS Statistic..........       0.34            0.33333 
    ## 
    ## 
    ## Before Matching Minimum p.value: < 2.22e-16 
    ## Variable Name(s): hum_rig  Number(s): 7 
    ## 
    ## After Matching Minimum p.value: 0.25697 
    ## Variable Name(s): fem_leg  Number(s): 8

#### H2 vs R2: Comparison of Matching Results

``` r
#install.packages("cobalt")
library(cobalt)

love.plot(mb_formula_rb2, 
          data = df_clean_rb2, 
          weights = m_out_rb2, # Use the match object as the source of weights
          binary = "std",
          thresholds = c(m = .25),
          alpha = 0.7,
          title = "R2 (SMD)",
          grid = TRUE)
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20R2:%20Love%20Plots-1.png)<!-- -->

``` r
love.plot(mb_formula_rb2, 
          data = df_clean_rb2, 
          weights = m_out_rb2, # Use the match object as the source of weights
          stats = "ks.statistics", # Change to KS statistics
          binary = "std",
          thresholds = c(ks = 0.1), 
          alpha = 0.7,
          grid = TRUE,
          title = "R2 (KS)")
```

![](Impact-of-Women-s-Participation-in-Peace-Negotiations-and-Durability-of-Peace--Replication-_files/figure-gfm/Model%20R2:%20Love%20Plots-2.png)<!-- -->

``` r
bal.tab(mb_formula_rb2, 
        data = df_clean_rb2, 
        weights = m_out_rb2, # Use the match object as the source of weights
        estimand = "ATT",
        binary = "std",      # <--- Forces binary vars to use SMD
        continuous = "std",  # <--- Forces continuous vars (default) to use SMD
        un = TRUE,
        stats = c("m", "v", "ks"),   # Mean diffs, Variance ratios, KS stats
        thresholds = c(m = 0.25, ks = 0.1))
```

    ## Balance Measures
    ##                   Type Diff.Un V.Ratio.Un  KS.Un Diff.Adj         M.Threshold
    ## con_dur        Contin.  0.4754     0.8409 0.3533   0.0119     Balanced, <0.25
    ## con_int        Contin. -0.8638     0.3793 0.3867  -0.0874     Balanced, <0.25
    ## con_iss         Binary -0.2404          . 0.1133   0.0000     Balanced, <0.25
    ## war_par        Contin. -0.7352     0.1659 0.1800   0.0659     Balanced, <0.25
    ## gdp            Contin.  0.6629     2.2964 0.4667   0.4957 Not Balanced, >0.25
    ## dem            Contin.  0.6819     2.5521 0.3467   0.2214     Balanced, <0.25
    ## hum_rig        Contin.  1.0682     1.6682 0.7333   0.5554 Not Balanced, >0.25
    ## fem_leg        Contin. -0.3897     0.5982 0.1600  -0.6642 Not Balanced, >0.25
    ## fem_com        Contin.  0.6102     1.1691 0.2667   0.1426     Balanced, <0.25
    ## lef_ide         Binary  0.6223          . 0.2933   0.0000     Balanced, <0.25
    ## pow_sha        Contin. -0.6208     0.5947 0.2000  -0.3043 Not Balanced, >0.25
    ## quo             Binary  0.5798          . 0.2733   0.0000     Balanced, <0.25
    ## un_pea_con     Contin.  0.5095     9.9881 0.2733   0.3907 Not Balanced, >0.25
    ## start_date_num Contin. -0.2229     0.8287 0.3400  -0.1678     Balanced, <0.25
    ##                V.Ratio.Adj KS.Adj       KS.Threshold
    ## con_dur             0.7494 0.1667 Not Balanced, >0.1
    ## con_int             0.6357 0.1667 Not Balanced, >0.1
    ## con_iss                  . 0.0000     Balanced, <0.1
    ## war_par             1.1925 0.1667 Not Balanced, >0.1
    ## gdp                 1.7550 0.5000 Not Balanced, >0.1
    ## dem                 2.1250 0.1667 Not Balanced, >0.1
    ## hum_rig             0.6305 0.5000 Not Balanced, >0.1
    ## fem_leg             0.8500 0.1667 Not Balanced, >0.1
    ## fem_com             0.7321 0.1667 Not Balanced, >0.1
    ## lef_ide                  . 0.0000     Balanced, <0.1
    ## pow_sha             0.4500 0.1667 Not Balanced, >0.1
    ## quo                      . 0.0000     Balanced, <0.1
    ## un_pea_con          3.7838 0.1667 Not Balanced, >0.1
    ## start_date_num      0.6403 0.3333 Not Balanced, >0.1
    ## 
    ## Balance tally for mean differences
    ##                     count
    ## Balanced, <0.25         9
    ## Not Balanced, >0.25     5
    ## 
    ## Variable with the greatest mean difference
    ##  Variable Diff.Adj         M.Threshold
    ##   fem_leg  -0.6642 Not Balanced, >0.25
    ## 
    ## Balance tally for KS statistics
    ##                    count
    ## Balanced, <0.1         3
    ## Not Balanced, >0.1    11
    ## 
    ## Variable with the greatest KS statistic
    ##  Variable KS.Adj       KS.Threshold
    ##       gdp    0.5 Not Balanced, >0.1
    ## 
    ## Effective sample sizes
    ##            Control Treated
    ## Unadjusted      50       6
    ## Adjusted         6       6

``` r
set.seed(123)
# --- Call Function ---
balance_table_rb2 <- get_balance_table(
  formula = mb_formula_rb2, 
  data = df_clean_rb2, 
  match_out = m_out_rb2, 
  nboots = 500
)

balance_table_rb2
```

    ##          Variable Pre_T_P Post_T_P Pre_KS_P Post_KS_P Status
    ## 1         con_dur   0.315    0.976    0.382     1.000   PASS
    ## 2         con_int   0.100    0.902    0.244     1.000   PASS
    ## 3         con_iss   0.624    1.000       NA        NA   PASS
    ## 4         war_par   0.192    0.894    0.858     1.000   PASS
    ## 5             gdp   0.169    0.274    0.128     0.366   PASS
    ## 6             dem   0.158    0.578    0.112     0.902   PASS
    ## 7         hum_rig   0.047    0.280    0.000     0.302   PASS
    ## 8         fem_leg   0.412    0.257    0.762     0.952   PASS
    ## 9         fem_com   0.204    0.827    0.390     0.968   PASS
    ## 10        lef_ide   0.224    1.000       NA        NA   PASS
    ## 11        pow_sha   0.207    0.323    0.462     0.918   PASS
    ## 12            quo   0.254    1.000       NA        NA   PASS
    ## 13     un_pea_con   0.269    0.331    0.314     0.960   PASS
    ## 14 start_date_num   0.627    0.746    0.436     0.848   PASS

``` r
matched_data_H2 <- rbind(
  df_clean_H2[m_out_H2$index.treated, ],
  df_clean_H2[m_out_H2$index.control, ]
)
n_pairs <- length(m_out_H2$index.treated)
matched_data_H2$pair_id <- c(1:n_pairs, 1:n_pairs)

matched_data_rb2 <- rbind(
  df_clean_rb2[m_out_rb2$index.treated, ],
  df_clean_rb2[m_out_rb2$index.control, ]
)
n_pairs <- length(m_out_rb2$index.treated)
matched_data_rb2$pair_id <- c(1:n_pairs, 1:n_pairs)

matches <- cbind(Pair_ID = matched_data_H2$pair_id, 
                 Treated = matched_data_H2$cas_id[matched_data_H2$fem_sig == 1], 
                 ModelH2_Matches = matched_data_H2$cas_id[matched_data_H2$fem_sig == 0], 
                 ModelR2_Matches = matched_data_rb2$cas_id[matched_data_rb2$fem_sig == 0])
matches[1:6, ]
```

    ##      Pair_ID Treated ModelH2_Matches ModelR2_Matches
    ## [1,]       1      34              25              10
    ## [2,]       2      36              50              50
    ## [3,]       3      38              53              53
    ## [4,]       4      47              28              74
    ## [5,]       5      56              57              57
    ## [6,]       6      81              41              41

``` r
# Compare outcome observations of matched units
matchcomp_cpa <- cbind(Pair_ID = matched_data_H2$pair_id,
                        cas_id = matched_data_H2$cas_id,
                        fem_sig = matched_data_H2$fem_sig,
                        cpa_H2 = matched_data_H2$cpa,
                        cpa_rb2 = matched_data_rb2$cpa)
matchcomp_civ_soc <- cbind(Pair_ID = matched_data_H2$pair_id,
                      cas_id = matched_data_H2$cas_id,
                      fem_sig = matched_data_H2$fem_sig,
                      civ_soc_H2 = matched_data_H2$civ_soc,
                      civ_soc_rb2 = matched_data_rb2$civ_soc)
matchcomp_cpa
```

    ##       Pair_ID cas_id fem_sig cpa_H2 cpa_rb2
    ##  [1,]       1     34       1      0       0
    ##  [2,]       2     36       1      1       1
    ##  [3,]       3     38       1      1       1
    ##  [4,]       4     47       1      1       1
    ##  [5,]       5     56       1      1       1
    ##  [6,]       6     81       1      1       1
    ##  [7,]       1     25       0      0       0
    ##  [8,]       2     50       0      0       0
    ##  [9,]       3     53       0      1       1
    ## [10,]       4     28       0      1       0
    ## [11,]       5     57       0      1       1
    ## [12,]       6     41       0      0       0

``` r
matchcomp_civ_soc
```

    ##       Pair_ID cas_id fem_sig civ_soc_H2 civ_soc_rb2
    ##  [1,]       1     34       1          1           1
    ##  [2,]       2     36       1          1           1
    ##  [3,]       3     38       1          1           1
    ##  [4,]       4     47       1          1           1
    ##  [5,]       5     56       1          1           1
    ##  [6,]       6     81       1          1           1
    ##  [7,]       1     25       0          0           1
    ##  [8,]       2     50       0          1           1
    ##  [9,]       3     53       0          1           1
    ## [10,]       4     28       0          1           1
    ## [11,]       5     57       0          1           1
    ## [12,]       6     41       0          0           0

#### H2 vs R2: Comparison of Treatment Effect Estimates

``` r
# ========== Run Match() with outome variable (cpa) ==============
set.seed(123)
# Outcome
Y  <- df_clean_rb2$cpa
m_out_rb2A <- Match(Y = Y, Tr = Tr, X = X, Weight.matrix = genout_rb2, estimand = "ATT", replace = FALSE)

# ===== Estimate Treatment Effect, SE, and CI ======

summary(m_out_rb2A)
```

    ## 
    ## Estimate...  0.5 
    ## SE.........  0.20412 
    ## T-stat.....  2.4495 
    ## p.val......  0.014306 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6

``` r
ATT_est <- m_out_rb2A$est
ATT_se <- 0.20412#m_out_rb2A$se

#----- Get Confidence Intervals ------
# CI bounds given by point estimate +/- margin of error
# CV for 95% interval is 1.96
ci_lower95 <- ATT_est - 1.96 * ATT_se
ci_upper95 <- ATT_est + 1.96 * ATT_se
# CV for 99% interval is 2.576
ci_lower99 <- ATT_est - 2.576 * ATT_se
ci_upper99 <- ATT_est + 2.576 * ATT_se

print(paste("Estimated ATT:", round(ATT_est, 2)))
```

    ## [1] "Estimated ATT: 0.5"

``` r
print(paste("Standard Error:", round(ATT_se, 2)))
```

    ## [1] "Standard Error: 0.2"

``` r
print(paste("95% CI: [", round(ci_lower95, 3), ",", round(ci_upper95, 3), "]"))
```

    ## [1] "95% CI: [ 0.1 , 0.9 ]"

``` r
print(paste("99% CI: [", round(ci_lower99, 3), ",", round(ci_upper99, 3), "]"))
```

    ## [1] "99% CI: [ -0.026 , 1.026 ]"

``` r
set.seed(123)
# ========== Run Match() with outome variable (civ_soc) ==============
# Outcome
Y  <- df_clean_rb2$civ_soc
m_out_rb2B <- Match(Y = Y, Tr = Tr, X = X, Weight.matrix = genout_rb2, estimand = "ATT", replace = FALSE)

# ===== Estimate Treatment Effect, SE, and CI ======
summary(m_out_rb2B)
```

    ## 
    ## Estimate...  0.16667 
    ## SE.........  0.15215 
    ## T-stat.....  1.0954 
    ## p.val......  0.27332 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6

``` r
ATT_est <- m_out_rb2B$est
ATT_se <- 0.15215 #m_out_rb2B$se

#----- Get Confidence Intervals ------
# CI bounds given by point estimate +/- margin of error
# CV for 95% interval is 1.96
ci_lower95 <- ATT_est - 1.96 * ATT_se
ci_upper95 <- ATT_est + 1.96 * ATT_se
# CV for 99% interval is 2.576
ci_lower99 <- ATT_est - 2.576 * ATT_se
ci_upper99 <- ATT_est + 2.576 * ATT_se

print(paste("Estimated ATT:", round(ATT_est, 3)))
```

    ## [1] "Estimated ATT: 0.167"

``` r
print(paste("Standard Error:", round(ATT_se, 3)))
```

    ## [1] "Standard Error: 0.152"

``` r
print(paste("95% CI: [", round(ci_lower95, 3), ",", round(ci_upper95, 3), "]"))
```

    ## [1] "95% CI: [ -0.132 , 0.465 ]"

``` r
print(paste("99% CI: [", round(ci_lower99, 3), ",", round(ci_upper99, 3), "]"))
```

    ## [1] "99% CI: [ -0.225 , 0.559 ]"

``` r
print ("H2A vs. R2A")
```

    ## [1] "H2A vs. R2A"

``` r
summary(m_out_H2A)
```

    ## 
    ## Estimate...  0.33333 
    ## AI SE......  0.22222 
    ## T-stat.....  1.5 
    ## p.val......  0.13361 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6

``` r
summary(m_out_rb2A)
```

    ## 
    ## Estimate...  0.5 
    ## SE.........  0.20412 
    ## T-stat.....  2.4495 
    ## p.val......  0.014306 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6

``` r
print ("H2B vs. R2B")
```

    ## [1] "H2B vs. R2B"

``` r
summary(m_out_H2B)
```

    ## 
    ## Estimate...  0.16667 
    ## AI SE......  0.17568 
    ## T-stat.....  0.94868 
    ## p.val......  0.34278 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6

``` r
summary(m_out_rb2B)
```

    ## 
    ## Estimate...  0.16667 
    ## SE.........  0.15215 
    ## T-stat.....  1.0954 
    ## p.val......  0.27332 
    ## 
    ## Original number of observations..............  56 
    ## Original number of treated obs...............  6 
    ## Matched number of observations...............  6 
    ## Matched number of observations  (unweighted).  6
