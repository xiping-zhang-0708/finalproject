# BMI and Systolic Blood Pressure Among U.S. Adults

## Abstract

This study investigates the association between body mass index (BMI)
and systolic blood pressure among U.S. adults aged $`20`$ and older
using the $`2009`$–$`2012`$ NHANES educational dataset. The final
analytical sample consists of $`6,420`$ observations representing
$`4,088`$ unique participants.

Simple and multiple linear regression, participant-level cluster-robust
statistical inference, nonlinear regression, and interaction analysis
are used to examine the relationship. After adjustment for age, gender,
race and ethnicity, and income-to-poverty ratio, a one-unit increase in
BMI is associated with an estimated increase of $`0.226`$ mmHg in
systolic blood pressure ($`95\%`$ CI: $`0.142`$–$`0.310`$).

A statistically significant negative interaction between BMI and age
suggests that the association becomes weaker with increasing age. Both
findings remain consistent in a survey-weighted sensitivity analysis.
Participant-level grouped cross-validation identifies the BMI-age
interaction model as having the lowest out-of-sample RMSE ($`14.99`$
mmHg) among the candidate models, although the improvement over the
other adjusted models is modest.

Overall, the findings highlight the importance of demographic
differences in studying the association between BMI and systolic blood
pressure and illustrate the distinction between identifying statistical
associations and achieving accurate individual-level predictions.

## 1. Introduction

### 1.1 Background and Motivation

During my undergraduate studies, I developed an interest in
understanding the relationships between health indicators through
statistical modeling. Building on my previous experience in applied
regression analysis, I would like to further explore how individual
health characteristics are associated with cardiovascular health.

Previous studies have identified associations between body mass index
(BMI) and blood pressure ([Wu et al. 2017](#ref-Wu2017)). Moreover, the
relationship between BMI and hypertension may differ across demographic
groups, particularly across age groups ([Zhang et al.
2021](#ref-Zhang2021)).

From my perspective, it is particularly interesting to investigate
whether the relationship between BMI and systolic blood pressure remains
after accounting for demographic and socioeconomic characteristics, and
whether a simple linear relationship adequately describes this
association.

### 1.2 Research Question

**How is body mass index (BMI) associated with systolic blood pressure
among U.S. adults aged $`20`$ and older, after adjusting for demographic
and socioeconomic characteristics?**

The primary objective of this analysis is to examine the association
between BMI and average systolic blood pressure using simple and
multiple linear regression. Additional analyses will investigate
potential nonlinearity, demographic differences, model assumptions, and
predictive performance.

## 2. Data Description and Preparation

### 2.1 Data Source and Study Design

The data used in this analysis are derived from the National Health and
Nutrition Examination Survey (NHANES), conducted by the National Center
for Health Statistics. Specifically, I use the educational dataset
available through the `NHANES` R package, which contains resampled
observations from the $`2009`$–$`2012`$ survey cycles.

The analysis follows a cross-sectional observational study design and
focuses on adults aged $`20`$ and older. Average systolic blood pressure
is treated as a continuous outcome, while BMI is the primary explanatory
variable of interest.

The original NHANES survey employs a complex sampling design. Since the
dataset used in the primary analysis has been adapted for educational
purposes, the findings will be interpreted as exploratory statistical
associations rather than definitive causal or population-level
conclusions.

Data documentation:
<https://cran.r-project.org/web/packages/NHANES/refman/NHANES.html>

Code

``` r

library(NHANES)
library(dplyr)

data("NHANES", package = "NHANES")

nhanes_data <- NHANES
```

### 2.2 Initial Data Exploration

Code

``` r

dim(nhanes_data)
```

    [1] 10000    77

Code

``` r

head(nhanes_data[, intersect(
  c("ID", "SurveyYr", "Age", "Gender", "Sex",
    "Race1", "Poverty", "BMI", "BPSysAve"),
  names(nhanes_data)
)])
```

         ID SurveyYr Age Gender    Sex Race1 Poverty   BMI BPSysAve
    1 51624  2009_10  34   male   male White    1.36 32.22      113
    2 51624  2009_10  34   male   male White    1.36 32.22      113
    3 51624  2009_10  34   male   male White    1.36 32.22      113
    4 51625  2009_10   4   male   male Other    1.07 15.30       NA
    5 51630  2009_10  49 female female White    1.91 30.57      112
    6 51638  2009_10   9   male   male White    1.84 16.82       86

Code

``` r

str(nhanes_data[, intersect(
  c("ID", "SurveyYr", "Age", "Gender", "Sex",
    "Race1", "Poverty", "BMI", "BPSysAve"),
  names(nhanes_data)
)])
```

    'data.frame':   10000 obs. of  9 variables:
     $ ID      : int  51624 51624 51624 51625 51630 51638 51646 51647 51647 51647 ...
     $ SurveyYr: Factor w/ 2 levels "2009_10","2011_12": 1 1 1 1 1 1 1 1 1 1 ...
     $ Age     : int  34 34 34 4 49 9 8 45 45 45 ...
     $ Gender  : Factor w/ 2 levels "female","male": 2 2 2 2 1 2 2 1 1 1 ...
     $ Sex     : Factor w/ 2 levels "female","male": 2 2 2 2 1 2 2 1 1 1 ...
     $ Race1   : Factor w/ 5 levels "Black","Hispanic",..: 4 4 4 5 4 4 4 4 4 4 ...
     $ Poverty : num  1.36 1.36 1.36 1.07 1.91 1.84 2.33 5 5 5 ...
     $ BMI     : num  32.2 32.2 32.2 15.3 30.6 ...
     $ BPSysAve: int  113 113 113 NA 112 86 107 118 118 118 ...

Code

``` r

packageVersion("NHANES")
```

    [1] '2.1.4'

The resampled educational NHANES dataset contains $`10,000`$
observations and $`77`$ variables. For this analysis, I focus on a
subset of variables representing demographic characteristics,
socioeconomic status, BMI, and average systolic blood pressure. The
participant identifier and survey cycle are also retained to facilitate
data exploration and subsequent model evaluation.

### 2.3 Study Population

Code

``` r

nhanes_adults <- nhanes_data |>
  filter(Age >= 20)

nrow(nhanes_adults)
```

    [1] 7235

Code

``` r

data.frame(
  Observations = nrow(nhanes_adults),
  Unique_Participants = n_distinct(nhanes_adults$ID),
  Repeated_ID_Rows = sum(duplicated(nhanes_adults$ID))
)
```

      Observations Unique_Participants Repeated_ID_Rows
    1         7235                4654             2581

Code

``` r

table(nhanes_adults$Gender, nhanes_adults$Sex,
      useNA = "ifany")
```


             female male
      female   3683    0
      male        0 3552

After restricting the dataset to adults aged $`20`$ and older, the study
sample contains $`7,235`$ observations representing $`4,654`$ unique
participants. The difference is attributable to the resampling process
used to construct the educational NHANES dataset. Therefore, repeated
participant identifiers are retained in the primary exploratory
analysis, while their implications for statistical inference and
cross-validation will be considered during model evaluation.

The variables `Gender` and `Sex` are identical within the adult sample.
To avoid redundant information and remain consistent with the original
project proposal, I retain `Gender` for subsequent analyses.

#### Variable Selection

The explanatory variables were selected based on the original research
question, the existing literature, and my understanding of
characteristics potentially associated with both BMI and systolic blood
pressure.

BMI is retained as the primary explanatory variable, while age, gender,
race and ethnicity, and the family income-to-poverty ratio are included
as adjustment variables.

Rather than selecting variables solely based on statistical
significance, I retain the adjustment set specified in the original
project proposal. Additional variables, such as height and weight, are
not included because BMI already incorporates information from both
measurements. Other potentially relevant health and behavioral
characteristics are acknowledged as limitations of the current analysis.

Participant identifiers and survey cycle information are retained for
data exploration and model evaluation rather than included as predictors
in the primary regression model. Age is modeled continuously; the age
groups are used for descriptive and stratified visualizations. Gender
and race and ethnicity are modeled as categorical variables.

### 2.4 Missing Data Analysis

Code

``` r

nhanes_selected <- nhanes_adults |>
  select(ID, SurveyYr, BPSysAve, BMI,
         Age, Gender, Race1, Poverty)

head(nhanes_selected)
```

         ID SurveyYr BPSysAve   BMI Age Gender Race1 Poverty
    1 51624  2009_10      113 32.22  34   male White    1.36
    2 51624  2009_10      113 32.22  34   male White    1.36
    3 51624  2009_10      113 32.22  34   male White    1.36
    4 51630  2009_10      112 30.57  49 female White    1.91
    5 51647  2009_10      118 27.24  45 female White    5.00
    6 51647  2009_10      118 27.24  45 female White    5.00

Code

``` r

missing_summary <- data.frame(
  Variable = names(nhanes_selected),
  Missing_Count = colSums(is.na(nhanes_selected)),
  Missing_Percent = round(
    colMeans(is.na(nhanes_selected)) * 100, 2
  )
)

missing_summary
```

             Variable Missing_Count Missing_Percent
    ID             ID             0            0.00
    SurveyYr SurveyYr             0            0.00
    BPSysAve BPSysAve           264            3.65
    BMI           BMI            63            0.87
    Age           Age             0            0.00
    Gender     Gender             0            0.00
    Race1       Race1             0            0.00
    Poverty   Poverty           537            7.42

Code

``` r

summary(
  nhanes_selected |>
    select(BPSysAve, BMI, Age, Poverty)
)
```

        BPSysAve        BMI             Age           Poverty
     Min.   : 78   Min.   :15.02   Min.   :20.00   Min.   :0.000
     1st Qu.:109   1st Qu.:24.10   1st Qu.:33.00   1st Qu.:1.360
     Median :119   Median :27.77   Median :46.00   Median :2.910
     Mean   :121   Mean   :28.77   Mean   :47.17   Mean   :2.944
     3rd Qu.:130   3rd Qu.:32.20   3rd Qu.:60.00   3rd Qu.:5.000
     Max.   :226   Max.   :81.25   Max.   :80.00   Max.   :5.000
     NAs    :264   NAs    :63                      NAs    :537    

Code

``` r

analysis_vars <- c(
  "BPSysAve", "BMI", "Age",
  "Gender", "Race1", "Poverty"
)

nhanes_missing <- nhanes_selected |>
  mutate(
    Age_Group = cut(
      Age,
      breaks = c(20, 40, 60, Inf),
      labels = c("20-39", "40-59", "60+"),
      right = FALSE
    ),
    Has_Missing = if_any(
      all_of(analysis_vars), is.na
    )
  )

nhanes_missing |>
  group_by(Age_Group, Gender) |>
  summarise(
    Total = n(),
    Missing = sum(Has_Missing),
    Missing_Percent = round(mean(Has_Missing) * 100, 2),
    .groups = "drop"
  )
```

    # A tibble: 6 × 5
      Age_Group Gender Total Missing Missing_Percent
      <fct>     <fct>  <int>   <int>           <dbl>
    1 20-39     female  1358     158           11.6
    2 20-39     male    1336     144           10.8
    3 40-59     female  1304     146           11.2
    4 40-59     male    1398     135            9.66
    5 60+       female  1021     141           13.8
    6 60+       male     818      91           11.1 

Among the $`7,235`$ adult observations, the family income-to-poverty
ratio has the highest proportion of missing values, with $`537`$ missing
observations ($`7.42\%`$), followed by average systolic blood pressure
($`264`$; $`3.65\%`$) and BMI ($`63`$; $`0.87\%`$). No missing values
are observed in the remaining selected variables.

The observed ranges of systolic blood pressure, BMI, age, and poverty
ratio were examined for potential data quality issues. Although some
extreme values are present, there is insufficient evidence to classify
them as recording errors. Therefore, these observations are retained for
subsequent diagnostic analysis.

The proportion of observations with at least one missing analysis
variable ranges from $`9.66\%`$ to $`13.81\%`$ across age and gender
groups. Although these differences do not establish a particular missing
data mechanism, they suggest that complete-case analysis may introduce
selection bias. This possibility will be considered when interpreting
the results.

### 2.5 Complete-Case Analysis

Code

``` r

nhanes_analysis <- nhanes_missing |>
  filter(!Has_Missing) |>
  select(-Has_Missing)

dim(nhanes_analysis)
```

    [1] 6420    9

Code

``` r

sample_summary <- data.frame(
  Original_Observations = nrow(nhanes_data),
  Adult_Observations = nrow(nhanes_adults),
  Excluded_Missing = nrow(nhanes_adults) -
    nrow(nhanes_analysis),
  Final_Observations = nrow(nhanes_analysis),
  Unique_Participants = n_distinct(nhanes_analysis$ID),
  Retained_Percent = round(
    nrow(nhanes_analysis) / nrow(nhanes_adults) * 100, 2
  )
)

sample_summary
```

      Original_Observations Adult_Observations Excluded_Missing Final_Observations
    1                 10000               7235              815               6420
      Unique_Participants Retained_Percent
    1                4088            88.74

Code

``` r

colSums(is.na(nhanes_analysis))
```

           ID  SurveyYr  BPSysAve       BMI       Age    Gender     Race1   Poverty
            0         0         0         0         0         0         0         0
    Age_Group
            0 

After excluding observations with missing values in any of the selected
analysis variables, the final analytical dataset contains $`6,420`$
observations representing $`4,088`$ unique participants. A total of
$`815`$ observations were excluded, corresponding to approximately
$`11.26\%`$ of the adult sample.

The complete-case dataset retains $`88.74\%`$ of the original adult
observations and contains no remaining missing values. This dataset will
be used consistently for both unadjusted and adjusted regression
analyses, allowing the models to be compared using the same set of
observations.

## 3. Exploratory Data Analysis

### 3.1 Descriptive Statistics

Code

``` r

numeric_vars <- c("BPSysAve", "BMI", "Age", "Poverty")

numeric_summary <- lapply(numeric_vars, function(v) {
  x <- nhanes_analysis[[v]]

  data.frame(
    Variable = v,
    Mean = mean(x),
    SD = sd(x),
    Median = median(x),
    Q1 = quantile(x, 0.25, names = FALSE),
    Q3 = quantile(x, 0.75, names = FALSE),
    Min = min(x),
    Max = max(x)
  )
}) |>
  bind_rows()

knitr::kable(
  numeric_summary,
  digits = 2,
  caption = "Descriptive statistics for continuous variables."
)
```

| Variable |   Mean |    SD | Median |     Q1 |     Q3 |   Min |    Max |
|:---------|-------:|------:|-------:|-------:|-------:|------:|-------:|
| BPSysAve | 120.90 | 16.87 | 119.00 | 109.00 | 129.00 | 78.00 | 226.00 |
| BMI      |  28.84 |  6.68 |  27.80 |  24.10 |  32.26 | 15.02 |  81.25 |
| Age      |  47.06 | 16.84 |  46.00 |  33.00 |  60.00 | 20.00 |  80.00 |
| Poverty  |   2.96 |  1.66 |   2.95 |   1.37 |   5.00 |  0.00 |   5.00 |

Descriptive statistics for continuous variables. {.table .caption-top}

Code

``` r

categorical_vars <- c("Gender", "Race1", "Age_Group")

categorical_summary <- lapply(categorical_vars, function(v) {
  counts <- table(nhanes_analysis[[v]])

  data.frame(
    Variable = v,
    Category = names(counts),
    Count = as.integer(counts),
    Percentage = round(
      as.numeric(prop.table(counts)) * 100, 2
    )
  )
}) |>
  bind_rows()

knitr::kable(
  categorical_summary,
  caption = "Distribution of demographic characteristics."
)
```

| Variable  | Category | Count | Percentage |
|:----------|:---------|------:|-----------:|
| Gender    | female   |  3238 |      50.44 |
| Gender    | male     |  3182 |      49.56 |
| Race1     | Black    |   689 |      10.73 |
| Race1     | Hispanic |   360 |       5.61 |
| Race1     | Mexican  |   503 |       7.83 |
| Race1     | White    |  4412 |      68.72 |
| Race1     | Other    |   456 |       7.10 |
| Age_Group | 20-39    |  2392 |      37.26 |
| Age_Group | 40-59    |  2421 |      37.71 |
| Age_Group | 60+      |  1607 |      25.03 |

Distribution of demographic characteristics. {.table .caption-top}

The mean systolic blood pressure in the analytical sample is $`120.90`$
mmHg, with a standard deviation of $`16.87`$ mmHg. The average BMI is
$`28.84`$ kg/m², while the median BMI is $`27.80`$ kg/m². The
differences between the means and medians suggest possible
right-skewness in both distributions, which will be further examined
through graphical analysis.

The average age is $`47.06`$ years, with a standard deviation of
$`16.84`$ years. The mean family income-to-poverty ratio is $`2.96`$.
Regarding demographic characteristics, the sample is relatively balanced
by gender, consisting of $`50.44\%`$ female and $`49.56\%`$ male
observations.

These descriptive statistics provide an initial understanding of the
analytical sample before examining relationships among the variables.

### 3.2 Distribution of BMI and Systolic Blood Pressure

Code

``` r

library(ggplot2)

theme_nhanes <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )
```

Code

``` r

ggplot(nhanes_analysis, aes(x = BMI)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 35,
    fill = "#93C5FD",
    color = "white"
  ) +
  geom_density(
    color = "#1D4ED8",
    linewidth = 1.2
  ) +
  geom_vline(
    xintercept = mean(nhanes_analysis$BMI),
    linetype = "dashed",
    color = "#B91C1C"
  ) +
  labs(
    title = "Distribution of Body Mass Index",
    subtitle = "The dashed line represents the sample mean",
    x = "BMI (kg/m²)",
    y = "Density"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-19-1.png)

Code

``` r

ggplot(nhanes_analysis, aes(x = BPSysAve)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 35,
    fill = "#99D5C9",
    color = "white"
  ) +
  geom_density(
    color = "#0F766E",
    linewidth = 1.2
  ) +
  geom_vline(
    xintercept = mean(nhanes_analysis$BPSysAve),
    linetype = "dashed",
    color = "#B91C1C"
  ) +
  labs(
    title = "Distribution of Systolic Blood Pressure",
    subtitle = "The dashed line represents the sample mean",
    x = "Systolic Blood Pressure (mmHg)",
    y = "Density"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-20-1.png)

The distribution of BMI is right-skewed, with most observations
concentrated between approximately $`20`$ and $`40`$ kg/m² and a
relatively long right tail. The mean BMI of $`28.84`$ kg/m² is higher
than the median of $`27.80`$ kg/m², which is consistent with the
observed positive skewness.

Average systolic blood pressure also exhibits a right-skewed
distribution, with a concentration of observations around
$`110`$–$`130`$ mmHg and a smaller number of substantially higher
measurements.

From my perspective, these distributions highlight the importance of
examining potentially influential observations and model assumptions
during the subsequent regression analysis. Extreme observations are not
automatically excluded, since they may represent meaningful variation in
the study population.

### 3.3 Systolic Blood Pressure Across Demographic Groups

Code

``` r

ggplot(nhanes_analysis, 
       aes(x = Age_Group, y = BPSysAve)) +
  geom_boxplot(
    fill = "#93C5FD",
    color = "#1E40AF",
    alpha = 0.7,
    outlier.alpha = 0.4
  ) +
  labs(
    title = "Systolic Blood Pressure by Age Group",
    x = "Age Group (Years)",
    y = "Systolic Blood Pressure (mmHg)"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-21-1.png)

Code

``` r

ggplot(nhanes_analysis,
       aes(x = Gender, y = BPSysAve, fill = Gender)) +
  geom_boxplot(
    alpha = 0.7,
    outlier.alpha = 0.4
  ) +
  scale_fill_manual(
    values = c("female" = "#C4B5FD",
               "male" = "#93C5FD")
  ) +
  labs(
    title = "Systolic Blood Pressure by Gender",
    x = "Gender",
    y = "Systolic Blood Pressure (mmHg)"
  ) +
  theme_nhanes +
  theme(legend.position = "none")
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-22-1.png)

Code

``` r

ggplot(nhanes_analysis,
       aes(x = Race1, y = BPSysAve)) +
  geom_boxplot(
    fill = "#99D5C9",
    color = "#0F766E",
    alpha = 0.7,
    outlier.alpha = 0.4
  ) +
  labs(
    title = "Systolic Blood Pressure by Race and Ethnicity",
    x = "Race and Ethnicity",
    y = "Systolic Blood Pressure (mmHg)"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-23-1.png)

Code

``` r

group_vars <- c("Age_Group", "Gender", "Race1")

group_summary <- lapply(group_vars, function(v) {
  nhanes_analysis |>
    group_by(Category = as.character(.data[[v]])) |>
    summarise(
      N = n(),
      Mean = mean(BPSysAve),
      SD = sd(BPSysAve),
      Median = median(BPSysAve),
      .groups = "drop"
    ) |>
    mutate(Variable = v, .before = 1)
}) |>
  bind_rows()

knitr::kable(
  group_summary,
  digits = 2,
  caption = "Systolic blood pressure across demographic groups."
)
```

| Variable  | Category |    N |   Mean |    SD | Median |
|:----------|:---------|-----:|-------:|------:|-------:|
| Age_Group | 20-39    | 2392 | 114.31 | 12.38 |    113 |
| Age_Group | 40-59    | 2421 | 120.84 | 15.59 |    120 |
| Age_Group | 60+      | 1607 | 130.79 | 19.51 |    129 |
| Gender    | female   | 3238 | 118.96 | 17.81 |    116 |
| Gender    | male     | 3182 | 122.88 | 15.61 |    121 |
| Race1     | Black    |  689 | 123.39 | 17.62 |    121 |
| Race1     | Hispanic |  360 | 119.25 | 17.76 |    116 |
| Race1     | Mexican  |  503 | 118.62 | 15.90 |    116 |
| Race1     | Other    |  456 | 117.12 | 15.89 |    116 |
| Race1     | White    | 4412 | 121.30 | 16.79 |    119 |

Systolic blood pressure across demographic groups. {.table .caption-top}

The boxplots reveal a clear increasing pattern in systolic blood
pressure across age groups. Mean systolic blood pressure increases from
$`114.31`$ mmHg among adults aged $`20`$–$`39`$ to $`120.84`$ mmHg among
those aged $`40`$–$`59`$, and further increases to $`130.79`$ mmHg among
adults aged $`60`$ and older. The variability in blood pressure also
increases across these age groups.

Male observations have a higher mean systolic blood pressure than female
observations ($`122.88`$ versus $`118.96`$ mmHg). Differences are also
observed across racial and ethnic categories, although the distributions
overlap considerably.

From my perspective, these descriptive findings highlight the importance
of considering demographic characteristics in the subsequent regression
models. However, these comparisons are unadjusted and may partly reflect
differences in the distribution of other health and socioeconomic
characteristics across groups.

### 3.4 Relationship Between BMI and Systolic Blood Pressure

Code

``` r

ggplot(nhanes_analysis,
       aes(x = BMI, y = BPSysAve)) +
  geom_point(
    alpha = 0.15,
    size = 1,
    color = "#64748B"
  ) +
  geom_smooth(
    aes(color = "Linear Fit"),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 1.2
  ) +
  geom_smooth(
    aes(color = "LOESS Smooth"),
    method = "loess",
    formula = y ~ x,
    span = 0.8,
    se = FALSE,
    linewidth = 1.2
  ) +
  scale_color_manual(
    values = c(
      "Linear Fit" = "#1D4ED8",
      "LOESS Smooth" = "#DC2626"
    )
  ) +
  labs(
    title = "Relationship Between BMI and Systolic Blood Pressure",
    x = "BMI (kg/m²)",
    y = "Systolic Blood Pressure (mmHg)",
    color = "Fitted Relationship"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-25-1.png)

Code

``` r

ggplot(nhanes_analysis,
       aes(x = BMI, y = BPSysAve)) +
  geom_point(
    alpha = 0.15,
    size = 0.9,
    color = "#64748B"
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "#1D4ED8",
    linewidth = 1.2
  ) +
  facet_wrap(~ Age_Group, nrow = 1) +
  labs(
    title = "BMI and Systolic Blood Pressure by Age Group",
    x = "BMI (kg/m²)",
    y = "Systolic Blood Pressure (mmHg)"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-26-1.png)

The overall scatterplot suggests a relatively weak positive linear
association between BMI and systolic blood pressure. However, the LOESS
curve indicates a potentially nonlinear relationship. Systolic blood
pressure initially increases with BMI, while the fitted relationship
becomes relatively flat at higher BMI values. The limited number of
observations at extremely high BMI values should be considered when
interpreting this pattern.

Interestingly, the age-stratified scatterplots reveal different
association patterns across age groups. A positive association is
observed among adults aged $`20`$–$`39`$ and $`40`$–$`59`$, whereas the
fitted line is slightly negative among adults aged $`60`$ and older.

These exploratory findings motivate further investigation of nonlinear
BMI terms and a potential interaction between BMI and age in the
subsequent regression analysis.

### 3.5 Correlation Analysis

Code

``` r

correlation_matrix <- nhanes_analysis |>
  select(BPSysAve, BMI, Age, Poverty) |>
  cor(method = "pearson")

knitr::kable(
  correlation_matrix,
  digits = 3,
  caption = "Pearson correlation matrix for continuous variables."
)
```

|          | BPSysAve |    BMI |   Age | Poverty |
|:---------|---------:|-------:|------:|--------:|
| BPSysAve |    1.000 |  0.122 | 0.412 |  -0.032 |
| BMI      |    0.122 |  1.000 | 0.038 |  -0.076 |
| Age      |    0.412 |  0.038 | 1.000 |   0.137 |
| Poverty  |   -0.032 | -0.076 | 0.137 |   1.000 |

Pearson correlation matrix for continuous variables. {.table
.caption-top}

Code

``` r

cor_data <- as.data.frame(as.table(correlation_matrix))

names(cor_data) <- c(
  "Variable1", "Variable2", "Correlation"
)

ggplot(cor_data,
       aes(x = Variable1, y = Variable2,
           fill = Correlation)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(
    aes(
      label = sprintf("%.2f", Correlation),
      color = abs(Correlation) > 0.7
    ),
    size = 4
  ) +
  scale_fill_gradient2(
    low = "#DC2626",
    mid = "white",
    high = "#1D4ED8",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  scale_color_manual(
    values = c("FALSE" = "#1F2937",
               "TRUE" = "white"),
    guide = "none"
  ) +
  labs(
    title = "Correlation Matrix of Continuous Variables",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  coord_equal() +
  theme_nhanes +
  theme(panel.grid = element_blank())
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-28-1.png)

The Pearson correlation analysis reveals a weak positive correlation
between BMI and systolic blood pressure ($`r = 0.122`$). Age exhibits a
stronger positive correlation with systolic blood pressure
($`r = 0.412`$), whereas the poverty ratio shows little marginal linear
association with systolic blood pressure ($`r = -0.032`$).

The correlations among the continuous explanatory variables are
relatively weak, with absolute correlation coefficients no greater than
$`0.137`$. Therefore, the correlation matrix does not suggest
substantial pairwise multicollinearity. However, a more comprehensive
assessment using variance inflation factors will be conducted after
fitting the multiple regression model.

## 4. Statistical Modeling

### 4.1 Simple Linear Regression

Code

``` r

model_unadjusted <- lm(
  BPSysAve ~ BMI,
  data = nhanes_analysis
)

coef(model_unadjusted)
```

    (Intercept)         BMI
    112.0465392   0.3069939 

### 4.2 Multiple Linear Regression

Code

``` r

nhanes_analysis <- nhanes_analysis |>
  mutate(
    Gender = relevel(Gender, ref = "female"),
    Race1 = relevel(Race1, ref = "White")
  )
```

Code

``` r

model_adjusted <- lm(
  BPSysAve ~ BMI + Age + Gender + Race1 + Poverty,
  data = nhanes_analysis
)

coef(model_adjusted)
```

      (Intercept)           BMI           Age    Gendermale    Race1Black
       94.3881039     0.2263111     0.4258645     4.5702642     2.7193140
    Race1Hispanic  Race1Mexican    Race1Other       Poverty
        0.1415351    -0.6001288    -1.4792860    -0.8349398 

### 4.3 Comparison of Unadjusted and Adjusted Models

Code

``` r

model_comparison <- data.frame(
  Model = c("Unadjusted", "Adjusted"),
  Observations = c(
    nobs(model_unadjusted),
    nobs(model_adjusted)
  ),
  BMI_Coefficient = c(
    coef(model_unadjusted)[["BMI"]],
    coef(model_adjusted)[["BMI"]]
  ),
  R_Squared = c(
    summary(model_unadjusted)$r.squared,
    summary(model_adjusted)$r.squared
  ),
  Adjusted_R_Squared = c(
    summary(model_unadjusted)$adj.r.squared,
    summary(model_adjusted)$adj.r.squared
  )
)

knitr::kable(
  model_comparison,
  digits = 4,
  caption = "Comparison of unadjusted and adjusted regression models."
)
```

| Model      | Observations | BMI_Coefficient | R_Squared | Adjusted_R_Squared |
|:-----------|-------------:|----------------:|----------:|-------------------:|
| Unadjusted |         6420 |          0.3070 |    0.0148 |             0.0146 |
| Adjusted   |         6420 |          0.2263 |    0.2088 |             0.2078 |

Comparison of unadjusted and adjusted regression models. {.table
.caption-top}

In the unadjusted model, a one-unit increase in BMI is associated with
an estimated increase of $`0.307`$ mmHg in systolic blood pressure.
After adjusting for age, gender, race and ethnicity, and poverty ratio,
the estimated coefficient decreases to $`0.226`$ mmHg, representing an
attenuation of approximately $`26.3\%`$.

The coefficient remains positive after adjustment, indicating that a
positive conditional association is still observed after accounting for
the included demographic and socioeconomic characteristics.

The explanatory ability of the model also improves substantially. The
R-squared increases from $`0.0148`$ in the unadjusted model to
$`0.2088`$ in the adjusted model, indicating that the inclusion of
additional explanatory variables accounts for a larger proportion of the
observed variation in systolic blood pressure. These values describe
in-sample model fit rather than out-of-sample predictive performance.

### 4.4 Statistical Inference with Cluster-Robust Standard Errors

Code

``` r

cluster_inference <- function(model, cluster_id) {

  estimates <- coef(model)

  robust_se <- sqrt(diag(
    sandwich::vcovCL(
      model,
      cluster = cluster_id,
      type = "HC1"
    )
  ))

  df <- n_distinct(cluster_id) - 1
  critical_value <- qt(0.975, df = df)
  t_statistic <- estimates / robust_se

  data.frame(
    Term = names(estimates),
    Estimate = as.numeric(estimates),
    Robust_SE = as.numeric(robust_se),
    CI_Lower = as.numeric(
      estimates - critical_value * robust_se
    ),
    CI_Upper = as.numeric(
      estimates + critical_value * robust_se
    ),
    P_Value = 2 * pt(-abs(t_statistic), df = df)
  )
}
```

Code

``` r

unadjusted_inference <- cluster_inference(
  model_unadjusted,
  nhanes_analysis$ID
)

knitr::kable(row.names = FALSE,
  unadjusted_inference |>
    mutate(P_Value = format.pval(
      P_Value, digits = 3, eps = 0.001
    )),
  digits = 3,
  caption = "Cluster-robust inference for the unadjusted model."
)
```

| Term        | Estimate | Robust_SE | CI_Lower | CI_Upper | P_Value |
|:------------|---------:|----------:|---------:|---------:|:--------|
| (Intercept) |  112.047 |     1.359 |  109.382 |  114.711 | \<0.001 |
| BMI         |    0.307 |     0.045 |    0.219 |    0.395 | \<0.001 |

Cluster-robust inference for the unadjusted model. {.table .caption-top}

Code

``` r

adjusted_inference <- cluster_inference(
  model_adjusted,
  nhanes_analysis$ID
)

knitr::kable(row.names = FALSE,
  adjusted_inference |>
    mutate(P_Value = format.pval(
      P_Value, digits = 3, eps = 0.001
    )),
  digits = 3,
  caption = "Cluster-robust inference for the adjusted model."
)
```

| Term          | Estimate | Robust_SE | CI_Lower | CI_Upper | P_Value |
|:--------------|---------:|----------:|---------:|---------:|:--------|
| (Intercept)   |   94.388 |     1.462 |   91.521 |   97.255 | \<0.001 |
| BMI           |    0.226 |     0.043 |    0.142 |    0.310 | \<0.001 |
| Age           |    0.426 |     0.017 |    0.392 |    0.460 | \<0.001 |
| Gendermale    |    4.570 |     0.542 |    3.507 |    5.634 | \<0.001 |
| Race1Black    |    2.719 |     0.757 |    1.235 |    4.204 | \<0.001 |
| Race1Hispanic |    0.142 |     1.009 |   -1.837 |    2.120 | 0.888   |
| Race1Mexican  |   -0.600 |     0.845 |   -2.257 |    1.057 | 0.478   |
| Race1Other    |   -1.479 |     0.932 |   -3.306 |    0.347 | 0.112   |
| Poverty       |   -0.835 |     0.176 |   -1.181 |   -0.489 | \<0.001 |

Cluster-robust inference for the adjusted model. {.table .caption-top}

Using participant-level cluster-robust standard errors, the association
between BMI and systolic blood pressure is statistically significant in
both the unadjusted and adjusted models ($`p < 0.001`$).

In the adjusted model, a one-unit increase in BMI is associated with an
estimated increase of $`0.226`$ mmHg in systolic blood pressure, with a
$`95\%`$ confidence interval of $`(0.142, 0.310)`$ mmHg, holding the
remaining explanatory variables constant.

Age is also positively associated with systolic blood pressure. Each
additional year of age corresponds to an estimated increase of $`0.426`$
mmHg, after adjustment for the other explanatory variables.

Although the adjusted association between BMI and systolic blood
pressure is statistically significant, its estimated magnitude is
relatively modest. This distinction highlights the importance of
considering both statistical significance and practical significance
when interpreting regression results.

### 4.5 Multicollinearity Diagnostics

Code

``` r

vif_results <- car::vif(model_adjusted)

knitr::kable(
  as.data.frame(vif_results),
  digits = 3,
  caption = "Generalized variance inflation factors for the adjusted model."
)
```

|         |  GVIF |  Df | GVIF^(1/(2\*Df)) |
|:--------|------:|----:|-----------------:|
| BMI     | 1.031 |   1 |            1.015 |
| Age     | 1.051 |   1 |            1.025 |
| Gender  | 1.006 |   1 |            1.003 |
| Race1   | 1.160 |   4 |            1.019 |
| Poverty | 1.116 |   1 |            1.056 |

Generalized variance inflation factors for the adjusted model. {.table
.caption-top}

The adjusted generalized variance inflation factors range from $`1.003`$
to $`1.056`$. All values are close to $`1`$, indicating that
multicollinearity is unlikely to be a substantial concern in the
adjusted regression model.

This finding is consistent with the earlier correlation analysis.
Therefore, all explanatory variables specified in the original project
proposal are retained in the model.

## 5. Model Diagnostics

### 5.1 Residual and Influence Diagnostics

Code

``` r

old_par <- par(no.readonly = TRUE)

par(mfrow = c(2, 2))

plot(model_adjusted, which = c(1, 2, 3, 4))
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-37-1.png)

Code

``` r

par(old_par)
```

Code

``` r

cooks_d <- cooks.distance(model_adjusted)

n <- nobs(model_adjusted)
cook_threshold <- 4 / n

influence_summary <- data.frame(
  Observations = n,
  Threshold = cook_threshold,
  Maximum_Cooks_Distance = max(cooks_d),
  Observations_Above_Threshold = sum(
    cooks_d > cook_threshold
  ),
  Unique_IDs_Above_Threshold = n_distinct(
    nhanes_analysis$ID[cooks_d > cook_threshold]
  )
)

knitr::kable(
  influence_summary,
  digits = 5,
  caption = "Summary of potentially influential observations."
)
```

| Observations | Threshold | Maximum_Cooks_Distance | Observations_Above_Threshold | Unique_IDs_Above_Threshold |
|---:|---:|---:|---:|---:|
| 6420 | 0.00062 | 0.01615 | 336 | 259 |

Summary of potentially influential observations. {.table .caption-top}

Code

``` r

top_influence <- nhanes_analysis |>
  mutate(
    Standardized_Residual = rstandard(model_adjusted),
    Leverage = hatvalues(model_adjusted),
    Cooks_Distance = cooks_d
  ) |>
  arrange(desc(Cooks_Distance)) |>
  select(
    ID, BMI, Age, BPSysAve,
    Standardized_Residual,
    Leverage, Cooks_Distance
  ) |>
  slice_head(n = 5)

knitr::kable(
  top_influence,
  digits = 4,
  caption = "Five observations with the largest Cook's distances."
)
```

|    ID |   BMI | Age | BPSysAve | Standardized_Residual | Leverage | Cooks_Distance |
|------:|------:|----:|---------:|----------------------:|---------:|---------------:|
| 55311 | 31.98 |  55 |      226 |                6.7713 |   0.0032 |         0.0162 |
| 65475 | 47.00 |  44 |      209 |                5.7820 |   0.0030 |         0.0113 |
| 71140 | 44.90 |  26 |      179 |                4.2423 |   0.0038 |         0.0077 |
| 59032 | 23.52 |  67 |      196 |                4.2556 |   0.0036 |         0.0073 |
| 53444 | 21.07 |  75 |      185 |                3.6929 |   0.0033 |         0.0050 |

Five observations with the largest Cook’s distances. {.table
.caption-top}

The residual diagnostic plots reveal several departures from the
assumptions of the classical linear regression model. The
residuals-versus-fitted plot suggests a mild systematic pattern, while
the scale-location plot indicates increasing residual variability at
higher fitted values. The normal Q-Q plot also exhibits noticeable
deviations in the upper tail, suggesting that the residual distribution
is not perfectly normal.

Using the screening threshold of $`4/n`$, a total of $`336`$
observations representing $`259`$ unique participants are identified as
potentially influential. The maximum Cook’s distance is approximately
$`0.0162`$.

Several of the most influential observations have substantially higher
observed systolic blood pressure than predicted by the model. However,
these observations are not necessarily data errors and should not be
automatically removed.

These diagnostic findings motivate further investigation of model
specification and sensitivity to influential observations.

### 5.2 Sensitivity to Influential Observations

Code

``` r

flagged_ids <- unique(
  nhanes_analysis$ID[cooks_d > cook_threshold]
)

nhanes_sensitivity <- nhanes_analysis |>
  filter(!ID %in% flagged_ids)

model_sensitivity <- lm(
  BPSysAve ~ BMI + Age + Gender + Race1 + Poverty,
  data = nhanes_sensitivity
)

sensitivity_inference <- cluster_inference(
  model_sensitivity,
  nhanes_sensitivity$ID
)
```

Code

``` r

sensitivity_comparison <- bind_rows(
  adjusted_inference |>
    filter(Term == "BMI") |>
    mutate(
      Model = "Full Analytical Sample",
      N = nobs(model_adjusted)
    ),
  sensitivity_inference |>
    filter(Term == "BMI") |>
    mutate(
      Model = "Excluding Flagged Participants",
      N = nobs(model_sensitivity)
    )
) |>
  select(Model, N, Estimate, CI_Lower, CI_Upper)

knitr::kable(
  sensitivity_comparison,
  row.names = FALSE,
  digits = 3,
  caption = "Sensitivity of the estimated BMI association to potentially influential observations."
)
```

| Model                          |    N | Estimate | CI_Lower | CI_Upper |
|:-------------------------------|-----:|---------:|---------:|---------:|
| Full Analytical Sample         | 6420 |    0.226 |    0.142 |    0.310 |
| Excluding Flagged Participants | 6084 |    0.279 |    0.209 |    0.349 |

Sensitivity of the estimated BMI association to potentially influential
observations. {.table .caption-top}

After excluding participants associated with potentially influential
observations, the sensitivity analysis retains $`6,084`$ observations.
The estimated BMI coefficient increases from $`0.226`$ to $`0.279`$
mmHg, with the corresponding $`95\%`$ confidence interval remaining
entirely above zero.

Although the magnitude of the estimated association changes, its
direction and statistical significance remain consistent. This suggests
that the positive association between BMI and systolic blood pressure is
relatively robust in direction, but its estimated magnitude is sensitive
to influential observations.

Since influential observations may represent genuine variation in the
study population, the full analytical sample is retained for the primary
analysis.

## 6. Extended Regression Models

### 6.1 Exploring Nonlinearity

Code

``` r

model_nonlinear <- lm(
  BPSysAve ~ splines::ns(BMI, df = 3) +
    Age + Gender + Race1 + Poverty,
  data = nhanes_analysis
)
```

### 6.2 Interaction Between BMI and Age

Code

``` r

nhanes_analysis <- nhanes_analysis |>
  mutate(
    BMI_centered = BMI - 30,
    Age_centered = Age - 50
  )
```

Code

``` r

model_interaction <- lm(
  BPSysAve ~ BMI_centered * Age_centered +
    Gender + Race1 + Poverty,
  data = nhanes_analysis
)

interaction_inference <- cluster_inference(
  model_interaction,
  nhanes_analysis$ID
)

knitr::kable(
  interaction_inference |>
    mutate(P_Value = format.pval(
      P_Value, digits = 3, eps = 0.001
    )),
  row.names = FALSE,
  digits = 4,
  caption = "Cluster-robust inference for the BMI-age interaction model."
)
```

| Term                      | Estimate | Robust_SE | CI_Lower | CI_Upper | P_Value |
|:--------------------------|---------:|----------:|---------:|---------:|:--------|
| (Intercept)               | 122.4200 |    0.6949 | 121.0577 | 123.7823 | \<0.001 |
| BMI_centered              |   0.1644 |    0.0479 |   0.0704 |   0.2583 | \<0.001 |
| Age_centered              |   0.4028 |    0.0174 |   0.3687 |   0.4370 | \<0.001 |
| Gendermale                |   4.5935 |    0.5399 |   3.5351 |   5.6520 | \<0.001 |
| Race1Black                |   2.5706 |    0.7546 |   1.0912 |   4.0500 | \<0.001 |
| Race1Hispanic             |   0.1827 |    1.0031 |  -1.7839 |   2.1493 | 0.855   |
| Race1Mexican              |  -0.6940 |    0.8408 |  -2.3424 |   0.9544 | 0.409   |
| Race1Other                |  -1.4800 |    0.9280 |  -3.2994 |   0.3393 | 0.111   |
| Poverty                   |  -0.8281 |    0.1761 |  -1.1733 |  -0.4830 | \<0.001 |
| BMI_centered:Age_centered |  -0.0129 |    0.0026 |  -0.0180 |  -0.0078 | \<0.001 |

Cluster-robust inference for the BMI-age interaction model. {.table
.caption-top style="width:100%;"}

The BMI-age interaction coefficient is negative and statistically
significant ($`\hat{\beta} = -0.0129`$, $`95\%`$ CI: $`-0.0180`$ to
$`-0.0078`$, $`p < 0.001`$).

This finding suggests that the association between BMI and systolic
blood pressure becomes weaker with increasing age, after adjusting for
gender, race and ethnicity, and poverty ratio. This result is consistent
with the different association patterns observed in the age-stratified
scatterplots.

The interaction model therefore provides a more informative
representation of the relationship between BMI and systolic blood
pressure than a model assuming a constant BMI coefficient across all
ages.

### 6.3 Combined Nonlinear and Interaction Model

Code

``` r

model_combined <- lm(
  BPSysAve ~ splines::ns(BMI, df = 3) *
    Age_centered + Gender + Race1 + Poverty,
  data = nhanes_analysis
)
```

### 6.4 Extended Model Comparison

Code

``` r

candidate_models <- list(
  "Adjusted Linear" = model_adjusted,
  "Nonlinear BMI" = model_nonlinear,
  "BMI-Age Interaction" = model_interaction,
  "Nonlinear and Interaction" = model_combined
)

extended_comparison <- lapply(
  names(candidate_models),
  function(name) {
    m <- candidate_models[[name]]

    data.frame(
      Model = name,
      R_Squared = summary(m)$r.squared,
      Adjusted_R_Squared = summary(m)$adj.r.squared,
      RMSE = sqrt(mean(residuals(m)^2)),
      MAE = mean(abs(residuals(m)))
    )
  }
) |>
  bind_rows()

knitr::kable(
  extended_comparison,
  digits = 4,
  caption = "In-sample performance comparison of competing regression models."
)
```

| Model                     | R_Squared | Adjusted_R_Squared |    RMSE |     MAE |
|:--------------------------|----------:|-------------------:|--------:|--------:|
| Adjusted Linear           |    0.2088 |             0.2078 | 15.0059 | 11.1477 |
| Nonlinear BMI             |    0.2093 |             0.2081 | 15.0005 | 11.1428 |
| BMI-Age Interaction       |    0.2157 |             0.2146 | 14.9402 | 11.1068 |
| Nonlinear and Interaction |    0.2175 |             0.2159 | 14.9233 | 11.0982 |

In-sample performance comparison of competing regression models. {.table
.caption-top style="width:100%;"}

The inclusion of nonlinear BMI terms alone produces only a modest
improvement in model fit. In contrast, introducing the BMI-age
interaction increases the adjusted R-squared from $`0.2078`$ to
$`0.2146`$.

The combined nonlinear and interaction model achieves the highest
adjusted R-squared ($`0.2159`$) and the lowest in-sample RMSE
($`14.9233`$ mmHg) among the candidate models. Nevertheless, the
improvement is relatively modest, and a more complex model does not
necessarily provide better predictions for unseen observations.

Cross-validation will therefore be used to further evaluate the
predictive performance of the competing models.

### 6.5 Visualization of Adjusted Relationships

Code

``` r

ages <- c(30, 50, 70)

interaction_coef <- coef(model_interaction)

interaction_vcov <- sandwich::vcovCL(
  model_interaction,
  cluster = nhanes_analysis$ID,
  type = "HC1"
)

L <- matrix(
  0,
  nrow = length(ages),
  ncol = length(interaction_coef),
  dimnames = list(NULL, names(interaction_coef))
)

L[, "BMI_centered"] <- 1
L[, "BMI_centered:Age_centered"] <- ages - 50

age_slopes <- as.numeric(L %*% interaction_coef)

age_se <- sqrt(diag(
  L %*% interaction_vcov %*% t(L)
))

critical_value <- qt(
  0.975,
  df = n_distinct(nhanes_analysis$ID) - 1
)

age_specific_results <- data.frame(
  Age = ages,
  BMI_Slope = age_slopes,
  CI_Lower = age_slopes - critical_value * age_se,
  CI_Upper = age_slopes + critical_value * age_se
)

knitr::kable(
  age_specific_results,
  digits = 4,
  caption = "Estimated BMI associations at selected ages."
)
```

| Age | BMI_Slope | CI_Lower | CI_Upper |
|----:|----------:|---------:|---------:|
|  30 |    0.4220 |   0.3282 |   0.5158 |
|  50 |    0.1644 |   0.0704 |   0.2583 |
|  70 |   -0.0933 |  -0.2649 |   0.0784 |

Estimated BMI associations at selected ages. {.table .caption-top}

Code

``` r

ggplot(age_specific_results,
       aes(x = Age, y = BMI_Slope)) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_errorbar(
    aes(ymin = CI_Lower, ymax = CI_Upper),
    width = 2,
    color = "#1D4ED8"
  ) +
  geom_point(
    size = 4,
    color = "#1D4ED8"
  ) +
  scale_x_continuous(breaks = ages) +
  labs(
    title = "Estimated BMI Association at Different Ages",
    subtitle = "Participant-level cluster-robust 95% confidence intervals",
    x = "Age (Years)",
    y = "Estimated SBP Difference per Unit of BMI (mmHg)"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-48-1.png)

Code

``` r

bmi_grid <- seq(
  quantile(nhanes_analysis$BMI, 0.01),
  quantile(nhanes_analysis$BMI, 0.99),
  length.out = 100
)

prediction_grid <- expand.grid(
  BMI = bmi_grid,
  Age = c(30, 50, 70)
) |>
  mutate(
    BMI_centered = BMI - 30,
    Age_centered = Age - 50,
    Gender = factor(
      "female",
      levels = levels(nhanes_analysis$Gender)
    ),
    Race1 = factor(
      "White",
      levels = levels(nhanes_analysis$Race1)
    ),
    Poverty = median(nhanes_analysis$Poverty)
  )

prediction_grid$Predicted_SBP <- predict(
  model_combined,
  newdata = prediction_grid
)

ggplot(prediction_grid,
       aes(x = BMI, y = Predicted_SBP,
           color = factor(Age))) +
  geom_line(linewidth = 1.3) +
  scale_color_manual(
    values = c(
      "30" = "#2563EB",
      "50" = "#0D9488",
      "70" = "#DC2626"
    )
  ) +
  labs(
    title = "Model-Estimated BMI and Blood Pressure Relationships",
    subtitle = "Reference profile: female, White, median poverty ratio",
    x = "BMI (kg/m²)",
    y = "Estimated Mean Systolic Blood Pressure (mmHg)",
    color = "Age (Years)"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-49-1.png)

The estimated association between BMI and systolic blood pressure
becomes substantially weaker with increasing age. At age $`30`$, a
one-unit increase in BMI is associated with an estimated increase of
$`0.4220`$ mmHg in systolic blood pressure. This estimated association
decreases to $`0.1644`$ mmHg at age $`50`$.

At age $`70`$, the estimated coefficient becomes negative ($`-0.0933`$
mmHg). However, its $`95\%`$ confidence interval includes zero,
indicating insufficient evidence of a statistically significant
association at this age.

The prediction curves from the combined model further illustrate how the
estimated relationship varies across ages. These curves represent
conditional mean predictions for a specified demographic and
socioeconomic reference profile rather than average predictions for the
entire study population.

Overall, these findings demonstrate the importance of considering
potential effect modification when studying the association between BMI
and systolic blood pressure.

## 7. Model Evaluation

### 7.1 Grouped 10-Fold Cross-Validation

Code

``` r

set.seed(708)

unique_ids <- unique(nhanes_analysis$ID)

id_folds <- data.frame(
  ID = unique_ids,
  Fold = sample(
    rep(1:10, length.out = length(unique_ids))
  )
)

cv_data <- nhanes_analysis |>
  left_join(id_folds, by = "ID")

cv_data |>
  group_by(Fold) |>
  summarise(
    Observations = n(),
    Unique_Participants = n_distinct(ID),
    .groups = "drop"
  ) |>
  knitr::kable(
    caption = "Participant-level allocation across ten folds."
  )
```

| Fold | Observations | Unique_Participants |
|-----:|-------------:|--------------------:|
|    1 |          655 |                 409 |
|    2 |          652 |                 409 |
|    3 |          627 |                 409 |
|    4 |          649 |                 409 |
|    5 |          649 |                 409 |
|    6 |          681 |                 409 |
|    7 |          657 |                 409 |
|    8 |          603 |                 409 |
|    9 |          628 |                 408 |
|   10 |          619 |                 408 |

Participant-level allocation across ten folds. {.table .caption-top}

Code

``` r

cv_models <- c(
  list("Unadjusted BMI" = model_unadjusted),
  candidate_models
)

cv_predictions <- lapply(1:10, function(k) {

  training_data <- cv_data |>
    filter(Fold != k)

  testing_data <- cv_data |>
    filter(Fold == k)

  stopifnot(
    length(intersect(
      training_data$ID,
      testing_data$ID
    )) == 0
  )

  lapply(names(cv_models), function(name) {

    fitted_model <- lm(
      formula(cv_models[[name]]),
      data = training_data
    )

    predicted_values <- predict(
      fitted_model,
      newdata = testing_data
    )

    data.frame(
      Model = name,
      Fold = k,
      ID = testing_data$ID,
      Observed = testing_data$BPSysAve,
      Predicted = as.numeric(predicted_values)
    )

  }) |>
    bind_rows()

}) |>
  bind_rows()
```

Code

``` r

cv_comparison <- cv_predictions |>
  group_by(Model) |>
  summarise(
    RMSE = sqrt(mean((Observed - Predicted)^2)),
    MAE = mean(abs(Observed - Predicted)),
    CV_R_Squared = 1 -
      sum((Observed - Predicted)^2) /
      sum((Observed - mean(Observed))^2),
    .groups = "drop"
  ) |>
  arrange(RMSE)

knitr::kable(
  cv_comparison,
  digits = 4,
  caption = "Out-of-sample performance using grouped 10-fold cross-validation."
)
```

| Model                     |    RMSE |     MAE | CV_R_Squared |
|:--------------------------|--------:|--------:|-------------:|
| BMI-Age Interaction       | 14.9925 | 11.1401 |       0.2102 |
| Nonlinear and Interaction | 14.9980 | 11.1459 |       0.2096 |
| Adjusted Linear           | 15.0544 | 11.1782 |       0.2036 |
| Nonlinear BMI             | 15.0585 | 11.1784 |       0.2032 |
| Unadjusted BMI            | 16.7516 | 12.6370 |       0.0140 |

Out-of-sample performance using grouped 10-fold cross-validation.
{.table .caption-top}

The participant-level grouped cross-validation procedure allocates
approximately $`408`$–$`409`$ unique participants to each fold, ensuring
that repeated observations from the same participant do not appear in
both the training and testing sets.

Among the candidate models, the BMI-age interaction model achieves the
lowest out-of-sample RMSE ($`14.9925`$ mmHg) and MAE ($`11.1401`$ mmHg),
together with the highest cross-validated R-squared ($`0.2102`$).

Interestingly, although the combined nonlinear and interaction model
achieves the best in-sample performance, it does not outperform the
simpler interaction model during cross-validation. The difference in
predictive performance is very small, suggesting that the additional
model complexity provides limited improvement.

From my perspective, this result illustrates the importance of
evaluating statistical models using unseen data rather than relying
exclusively on in-sample measures of model fit.

### 7.2 Observed vs. Predicted Systolic Blood Pressure

Code

``` r

best_model_name <- cv_comparison$Model[1]

best_cv_predictions <- cv_predictions |>
  filter(Model == best_model_name)

plot_range <- range(
  c(
    best_cv_predictions$Observed,
    best_cv_predictions$Predicted
  )
)

ggplot(best_cv_predictions,
       aes(x = Predicted, y = Observed)) +
  geom_point(
    alpha = 0.2,
    size = 1,
    color = "#0D9488"
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "#DC2626",
    linewidth = 1
  ) +
  coord_equal(
    xlim = plot_range,
    ylim = plot_range
  ) +
  labs(
    title = "Observed vs. Predicted Systolic Blood Pressure",
    subtitle = paste(
      best_model_name,
      "- Grouped 10-Fold Cross-Validation"
    ),
    x = "Predicted Systolic Blood Pressure (mmHg)",
    y = "Observed Systolic Blood Pressure (mmHg)"
  ) +
  theme_nhanes
```

![](nhanes-analysis_files/figure-html/unnamed-chunk-53-1.png)

The observed-versus-predicted plot shows that predicted systolic blood
pressure values are concentrated within a narrower range than the
observed measurements. The model tends to underestimate some of the
highest observed blood pressure values and overestimate some of the
lowest values.

Although the BMI-age interaction model captures meaningful associations
in the data, substantial individual-level variability remains
unexplained. Therefore, the model is more useful for investigating
average statistical associations than for making precise
individual-level blood pressure predictions.

## 8. Survey-Weighted Sensitivity Analysis

### 8.1 Examination of the Original Survey Data

Code

``` r

data("NHANESraw", package = "NHANES")

dim(NHANESraw)
```

    [1] 20293    79

Code

``` r

grep(
  "weight|wtmec|wtint|sdmv|strat|psu",
  names(NHANESraw),
  value = TRUE,
  ignore.case = TRUE
)
```

    [1] "Weight"   "WTINT2YR" "WTMEC2YR" "SDMVPSU"  "SDMVSTRA"

### 8.2 Constructing the Survey Design

To examine the sensitivity of the primary findings to the original
complex sampling design, an additional survey-weighted analysis is
conducted using `NHANESraw`.

Because the primary exposure and outcome are based on physical
examination measurements, Mobile Examination Center (MEC) examination
weights are used. Following the CDC guidance for combining the
$`2009`$–$`2010`$ and $`2011`$–$`2012`$ survey cycles, the two-year
examination weights are divided by $`2`$ to construct four-year weights.

The survey design incorporates sampling weights, strata, and primary
sampling units. I first construct the survey design using eligible
examination records and then restrict the design to the adult
complete-case domain.

Reference: <https://wwwn.cdc.gov/nchs/nhanes/tutorials/Weighting.aspx>

Code

``` r

library(survey)

raw_design_data <- NHANESraw |>
  filter(
    is.finite(WTMEC2YR),
    WTMEC2YR > 0,
    !is.na(SDMVPSU),
    !is.na(SDMVSTRA)
  ) |>
  mutate(
    MEC_Weight_4yr = WTMEC2YR / 2,
    Gender = relevel(factor(Gender), ref = "female"),
    Race1 = relevel(factor(Race1), ref = "White"),
    BMI_centered = BMI - 30,
    Age_centered = Age - 50,
    CompleteCase = if_all(
      all_of(analysis_vars), 
      ~ !is.na(.x)
    )
  )
```

Code

``` r

full_survey_design <- svydesign(
  ids = ~SDMVPSU,
  strata = ~SDMVSTRA,
  weights = ~MEC_Weight_4yr,
  nest = TRUE,
  data = raw_design_data
)

adult_survey_design <- subset(
  full_survey_design,
  Age >= 20 & CompleteCase
)

nrow(adult_survey_design$variables)
```

    [1] 9799

### 8.3 Survey-Weighted Regression

Code

``` r

model_weighted <- svyglm(
  BPSysAve ~ BMI + Age + Gender + Race1 + Poverty,
  design = adult_survey_design
)

weighted_ci <- confint(model_weighted, parm = "BMI")

weighted_comparison <- bind_rows(
  adjusted_inference |>
    filter(Term == "BMI") |>
    mutate(Model = "Primary Exploratory Model") |>
    select(Model, Estimate, CI_Lower, CI_Upper),

  data.frame(
    Model = "Survey-Weighted Model",
    Estimate = as.numeric(coef(model_weighted)["BMI"]),
    CI_Lower = as.numeric(weighted_ci[1, 1]),
    CI_Upper = as.numeric(weighted_ci[1, 2])
  )
)

knitr::kable(
  weighted_comparison,
  row.names = FALSE,
  digits = 4,
  caption = "Comparison of exploratory and survey-weighted regression estimates."
)
```

| Model                     | Estimate | CI_Lower | CI_Upper |
|:--------------------------|---------:|---------:|---------:|
| Primary Exploratory Model |   0.2263 |   0.1423 |   0.3103 |
| Survey-Weighted Model     |   0.2513 |   0.1927 |   0.3099 |

Comparison of exploratory and survey-weighted regression estimates.
{.table .caption-top}

Code

``` r

model_weighted_interaction <- svyglm(
  BPSysAve ~ BMI_centered * Age_centered +
    Gender + Race1 + Poverty,
  design = adult_survey_design
)

weighted_interaction_ci <- confint(
  model_weighted_interaction,
  parm = "BMI_centered:Age_centered"
)

weighted_interaction_comparison <- data.frame(
  Model = c(
    "Primary Interaction Model",
    "Survey-Weighted Interaction Model"
  ),
  Estimate = c(
    coef(model_interaction)[["BMI_centered:Age_centered"]],
    coef(model_weighted_interaction)[["BMI_centered:Age_centered"]]
  ),
  CI_Lower = c(
    interaction_inference$CI_Lower[
      interaction_inference$Term == "BMI_centered:Age_centered"
    ],
    weighted_interaction_ci[1, 1]
  ),
  CI_Upper = c(
    interaction_inference$CI_Upper[
      interaction_inference$Term == "BMI_centered:Age_centered"
    ],
    weighted_interaction_ci[1, 2]
  )
)

knitr::kable(
  weighted_interaction_comparison,
  digits = 4,
  caption = "Sensitivity of the BMI-age interaction to survey weighting."
)
```

| Model                             | Estimate | CI_Lower | CI_Upper |
|:----------------------------------|---------:|---------:|---------:|
| Primary Interaction Model         |  -0.0129 |   -0.018 |  -0.0078 |
| Survey-Weighted Interaction Model |  -0.0115 |   -0.015 |  -0.0080 |

Sensitivity of the BMI-age interaction to survey weighting. {.table
.caption-top}

The survey-weighted adult complete-case sample contains 9,799 survey
records. After accounting for the complex survey design, the estimated
BMI coefficient is $`0.2513`$ mmHg, with a $`95\%`$ confidence interval
of $`(0.1927, 0.3099)`$. This estimate is reasonably consistent with the
primary exploratory estimate of $`0.2263`$ mmHg.

The BMI-age interaction also remains negative under the survey-weighted
model, with an estimated coefficient of $`-0.0115`$ and a $`95\%`$
confidence interval of $`(-0.0150, -0.0080)`$.

These findings provide additional evidence that both the positive
adjusted association between BMI and systolic blood pressure and the
weakening association with increasing age are relatively robust to the
incorporation of the complex survey design. Nevertheless, the
survey-weighted analysis remains subject to the limitations of the
educational dataset and complete-case analysis.

## 9. Discussion

### 9.1 Main Findings

The primary objective of this study was to investigate the association
between BMI and systolic blood pressure among U.S. adults after
adjusting for demographic and socioeconomic characteristics.

The results reveal a statistically significant positive association
between BMI and systolic blood pressure in both unadjusted and adjusted
regression models. Although the magnitude of this association decreases
after adjustment, it remains statistically significant. These findings
are broadly consistent with previous research examining the relationship
between BMI and blood pressure ([Wu et al. 2017](#ref-Wu2017)).

What I found particularly interesting is that the relationship between
BMI and systolic blood pressure is not constant across different ages.
Both the exploratory visualizations and the interaction model suggest
that this association becomes weaker with increasing age. This finding
is broadly consistent with previous research examining demographic
differences in the relationship between BMI and hypertension ([Zhang et
al. 2021](#ref-Zhang2021)), although the outcome in this analysis is
continuous systolic blood pressure rather than hypertension status.

The sensitivity analyses provide additional context for these
conclusions. After excluding participants associated with potentially
influential observations, the estimated adjusted BMI coefficient
increases from $`0.226`$ to $`0.279`$ mmHg, while the direction of the
association remains positive. The survey-weighted analysis also supports
the positive adjusted BMI association and the negative BMI-age
interaction. Together, these analyses suggest that the direction of the
main findings is relatively robust, although the estimated magnitude
depends to some extent on analytical choices.

### 9.2 Explanatory Analysis versus Predictive Modeling

Another important observation is the distinction between explaining
statistical associations and making accurate individual-level
predictions.

Although the BMI-age interaction model achieves the best out-of-sample
performance among the candidate models, its cross-validated R-squared is
approximately $`0.2102`$, with an RMSE of approximately $`14.99`$ mmHg.
Therefore, substantial variation in systolic blood pressure remains
unexplained. Moreover, the difference in RMSE between the interaction
model and the combined nonlinear and interaction model is very small.

From my perspective, this result illustrates why introducing additional
explanatory variables or more complex model structures does not
necessarily lead to meaningfully better predictions. In this study, the
models are more useful for investigating statistical associations than
for predicting an individual’s blood pressure with high precision.

### 9.3 Limitations and Future Research

Several limitations should be considered when interpreting these
results.

First, the cross-sectional study design limits the ability to establish
temporal relationships between BMI and systolic blood pressure. The
estimated associations should not be interpreted as causal effects.
Several potentially important characteristics, including
antihypertensive medication use, physical activity, dietary habits, and
underlying medical conditions, are not incorporated into the primary
models. BMI also does not distinguish among different components of body
composition.

Second, the primary analysis uses an educational resampled version of
the NHANES dataset. Although participant-level cluster-robust standard
errors and grouped cross-validation address some concerns regarding
repeated participant identifiers, they do not reproduce all aspects of
the original complex survey design. The survey-weighted sensitivity
analysis provides a useful additional comparison but remains based on
data adapted for educational purposes.

Third, the complete-case approach excludes $`815`$ adult observations
with missing information. If the missing data mechanism is related to
the selected variables or other relevant characteristics, the results
may be affected by selection bias. The weighted analysis is also subject
to this limitation.

Fourth, the residual diagnostics indicate heteroscedasticity and
departures from normality, and the estimated BMI coefficient changes
after excluding potentially influential participants. Cluster-robust
inference addresses certain concerns about variance estimation but does
not eliminate potential model misspecification. The age interaction and
nonlinear terms were explored using patterns observed in the data, so
these findings should be examined further in independent datasets.

Finally, the cross-validated performance is evaluated within the
educational dataset rather than through validation in an external
population. The selected survey cycles are from $`2009`$–$`2012`$ and
may not reflect more recent population health patterns.

Future research could incorporate additional health-related variables,
investigate missing data mechanisms, consider alternative specifications
for age, and evaluate whether the observed associations persist in more
recent NHANES data.

## 10. Conclusion

This study examined the association between BMI and systolic blood
pressure among U.S. adults using the NHANES dataset. The findings
suggest that higher BMI is positively associated with systolic blood
pressure after adjusting for demographic and socioeconomic
characteristics. However, the relationship becomes weaker with
increasing age, highlighting the importance of considering potential
effect modification rather than assuming a uniform association across
all individuals.

Although the regression models capture meaningful statistical
relationships, their predictive performance remains relatively limited.
The findings are therefore most appropriately interpreted as exploratory
evidence of statistical associations rather than causal conclusions or
precise individual-level predictions.

Through this analysis, I was able to build upon my previous experience
in applied regression analysis while incorporating the reproducible data
science workflows, model evaluation techniques, and visualization
methods learned throughout BST 260.

## References

Wu, Xiaoyan, Xue Yang, Ruiqi Shan, et al. 2017. “Potential Mediating
Biomarkers Underlying the Association of Body Mass Index or Waist
Circumference with Blood Pressure: Results from Three Population-Based
Studies.” *Scientific Reports* 7: 5364.
<https://doi.org/10.1038/s41598-017-05677-3>.

Zhang, Zhenhong, Tao Zhang, Enhui Zhao, et al. 2021. “Interaction of
Sex, Age, Body Mass Index and Race on Hypertension Risk in the American
Population: A Cross-Sectional Study.” *European Journal of Public
Health* 31 (5): 1042–47. <https://doi.org/10.1093/eurpub/ckab107>.

## AI Assistance

**Model used:** ChatGPT (GPT-6.2)

**Prompts used:**

I used ChatGPT as a complementary tool to assist with R programming,
understanding statistical concepts, interpreting results, and refining
my writing. I developed the research questions and analytical framework
based on my previous research experience and original project proposal.
I conducted the analyses step by step in RStudio and reviewed the
resulting tables, figures, and statistical findings.

Representative prompts and requests included the following
(paraphrased):

- How should I organize my analysis according to my original research
  proposal?
- Explain the reasoning behind selecting and excluding particular
  explanatory variables.
- Help me develop and understand the R code for different stages of the
  analysis.
- Help me interpret my regression results and explain their statistical
  implications.
- Check whether my written interpretations are consistent with the
  actual statistical outputs.

Throughout this project, I used ChatGPT as a learning and programming
aid while remaining actively involved in the research process,
statistical analysis, and interpretation of the findings.
