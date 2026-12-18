# Foodborne and Waterborne Disease Outbreaks in the United States

## Abstract

Foodborne and waterborne disease outbreaks remain important public
health concerns in the United States. This study examines the
association between primary transmission mode and the number of reported
illnesses per outbreak using data from the CDC’s National Outbreak
Reporting System and its historical surveillance records.

The primary analytical sample included $`12,066`$ foodborne and
waterborne outbreaks reported during $`2009`$–$`2023`$. Poisson and
negative binomial regression models were fitted to estimate the
association while accounting for calendar year and geographic region.
State-level cluster-robust standard errors were used for statistical
inference.

The adjusted negative binomial model produced an expected illness count
ratio of $`0.9725`$ for waterborne relative to foodborne outbreaks
($`95\%`$ CI: $`0.7580`$–$`1.2478`$, p-value: $`0.823`$). Although no
statistically significant association was identified in the primary
analysis, the results were sensitive to the exclusion of exceptionally
large outbreaks and the inclusion of earlier reporting years.

These findings highlight the importance of considering outbreak size
distributions, model assumptions, and historical surveillance practices
when interpreting associations in disease outbreak data.

## 1. Introduction

### 1.1 Background and Motivation

Outbreak surveillance provides an opportunity to examine how the size
and characteristics of reported disease outbreaks vary across
transmission modes, calendar years, and geographic regions. Previous
research using the National Outbreak Reporting System has examined the
characteristics of reported disease outbreaks across different modes of
transmission ([Wikswo et al. 2022](#ref-Wikswo2022)).

From my perspective, it is particularly interesting to investigate not
only how frequently outbreaks are reported, but also how many
individuals are reported ill in each outbreak. Comparing foodborne and
waterborne outbreaks may therefore provide additional insights into the
differences in reported outbreak size.

### 1.2 Research Question

**How is the primary mode of disease transmission associated with the
number of reported illnesses per outbreak in the United States, after
accounting for calendar year and geographic region?**

The primary objective is to compare reported illness counts between
foodborne and waterborne outbreaks using exploratory data analysis and
count regression models.

## 2. Data Description and Preparation

### 2.1 Data Source

The data used in this analysis were obtained from the `waterborne`
dataset provided in the BST 260 final project package. The original data
source is the CDC National Outbreak Reporting System (NORS) and its
historical outbreak surveillance records ([Centers for Disease Control
and Prevention 2024b](#ref-CDCNORSData)).

Each observation represents a reported disease outbreak and contains
information about its timing, geographic location, primary mode of
transmission, and reported illness count.

The original dataset is stored as a list of outbreak records, requiring
data transformation and cleaning before statistical analysis.

Code

``` r

library(dplyr)
library(ggplot2)

data("waterborne", package = "finalproject")

class(waterborne)
```

    [1] "list"

Code

``` r

length(waterborne)
```

    [1] 66713

Code

``` r

waterborne[[1]]
```

    $`:id`
    [1] "row-hyg9-jcdi~yik4"

    $`:version`
    [1] "rv-vb33.4br8-pajm"

    $`:created_at`
    [1] "2024-12-20T19:57:31.962Z"

    $`:updated_at`
    [1] "2024-12-20T19:57:31.962Z"

    $year
    [1] "1971"

    $month
    [1] "2"

    $state
    [1] "California"

    $primary_mode
    [1] "Water"

    $etiology
    [1] "Copper"

    $etiology_status
    [1] "Confirmed"

    $setting
    [1] "Restaurant"

    $illnesses
    [1] "2"

    $deaths
    [1] "0"

    $water_exposure
    [1] "Drinking water"

    $water_type
    [1] "Community"

Code

``` r

unique(unlist(
  lapply(waterborne, names)
))
```

     [1] ":id"                          ":version"
     [3] ":created_at"                  ":updated_at"
     [5] "year"                         "month"
     [7] "state"                        "primary_mode"
     [9] "etiology"                     "etiology_status"
    [11] "setting"                      "illnesses"
    [13] "deaths"                       "water_exposure"
    [15] "water_type"                   "serotype_or_genotype"
    [17] "hospitalizations"             "info_on_hospitalizations"
    [19] "info_on_deaths"               "food_vehicle"
    [21] "ifsac_category"               "food_contaminated_ingredient"
    [23] "animal_type"                 

Code

``` r

field_counts <- sort(
  table(unlist(lapply(waterborne, names))),
  decreasing = TRUE
)

field_counts
```


                     :created_at                          :id
                           66713                        66713
                     :updated_at                     :version
                           66713                        66713
                       illnesses                        month
                           66713                        66713
                    primary_mode                        state
                           66713                        66713
                            year                      setting
                           66713                        60804
                          deaths     info_on_hospitalizations
                           58785                        58480
                  info_on_deaths             hospitalizations
                           58463                        58155
                        etiology              etiology_status
                           50375                        50375
            serotype_or_genotype                 food_vehicle
                           16470                        12446
                  ifsac_category               water_exposure
                           12005                         3106
    food_contaminated_ingredient                   water_type
                            2750                         2730
                     animal_type
                             587 

The original dataset contains $`66,713`$ reported outbreak records with
$`23`$ distinct fields, including administrative metadata. Although the
core variables are present in all records, additional information, such
as disease etiology, hospitalization, and exposure characteristics, is
available for only a subset of outbreaks.

Therefore, the relevant fields are extracted into a structured data
frame before further data cleaning and statistical analysis.

### 2.2 Data Transformation and Variable Selection

Code

``` r

extract_field <- function(record, field) {
  value <- record[[field]]

  if (is.null(value) || length(value) == 0) {
    return(NA_character_)
  }

  stopifnot(length(value) == 1)

  as.character(value)
}

selected_fields <- c(
  ":id", "year", "month",
  "state", "primary_mode", "illnesses"
)

outbreaks_raw <- as.data.frame(
  lapply(selected_fields, function(field) {
    vapply(
      waterborne,
      extract_field,
      character(1),
      field = field
    )
  }),
  stringsAsFactors = FALSE
)

names(outbreaks_raw) <- c(
  "Record_ID", "Year", "Month",
  "State", "Transmission", "Illnesses"
)

dim(outbreaks_raw)
```

    [1] 66713     6

Code

``` r

head(outbreaks_raw)
```

               Record_ID Year Month      State Transmission Illnesses
    1 row-hyg9-jcdi~yik4 1971     2 California        Water         2
    2 row-fpay-ixyk~rxc9 1971     6    Alabama        Water         3
    3 row-nujn.f7jr~xx8b 1971     6   Arkansas        Water        98
    4 row-vd6g_xag7-e4sg 1971     6   Missouri        Water         2
    5 row-g66x~6mng.bsbt 1971     6     Oregon        Water       200
    6 row-6gad~jc69_q24a 1971     6    Vermont        Water         3

Code

``` r

outbreaks <- outbreaks_raw |>
  mutate(
    across(
      c(Year, Month, Illnesses),
      ~ suppressWarnings(as.numeric(.x))
    ),
    across(
      c(Record_ID, State, Transmission),
      ~ na_if(trimws(.x), "")
    )
  )

str(outbreaks)
```

    'data.frame':   66713 obs. of  6 variables:
     $ Record_ID   : chr  "row-hyg9-jcdi~yik4" "row-fpay-ixyk~rxc9" "row-nujn.f7jr~xx8b" "row-vd6g_xag7-e4sg" ...
     $ Year        : num  1971 1971 1971 1971 1971 ...
     $ Month       : num  2 6 6 6 6 6 7 7 7 7 ...
     $ State       : chr  "California" "Alabama" "Arkansas" "Missouri" ...
     $ Transmission: chr  "Water" "Water" "Water" "Water" ...
     $ Illnesses   : num  2 3 98 2 200 3 3500 68 187 22 ...

Code

``` r

summary(outbreaks)
```

         Record_ID          Year          Month              State
     Length   :66713   Min.   :1971   Min.   : 1.000   Length   :66713
     N.unique :66713   1st Qu.:2009   1st Qu.: 2.000   N.unique :   58
     N.blank  :    0   Median :2014   Median : 5.000   N.blank  :    0
     Min.nchar:   18   Mean   :2013   Mean   : 5.692   Min.nchar:    4
     Max.nchar:   18   3rd Qu.:2018   3rd Qu.: 9.000   Max.nchar:   32
                       Max.   :2023   Max.   :12.000
        Transmission     Illnesses
     Length   :66713   Min.   :     2.00
     N.unique :    6   1st Qu.:     5.00
     N.blank  :    0   Median :    14.00
     Min.nchar:    4   Mean   :    33.25
     Max.nchar:   49   3rd Qu.:    30.00
                       Max.   :403000.00  

The original dataset was stored as a list of outbreak records rather
than a conventional data frame. I extracted six variables relevant to
the research question and converted the original records into a
structured data frame for subsequent analysis.

The number of reported illnesses was selected as the outcome variable,
while the primary mode of transmission was selected as the main
explanatory variable. Calendar year and state were retained to account
for temporal and geographic differences. I also retained month and the
unique record identifier to support date construction and data quality
assessment.

Other variables, including hospitalizations, deaths, etiology, and
transmission-specific exposure characteristics, were not included in the
primary analysis. From my perspective, including additional variables
without a clear connection to the original research question would
introduce unnecessary complexity and potentially reduce the
comparability between foodborne and waterborne outbreaks.

### 2.3 Initial Data Quality Assessment

Code

``` r

data.frame(
  Variable = names(outbreaks),
  Missing_Count = colSums(is.na(outbreaks)),
  Missing_Percent = round(
    colMeans(is.na(outbreaks)) * 100, 2
  )
)
```

                     Variable Missing_Count Missing_Percent
    Record_ID       Record_ID             0               0
    Year                 Year             0               0
    Month               Month             0               0
    State               State             0               0
    Transmission Transmission             0               0
    Illnesses       Illnesses             0               0

Code

``` r

sum(duplicated(outbreaks$Record_ID))
```

    [1] 0

Code

``` r

data.frame(
  Missing_Illnesses = sum(is.na(outbreaks$Illnesses)),
  Negative_Illnesses = sum(
    outbreaks$Illnesses < 0, na.rm = TRUE
  ),
  Zero_Illnesses = sum(
    outbreaks$Illnesses == 0, na.rm = TRUE
  ),
  Noninteger_Illnesses = sum(
    outbreaks$Illnesses != floor(outbreaks$Illnesses),
    na.rm = TRUE
  )
)
```

      Missing_Illnesses Negative_Illnesses Zero_Illnesses Noninteger_Illnesses
    1                 0                  0              0                    0

Code

``` r

outbreaks |>
  group_by(Transmission) |>
  summarise(
    Outbreaks = n(),
    First_Year = min(Year, na.rm = TRUE),
    Last_Year = max(Year, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(Outbreaks)) |>
  knitr::kable(
    caption = "Reported outbreaks and temporal coverage by transmission mode."
  )
```

| Transmission | Outbreaks | First_Year | Last_Year |
|:---|---:|---:|---:|
| Person-to-person | 32414 | 2009 | 2023 |
| Food | 24729 | 1998 | 2023 |
| Indeterminate/unknown | 5677 | 2009 | 2023 |
| Water | 3106 | 1971 | 2023 |
| Animal contact | 655 | 2009 | 2023 |
| Environmental contamination other than food/water | 132 | 2009 | 2023 |

Reported outbreaks and temporal coverage by transmission mode. {.table
.caption-top style="width:100%;"}

Code

``` r

food_water <- outbreaks |>
  filter(Transmission %in% c("Food", "Water"))

table(food_water$Year, food_water$Transmission)
```


           Food Water
      1971    0    20
      1972    0    30
      1973    0    27
      1974    0    24
      1975    0    26
      1976    0    36
      1977    0    37
      1978    0    41
      1979    0    55
      1980    0    68
      1981    0    43
      1982    0    73
      1983    0    69
      1984    0    41
      1985    0    29
      1986    0    30
      1987    0    32
      1988    0    36
      1989    0    32
      1990    0    30
      1991    0    44
      1992    0    43
      1993    0    32
      1994    0    29
      1995    0    43
      1996    0    27
      1997    0    22
      1998 1317    37
      1999 1336    40
      2000 1403    62
      2001 1247    48
      2002 1318    54
      2003 1086    41
      2004 1326    56
      2005  964    52
      2006 1254    56
      2007 1095   114
      2008 1025    69
      2009  669    52
      2010  855    79
      2011  796    72
      2012  833    76
      2013  833    75
      2014  875   103
      2015  919    87
      2016  855   147
      2017  864   125
      2018 1055   163
      2019  880   110
      2020  310    52
      2021  490    84
      2022  547   103
      2023  577   130

Code

``` r

food_water |>
  filter(!State %in% c(
    state.name, "District of Columbia"
  )) |>
  count(State, sort = TRUE)
```

                                 State   n
    1                       Multistate 781
    2                      Puerto Rico 186
    3                             Guam  27
    4                Republic of Palau   3
    5                   Virgin Islands   2
    6         Northern Mariana Islands   1
    7 Republic of the Marshall Islands   1

After transforming the original list into a structured data frame, I
obtained $`66,713`$ outbreak records with six selected variables. There
were no missing values or duplicated record identifiers. All reported
illness counts were positive integers, and the observed values ranged
from $`2`$ to $`403,000`$ in the original dataset.

However, the temporal coverage differed substantially across
transmission modes. Foodborne outbreaks were available from $`1998`$ to
$`2023`$, whereas waterborne outbreaks were available from $`1971`$ to
$`2023`$. This difference is important because changes in surveillance
and reporting practices over time may affect the comparability of the
two groups.

To maintain consistency with my research question, I restricted the
analysis to foodborne and waterborne outbreaks and further examined
their common reporting period before constructing the final analytical
sample.

### 2.4 Construction of the Analytical Sample

Code

``` r

food_water_nors <- food_water |>
  filter(Year >= 2009, Year <= 2023)

food_water_nors |>
  count(Transmission) |>
  mutate(Percentage = round(n / sum(n) * 100, 2)) |>
  knitr::kable(
    caption = "Foodborne and waterborne outbreaks during 2009–2023."
  )
```

| Transmission |     n | Percentage |
|:-------------|------:|-----------:|
| Food         | 11358 |      88.62 |
| Water        |  1458 |      11.38 |

Foodborne and waterborne outbreaks during 2009–2023. {.table
.caption-top}

Code

``` r

region_lookup <- data.frame(
  State = state.name,
  Region = as.character(state.region)
)

region_lookup <- region_lookup |>
  mutate(
    Region = ifelse(
      Region == "North Central",
      "Midwest",
      Region
    )
  )

region_lookup <- bind_rows(
  region_lookup,
  data.frame(
    State = "District of Columbia",
    Region = "South"
  )
)

knitr::kable(
  region_lookup,
  caption = "Classification of states into geographic regions."
)
```

| State                | Region    |
|:---------------------|:----------|
| Alabama              | South     |
| Alaska               | West      |
| Arizona              | West      |
| Arkansas             | South     |
| California           | West      |
| Colorado             | West      |
| Connecticut          | Northeast |
| Delaware             | South     |
| Florida              | South     |
| Georgia              | South     |
| Hawaii               | West      |
| Idaho                | West      |
| Illinois             | Midwest   |
| Indiana              | Midwest   |
| Iowa                 | Midwest   |
| Kansas               | Midwest   |
| Kentucky             | South     |
| Louisiana            | South     |
| Maine                | Northeast |
| Maryland             | South     |
| Massachusetts        | Northeast |
| Michigan             | Midwest   |
| Minnesota            | Midwest   |
| Mississippi          | South     |
| Missouri             | Midwest   |
| Montana              | West      |
| Nebraska             | Midwest   |
| Nevada               | West      |
| New Hampshire        | Northeast |
| New Jersey           | Northeast |
| New Mexico           | West      |
| New York             | Northeast |
| North Carolina       | South     |
| North Dakota         | Midwest   |
| Ohio                 | Midwest   |
| Oklahoma             | South     |
| Oregon               | West      |
| Pennsylvania         | Northeast |
| Rhode Island         | Northeast |
| South Carolina       | South     |
| South Dakota         | Midwest   |
| Tennessee            | South     |
| Texas                | South     |
| Utah                 | West      |
| Vermont              | Northeast |
| Virginia             | South     |
| Washington           | West      |
| West Virginia        | South     |
| Wisconsin            | Midwest   |
| Wyoming              | West      |
| District of Columbia | South     |

Classification of states into geographic regions. {.table .caption-top}

Code

``` r

food_water_region <- food_water_nors |>
  left_join(region_lookup, by = "State")

food_water_region |>
  filter(is.na(Region)) |>
  count(State, Transmission, sort = TRUE) |>
  knitr::kable(
    caption = "Outbreaks that cannot be assigned to a single U.S. Census region."
  )
```

| State       | Transmission |   n |
|:------------|:-------------|----:|
| Multistate  | Food         | 599 |
| Puerto Rico | Food         | 145 |
| Puerto Rico | Water        |   5 |
| Multistate  | Water        |   1 |

Outbreaks that cannot be assigned to a single U.S. Census region.
{.table .caption-top}

Code

``` r

outbreaks_analysis <- food_water_region |>
  filter(!is.na(Region)) |>
  mutate(
    Transmission = factor(
      Transmission,
      levels = c("Food", "Water")
    ),
    Region = factor(
      Region,
      levels = c("Northeast", "Midwest", "South", "West")
    ),
    Year_centered = Year - 2016,
    Outbreak_Date = as.Date(
      sprintf("%04d-%02d-01", Year, Month)
    )
  )

str(outbreaks_analysis)
```

    'data.frame':   12066 obs. of  9 variables:
     $ Record_ID    : chr  "row-wnn6~tjtn~jihi" "row-rbdb.3qmv-dg6z" "row-nww8-b5j6-6qsb" "row-cq5j-v44y.43uy" ...
     $ Year         : num  2009 2009 2009 2009 2009 ...
     $ Month        : num  1 1 1 1 1 1 1 1 1 1 ...
     $ State        : chr  "Minnesota" "Minnesota" "Minnesota" "Minnesota" ...
     $ Transmission : Factor w/ 2 levels "Food","Water": 1 1 1 1 1 1 1 1 1 1 ...
     $ Illnesses    : num  2 16 5 3 21 7 13 6 23 4 ...
     $ Region       : Factor w/ 4 levels "Northeast","Midwest",..: 2 2 2 2 2 2 3 2 2 2 ...
     $ Year_centered: num  -7 -7 -7 -7 -7 -7 -7 -7 -7 -7 ...
     $ Outbreak_Date: Date, format: "2009-01-01" "2009-01-01" ...

Code

``` r

colSums(is.na(outbreaks_analysis))
```

        Record_ID          Year         Month         State  Transmission
                0             0             0             0             0
        Illnesses        Region Year_centered Outbreak_Date
                0             0             0             0 

Code

``` r

sample_sizes <- c(
  nrow(outbreaks),
  nrow(food_water),
  nrow(food_water_nors),
  nrow(outbreaks_analysis)
)

sample_selection <- data.frame(
  Stage = c(
    "Original outbreak dataset",
    "Foodborne and waterborne outbreaks",
    "Outbreaks during 2009–2023",
    "Final region-classified analytical sample"
  ),
  Observations = sample_sizes,
  Excluded = c(NA, -diff(sample_sizes)),
  Retained_Percent = round(
    sample_sizes / sample_sizes[1] * 100,
    2
  )
)

knitr::kable(
  sample_selection,
  caption = "Construction of the final analytical sample."
)
```

| Stage | Observations | Excluded | Retained_Percent |
|:---|---:|---:|---:|
| Original outbreak dataset | 66713 | NA | 100.00 |
| Foodborne and waterborne outbreaks | 27835 | 38878 | 41.72 |
| Outbreaks during 2009–2023 | 12816 | 15019 | 19.21 |
| Final region-classified analytical sample | 12066 | 750 | 18.09 |

Construction of the final analytical sample. {.table .caption-top}

I restricted the primary analytical period to $`2009`$–$`2023`$ because
the CDC introduced the National Outbreak Reporting System (NORS) in
$`2009`$([Centers for Disease Control and Prevention
2024a](#ref-CDCNORS)). This restriction provides a more comparable
reporting period for foodborne and waterborne outbreaks.

To account for geographic differences, I classified the states and the
District of Columbia into four U.S. Census regions: Northeast, Midwest,
South, and West ([United States Census Bureau,
n.d.](#ref-CensusRegions)). Outbreaks reported as multistate or
occurring in Puerto Rico were excluded from the primary region-adjusted
analysis because they could not be assigned to a single Census region.

The final analytical sample consisted of $`12,066`$ outbreaks, including
$`10,614`$ foodborne outbreaks and $`1,452`$ waterborne outbreaks.
Approximately $`94.15\%`$ of the foodborne and waterborne outbreaks
reported during the selected period were retained in the final sample.

Although this restriction facilitates geographic adjustment, the
exclusion of multistate outbreaks may affect the estimated association,
particularly because these exclusions were more common among foodborne
outbreaks.

## 3. Exploratory Data Analysis

### 3.1 Descriptive Statistics of Outbreak Size

Code

``` r

outbreak_descriptive <- outbreaks_analysis |>
  group_by(Transmission) |>
  summarise(
    N = n(),
    Mean = mean(Illnesses),
    SD = sd(Illnesses),
    Median = median(Illnesses),
    Q1 = quantile(Illnesses, 0.25),
    Q3 = quantile(Illnesses, 0.75),
    Min = min(Illnesses),
    Max = max(Illnesses),
    .groups = "drop"
  )

knitr::kable(
  outbreak_descriptive,
  digits = 2,
  caption = "Descriptive statistics of reported illnesses by transmission mode."
)
```

| Transmission |     N |  Mean |    SD | Median |  Q1 |    Q3 | Min |  Max |
|:-------------|------:|------:|------:|-------:|----:|------:|----:|-----:|
| Food         | 10614 | 15.41 | 30.32 |      7 |   3 | 16.00 |   2 |  800 |
| Water        |  1452 | 14.99 | 56.04 |      4 |   2 |  9.25 |   2 | 1341 |

Descriptive statistics of reported illnesses by transmission mode.
{.table .caption-top}

Code

``` r

dispersion_summary <- outbreaks_analysis |>
  group_by(Transmission) |>
  summarise(
    Mean = mean(Illnesses),
    Variance = var(Illnesses),
    Variance_to_Mean = var(Illnesses) / mean(Illnesses),
    P95 = quantile(Illnesses, 0.95),
    P99 = quantile(Illnesses, 0.99),
    .groups = "drop"
  )

knitr::kable(
  dispersion_summary,
  digits = 2,
  caption = "Dispersion and upper percentiles of reported illness counts."
)
```

| Transmission |  Mean | Variance | Variance_to_Mean |   P95 |    P99 |
|:-------------|------:|---------:|-----------------:|------:|-------:|
| Food         | 15.41 |   919.15 |            59.65 | 53.00 | 138.74 |
| Water        | 14.99 |  3140.42 |           209.52 | 51.35 | 141.49 |

Dispersion and upper percentiles of reported illness counts. {.table
.caption-top}

The mean number of reported illnesses was relatively similar between
foodborne and waterborne outbreaks, with averages of $`15.41`$ and
$`14.99`$, respectively. However, the median number of illnesses was
higher for foodborne outbreaks ($`7`$) than for waterborne outbreaks
($`4`$).

Waterborne outbreaks also exhibited substantially greater variability,
with a standard deviation of $`56.04`$, compared with $`30.32`$ for
foodborne outbreaks. This suggests that although waterborne outbreaks
were generally smaller in terms of their median size, some unusually
large outbreaks contributed to their overall average.

Furthermore, the variance-to-mean ratios were $`59.65`$ and $`209.52`$
for foodborne and waterborne outbreaks, respectively. These results
provide preliminary evidence of potential overdispersion, which
motivates further examination of whether the Poisson regression model is
appropriate for this dataset.

### 3.2 Distribution of Reported Illnesses

Code

``` r

ggplot(
  outbreaks_analysis,
  aes(x = Illnesses, fill = Transmission)
) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 35,
    color = "white",
    alpha = 0.8
  ) +
  facet_wrap(~ Transmission, ncol = 1) +
  scale_x_log10(labels = scales::label_comma()) +
  scale_fill_manual(
    values = c("Food" = "#4878CF", "Water" = "#4A9C94")
  ) +
  labs(
    title = "Distribution of Reported Illnesses",
    subtitle = "Comparison of foodborne and waterborne outbreaks",
    x = "Reported illnesses per outbreak (logarithmic scale)",
    y = "Density on log10 scale"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-18-1.png)

Code

``` r

ggplot(
  outbreaks_analysis,
  aes(
    x = Transmission,
    y = Illnesses,
    fill = Transmission
  )
) +
  geom_boxplot(
    alpha = 0.65,
    width = 0.5,
    outlier.alpha = 0.25
  ) +
  scale_y_log10(labels = scales::label_comma()) +
  scale_fill_manual(
    values = c("Food" = "#4878CF", "Water" = "#4A9C94")
  ) +
  labs(
    title = "Outbreak Size by Transmission Mode",
    x = "Primary Mode of Transmission",
    y = "Reported illnesses per outbreak (logarithmic scale)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-19-1.png)

The histograms and boxplots demonstrate that both distributions were
strongly right-skewed, with most outbreaks involving relatively small
numbers of reported illnesses and a limited number of substantially
larger outbreaks.

Although the central distribution of waterborne outbreaks was lower than
that of foodborne outbreaks, waterborne outbreaks exhibited greater
variability and more extreme maximum values. From my perspective, these
distributional characteristics highlight the importance of selecting a
regression model that can appropriately accommodate the variability in
the reported illness counts.

### 3.3 Examination of Extreme Outbreaks

Code

``` r

outbreaks_analysis |>
  arrange(desc(Illnesses)) |>
  select(Year, State, Transmission, Illnesses) |>
  slice_head(n = 10) |>
  knitr::kable(
    caption = "Ten outbreaks with the largest reported illness counts."
  )
```

| Year | State          | Transmission | Illnesses |
|-----:|:---------------|:-------------|----------:|
| 2013 | Illinois       | Water        |      1341 |
| 2009 | Louisiana      | Food         |       800 |
| 2018 | Tennessee      | Water        |       693 |
| 2018 | South Carolina | Food         |       690 |
| 2018 | Ohio           | Food         |       647 |
| 2016 | Ohio           | Water        |       638 |
| 2010 | Utah           | Water        |       628 |
| 2013 | Michigan       | Water        |       597 |
| 2017 | Georgia        | Food         |       557 |
| 2018 | Vermont        | Food         |       500 |

Ten outbreaks with the largest reported illness counts. {.table
.caption-top}

The largest outbreak in the analytical dataset was a waterborne outbreak
reported in Illinois in $`2013`$, involving $`1,341`$ illnesses. The
largest foodborne outbreak involved $`800`$ illnesses.

I retained these observations in the primary analysis because large
outbreaks are an important component of the disease surveillance data
rather than necessarily representing data errors. However, their
potential influence on the estimated association will be examined
through sensitivity analysis.

### 3.4 Temporal Patterns

Code

``` r

annual_outbreaks <- outbreaks_analysis |>
  group_by(Year, Transmission) |>
  summarise(
    Outbreaks = n(),
    Mean_Illnesses = mean(Illnesses),
    Median_Illnesses = median(Illnesses),
    .groups = "drop"
  )

knitr::kable(
  annual_outbreaks,
  digits = 2,
  caption = "Annual outbreak frequencies and sizes by transmission mode."
)
```

| Year | Transmission | Outbreaks | Mean_Illnesses | Median_Illnesses |
|-----:|:-------------|----------:|---------------:|-----------------:|
| 2009 | Food         |       645 |          19.57 |              9.0 |
| 2009 | Water        |        51 |          16.25 |              6.0 |
| 2010 | Food         |       823 |          15.83 |              8.0 |
| 2010 | Water        |        79 |          21.94 |              6.0 |
| 2011 | Food         |       767 |          16.72 |              8.0 |
| 2011 | Water        |        72 |          19.24 |              8.0 |
| 2012 | Food         |       789 |          16.81 |              8.0 |
| 2012 | Water        |        75 |          16.73 |              5.0 |
| 2013 | Food         |       785 |          15.07 |              8.0 |
| 2013 | Water        |        74 |          41.73 |              5.5 |
| 2014 | Food         |       841 |          14.88 |              6.0 |
| 2014 | Water        |       103 |          19.73 |              5.0 |
| 2015 | Food         |       885 |          15.38 |              6.0 |
| 2015 | Water        |        87 |          14.95 |              5.0 |
| 2016 | Food         |       802 |          16.47 |              7.0 |
| 2016 | Water        |       147 |          22.06 |              5.0 |
| 2017 | Food         |       819 |          16.41 |              6.0 |
| 2017 | Water        |       125 |           7.21 |              3.0 |
| 2018 | Food         |       975 |          15.81 |              6.0 |
| 2018 | Water        |       163 |          13.63 |              3.0 |
| 2019 | Food         |       802 |          12.01 |              6.0 |
| 2019 | Water        |       109 |          11.39 |              3.0 |
| 2020 | Food         |       261 |          11.83 |              5.0 |
| 2020 | Water        |        52 |           4.85 |              2.5 |
| 2021 | Food         |       427 |          12.49 |              6.0 |
| 2021 | Water        |        84 |           8.88 |              3.0 |
| 2022 | Food         |       487 |          13.14 |              6.0 |
| 2022 | Water        |       103 |           6.79 |              2.0 |
| 2023 | Food         |       506 |          14.51 |              6.0 |
| 2023 | Water        |       128 |           6.54 |              3.0 |

Annual outbreak frequencies and sizes by transmission mode. {.table
.caption-top}

Code

``` r

ggplot(
  annual_outbreaks,
  aes(
    x = Year,
    y = Outbreaks,
    color = Transmission
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(
    values = c("Food" = "#4878CF", "Water" = "#4A9C94")
  ) +
  scale_x_continuous(
    breaks = seq(2009, 2023, 2)
  ) +
  labs(
    title = "Annual Number of Reported Outbreaks",
    x = "Calendar Year",
    y = "Number of reported outbreaks",
    color = "Transmission"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-22-1.png)

Code

``` r

ggplot(
  annual_outbreaks,
  aes(
    x = Year,
    y = Mean_Illnesses,
    color = Transmission
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(
    values = c("Food" = "#4878CF", "Water" = "#4A9C94")
  ) +
  scale_x_continuous(
    breaks = seq(2009, 2023, 2)
  ) +
  labs(
    title = "Annual Mean Outbreak Size",
    x = "Calendar Year",
    y = "Mean reported illnesses per outbreak",
    color = "Transmission"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-23-1.png)

The annual number of reported outbreaks varied substantially throughout
the study period. Foodborne outbreaks were consistently more frequently
reported than waterborne outbreaks, although both experienced a
noticeable decline in $`2020`$.

The mean size of foodborne outbreaks remained relatively stable compared
with that of waterborne outbreaks. In particular, the average size of
waterborne outbreaks reached $`41.73`$ reported illnesses in $`2013`$,
partly reflecting the presence of unusually large outbreaks.

These temporal differences support the inclusion of calendar year as an
adjustment variable. However, changes in reported outbreak frequencies
may reflect changes in surveillance and reporting practices rather than
changes in disease occurrence alone.

### 3.5 Geographic Patterns

Code

``` r

regional_summary <- outbreaks_analysis |>
  group_by(Region, Transmission) |>
  summarise(
    N = n(),
    Mean = mean(Illnesses),
    SD = sd(Illnesses),
    Median = median(Illnesses),
    .groups = "drop"
  )

knitr::kable(
  regional_summary,
  digits = 2,
  caption = "Reported outbreak size by geographic region and transmission mode."
)
```

| Region    | Transmission |    N |  Mean |    SD | Median |
|:----------|:-------------|-----:|------:|------:|-------:|
| Northeast | Food         | 1422 | 15.73 | 27.33 |      8 |
| Northeast | Water        |  214 | 11.11 | 27.33 |      3 |
| Midwest   | Food         | 3417 | 15.27 | 28.02 |      7 |
| Midwest   | Water        |  515 | 17.78 | 73.82 |      4 |
| South     | Food         | 2623 | 18.05 | 40.23 |      7 |
| South     | Water        |  496 | 10.90 | 38.57 |      3 |
| West      | Food         | 3152 | 13.22 | 23.45 |      6 |
| West      | Water        |  227 | 21.24 | 60.80 |      5 |

Reported outbreak size by geographic region and transmission mode.
{.table .caption-top}

Code

``` r

ggplot(
  outbreaks_analysis,
  aes(
    x = Region,
    y = Illnesses,
    fill = Transmission
  )
) +
  geom_boxplot(
    alpha = 0.7,
    outlier.alpha = 0.15
  ) +
  scale_y_log10(
    labels = scales::label_comma()
  ) +
  scale_fill_manual(
    values = c("Food" = "#4878CF", "Water" = "#4A9C94")
  ) +
  labs(
    title = "Outbreak Size Across Geographic Regions",
    x = "U.S. Census Region",
    y = "Reported illnesses (logarithmic scale)",
    fill = "Transmission"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-25-1.png)

The descriptive results indicate that the relationship between
transmission mode and outbreak size differed across geographic regions.
Foodborne outbreaks had higher mean illness counts in the Northeast and
South, whereas waterborne outbreaks had higher mean illness counts in
the Midwest and West.

Interestingly, the median illness count remained higher for foodborne
outbreaks across all four regions. This difference between the mean and
median further demonstrates the influence of large outbreaks on the
distribution of reported illnesses.

These findings motivate the inclusion of geographic region in the
regression model and suggest that potential regional differences in the
association may warrant further investigation.

## 4. Statistical Modeling

### 4.1 Unadjusted Poisson Regression

Code

``` r

model_poisson_unadjusted <- glm(
  Illnesses ~ Transmission,
  family = poisson(link = "log"),
  data = outbreaks_analysis
)

coef(model_poisson_unadjusted)
```

          (Intercept) TransmissionWater
           2.73494487       -0.02762955 

Code

``` r

exp(coef(model_poisson_unadjusted))
```

          (Intercept) TransmissionWater
           15.4088939         0.9727487 

The unadjusted Poisson regression yielded an estimated coefficient of
$`-0.0276`$ for waterborne transmission, corresponding to an expected
illness count ratio of $`0.9727`$. This indicates that the expected
number of reported illnesses per waterborne outbreak was approximately
$`2.73\%`$ lower than that of a foodborne outbreak before accounting for
calendar year and geographic region.

### 4.2 Adjusted Poisson Regression

The adjusted model included transmission mode, calendar year, and
geographic region as explanatory variables. Foodborne transmission and
the Northeast region were selected as the reference categories, while
calendar year was centered at $`2016`$ to facilitate the interpretation
of the intercept.

Exponentiated regression coefficients represent ratios of expected
reported illness counts per outbreak rather than individual infection
risk or population-level incidence rates.

Code

``` r

model_poisson_adjusted <- glm(
  Illnesses ~ Transmission + Year_centered + Region,
  family = poisson(link = "log"),
  data = outbreaks_analysis
)

coef(model_poisson_adjusted)
```

          (Intercept) TransmissionWater     Year_centered     RegionMidwest
           2.68366099       -0.01415725       -0.03052623        0.03888307
          RegionSouth        RegionWest
           0.13747560       -0.08283150 

Code

``` r

exp(coef(model_poisson_adjusted))
```

          (Intercept) TransmissionWater     Year_centered     RegionMidwest
           14.6385871         0.9859425         0.9699350         1.0396489
          RegionSouth        RegionWest
            1.1473737         0.9205062 

After adjusting for calendar year and geographic region, the estimated
count ratio increased slightly from $`0.9727`$ to $`0.9859`$. This
suggests that accounting for temporal and geographic differences moved
the estimated association closer to the null value of $`1`$.

However, the appropriateness of the Poisson model must be evaluated
before drawing statistical conclusions from these estimates.

### 4.3 Assessment of Overdispersion

Code

``` r

pearson_dispersion <- function(model) {
  sum(residuals(model, type = "pearson")^2) /
    df.residual(model)
}

poisson_diagnostics <- data.frame(
  Model = c("Unadjusted Poisson", "Adjusted Poisson"),
  Observations = c(
    nobs(model_poisson_unadjusted),
    nobs(model_poisson_adjusted)
  ),
  Residual_Deviance = c(
    deviance(model_poisson_unadjusted),
    deviance(model_poisson_adjusted)
  ),
  Residual_DF = c(
    df.residual(model_poisson_unadjusted),
    df.residual(model_poisson_adjusted)
  ),
  Pearson_Dispersion = c(
    pearson_dispersion(model_poisson_unadjusted),
    pearson_dispersion(model_poisson_adjusted)
  )
)

knitr::kable(
  poisson_diagnostics,
  digits = 3,
  caption = "Assessment of overdispersion in Poisson regression models."
)
```

| Model | Observations | Residual_Deviance | Residual_DF | Pearson_Dispersion |
|:---|---:|---:|---:|---:|
| Unadjusted Poisson | 12066 | 313357.5 | 12064 | 77.676 |
| Adjusted Poisson | 12066 | 309537.3 | 12060 | 74.939 |

Assessment of overdispersion in Poisson regression models. {.table
.caption-top}

The Pearson dispersion statistics were $`77.676`$ and $`74.939`$ for the
unadjusted and adjusted Poisson models, respectively. Both values were
substantially greater than the theoretical value of $`1`$, indicating
severe overdispersion.

Although including calendar year and geographic region slightly reduced
the dispersion, the additional covariates did not resolve the underlying
violation of the Poisson variance assumption. Therefore, I proceeded
with negative binomial regression to better account for the variability
in the reported illness counts.

### 4.4 Negative Binomial Regression

Code

``` r

model_nb_unadjusted <- MASS::glm.nb(
  Illnesses ~ Transmission,
  data = outbreaks_analysis,
  control = glm.control(maxit = 100)
)

model_nb_adjusted <- MASS::glm.nb(
  Illnesses ~ Transmission + Year_centered + Region,
  data = outbreaks_analysis,
  control = glm.control(maxit = 100)
)

coef(model_nb_unadjusted)
```

          (Intercept) TransmissionWater
           2.73494487       -0.02762956 

Code

``` r

coef(model_nb_adjusted)
```

          (Intercept) TransmissionWater     Year_centered     RegionMidwest
           2.68867806       -0.02785206       -0.03037986        0.03505529
          RegionSouth        RegionWest
           0.12752162       -0.08029418 

Code

``` r

count_models <- list(
  "Unadjusted Poisson" = model_poisson_unadjusted,
  "Adjusted Poisson" = model_poisson_adjusted,
  "Unadjusted Negative Binomial" = model_nb_unadjusted,
  "Adjusted Negative Binomial" = model_nb_adjusted
)

model_comparison <- bind_rows(
  lapply(names(count_models), function(name) {
    model <- count_models[[name]]

    data.frame(
      Model = name,
      N = nobs(model),
      Water_Food_Ratio = exp(
        unname(coef(model)["TransmissionWater"])
      ),
      Log_Likelihood = as.numeric(logLik(model)),
      AIC = AIC(model),
      Pearson_Dispersion = pearson_dispersion(model),
      Theta = if (inherits(model, "negbin")) {
        model$theta
      } else {
        NA_real_
      },
      Converged = model$converged
    )
  })
)

knitr::kable(
  model_comparison,
  digits = 4,
  caption = "Comparison of Poisson and negative binomial regression models."
)
```

| Model | N | Water_Food_Ratio | Log_Likelihood | AIC | Pearson_Dispersion | Theta | Converged |
|:---|---:|---:|---:|---:|---:|---:|:---|
| Unadjusted Poisson | 12066 | 0.9727 | -180158.22 | 360320.44 | 77.6757 | NA | TRUE |
| Adjusted Poisson | 12066 | 0.9859 | -178248.16 | 356508.33 | 74.9393 | NA | TRUE |
| Unadjusted Negative Binomial | 12066 | 0.9727 | -45310.52 | 90627.04 | 4.0799 | 0.8465 | TRUE |
| Adjusted Negative Binomial | 12066 | 0.9725 | -45211.17 | 90436.34 | 3.9548 | 0.8580 | TRUE |

Comparison of Poisson and negative binomial regression models. {.table
.caption-top}

The negative binomial regression models demonstrated substantially
improved model fit relative to the Poisson models. The AIC decreased
from $`356,508.33`$ for the adjusted Poisson model to $`90,436.34`$ for
the adjusted negative binomial model. Furthermore, the Pearson
dispersion statistic decreased from $`74.9393`$ to $`3.9548`$.

The adjusted negative binomial model produced an estimated count ratio
of $`0.9725`$, suggesting that the expected number of reported illnesses
was approximately $`2.75\%`$ lower for waterborne outbreaks than for
foodborne outbreaks, after accounting for calendar year and geographic
region.

Based on these results, I selected the adjusted negative binomial
regression as the primary analytical model. Nevertheless, the remaining
overdispersion indicates that additional caution is necessary when
conducting statistical inference.

### 4.5 State-Level Cluster-Robust Inference

Code

``` r

data.frame(
  Observations = nrow(outbreaks_analysis),
  State_Clusters = n_distinct(outbreaks_analysis$State)
)
```

      Observations State_Clusters
    1        12066             51

Code

``` r

cluster_robust_count <- function(model, data) {

  stopifnot(nobs(model) == nrow(data))

  robust_vcov <- sandwich::vcovCL(
    model,
    cluster = data$State,
    type = "HC1"
  )

  estimates <- coef(model)
  robust_se <- sqrt(diag(robust_vcov))

  clusters <- length(unique(data$State))
  critical_value <- qt(0.975, df = clusters - 1)

  data.frame(
    Term = names(estimates),
    Estimate = unname(estimates),
    Robust_SE = unname(robust_se),
    Count_Ratio = unname(exp(estimates)),
    CI_Lower = unname(
      exp(estimates - critical_value * robust_se)
    ),
    CI_Upper = unname(
      exp(estimates + critical_value * robust_se)
    ),
    P_Value = unname(
      2 * pt(
        abs(estimates / robust_se),
        df = clusters - 1,
        lower.tail = FALSE
      )
    )
  )
}
```

Code

``` r

nb_robust_results <- cluster_robust_count(
  model_nb_adjusted,
  outbreaks_analysis
)

nb_robust_results |>
  mutate(
    P_Value = format.pval(
      P_Value,
      digits = 3,
      eps = 0.001
    )
  ) |>
  knitr::kable(
    digits = 4,
    row.names = FALSE,
    caption = "State-clustered robust inference for the adjusted negative binomial model."
  )
```

| Term              | Estimate | Robust_SE | Count_Ratio | CI_Lower | CI_Upper | P_Value |
|:------------------|---------:|----------:|------------:|---------:|---------:|:--------|
| (Intercept)       |   2.6887 |    0.0861 |     14.7122 |  12.3747 |  17.4913 | \<0.001 |
| TransmissionWater |  -0.0279 |    0.1241 |      0.9725 |   0.7580 |   1.2478 | 0.823   |
| Year_centered     |  -0.0304 |    0.0054 |      0.9701 |   0.9596 |   0.9807 | \<0.001 |
| RegionMidwest     |   0.0351 |    0.1111 |      1.0357 |   0.8285 |   1.2947 | 0.754   |
| RegionSouth       |   0.1275 |    0.1596 |      1.1360 |   0.8245 |   1.5652 | 0.428   |
| RegionWest        |  -0.0803 |    0.1055 |      0.9228 |   0.7467 |   1.1406 | 0.450   |

State-clustered robust inference for the adjusted negative binomial
model. {.table .caption-top}

Code

``` r

robust_model_comparison <- bind_rows(
  lapply(
    count_models,
    function(model) {
      cluster_robust_count(
        model,
        outbreaks_analysis
      )
    }
  ),
  .id = "Model"
) |>
  filter(Term == "TransmissionWater")

robust_model_comparison |>
  select(
    Model,
    Count_Ratio,
    CI_Lower,
    CI_Upper,
    P_Value
  ) |>
  mutate(
    P_Value = format.pval(
      P_Value,
      digits = 3,
      eps = 0.001
    )
  ) |>
  knitr::kable(
    digits = 4,
    row.names = FALSE,
    caption = "Comparison of transmission-mode associations using state-clustered confidence intervals."
  )
```

| Model                        | Count_Ratio | CI_Lower | CI_Upper | P_Value |
|:-----------------------------|------------:|---------:|---------:|:--------|
| Unadjusted Poisson           |      0.9727 |   0.7467 |   1.2673 | 0.835   |
| Adjusted Poisson             |      0.9859 |   0.7660 |   1.2690 | 0.911   |
| Unadjusted Negative Binomial |      0.9727 |   0.7467 |   1.2673 | 0.835   |
| Adjusted Negative Binomial   |      0.9725 |   0.7580 |   1.2478 | 0.823   |

Comparison of transmission-mode associations using state-clustered
confidence intervals. {.table .caption-top style="width:100%;"}

To account for potential dependence among outbreaks reported within the
same state, I employed state-level cluster-robust standard errors using
$`51`$ geographic clusters.

The adjusted negative binomial model yielded an expected illness count
ratio of $`0.9725`$ for waterborne relative to foodborne outbreaks, with
a $`95\%`$ confidence interval of $`(0.7580, 1.2478)`$ and a p-value of
$`0.823`$. Therefore, the analysis did not provide statistically
significant evidence of a difference in the expected number of reported
illnesses between the two transmission modes after adjusting for
calendar year and geographic region.

Calendar year was negatively associated with reported outbreak size,
with an estimated count ratio of $`0.9701`$ per additional year,
corresponding to an estimated annual decrease of approximately
$`2.99\%`$. None of the geographic region coefficients were
statistically significant at the $`5\%`$ significance level.

### 4.6 Visualization of Regression Estimates

Code

``` r

coefficient_plot_data <- nb_robust_results |>
  filter(Term != "(Intercept)") |>
  mutate(
    Term = recode(
      Term,
      "TransmissionWater" = "Water vs. Food",
      "Year_centered" = "Calendar year (per year)",
      "RegionMidwest" = "Midwest vs. Northeast",
      "RegionSouth" = "South vs. Northeast",
      "RegionWest" = "West vs. Northeast"
    )
  )

ggplot(
  coefficient_plot_data,
  aes(
    x = reorder(Term, Count_Ratio),
    y = Count_Ratio
  )
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_errorbar(
    aes(
      ymin = CI_Lower,
      ymax = CI_Upper
    ),
    width = 0.15,
    color = "#4878CF"
  ) +
  geom_point(
    size = 3,
    color = "#4878CF"
  ) +
  coord_flip() +
  labs(
    title = "Adjusted Negative Binomial Regression Estimates",
    subtitle = "State-clustered robust 95% confidence intervals",
    x = NULL,
    y = "Expected illness count ratio"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-35-1.png)

Code

``` r

ggplot(
  robust_model_comparison,
  aes(
    x = Model,
    y = Count_Ratio
  )
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_errorbar(
    aes(
      ymin = CI_Lower,
      ymax = CI_Upper
    ),
    width = 0.15,
    color = "#4A9C94"
  ) +
  geom_point(
    size = 3,
    color = "#4A9C94"
  ) +
  coord_flip() +
  labs(
    title = "Estimated Association Across Regression Models",
    subtitle = "Waterborne versus foodborne outbreaks",
    x = NULL,
    y = "Expected illness count ratio (95% CI)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-36-1.png)

The coefficient plots illustrate that the confidence intervals for the
transmission-mode association included the null value of $`1`$ across
all four regression models. The estimated count ratios were also
relatively consistent across different model specifications.

From my perspective, this consistency suggests that the overall
conclusion was not particularly sensitive to the choice between Poisson
and negative binomial regression in this analytical sample.
Nevertheless, the relatively wide confidence intervals indicate that
meaningful differences in either direction cannot be ruled out.

## 5. Model Diagnostics

### 5.1 Observed and Predicted Outbreak Sizes

Code

``` r

diagnostic_data <- outbreaks_analysis |>
  mutate(
    Predicted = predict(
      model_nb_adjusted,
      type = "response"
    ),
    Pearson_Residual = residuals(
      model_nb_adjusted,
      type = "pearson"
    )
  )

prediction_summary <- diagnostic_data |>
  summarise(
    Mean_Observed = mean(Illnesses),
    Mean_Predicted = mean(Predicted),
    RMSE = sqrt(mean((Illnesses - Predicted)^2)),
    MAE = mean(abs(Illnesses - Predicted))
  )

knitr::kable(
  prediction_summary,
  digits = 4,
  caption = "In-sample prediction performance of the adjusted negative binomial model."
)
```

| Mean_Observed | Mean_Predicted |    RMSE |     MAE |
|--------------:|---------------:|--------:|--------:|
|       15.3584 |        15.3557 | 34.3684 | 14.5244 |

In-sample prediction performance of the adjusted negative binomial
model. {.table .caption-top}

Code

``` r

ggplot(
  diagnostic_data,
  aes(
    x = Predicted,
    y = Illnesses
  )
) +
  geom_point(
    alpha = 0.15,
    color = "#4A9C94",
    size = 1
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "#C44E52"
  ) +
  scale_x_log10() +
  scale_y_log10(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Observed vs. Predicted Outbreak Size",
    subtitle = "Adjusted negative binomial regression",
    x = "Predicted expected illness count (log scale)",
    y = "Observed illness count (log scale)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-38-1.png)

The adjusted negative binomial model produced a mean predicted illness
count of $`15.3557`$, which was very close to the observed mean of
$`15.3584`$. However, the RMSE and MAE were $`34.3684`$ and $`14.5244`$,
respectively.

These results suggest that although the model approximated the average
outbreak size in the analytical sample, its ability to predict the size
of individual outbreaks was limited, particularly for unusually large
outbreaks.

### 5.2 Calibration of the Estimated Mean

Code

``` r

calibration_summary <- diagnostic_data |>
  mutate(
    Prediction_Group = ntile(Predicted, 10)
  ) |>
  group_by(Prediction_Group) |>
  summarise(
    N = n(),
    Observed_Mean = mean(Illnesses),
    Predicted_Mean = mean(Predicted),
    .groups = "drop"
  )

knitr::kable(
  calibration_summary,
  digits = 3,
  caption = "Observed and predicted mean illness counts by prediction group."
)
```

| Prediction_Group |    N | Observed_Mean | Predicted_Mean |
|-----------------:|-----:|--------------:|---------------:|
|                1 | 1207 |        11.657 |         11.822 |
|                2 | 1207 |        13.161 |         12.963 |
|                3 | 1207 |        13.122 |         13.734 |
|                4 | 1207 |        13.985 |         14.343 |
|                5 | 1207 |        15.632 |         15.020 |
|                6 | 1207 |        15.568 |         15.602 |
|                7 | 1206 |        16.847 |         16.200 |
|                8 | 1206 |        16.666 |         16.896 |
|                9 | 1206 |        17.823 |         17.781 |
|               10 | 1206 |        19.130 |         19.203 |

Observed and predicted mean illness counts by prediction group. {.table
.caption-top}

Code

``` r

ggplot(
  calibration_summary,
  aes(
    x = Predicted_Mean,
    y = Observed_Mean
  )
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "#C44E52"
  ) +
  geom_point(
    size = 3,
    color = "#4878CF"
  ) +
  coord_equal() +
  labs(
    title = "Calibration of Estimated Outbreak Size",
    subtitle = "Ten groups based on predicted expected illness counts",
    x = "Mean predicted illness count",
    y = "Mean observed illness count"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-40-1.png)

The calibration plot demonstrates that the observed and predicted mean
illness counts were relatively close across the ten prediction groups.
Most points were located near the reference line, indicating relatively
good in-sample calibration of the estimated conditional mean.

However, good calibration of the mean does not necessarily imply that
the model accurately represents the entire distribution of outbreak
sizes.

### 5.3 Residual Diagnostics

Code

``` r

ggplot(
  diagnostic_data,
  aes(
    x = Predicted,
    y = Pearson_Residual
  )
) +
  geom_point(
    alpha = 0.15,
    color = "#4878CF"
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#C44E52"
  ) +
  labs(
    title = "Pearson Residuals vs. Fitted Values",
    x = "Fitted expected illness count",
    y = "Pearson residual"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-41-1.png)

The Pearson residual plot revealed a substantial right tail, with
several observations exhibiting unusually large positive residuals.
Although most residuals were relatively close to zero, the presence of
these extreme values indicates that the model underestimated the size of
some large outbreaks.

This finding is consistent with the remaining overdispersion observed in
the adjusted negative binomial model.

### 5.4 Examination of Potentially Influential Outbreaks

Code

``` r

diagnostic_data <- diagnostic_data |>
  mutate(
    Cooks_Distance = cooks.distance(model_nb_adjusted)
  )

influence_summary <- data.frame(
  Observations = nrow(diagnostic_data),
  Threshold = 4 / nrow(diagnostic_data),
  Maximum_Cooks_Distance = max(
    diagnostic_data$Cooks_Distance
  ),
  Observations_Above_Threshold = sum(
    diagnostic_data$Cooks_Distance >
      4 / nrow(diagnostic_data)
  )
)

knitr::kable(
  influence_summary,
  digits = 5,
  caption = "Screening of potentially influential outbreak records."
)
```

| Observations | Threshold | Maximum_Cooks_Distance | Observations_Above_Threshold |
|-------------:|----------:|-----------------------:|-----------------------------:|
|        12066 |   0.00033 |                0.83267 |                          603 |

Screening of potentially influential outbreak records. {.table
.caption-top}

Code

``` r

diagnostic_data |>
  arrange(desc(Cooks_Distance)) |>
  select(
    Year,
    State,
    Transmission,
    Illnesses,
    Predicted,
    Pearson_Residual,
    Cooks_Distance
  ) |>
  slice_head(n = 5) |>
  knitr::kable(
    digits = 4,
    caption = "Five outbreak records with the largest approximate Cook's distances."
  )
```

| Year | State | Transmission | Illnesses | Predicted | Pearson_Residual | Cooks_Distance |
|---:|:---|:---|---:|---:|---:|---:|
| 2013 | Illinois | Water | 1341 | 16.2326 | 73.6755 | 0.8327 |
| 2010 | Utah | Water | 628 | 15.8443 | 34.8572 | 0.2482 |
| 2018 | Tennessee | Water | 693 | 15.2959 | 39.9363 | 0.2363 |
| 2016 | Ohio | Water | 638 | 14.8186 | 37.8740 | 0.2045 |
| 2013 | Michigan | Water | 597 | 16.2326 | 32.2987 | 0.1600 |

Five outbreak records with the largest approximate Cook’s distances.
{.table .caption-top}

Using the screening threshold of $`4/n`$, I identified $`603`$
potentially influential observations. The outbreak with the largest
approximate Cook’s distance was the waterborne outbreak reported in
Illinois in $`2013`$, which involved $`1,341`$ illnesses.

Interestingly, all five observations with the largest approximate Cook’s
distances were waterborne outbreaks. This suggests that unusually large
waterborne outbreaks may have a considerable influence on the estimated
association. Rather than automatically excluding these observations, I
further examined their impact through sensitivity analysis.

### 5.5 Assessment of the Count Distribution

Code

``` r

mu <- diagnostic_data$Predicted
theta <- model_nb_adjusted$theta

expected_probabilities <- c(
  mean(pnbinom(1, size = theta, mu = mu)),
  mean(
    pnbinom(9, size = theta, mu = mu) -
      pnbinom(1, size = theta, mu = mu)
  ),
  mean(
    pnbinom(49, size = theta, mu = mu) -
      pnbinom(9, size = theta, mu = mu)
  ),
  mean(
    pnbinom(99, size = theta, mu = mu) -
      pnbinom(49, size = theta, mu = mu)
  ),
  mean(
    pnbinom(99, size = theta, mu = mu, lower.tail = FALSE)
  )
)

illness_groups <- cut(
  diagnostic_data$Illnesses,
  breaks = c(-Inf, 1, 9, 49, 99, Inf),
  labels = c("0-1", "2-9", "10-49", "50-99", "100+")
)

distribution_comparison <- data.frame(
  Illness_Count = levels(illness_groups),
  Observed_Percent = as.numeric(
    prop.table(table(illness_groups))
  ) * 100,
  Model_Estimated_Percent = expected_probabilities * 100
)

knitr::kable(
  distribution_comparison,
  digits = 2,
  caption = "Observed and model-estimated distribution of outbreak sizes."
)
```

| Illness_Count | Observed_Percent | Model_Estimated_Percent |
|:--------------|-----------------:|------------------------:|
| 0-1           |             0.00 |                   14.76 |
| 2-9           |            62.26 |                   34.68 |
| 10-49         |            32.23 |                   45.45 |
| 50-99         |             3.59 |                    4.75 |
| 100+          |             1.92 |                    0.36 |

Observed and model-estimated distribution of outbreak sizes. {.table
.caption-top}

A comparison of the observed and model-estimated count distributions
revealed additional limitations of the negative binomial model.
Approximately $`62.26\%`$ of the observed outbreaks involved between
$`2`$ and $`9`$ illnesses, compared with a model-estimated proportion of
$`34.68\%`$.

Furthermore, the model assigned a probability of $`14.76\%`$ to illness
counts below $`2`$, even though no such observations were present in the
analytical dataset. The model also underestimated the proportion of
outbreaks involving at least $`100`$ illnesses.

Therefore, while the negative binomial model provides a considerably
better fit than the Poisson model, I primarily use it to examine the
association between transmission mode and expected outbreak size rather
than to fully characterize the outbreak size distribution.

## 6. Sensitivity Analysis

### 6.1 Sensitivity to Extreme Outbreaks

Code

``` r

data_without_largest <- outbreaks_analysis |>
  filter(Illnesses < max(Illnesses))

model_nb_without_largest <- MASS::glm.nb(
  Illnesses ~ Transmission + Year_centered + Region,
  data = data_without_largest,
  control = glm.control(maxit = 100)
)
```

Code

``` r

threshold_99 <- quantile(
  outbreaks_analysis$Illnesses,
  0.99
)

threshold_99
```

    99%
    140 

Code

``` r

outbreaks_analysis |>
  group_by(Transmission) |>
  summarise(
    N = n(),
    Excluded = sum(Illnesses > threshold_99),
    Excluded_Percent = round(Excluded / N * 100, 2),
    .groups = "drop"
  ) |>
  knitr::kable(
    caption = "Exclusion of outbreaks above the pooled 99th percentile."
  )
```

| Transmission |     N | Excluded | Excluded_Percent |
|:-------------|------:|---------:|-----------------:|
| Food         | 10614 |      101 |             0.95 |
| Water        |  1452 |       18 |             1.24 |

Exclusion of outbreaks above the pooled 99th percentile. {.table
.caption-top}

Code

``` r

data_trimmed <- outbreaks_analysis |>
  filter(Illnesses <= threshold_99)

model_nb_trimmed <- MASS::glm.nb(
  Illnesses ~ Transmission + Year_centered + Region,
  data = data_trimmed,
  control = glm.control(maxit = 100)
)
```

After excluding the largest outbreak, the estimated count ratio
decreased from $`0.9725`$ to $`0.9185`$, although the association
remained statistically insignificant.

When outbreaks above the pooled $`99`$th percentile were excluded, the
estimated count ratio decreased further to $`0.7893`$, with a $`95\%`$
confidence interval of $`(0.6636, 0.9389)`$ and a p-value of $`0.009`$.

This suggests that unusually large outbreaks, particularly waterborne
outbreaks, contributed substantially to the estimated association in the
full analytical sample. However, excluding these observations changes
the population of outbreaks being examined. Therefore, I retained the
complete analytical sample for the primary analysis.

### 6.2 Alternative Adjustment for Calendar Year

Code

``` r

model_nb_categorical_year <- MASS::glm.nb(
  Illnesses ~ Transmission + factor(Year) + Region,
  data = outbreaks_analysis,
  control = glm.control(maxit = 100)
)

coef(model_nb_categorical_year)["TransmissionWater"]
```

    TransmissionWater
          -0.04102345 

Treating calendar year as a categorical variable produced an estimated
count ratio of $`0.9598`$, compared with $`0.9725`$ in the primary
model. The confidence interval continued to include the null value of
$`1`$.

This indicates that the primary conclusion was relatively insensitive to
whether calendar year was modeled as a continuous or categorical
variable.

### 6.3 Sensitivity to the Analytical Time Period

Code

``` r

data_extended_period <- food_water |>
  filter(Year >= 1998, Year <= 2023) |>
  left_join(region_lookup, by = "State") |>
  filter(!is.na(Region)) |>
  mutate(
    Transmission = factor(
      Transmission,
      levels = c("Food", "Water")
    ),
    Region = factor(
      Region,
      levels = c("Northeast", "Midwest", "South", "West")
    ),
    Year_centered = Year - 2016
  )

data_extended_period |>
  count(Transmission)
```

      Transmission     n
    1         Food 23753
    2        Water  2073

Code

``` r

model_nb_extended_period <- MASS::glm.nb(
  Illnesses ~ Transmission + Year_centered + Region,
  data = data_extended_period,
  control = glm.control(maxit = 100)
)
```

Extending the analytical period to $`1998`$–$`2023`$ increased the
sample size to $`25,826`$ outbreaks. Interestingly, the estimated count
ratio increased to $`1.7097`$, with a $`95\%`$ confidence interval of
$`(1.2861, 2.2729)`$.

This result suggests that the association between transmission mode and
outbreak size was sensitive to the selected analytical period.
Differences in historical outbreak characteristics, surveillance
systems, and reporting practices may contribute to this finding.
However, the available data do not allow me to determine which
explanation is primarily responsible.

I retained $`2009`$–$`2023`$ as the primary analytical period because
this restriction was established based on the introduction of NORS
before fitting the regression models.

### 6.4 Sensitivity to Geographic Exclusions

Code

``` r

data_expanded_geography <- food_water_region |>
  mutate(
    Geography = ifelse(
      is.na(Region),
      State,
      as.character(Region)
    ),
    Geography = factor(
      Geography,
      levels = c(
        "Northeast",
        "Midwest",
        "South",
        "West",
        "Multistate",
        "Puerto Rico"
      )
    ),
    Transmission = factor(
      Transmission,
      levels = c("Food", "Water")
    ),
    Year_centered = Year - 2016
  )

stopifnot(!anyNA(data_expanded_geography$Geography))

data_expanded_geography |>
  count(Geography, Transmission) |>
  knitr::kable(
    caption = "Expanded analytical sample including additional geographic categories."
  )
```

| Geography   | Transmission |    n |
|:------------|:-------------|-----:|
| Northeast   | Food         | 1422 |
| Northeast   | Water        |  214 |
| Midwest     | Food         | 3417 |
| Midwest     | Water        |  515 |
| South       | Food         | 2623 |
| South       | Water        |  496 |
| West        | Food         | 3152 |
| West        | Water        |  227 |
| Multistate  | Food         |  599 |
| Multistate  | Water        |    1 |
| Puerto Rico | Food         |  145 |
| Puerto Rico | Water        |    5 |

Expanded analytical sample including additional geographic categories.
{.table .caption-top}

Code

``` r

model_nb_expanded_geography <- MASS::glm.nb(
  Illnesses ~ Transmission + Year_centered + Geography,
  data = data_expanded_geography,
  control = glm.control(maxit = 100)
)
```

Including multistate and Puerto Rico outbreaks increased the analytical
sample to $`12,816`$ observations. The estimated count ratio was
$`0.9809`$, with a $`95\%`$ confidence interval of $`(0.7658, 1.2565)`$.

This estimate was very similar to that obtained from the primary model,
suggesting that the geographic exclusions did not substantially alter
the primary point estimate. Nevertheless, caution is required when
interpreting the confidence interval because multistate reports do not
correspond to a single independent geographic cluster.

### 6.5 Summary of Sensitivity Analyses

Code

``` r

sensitivity_models <- list(
  "Primary model" = list(
    model = model_nb_adjusted,
    data = outbreaks_analysis
  ),
  "Excluding largest outbreak" = list(
    model = model_nb_without_largest,
    data = data_without_largest
  ),
  "Excluding upper 1%" = list(
    model = model_nb_trimmed,
    data = data_trimmed
  ),
  "Categorical year adjustment" = list(
    model = model_nb_categorical_year,
    data = outbreaks_analysis
  ),
  "Extended period: 1998-2023" = list(
    model = model_nb_extended_period,
    data = data_extended_period
  ),
  "Expanded geographic sample" = list(
    model = model_nb_expanded_geography,
    data = data_expanded_geography
  )
)

sensitivity_results <- bind_rows(
  lapply(sensitivity_models, function(item) {

    cluster_robust_count(
      item$model,
      item$data
    ) |>
      filter(Term == "TransmissionWater") |>
      mutate(
        N = nobs(item$model),
        Converged = item$model$converged
      )
  }),
  .id = "Model"
)

sensitivity_results |>
  select(
    Model,
    N,
    Count_Ratio,
    CI_Lower,
    CI_Upper,
    P_Value,
    Converged
  ) |>
  mutate(
    P_Value = format.pval(
      P_Value,
      digits = 3,
      eps = 0.001
    )
  ) |>
  knitr::kable(
    digits = 4,
    row.names = FALSE,
    caption = "Sensitivity of the estimated transmission-mode association to alternative analytical specifications."
  )
```

| Model | N | Count_Ratio | CI_Lower | CI_Upper | P_Value | Converged |
|:---|---:|---:|---:|---:|:---|:---|
| Primary model | 12066 | 0.9725 | 0.7580 | 1.2478 | 0.82332 | TRUE |
| Excluding largest outbreak | 12065 | 0.9185 | 0.7070 | 1.1933 | 0.51701 | TRUE |
| Excluding upper 1% | 11947 | 0.7893 | 0.6636 | 0.9389 | 0.00852 | TRUE |
| Categorical year adjustment | 12066 | 0.9598 | 0.7513 | 1.2262 | 0.73802 | TRUE |
| Extended period: 1998-2023 | 25826 | 1.7097 | 1.2861 | 2.2729 | \< 0.001 | TRUE |
| Expanded geographic sample | 12816 | 0.9809 | 0.7658 | 1.2565 | 0.87664 | TRUE |

Sensitivity of the estimated transmission-mode association to
alternative analytical specifications. {.table .caption-top}

Code

``` r

sensitivity_results |>
  mutate(
    Model = factor(
      Model,
      levels = rev(names(sensitivity_models))
    )
  ) |>
  ggplot(
    aes(
      x = Model,
      y = Count_Ratio
    )
  ) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_errorbar(
    aes(
      ymin = CI_Lower,
      ymax = CI_Upper
    ),
    width = 0.15,
    color = "#4878CF"
  ) +
  geom_point(
    size = 3,
    color = "#4878CF"
  ) +
  coord_flip() +
  labs(
    title = "Sensitivity of the Estimated Transmission-Mode Association",
    subtitle = "Waterborne versus foodborne outbreaks",
    x = NULL,
    y = "Expected illness count ratio (95% CI)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )
```

![](outbreak-analysis_files/figure-html/unnamed-chunk-53-1.png)

Overall, the sensitivity analyses suggest that the primary conclusion
was relatively stable under alternative calendar-year specifications and
geographic inclusion criteria. However, the estimated association was
sensitive to the exclusion of large outbreaks and the inclusion of
earlier reporting years.

These findings highlight the importance of considering both the
underlying count distribution and the historical context of disease
surveillance when interpreting the relationship between transmission
mode and reported outbreak size.

### 6.6 Comparison of Historical and Contemporary Outbreaks

Code

``` r

data_extended_period |>
  mutate(
    Period = ifelse(
      Year < 2009,
      "1998-2008",
      "2009-2023"
    )
  ) |>
  group_by(Period, Transmission) |>
  summarise(
    N = n(),
    Mean = mean(Illnesses),
    SD = sd(Illnesses),
    Median = median(Illnesses),
    P99 = quantile(Illnesses, 0.99),
    Max = max(Illnesses),
    .groups = "drop"
  ) |>
  knitr::kable(
    digits = 2,
    caption = "Comparison of outbreak size before and after the introduction of NORS."
  )
```

| Period    | Transmission |     N |  Mean |     SD | Median |     P99 |  Max |
|:----------|:-------------|------:|------:|-------:|-------:|--------:|-----:|
| 1998-2008 | Food         | 13139 | 19.70 |  48.24 |      7 |  191.00 | 1644 |
| 1998-2008 | Water        |   621 | 65.42 | 304.78 |     12 | 1380.00 | 5697 |
| 2009-2023 | Food         | 10614 | 15.41 |  30.32 |      7 |  138.74 |  800 |
| 2009-2023 | Water        |  1452 | 14.99 |  56.04 |      4 |  141.49 | 1341 |

Comparison of outbreak size before and after the introduction of NORS.
{.table .caption-top}

Code

``` r

data_historical <- data_extended_period |>
  filter(Year < 2009) |>
  mutate(
    Year_centered = Year - 2003
  )

model_nb_historical <- MASS::glm.nb(
  Illnesses ~ Transmission + Year_centered + Region,
  data = data_historical,
  control = glm.control(maxit = 100)
)

period_comparison <- bind_rows(
  "Historical period: 1998-2008" =
    cluster_robust_count(
      model_nb_historical,
      data_historical
    ),
  "Contemporary period: 2009-2023" =
    cluster_robust_count(
      model_nb_adjusted,
      outbreaks_analysis
    ),
  .id = "Period"
) |>
  filter(Term == "TransmissionWater") |>
  select(
    Period,
    Count_Ratio,
    CI_Lower,
    CI_Upper,
    P_Value
  )

period_comparison |>
  mutate(
    P_Value = format.pval(
      P_Value,
      digits = 3,
      eps = 0.001
    )
  ) |>
  knitr::kable(
    digits = 4,
    caption = "Period-specific associations between transmission mode and reported outbreak size."
  )
```

| Period                         | Count_Ratio | CI_Lower | CI_Upper | P_Value |
|:-------------------------------|------------:|---------:|---------:|:--------|
| Historical period: 1998-2008   |      3.2201 |    2.179 |   4.7586 | \<0.001 |
| Contemporary period: 2009-2023 |      0.9725 |    0.758 |   1.2478 | 0.823   |

Period-specific associations between transmission mode and reported
outbreak size. {.table .caption-top}

The period-specific analysis revealed substantial differences in
outbreak characteristics between the historical and contemporary
reporting periods. During $`1998`$–$`2008`$, the mean illness count for
waterborne outbreaks was $`65.42`$, compared with $`19.70`$ for
foodborne outbreaks. Waterborne outbreaks also exhibited considerably
greater variability and more extreme upper-tail observations.

The historical regression model yielded an adjusted count ratio of
$`3.2201`$, with a $`95\%`$ confidence interval of $`(2.1790, 4.7586)`$.
In contrast, the contemporary model produced an estimated count ratio of
$`0.9725`$.

These findings help explain why extending the analytical period
substantially changed the estimated association. However, the observed
differences cannot necessarily be attributed to the introduction of NORS
itself, as other changes in disease occurrence, outbreak
characteristics, surveillance, and reporting practices may have occurred
over time.

## 7. Discussion

The primary objective of this study was to examine whether the number of
reported illnesses per outbreak differed between foodborne and
waterborne transmission modes after accounting for calendar year and
geographic region.

The descriptive analysis revealed that although the mean outbreak sizes
were relatively similar between the two transmission modes, their
underlying distributions differed substantially. Waterborne outbreaks
generally had lower median illness counts but greater variability,
suggesting that a limited number of unusually large outbreaks
contributed substantially to their overall average.

From a methodological perspective, the Poisson regression models
exhibited severe overdispersion. Negative binomial regression
substantially improved model fit and was therefore selected as the
primary analytical approach. After adjusting for calendar year and
geographic region, the estimated count ratio was $`0.9725`$, and the
cluster-robust confidence interval included the null value of $`1`$.
Consequently, the primary analysis did not provide statistically
significant evidence of a difference in expected outbreak size between
the two transmission modes.

The sensitivity analyses provided additional insights. Excluding
exceptionally large outbreaks resulted in a lower estimated count ratio,
indicating that these observations contributed considerably to the
overall association. Furthermore, extending the analytical period to
include earlier surveillance records resulted in a substantially higher
estimate.

From my perspective, the period-specific analysis is particularly
important because it demonstrates that the relationship between
transmission mode and reported outbreak size should not necessarily be
interpreted as constant across historical periods. Surveillance-based
associations need to be interpreted within the context of how and when
the underlying data were collected.

Overall, the findings illustrate the value of examining distributional
characteristics, conducting model diagnostics, and performing
sensitivity analyses rather than relying exclusively on a single
regression estimate.

## 8. Limitations and Future Research

Several limitations should be considered when interpreting the results
of this study.

First, the National Outbreak Reporting System relies on the detection,
investigation, and reporting of outbreaks by public health agencies. As
a result, the dataset may not capture all outbreaks occurring in the
United States, and differences in reporting practices across states,
years, and transmission modes may introduce selection and reporting
biases ([Wikswo et al. 2022](#ref-Wikswo2022)).

Second, this analysis focused on the number of reported illnesses per
outbreak rather than population-level disease incidence or individual
infection risk. The available data do not provide an appropriate
population or exposure denominator for estimating such measures.

Third, although calendar year and geographic region were included in the
adjusted models, other potentially relevant characteristics, including
pathogen type, outbreak setting, and specific exposure conditions, were
not explicitly accounted for. Therefore, residual confounding may
remain, and the results should not be interpreted causally.

Fourth, the negative binomial model did not fully reproduce the observed
count distribution. In particular, it assigned positive probability to
illness counts below $`2`$ and underestimated the proportion of
extremely large outbreaks. Although cluster-robust standard errors were
employed, they do not eliminate possible model misspecification.

Finally, the prediction and calibration assessments were conducted using
the same analytical sample employed for model fitting. Therefore, these
results describe in-sample performance rather than the model’s
predictive performance on independent outbreak data.

Future research could incorporate more detailed outbreak
characteristics, investigate potential differences across historical
periods and geographic regions, and examine alternative count models
that better accommodate the observed minimum counts and heavy-tailed
distributions.

## 9. Conclusion

This study examined the relationship between primary transmission mode
and reported outbreak size using CDC outbreak surveillance data.

The primary negative binomial regression analysis did not identify a
statistically significant difference in the expected number of reported
illnesses between foodborne and waterborne outbreaks during
$`2009`$–$`2023`$, after accounting for calendar year and geographic
region.

However, the estimated association was sensitive to unusually large
outbreaks and the inclusion of earlier reporting years. These findings
emphasize the importance of considering data provenance, distributional
assumptions, and analytical decisions when conducting statistical
analyses of public health surveillance data.

## References

Centers for Disease Control and Prevention. 2024a. *National Outbreak
Reporting System (NORS)*. <https://www.cdc.gov/nors/index.html>.

Centers for Disease Control and Prevention. 2024b. *National Outbreak
Reporting System (NORS) Public Data*.
<https://data.cdc.gov/Foodborne-Waterborne-and-Related-Diseases/NORS/5xkq-dg7x>.

United States Census Bureau. n.d. *Geographic Levels*. Accessed December
18, 2026.
<https://www.census.gov/programs-surveys/economic-census/guidance-geographies/levels.html>.

Wikswo, Mary E., Virginia Roberts, Zachary Marsh, et al. 2022. “Enteric
Illness Outbreaks Reported Through the National Outbreak Reporting
System—United States, 2009–2019.” *Clinical Infectious Diseases* 74
(11): 1906–13. <https://doi.org/10.1093/cid/ciab771>.

## AI Assistance

**Model used:** ChatGPT (GPT-6.2).

I used ChatGPT as a complementary tool throughout this analysis. The
research question and initial analytical framework were developed in my
original project proposal.

ChatGPT assisted me in discussing statistical methods, suggesting and
explaining R code, reviewing model diagnostics, and refining the written
interpretation of the findings. I conducted the analyses in RStudio,
examined the resulting tables and figures, and reviewed the statistical
results.

Representative requests during this analysis included the following,
paraphrased from my interactions with ChatGPT:

- Explain how to transform the original nested list into a structured
  data frame.
- Discuss the variable selection process and the rationale for
  restricting the analytical period.
- Explain the differences between Poisson and negative binomial
  regression and how to assess overdispersion.
- Assist with the interpretation of regression estimates, confidence
  intervals, model diagnostics, and sensitivity analysis results.

Throughout this process, I followed my original research proposal and
reviewed the results obtained from the actual dataset.
