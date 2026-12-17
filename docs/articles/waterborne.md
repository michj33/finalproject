# Waterborne data: Is there an association between the water exposure and the number of illnesses reported in a waterborne disease outbreak?

## Introduction

### Objectives

The main objective of this analysis to answer the research question: is
there an association between the type of water exposure and number of
illnesses reported in a waterborne disease outbreak?

The primary objective is to estimate this association. The exposure of
interest is the type of water exposure, which is a categorical variable.
I also want to adjust for potential confounders that may influence this
relationship, for example the year, season, and state. Since the outcome
type is count data, I want to also address any issues of overdispersion
that would influence my model choice.

## Data Provenance

The dataset used is the waterborne dataset from the CDC, which contains
records of waterborne disease outbreaks in the United States from 1971
to 2023. The unit of analysis is individual outbreaks that are recorded.
The study population is reported disease outbreaks, not individuals.

The primary exposure variable is water type, which includes the 4
following categories: drinking water, treated recreational water,
untreated recreational water, and other/environmental water. The outcome
variable is the number of illnesses reported in each outbreak. This is
important to keep in mind during model interpretation, as the number of
illnesses should be interpreted as an outbreak-level outcome, not
individual. This must be a non-negative count variable and reperesents
the total number of individuals who became ill.

Potential variables that I anticipate include the time of year (specific
year and month) when the outbreak occurred. This might change depending
on the season, as potential seasonal patterns may influence both the
bacteria in water and human illness.

The literature ([McClung et al. 2017](#ref-mcclungwaterborne)) was used
to provide relevant background for this analysis, looking at waterborne
disease outbreaks that were associated specifically environmental water
exposures. I used this to provide context on the different types of
water exposures when developing this analysis plan.

### Variable Preparation

The variables used in the analysis are converted to their appropriate
data types. The number of illnesses and deaths, and year, are converted
to numeric variables. Month, water exposure, and other categorical
variables are treated as factors.

``` r

load("../data/waterborne.rda")
waterborne_df <- bind_rows(waterborne)

waterborne_df <- waterborne_df %>%
  mutate(
    year = as.numeric(year),
    month = as.numeric(month),
    illnesses = as.numeric(illnesses),
    deaths = as.numeric(deaths),
    water_exposure = as.factor(water_exposure),
    state = as.factor(state)
  )


waterborne_df <- waterborne_df %>%
  mutate(
    exposure_group = case_when(
      is.na(water_exposure) ~ "Missing exposure",

      str_detect(as.character(water_exposure), fixed(";")) ~
        "Multiple exposure types",

      as.character(water_exposure) == "Drinking water" ~
        "Drinking water",

      as.character(water_exposure) == "Other/Environmental water" ~
        "Environmental water",

      as.character(water_exposure) == "Recreational water -- treated" ~
        "Treated recreational water",

      as.character(water_exposure) == "Recreational water -- untreated" ~
        "Untreated recreational water",

      as.character(water_exposure) == "Undetermined water" ~
        "Undetermined water",

      TRUE ~ "Other/unknown"
    )
  )


waterborne_df <- waterborne_df %>%
  mutate(
    setting_group = case_when(
      is.na(setting) ~ "Unknown",

      str_detect(str_to_lower(as.character(setting)),
                 "unknown|undetermined") ~ "Unknown",

      str_detect(as.character(setting), fixed(";")) ~
        "Other or multiple settings",

      str_detect(str_to_lower(as.character(setting)),
                 "restaurant|cafeteria|food service") ~
        "Food service",

      str_detect(str_to_lower(as.character(setting)),
                 "hotel|motel|camp|cabin") ~
        "Lodging and recreation",

      str_detect(str_to_lower(as.character(setting)),
                 "hospital|nursing|correctional") ~
        "Healthcare and institutional",

      str_detect(str_to_lower(as.character(setting)),
                 "school|college|daycare|child care") ~
        "School and childcare",

      str_detect(str_to_lower(as.character(setting)),
                 "community|municipality|public") ~
        "Community and public settings",

      str_detect(str_to_lower(as.character(setting)),
                 "private home|residence") ~
        "Private residence",

      TRUE ~ "Other or multiple settings"
    )
  )
```

## Exploratory Data Analysis

I first created a table 1 to look at the characteristics of the
outbreaks and water exposure categories. Continuous variables are
summarized via median and IQR, whereas categorical variables are
summarized using counts.

``` r

# Table 1: Characteristics of Waterborne Disease Outbreaks

table1_data <- waterborne_df %>%
  filter(
    !is.na(exposure_group)
  ) %>%
  mutate(
    setting_group = factor(setting_group)
  )

table1 <- table1_data %>%
  select(
    exposure_group,
    year,
    month,
    illnesses,
    deaths,
    etiology_status,
    setting_group
  ) %>%
  tbl_summary(
    by = exposure_group,
    statistic = list(
      all_continuous() ~ "{median} ({p25}, {p75})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = list(
      all_continuous() ~ 1,
      all_categorical() ~ 1
    ),
    missing = "ifany",
    label = list(
      year ~ "Year of outbreak",
      month ~ "Month of outbreak",
      illnesses ~ "Number of illnesses",
      deaths ~ "Number of deaths",
      etiology_status ~ "Etiology status",
      setting_group ~ "Outbreak setting"
    )
  ) %>%
  add_overall(last = FALSE) %>%
  add_n() %>%
  bold_labels()

table1
```

[TABLE]

Based on the table 1 created, we see that there are an observed 66,713
records, but much of the dataset is missing with respect to the type of
water exposure.

Among the data that we have, there is 3,106 outbreaks that had a
recorded exposure category and that we use for our analysis. Drinking
water looks like the most common exposure category, with 1,256
outbreaks, and following it is treated recreational water, with 1,085
outbreaks. The median number of illnesses across all types of outbreaks
was 9, with drinking water outbreaks with the highest median of 14.

Looking by year, we can also see that the median outbreak year was 1995
for drinking water, compared with 2009 and 2010 for treated recreational
water and other/environmental water respectively. This could also
provide us with some background information, as public health measures
may have changed between 1995 and 2009-2010. This could indicate that
the public health measures to ensure clean drinking water may have
improved, whereas recreational and other environmental water still need
programs to help ensure its cleanliness. For example, different water
safety practices, surveillance, or reporting could potentially
contribute to these observed changes.

If we look specifically at the outbreak setting, healthcare and
institutional settings represented the largest proportion of outbreaks,
with about 34.4% of outbreaks, followed by food service settings
(22.5%). This intuitively makes sense, as healthcare institutions may
have some cross-contamination that happens and with food service
settings, they may not have the appropriate water cleanliness measures
in place or is a lot more difficult to implement there.

This table 1 provides a good overview of the characterisitcs of the
waterborne data that we can keep in mind while modeling, but it is
important to note that there is a substantial amount of msising water
exposure information. Since this is our main question, we are unable to
use that data and so interpretation of this model should be done
carefully.

``` r

waterborne_model <- waterborne_df |>
  filter(!is.na(water_exposure))

model_data <- waterborne_model |>
  filter(
    !is.na(illnesses),
    illnesses >= 0,
    !is.na(year),
    !is.na(month)
  ) %>%
  mutate(
    exposure_group = droplevels(factor(exposure_group)),
    setting_group = factor(setting_group),
    month = factor(
      month,
      levels = 1:12,
      labels = month.abb
    )
  )

p3 <- waterborne_model |>
  count(exposure_group) |>
  ggplot(aes(x = exposure_group, y = n)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "Water exposure category",
    y = "Number of outbreaks",
    title = "C. Number of outbreaks by exposure"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 35, hjust = 1)
  )

p3
```

![](waterborne_files/figure-html/fig-eda-1.png)

Figure 1: Distribution of outbreak illnesses and crude comparisons
across water exposure categories.

The graph above visualizes the distribution of outbreaks across the
different water exposure categories. We can see that drinking water was
the most frequently reported exposure, which is then followed by treated
recreational water and untreated recreational water. This intuitively
makes sense, as recreational water exists in camp sites or other parks
that may not have the infrastructure or capacity to be continuously
monitored for water quality.

``` r

library(patchwork)

p_year <- ggplot(
  waterborne_model,
  aes(x = exposure_group, y = year)
) +
  geom_boxplot(
    fill = "grey85",
    outlier.size = 0.5
  ) +
  scale_y_continuous(
    breaks = seq(1970, 2025, by = 5)
  ) +
  labs(
    x = "Water exposure category",
    y = "Year of outbreak",
    title = "A. Outbreak year"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 35, hjust = 1)
  )

p_month <- ggplot(
  waterborne_model,
  aes(x = exposure_group, y = month)
) +
  geom_boxplot(
    fill = "grey85",
    outlier.size = 0.5
  ) +
  scale_y_continuous(
    breaks = 1:12,
    limits = c(1, 12)
  ) +
  labs(
    x = "Water exposure category",
    y = "Month of outbreak",
    title = "B. Outbreak month"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 35, hjust = 1)
  )

(p_year / p_month) +
  plot_layout(heights = c(1.2, 1))
```

![](waterborne_files/figure-html/fig-covar-1.png)

Figure 2: Distribution of outbreak year and month by water exposure
category.

The above graph also depicts the type of outbreak and its distribution
across year and month. Originally, I was expecting that potentially,
some types of water exposure types would be more likely to occur in the
summer months, where more people go camping/travel, along with the warm
weather that might affect bacteria growth and are more susceptible to
more outbreaks. We see that the median month of outbreak is around July,
but this makes sense as it is the median, so the rough disribution of
outbreaks should be fairly uniform across the year.

## Modeling

I started with a poisson model, as the outcome data is count data, which
is appropriate for the poisson model. I included the setting of
outbreak, month, and year. I was originally worried that including both
month and year would be highly collinear, but they represent different
aspects of outbreak timing. The year accounts for more long-term trends,
which can reflect more policy level changes such as water safety
practices or surveillance. By including month, it can account for
seasonal patterns. I also checked their correlation (-0.008) just to
ensure that they were not highly collinear.

``` r

waterborne_model <- waterborne_df %>%
  filter(!is.na(water_exposure))

model_data <- waterborne_model %>%
  filter(
    !is.na(illnesses),
    illnesses >= 0,
    !is.na(year),
    !is.na(month)
  ) %>%
  mutate(
    exposure_group = droplevels(factor(exposure_group)),
    setting_group = factor(setting_group),
    month = factor(
      month,
      levels = 1:12,
      labels = month.abb
    )
  )

poisson_model <- glm(
  illnesses ~ exposure_group + year + month + setting_group,
  family = poisson(link = "log"),
  data = model_data
)

summary(poisson_model)
```

    Call:
    glm(formula = illnesses ~ exposure_group + year + month + setting_group,
        family = poisson(link = "log"), data = model_data)

    Coefficients:
                                                 Estimate Std. Error  z value
    (Intercept)                                -2.919e+00  1.982e-01  -14.728
    exposure_groupEnvironmental water          -2.376e+00  1.825e-02 -130.151
    exposure_groupMultiple exposure types      -3.175e+00  9.005e-02  -35.260
    exposure_groupTreated recreational water   -2.306e+00  5.191e-03 -444.249
    exposure_groupUndetermined water           -2.746e+00  2.580e-02 -106.466
    exposure_groupUntreated recreational water -1.602e+00  8.760e-03 -182.889
    year                                        5.089e-03  9.966e-05   51.065
    monthFeb                                   -9.452e-01  1.458e-02  -64.837
    monthMar                                    2.587e+00  7.171e-03  360.778
    monthApr                                   -9.927e-01  1.278e-02  -77.693
    monthMay                                   -4.802e-01  9.831e-03  -48.847
    monthJun                                    3.057e-02  8.324e-03    3.673
    monthJul                                   -1.938e-01  8.465e-03  -22.894
    monthAug                                   -3.054e-01  8.595e-03  -35.533
    monthSep                                   -6.567e-01  1.129e-02  -58.155
    monthOct                                   -9.457e-01  1.186e-02  -79.744
    monthNov                                   -1.231e+00  1.246e-02  -98.750
    monthDec                                   -7.902e-01  1.336e-02  -59.148
    setting_groupFood service                  -3.203e+00  1.110e-02 -288.723
    setting_groupHealthcare and institutional  -5.441e+00  1.843e-02 -295.148
    setting_groupLodging and recreation        -2.673e+00  5.322e-03 -502.360
    setting_groupOther or multiple settings    -2.633e+00  4.421e-03 -595.449
    setting_groupPrivate residence             -4.590e+00  2.579e-02 -178.007
    setting_groupSchool and childcare          -1.872e+00  1.319e-02 -141.861
    setting_groupUnknown                       -2.655e+00  1.235e-02 -214.962
                                               Pr(>|z|)
    (Intercept)                                 < 2e-16 ***
    exposure_groupEnvironmental water           < 2e-16 ***
    exposure_groupMultiple exposure types       < 2e-16 ***
    exposure_groupTreated recreational water    < 2e-16 ***
    exposure_groupUndetermined water            < 2e-16 ***
    exposure_groupUntreated recreational water  < 2e-16 ***
    year                                        < 2e-16 ***
    monthFeb                                    < 2e-16 ***
    monthMar                                    < 2e-16 ***
    monthApr                                    < 2e-16 ***
    monthMay                                    < 2e-16 ***
    monthJun                                    0.00024 ***
    monthJul                                    < 2e-16 ***
    monthAug                                    < 2e-16 ***
    monthSep                                    < 2e-16 ***
    monthOct                                    < 2e-16 ***
    monthNov                                    < 2e-16 ***
    monthDec                                    < 2e-16 ***
    setting_groupFood service                   < 2e-16 ***
    setting_groupHealthcare and institutional   < 2e-16 ***
    setting_groupLodging and recreation         < 2e-16 ***
    setting_groupOther or multiple settings     < 2e-16 ***
    setting_groupPrivate residence              < 2e-16 ***
    setting_groupSchool and childcare           < 2e-16 ***
    setting_groupUnknown                        < 2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for poisson family taken to be 1)

        Null deviance: 6785600  on 3105  degrees of freedom
    Residual deviance: 3329920  on 3081  degrees of freedom
    AIC: 3343449

    Number of Fisher Scoring iterations: 9

Looking at the poisson model results, we should first check if
overdispersion is present. If it is, we need to use a negative binomial
model. We can do a basic check of dividng the residual deviance by
degrees of freedom, which gives us around 1,081. This shows
overdispersion, so we do not choose the poisson model as our final
model.

``` r

model_data <- model_data %>%
  mutate(year_centered = year - mean(year, na.rm = TRUE))

# install.packages("glmmTMB")
nb_tmb <- glmmTMB::glmmTMB(
  illnesses ~ exposure_group + setting_group + year_centered + month,
  family = glmmTMB::nbinom2,
  data = model_data
)
summary(nb_tmb)
```

     Family: nbinom2  ( log )
    Formula:          illnesses ~ exposure_group + setting_group + year_centered +
        month
    Data: model_data

          AIC       BIC    logLik -2*log(L)  df.resid
      28132.5   28289.6  -14040.3   28080.5      3080


    Dispersion parameter for nbinom2 family (): 0.517

    Conditional model:
                                                Estimate Std. Error z value
    (Intercept)                                 5.673118   0.137708   41.20
    exposure_groupEnvironmental water          -0.667035   0.122069   -5.46
    exposure_groupMultiple exposure types      -0.836068   0.278020   -3.01
    exposure_groupTreated recreational water   -0.479043   0.071691   -6.68
    exposure_groupUndetermined water           -1.024056   0.129434   -7.91
    exposure_groupUntreated recreational water -0.421753   0.099107   -4.26
    setting_groupFood service                  -1.820684   0.176334  -10.33
    setting_groupHealthcare and institutional  -2.997119   0.127876  -23.44
    setting_groupLodging and recreation        -2.144796   0.100924  -21.25
    setting_groupOther or multiple settings    -1.619131   0.102262  -15.83
    setting_groupPrivate residence             -3.097577   0.145078  -21.35
    setting_groupSchool and childcare          -1.784979   0.175000  -10.20
    setting_groupUnknown                       -1.749756   0.150375  -11.64
    year_centered                              -0.052285   0.002327  -22.46
    monthFeb                                   -0.329693   0.163890   -2.01
    monthMar                                    1.564997   0.157967    9.91
    monthApr                                   -0.447361   0.149531   -2.99
    monthMay                                    0.008972   0.142226    0.06
    monthJun                                    0.525563   0.129922    4.05
    monthJul                                    0.319390   0.125938    2.54
    monthAug                                    0.051454   0.130150    0.40
    monthSep                                   -0.242265   0.148042   -1.64
    monthOct                                   -0.585635   0.161299   -3.63
    monthNov                                   -0.710165   0.165079   -4.30
    monthDec                                   -0.177170   0.171374   -1.03
                                               Pr(>|z|)
    (Intercept)                                 < 2e-16 ***
    exposure_groupEnvironmental water          4.64e-08 ***
    exposure_groupMultiple exposure types      0.002636 **
    exposure_groupTreated recreational water   2.36e-11 ***
    exposure_groupUndetermined water           2.54e-15 ***
    exposure_groupUntreated recreational water 2.09e-05 ***
    setting_groupFood service                   < 2e-16 ***
    setting_groupHealthcare and institutional   < 2e-16 ***
    setting_groupLodging and recreation         < 2e-16 ***
    setting_groupOther or multiple settings     < 2e-16 ***
    setting_groupPrivate residence              < 2e-16 ***
    setting_groupSchool and childcare           < 2e-16 ***
    setting_groupUnknown                        < 2e-16 ***
    year_centered                               < 2e-16 ***
    monthFeb                                   0.044254 *
    monthMar                                    < 2e-16 ***
    monthApr                                   0.002774 **
    monthMay                                   0.949701
    monthJun                                   5.23e-05 ***
    monthJul                                   0.011210 *
    monthAug                                   0.692589
    monthSep                                   0.101743
    monthOct                                   0.000283 ***
    monthNov                                   1.69e-05 ***
    monthDec                                   0.301220
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

The negative binomial model fits the data much better and taking
overdisperson into consideration.

Summarizing the model, we see an association between water type and
outbreak size. Compared with the reference exposure type of “drinking
water”, we see that every other group of water exposure type has fewer
expected illnesses per outbreak. For example, the untreated recreational
water type has an incidence rate of illness outbreak 0.66 times the
incidence rate of illness due to drinking water. While this may seem
contradictory at first, it’s important to keep the context in mind. For
example, a community drinking water system can expose hundreds of
thousands of people at once, whereas an untreated recreational water
center, such as a swimming pool, is less likely to expose individuals to
an illness. Additionally, there a few very large outbreaks in history
that may drive this direction of the relationship. In 1993, the
Milkwaukee outbreak is classified in the dataset as a drinking-water
outbreak, which can skew the relationship. Moreover, the incidence rate
of environmental water exposure is 0.51 times the incidence rate of
illness due to drinking water.

Looking at the other coefficients, we see that the incidence rate of
illness outbreak for a 1 year increase is 0.949 times the incidence rate
of the year prior, on average, holding all other covariates constant,
according to this data. In other words, there are about 5% fewer
expected illnesses per outbreak each year. From a public health
standpoint, this makes sense and can be explained by improvements in
public health practices over time, which include improvements in water
safety and general public awareness.

Looking at the specific setting of the outbreak, we see that all
settings have a much lower average incidence rate of illness outbreak
compared to the reference level of community and public settings. This
also makes sense, as even if there was an small “outbreak” of illness in
settings such as healthcare and private residences, the number of people
affected are much less than in a community area.

## Limitations

There are a few important limitations that need to be addressed. First,
the unit of analysis is the outbreak itself, not individuals who have or
got the illness. These results will thus compare outbreaks linked to
particular water exposure types, not about an individual’s risk of
illness in the outbreak. This is important when making public health
decisions against the results of this analysis. The severity of the
outbreak will also depend on how many people are exposed. If a community
pool was the source of the outbreak, then the number of people affected
would be a less than if a communal water supply (for example, an entire
city relies on 1 source of water).

Furthermore, the outbreaks reported in this dataset are those that were
detected and reported on a national level. There may be smaller
outbreaks that never made it into the data, so this is just an estimate.

Finally, there may be an issue with exposure classification in some
instances. In the dataset, there were 2 categories that were called
“undetermined” and “multiple exposure types” for water exposure type. We
are unable to determine where these water exposures come from and thus
makes the analysis more difficult in terms of public health conclusions
able to be drawn from this, as it becomes a missing data problem.

## Final Conclusions

In this analysis, I looked at waterborne disease outbreaks in the US and
wanted to investigate if there was a relationship between water exposure
type and outbreak. I adjusted for year, month, and setting. A negative
binomial model was used and found that on average, all types of water
exposure (environmental, treated recreational, untreated recreational,
multiple exposure, and undetermined exposures) had lower incidence rates
than compared to the reference exposure of drinking water.

From a public health perspective, this suggests that outbreaks related
to drinking water affect many more people per event than the other
exposure types measured in the dataset. This highlights the importance
and need for consistent monitoring, treatment, and response for drinking
water outbreaks. There is a higher need for prioritizing drinking water
safety as an important piece of disease prevention.

McClung, R. Paul, David M. Roth, Marissa Vigar, et al. 2017. “Waterborne
Disease Outbreaks Associated with Environmental and Undetermined
Exposures to Water — United States, 2013–2014.” *Morbidity and Mortality
Weekly Report* 66 (44): 1222–25.
<https://doi.org/10.15585/mmwr.mm6644a4>.
