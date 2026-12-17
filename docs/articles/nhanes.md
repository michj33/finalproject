# NHANES Dataset: Is short sleep duration associated with depressive symptoms among US adults?

``` r

# Setup
library(NHANES)
library(knitr)
library(tidyverse)
```

    ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ✔ ggplot2   4.0.4     ✔ tibble    3.3.1
    ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ✔ purrr     1.2.2
    ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ✖ dplyr::filter() masks stats::filter()
    ✖ dplyr::lag()    masks stats::lag()
    ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r

library(gtsummary)
library(VGAM)
```

    Loading required package: stats4
    Loading required package: splines

## Introduction

### Objectives

The main objective is to answer the research question: is short sleep
duration associated with depressive symptoms among US adults?

We can set a few objectives for this analysis: first, our primary
objective is to estimate the association between self-reported sleep
duration (our exposure) and the number of days in a depressed mood in
the last 2 weeks, among US adults 18 years or older. Secondary
objectives can include seeing what kind of relationship this is, if
there is one. For example, it could be linear on the log-odds scale or
nonlinear. In the literature, there is prior work done that reports
there is a non-linear response, with both short and long sleep linked to
depressive symptoms \[@owususleep\]. Another secondary objective could
be looking and deciding what covariates act as confounders.

## Data Provenance

The NHANES data come from the NHANES survey that uses survey data from
2009-2010 and 2011-2012. The unit of analysis is the individual
participant and we will restrict the age to greater than or equal to 18
years old. Our main exposure is the variable “SleepHrsNight”, which is a
self reported usual hours of sleep on weeknights, ranging from 2 to 12
hours. The outcome variable is “Depressed”, which is the self-reported
number of days in the past 2 weeks that an individual was feeling
depressed. It is a categorical variable, in which “none” is 0 days,
“several” is between 1 and 7 days, and “most” is considered greater than
8 days.

Before any data exploration, potential confounders could be age, gender,
education, if someone is physically active ‘PhysActive’, the number of
days someone is physically active ‘PhysActiveDays’, if someone is a
smoker ‘Smoke100’ (codes the same response as if someone is a smoker or
nonsmoker), and the number of TV an individual watches in a day
‘TVHrsDay’.

### Variable preparation

``` r

raw <- NHANES::NHANES

prep <- function(d) {
  d |>
    filter(Age >= 18) |>
    transmute(
      ID,
      age   = Age,
      sex   = Gender,
      race  = Race1,
      educ  = Education,
      income10k = HHIncomeMid / 10000,
      physact   = PhysActive,
      physdays  = if_else(physact == "No", 0, as.numeric(PhysActiveDays)),
      smoke = Smoke100,
      tv    = TVHrsDay,
      sleep = SleepHrsNight,
      dep_raw = Depressed,
      dep = factor(
        case_when(is.na(dep_raw)         ~ NA_character_,
                  dep_raw == "None"      ~ "None",
                  dep_raw == "Several"   ~ "Several",
                  TRUE                   ~ "Most"),
        levels = c("None", "Several", "Most"), ordered = TRUE),
      any_dep = as.integer(dep != "None"),
      sleep_cat = cut(sleep, breaks = c(-Inf, 5, 6, 8, Inf),
                      labels = c("<=5 h", "6 h", "7-8 h", ">=9 h")) |>
                  fct_relevel("7-8 h"),
      across(any_of(c("WTMEC2YR", "SDMVSTRA", "SDMVPSU")))
    ) |>
    select(-dep_raw)
}

dat <- prep(raw)
```

    The ages are restricted to be greater than or equal to 18 years old, as it defines the target population of US adults. I kept depression as an ordered factor, where None < Several < Most. This factoring preserves order and sets it up if we want to use a proportional odds model. The sleep categories are set up to be less than or equal to 5 hours, 6, 7-8 hours (which serves as the reference category), and greater than 9 hours. This also follows the structure in [@owususleep], so we follow the literature. For the physical days active, for any response equal to "no", the numerical data point was set to 0. The days variable is only defined for the physically active; leaving it `NA` would create another missingness issue. Income is prepared to be a continuous variable.

    # Exploratory Data Analysis

    We can look to see in general, how much missing data we are dealing with in the dataset.


    ::: {.cell}

    ```{.r .cell-code}
    primary_vars <- c("sleep", "dep", "age", "sex", "race", "educ", "income10k", "physact", "smoke")

    n_all   <- nrow(raw)
    n_adult <- nrow(dat)
    n_sleep <- sum(!is.na(dat$sleep))
    n_both  <- sum(complete.cases(dat[, c("sleep", "dep")]))
    n_cc    <- sum(complete.cases(dat[, primary_vars]))

    tibble(
      step = c("All NHANES records", "Adults (age >= 18)", "...with non-missing sleep",
               "...and non-missing depression", "...and non-missing covariates (analytic sample)"),
      n = c(n_all, n_adult, n_sleep, n_both, n_cc)
    ) |> mutate(dropped = lag(n) - n) |> kable(caption = "Participant flow")

| step                                          |     n | dropped |
|:----------------------------------------------|------:|--------:|
| All NHANES records                            | 10000 |      NA |
| Adults (age \>= 18)                           |  7481 |    2519 |
| …with non-missing sleep                       |  7464 |      17 |
| …and non-missing depression                   |  6660 |     804 |
| …and non-missing covariates (analytic sample) |  5948 |     712 |

Participant flow {.table .caption-top}

``` r

dat |>
  summarise(across(everything(), ~ sum(is.na(.)))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "n_missing") |>
  mutate(pct_missing = round(100 * n_missing / n_adult, 1)) |>
  arrange(desc(n_missing)) |>
  kable(caption = "Missing values among adults")
```

| variable  | n_missing | pct_missing |
|:----------|----------:|------------:|
| tv        |      3776 |        50.5 |
| physdays  |      1065 |        14.2 |
| dep       |       808 |        10.8 |
| any_dep   |       808 |        10.8 |
| income10k |       643 |         8.6 |
| educ      |       260 |         3.5 |
| smoke     |       246 |         3.3 |
| sleep     |        17 |         0.2 |
| sleep_cat |        17 |         0.2 |
| ID        |         0 |         0.0 |
| age       |         0 |         0.0 |
| sex       |         0 |         0.0 |
| race      |         0 |         0.0 |
| physact   |         0 |         0.0 |

Missing values among adults {.table .caption-top}

:::

Complete-case regression is unbiased if missingness depends on the
covariates in the model but not on the outcome after conditioning on
them (a form of MAR), so MCAR is not required. This assumption cannot be
tested directly. I can check whether missingness is related to observed
characteristics, which rules out MCAR but not MNAR.

``` r

dat <- dat |> mutate(incomplete = !complete.cases(dat[, primary_vars]))

dat |>
  select(incomplete, age, sex, race, income10k, physact) |>
  tbl_summary(by = incomplete, missing = "no",
              statistic = list(all_continuous() ~ "{mean} ({sd})")) |>
  add_p() |>
  modify_caption("Adults with complete vs. incomplete data on the primary variables")
```

[TABLE]

Adults with complete vs. incomplete data on the primary variables
{.table .gt_table .caption-top quarto-bootstrap="false"}

If these groups differ (they very likely do, because the oldest and
youngest adults are under-represented in the complete cases), MCAR is
implausible and the complete-case estimate rests on MAR given the
covariates.

To visualize the data better, I created a table 1. This can help us with
better intuition when we build our regression model.

``` r

cc <- dat |> drop_na(all_of(primary_vars))
cc |>
  select(dep, sleep, sleep_cat, age, sex, race, educ, income10k, physact, smoke) |>
  tbl_summary(
    by = dep,
    label = list(sleep ~ "Sleep (h/night)", sleep_cat ~ "Sleep category", age ~ "Age (y)",
                 sex ~ "Sex", race ~ "Race/ethnicity", educ ~ "Education",
                 income10k ~ "Household income ($10k)", physact ~ "Physically active",
                 smoke ~ "Smoked >=100 cigarettes"),
    statistic = list(all_continuous() ~ "{mean} ({sd}); median {median}"),
    digits = all_continuous() ~ 1
  ) |>
  add_overall() |>
  add_p() |>
  modify_caption("Table 1. Characteristics by days depressed in past 2 weeks")
```

[TABLE]

Table 1. Characteristics by days depressed in past 2 weeks {.table
.gt_table .caption-top style="width:100%;" quarto-bootstrap="false"}

I can also look more closely at the sleep outcome for a better idea when
modeling.

``` r

cc |>
  summarise(n = n(), mean = mean(sleep), sd = sd(sleep), min = min(sleep),
            q1 = quantile(sleep, .25), median = median(sleep), q3 = quantile(sleep, .75),
            max = max(sleep)) |>
  kable(digits = 2, caption = "Exposure: hours of sleep per night")
```

|    n | mean |   sd | min |  q1 | median |  q3 | max |
|-----:|-----:|-----:|----:|----:|-------:|----:|----:|
| 5948 |  6.9 | 1.33 |   2 |   6 |      7 |   8 |  12 |

Exposure: hours of sleep per night {.table .caption-top}

``` r

cc |> count(dep) |> mutate(pct = round(100 * n / sum(n), 1)) |>
  kable(caption = "Outcome distribution")
```

| dep     |    n | pct |
|:--------|-----:|----:|
| None    | 4699 |  79 |
| Several |  890 |  15 |
| Most    |  359 |   6 |

Outcome distribution {.table .caption-top}

I also created some graphs to visualize these differences.

``` r

library(patchwork)

p1 <- ggplot(cc, aes(sleep)) +
  geom_histogram(binwidth = 1, boundary = 0.5, fill = "steelblue", colour = "white") +
  labs(x = "Sleep (h/night)", y = "Count", title = "A. Sleep duration")

p2 <- cc |>
  group_by(sleep) |>
  summarise(n = n(), p = mean(any_dep), se = sqrt(p * (1 - p) / n), .groups = "drop") |>
  ggplot(aes(sleep, p)) +
  geom_pointrange(aes(ymin = pmax(0, p - 1.96 * se), ymax = pmin(1, p + 1.96 * se), size = n),
                  show.legend = FALSE) +
  geom_smooth(method = "loess", se = FALSE, colour = "firebrick", linewidth = .6, formula = y ~ x) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Sleep (h/night)", y = "Pr(any depressed days)", title = "B. Crude risk by hour")

p3 <- cc |>
  count(sleep_cat, dep) |>
  group_by(sleep_cat) |>
  mutate(p = n / sum(n)) |>
  ggplot(aes(sleep_cat, p, fill = dep)) +
  geom_col() +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Blues") +
  labs(x = "Sleep category", y = "Proportion", fill = "Days depressed",
       title = "C. Outcome mix by sleep category")

(p1 | p2) / p3
```

![](nhanes_files/figure-html/fig-eda-1.png)

Figure 1: Distribution of sleep duration, and the crude association
between sleep and depressive symptoms.

Looking at the graphs, the sleep distribution is concentrated as
expected, near 6-8 hours per night. However, there are a few data points
that seem like they could be outliers, such as near the tails of 12.5
hours and 2 hours. Also breaking down the outcome by sleep category,
this could give us an idea of which how many days depressed is
associated with a certain sleep hour category.

``` r

cc |>
  mutate(income_q = ntile(income10k, 4) |> factor(labels = c("Q1 (lowest)", "Q2", "Q3", "Q4"))) |>
  pivot_longer(c(sex, race, educ, physact, smoke, income_q), names_to = "var", values_to = "level") |>
  ggplot(aes(level, sleep)) +
  geom_boxplot(fill = "grey90", outlier.size = .5) +
  facet_wrap(~ var, scales = "free_x") +
  theme(axis.text.x = element_text(angle = 35, hjust = 1)) +
  labs(x = NULL, y = "Sleep (h/night)")
```

![](nhanes_files/figure-html/fig-covar-1.png)

Figure 2: Sleep duration by candidate confounders.

Roughly across the primary covariates, we see that the distribution is
fairly similar.

## Modeling

I used a proportional-odds logistic regression model to model the
various levels of outcomes of depression.

Let $`Y_i \in \{1, 2, 3\}`$ = {None, Several, Most} be the ordered
outcome for person $`i`$, and let \$X\_{i1} = \$ sleep (h/night), with
$`X_{i2}`$ is age (years), $`X_{i3}`$ is sex (male is the reference
level), $`X_{i4}`$ to $`X_{i7}`$ are the races (with black as the
reference), $`X_{i8}`$ to $`X_{i11}`$ are the education levels, with
“8th grade or less” being the reference level, $`X_{i12}`$ is income,
$`X_{i13}`$ is an indicator variable of physical activity and
$`X_{i14}`$ is an indicator variable of smoking.

- $`P(Y_i \ge k)`$ is the cumulative probability of being in category
  $`k`$ or higher.
- $`\dfrac{P(Y_i \ge k)}{P(Y_i < k)}`$ is the cumulative odds of
  category $`\ge k`$ versus $`< k`$. In this model, we choose that a cut
  point of k = 2 (several or most vs. none). We use the logit link, so
  the log cumulative odds is linear in the predictors:

``` math
\begin{aligned}
\log\frac{P(Y_i \in \{\text{Several},\text{Most}\})}{P(Y_i = \text{None})}
 &= \beta_{(2),0} + \beta_1 X_{i1} + \beta_2 X_{i2} + \beta_3 X_{i3} + \beta_4 X_{i4} + \beta_5 X_{i5} \\
 &\quad + \beta_6 X_{i6} + \beta_7 X_{i7} + \beta_8 X_{i8} + \beta_9 X_{i9} + \beta_{10} X_{i10} \\
 &\quad + \beta_{11} X_{i11} + \beta_{12} X_{i12} + \beta_{13} X_{i13} + \beta_{14} X_{i14}
\end{aligned}
```
Model selection was performed using a backward stepwise approach using
AIC. The initial model included all main effects plus any interaction
term between sleep duration and each covariate. Interactions were then
removed when their removal resulted in a lower AIC. The final model was
selected because it had the lowest AIC relative to the initial full
model.

``` r

model <- vglm(
  dep ~ sleep + age + sex + race + educ + income10k +
    physact + smoke +
    sleep:educ + sleep:income10k,
  cumulative(parallel = TRUE, reverse = TRUE),
  data = cc
)
summary(model)
```

    Call:
    vglm(formula = dep ~ sleep + age + sex + race + educ + income10k +
        physact + smoke + sleep:educ + sleep:income10k, family = cumulative(parallel = TRUE,
        reverse = TRUE), data = cc)

    Coefficients:
                              Estimate Std. Error z value Pr(>|z|)
    (Intercept):1             1.088975   0.609917   1.785 0.074189 .
    (Intercept):2            -0.403912   0.610185  -0.662 0.508003
    sleep                    -0.192749   0.085805  -2.246 0.024680 *
    age                      -0.006823   0.002018  -3.382 0.000721 ***
    sexmale                  -0.468685   0.066998  -6.996 2.64e-12 ***
    raceHispanic              0.354188   0.161073   2.199 0.027883 *
    raceMexican               0.254377   0.148988   1.707 0.087755 .
    raceWhite                -0.012830   0.106513  -0.120 0.904127
    raceOther                -0.069177   0.162912  -0.425 0.671107
    educ9 - 11th Grade        0.183315   0.675472   0.271 0.786092
    educHigh School          -1.064587   0.650733  -1.636 0.101844
    educSome College         -1.153480   0.636125  -1.813 0.069787 .
    educCollege Grad         -2.187541   0.713327  -3.067 0.002165 **
    income10k                 0.101216   0.056842   1.781 0.074971 .
    physactYes               -0.343646   0.069937  -4.914 8.94e-07 ***
    smokeYes                  0.406316   0.068377   5.942 2.81e-09 ***
    sleep:educ9 - 11th Grade -0.004641   0.099328  -0.047 0.962730
    sleep:educHigh School     0.147497   0.095314   1.547 0.121747
    sleep:educSome College    0.161491   0.092550   1.745 0.081003 .
    sleep:educCollege Grad    0.306502   0.103341   2.966 0.003018 **
    sleep:income10k          -0.030218   0.008307  -3.638 0.000275 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Names of linear predictors: logitlink(P[Y>=2]), logitlink(P[Y>=3])

    Residual deviance: 7208.568 on 11875 degrees of freedom

    Log-likelihood: -3604.284 on 11875 degrees of freedom

    Number of Fisher scoring iterations: 5


    Exponentiated coefficients:
                       sleep                      age                  sexmale
                   0.8246889                0.9932002                0.6258247
                raceHispanic              raceMexican                raceWhite
                   1.4250232                1.2896584                0.9872524
                   raceOther       educ9 - 11th Grade          educHigh School
                   0.9331612                1.2011933                0.3448704
            educSome College         educCollege Grad                income10k
                   0.3155368                0.1121923                1.1065151
                  physactYes                 smokeYes sleep:educ9 - 11th Grade
                   0.7091801                1.5012775                0.9953694
       sleep:educHigh School   sleep:educSome College   sleep:educCollege Grad
                   1.1589295                1.1752614                1.3586640
             sleep:income10k
                   0.9702342 

## Results

This analysis includes about 5,948 US adults and I fit an ordinal model
adjusted for age, sex, race, education, household income, physical
activity, and smoking. I included 2 interactions: sleep/education and
sleep/income. The sleep coefficient is -0.193, which is the log odds
ratio. The cumulative odds ratio is 0.82, meaning that for the baseline
level (8th grade or less education, zero income, male, and African
American), each additional hour of sleep is associated with 18% lower
odds of being in a higher depression category. The estimated cumulative
odds ratio of being in a higher depression category (Several or Most
vs. None, and Most vs. None or Several) for those with 1 more hour of
sleep vs. their current level is 0.82, on average, holding all other
covariates fixed, according to the sample data.

Additionally, shorter sleep was associated with higher odds of more days
depressed, which is the main effect I studied. The size of this
assocation differs by education and income, with a weaker association
among college graduates and a slightly stronger association at higher
household incomes, which was interesting to look out. This indicates
that potentially, sleep-related depressive risk may be larger in some
groups which could be relevant for priotizing certtian resources or
outreach programs. Education and income are both related to work
schedules, job strain, and/or housing conditions. These conditions
affect both sleep and mental health, so the stronger association may
reflect those shared factors rather than just sleep itself.

## Limitations

There are a few limitations that should be addressed. First, the data by
design was a survey and thus is susceptible to its own biases, such as
volunteer bias. The data can only show an association and is not a
causal study. There is also a concern that depression can shorten sleep
and as such, there may be a bidirectionality of this relationship. Since
the data is a survey, it is also self-reported and may not be entirely
scientifically accurate.

There are other confounding issues that would need to be further
addressed by more detailed data collection. For example, individuals may
have past history of mental health disorders or other disorders
coinciding with depression. They may have sleep disorders or
alochol/drug use that also affect sleep and mental health state.

Finally, missing data is an issue that needs to be stated. Education was
only collected for adults 20 and older in the NHANES data collection, so
other individuals were censored for this covariate. Potential further
steps to address this are multiple imputation or using survey weights to
offset the missingness of some individuals.

## Final Conclusions

Despite the limitations, this study has many strengths important to the
public health field. First, it uses nationally sourced data, which uses
standardized interviews and exams. This can support a broad
generalization of results to US adults, as the study sample is likely
unbiased. It is also a fairly large sample, which gives precise
estimates for the main association that I wanted to study.

The ordinal model also gives us power to draw important conclusions, as
treating days of depressed mood in an ordered category keeps more
information, rather than just collapsing it into a binary yes or no
variable. Potential confounders were also looked at separately from this
analysis using both classical and operational definitions to ensure the
model’s validity.

Insufficient sleep and depression are both common and costly public
health issues. Understanding whether or how closely they are linked
across the adult population in the US can provide public health programs
with more information on strategies and information for prevention
efforts.
