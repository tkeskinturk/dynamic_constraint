
# - dynamic constraint ------------------------------------------------------- #
# - 2 | description ---------------------------------------------------------- #

### note: this script
###       (a) generates a balance table across treatment conditions,
###       (b) generates several plots to assess the distribution of outcomes,
###       (b) tests whether there are q-order effects in the control arms.

# ---------------------------------------------------------------------------- #

rm(list = ls()) # clean-up
pacman::p_load(
  survey,
  fixest,
  hrbrthemes,
  patchwork,
  modelsummary,
  gtsummary,
  tidyverse)
# --- helpers
my_oka <-
  c("#82B2C0",
    "#F6C7B3",
    "#eebd64")
us_oka <- 
  c("#013364",
    "#cbcaca",
    "#cc0000")
theme_set(theme_ipsum_rc(
  grid = "XY",
  axis_title_size = 12,
  plot_margin =
    margin(10, 10, 10, 10)
))
`%nin%` = Negate(`%in%`)

# --- data file
d <- readRDS("./data/output/dat.rds")

# ---------------------------------------------------------------------------- #
# PART 1: DESCRIPTIVES ------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

desc1 <- suppressWarnings(
  d |>
    mutate(
      ## looks cleaner in the table
      group = factor(group, labels = c("C", 
                                       "T1", 
                                       "T2", 
                                       "T3", 
                                       "T4"))
    ) |>
    tbl_summary(
      include = c(age, gender, race, educ, income, pid, pol, att, group),
      by = group,
      statistic = list(
        all_continuous() ~ "{mean}", 
        all_categorical() ~ "{p}%"),
      type = list(
        pol ~ "continuous", 
        att ~ "continuous"),
      digits = list(
        all_continuous() ~ 2, 
        all_categorical() ~ 1),
      label = list(
        age = "Age",
        gender = "Gender",
        race = "Race",
        educ = "Educational Attainment",
        income = "Income ($)",
        pid = "Party Identification",
        att = "Political Attention",
        pol = "Ideological Identification"
      )
    )) |>
  modify_footnote(all_stat_cols() ~ NA) |>
  modify_header(all_stat_cols() ~ "**{level}**\nN = {n}")

saveRDS(desc1, file = "./output/descA.rds")

# ---------------------------------------------------------------------------- #
# PART 2: THE DISTRIBUTIONS OF OUTCOMES -------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- look-ups
lookup <- tibble(
  vars = c(
    "q1_1",
    "q1_2",
    "q1_3",
    "q2_1",
    "q2_2",
    "q2_3",
    "q3_1",
    "q3_2",
    "q3_3",
    "q3_4",
    "q3_5",
    "q3_6"
  ),
  labs = c(
    ## inequality
    "The Rise in Income Inequality",
    "Too Much Inequality in the U.S.",
    "Poverty Due to Lack of Effort",
    ## mobilities
    "The Chances for Social Mobility",
    "Being Successful in the U.S.",
    "The Influence of Parents on SES",
    ## preferences
    "Redistribution via Government",
    "Poverty Alleviation via Government",
    "Progressive Tax on High Income",
    "Government Social Mobility Programs",
    "Pre-K and Subsidized Childcare",
    "Inheritance Tax for Wealth Transfer"
  ),
  tops = c(
    rep("Inequality", 3),
    rep("Social Mobility", 3),
    rep("Preferences", 6)
  )
)

# --- plot 1
d |>
  select(q1_1, q1_2, q1_3, q2_1, q2_2, q2_3) |>
  pivot_longer(everything()) |>
  ## add pretty names
  left_join(lookup, by = c("name" = "vars")) |>
  mutate(value = factor(
    value,
    levels = c(0, 0.25, 0.5, 0.75, 1),
    labels = c("Low/Disagree", "2", "3", "4", "High/Agree")
  )) |>
  ## put an ordering
  mutate(labs = factor(
    labs,
    levels = c(
      ## inequality
      "The Rise in Income Inequality",
      "Too Much Inequality in the U.S.",
      "Poverty Due to Lack of Effort",
      ## mobilities
      "The Chances for Social Mobility",
      "Being Successful in the U.S.",
      "The Influence of Parents on SES"
    )
  )) |> 
  ggplot(aes(x = value)) +
  geom_bar(aes(fill = tops)) +
  facet_wrap(tops ~ labs, scales = "free_x") +
  scale_fill_manual(values = my_oka[1:2]) +
  theme(legend.position = "none") +
  labs(x = "Value",
       y = "Count")
ggsave(
  "output/suppsA.png",
  w = 12,
  h = 6,
  units = "in",
  bg = "white",
  dpi = 500
)

# --- plot 2
d |>
  select(q3_1, q3_2, q3_3, q3_4, q3_5, q3_6) |>
  pivot_longer(everything()) |>
  ## add pretty names
  left_join(lookup, by = c("name" = "vars")) |>
  mutate(value = factor(
    value,
    levels = c(unique(d$q3_1)),
    labels = c("Low/Disagree", "2", "3", "4", "5", "6", "High/Agree")
  )) |>
  ## put an ordering
  mutate(labs = factor(
    labs,
    levels = c(
      "Redistribution via Government",
      "Poverty Alleviation via Government",
      "Progressive Tax on High Income",
      "Government Social Mobility Programs",
      "Pre-K and Subsidized Childcare",
      "Inheritance Tax for Wealth Transfer"
    )
  )) |> 
  ggplot(aes(x = value)) +
  geom_bar(fill = my_oka[1]) +
  facet_wrap(~ labs, scales = "free_x") +
  theme(legend.position = "none") +
  labs(x = "Value",
       y = "Count")
ggsave(
  "output/suppsB.png",
  w = 15,
  h = 6,
  units = "in",
  bg = "white",
  dpi = 500
)

# ---------------------------------------------------------------------------- #
# PART 3: ORDER EFFECTS ------------------------------------------------------ #
# ---------------------------------------------------------------------------- #

notes <- 
  "\\footnotesize \\textit{Notes}: 
  OLS estimates of order effects within the control group.
  Model 1 analyzes the rise in income inequality. 
  Model 2 analyzes too much inequality in the U.S. 
  Model 3 analyzes poverty due to lack of effort. 
  Model 4 analyzes the chances for social mobility. 
  Model 5 analyzes being successful in the U.S. 
  Model 6 analyzes the influence of parents on SES. 
  Robust standard errors in parantheses."

d_control <- d |> ## prepare the subset of the data
  filter(q_order != "Baseline") |>
  mutate(q_order = fct_drop(q_order, only = "Baseline"))

desc2 <- modelsummary(
  models = list(
    `(1)` = feols(q1_1 ~ q_order, 
                  data = d_control, 
                  vcov = "HC1"),
    `(2)` = feols(q1_2 ~ q_order, 
                  data = d_control, 
                  vcov = "HC1"),
    `(3)` = feols(q1_3 ~ q_order, 
                  data = d_control, 
                  vcov = "HC1"),
    `(4)` = feols(q2_1 ~ q_order, 
                  data = d_control, 
                  vcov = "HC1"),
    `(5)` = feols(q2_2 ~ q_order, 
                  data = d_control, 
                  vcov = "HC1"),
    `(6)` = feols(q2_3 ~ q_order, 
                  data = d_control, 
                  vcov = "HC1")
  ),
  coef_map = c(
    "q_orderOrder 2" = "Order"
  ),
  fmt = 2,
  gof_map =
    list(
      list(
        "raw" = "nobs",
        "clean" = "N",
        "fmt" = 0
      ),
      list(
        "raw" = "r.squared",
        "clean" = "R2",
        "fmt" = 2
      )
    ),
  escape = FALSE,
  output = "tinytable",
  notes = list(notes),
  width = c(.4, rep(.1, 6))
)

saveRDS(desc2, file = "./output/descB.rds")

# ---------------------------------------------------------------------------- #
