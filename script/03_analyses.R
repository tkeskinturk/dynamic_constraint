
# - dynamic constraint ------------------------------------------------------- #
# - 3 | analyses ------------------------------------------------------------- #

### note: this script
###       (a) analyzes the effects of treatments on target and focal beliefs,
###       (b) analyzes the effects of treatments on belief --> preference.

# ---------------------------------------------------------------------------- #

rm(list = ls()) # clean-up

pacman::p_load(
  fixest,
  psych,
  hrbrthemes,
  patchwork,
  tidyverse,
  modelsummary)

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

# ---------------------------------------------------------------------------- #
# PART 1: PREPS -------------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- datafile
d <- readRDS("./data/output/dat.rds")

# --- data arm
ineq <- c("Control", 
          "Inequality", 
          "Inequality + Cue")
mobl <- c("Control", 
          "Mobility", 
          "Mobility + Cue")
d_ineq <- d |>
  filter(group %in% ineq) |>
  mutate(group = factor(group, levels = ineq))
d_mobl <- d |>
  filter(group %in% mobl) |>
  mutate(group = factor(group, levels = mobl))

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

# ---------------------------------------------------------------------------- #
# PART 2: BELIEFS ------------------------------------------------------------ #
# ---------------------------------------------------------------------------- #

# --- models
m_ineq <- feols(
  c(q1_1,
    q1_2,
    q1_3,
    q2_1,
    q2_2,
    q2_3) ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_ineq |> 
    ## standardize the outcomes
    mutate(across(c(q1_1,
                    q1_2,
                    q1_3,
                    q2_1,
                    q2_2,
                    q2_3), ~ as.numeric(scale(.x)))),
  vcov = "HC1" ## robust errors
)
m_mobl <- feols(
  c(q1_1,
    q1_2,
    q1_3,
    q2_1,
    q2_2,
    q2_3) ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_mobl |> 
    ## standardize the outcomes
    mutate(across(c(q1_1,
                    q1_2,
                    q1_3,
                    q2_1,
                    q2_2,
                    q2_3), ~ as.numeric(scale(.x)))),
  vcov = "HC1" ## robust errors
)

# --- coefficients
m_coef <- bind_rows(
  imap_dfr(m_ineq, ~ {
    broom::tidy(
      .x,
      conf.int = TRUE,
      ## adjust confidence intervals for multiple tests
      conf.level = 1 - 0.05 / 6
    ) |>
      mutate(model = .y, dv = as.character(formula(.x)[[2]]))
  }) |>
    mutate(sample = "Inequality"),
  imap_dfr(m_mobl, ~ {
    broom::tidy(
      .x,
      conf.int = TRUE,
      ## adjust confidence intervals for multiple tests
      conf.level = 1 - 0.05 / 6
    ) |>
      mutate(model = .y, dv = as.character(formula(.x)[[2]]))
  }) |>
    mutate(sample = "Social Mobility")) |>
  ## drop intercepts
  filter(
    term %in% c(
      "groupInequality",
      "groupInequality + Cue",
      "groupMobility",
      "groupMobility + Cue"
    )
  ) |> 
  ## add a cue term for condition
  mutate(cue = if_else(
    str_detect(term, pattern = "Cue") == TRUE, 
    "Cue", 
    "No Cue"
  )) |>
  mutate(cue = factor(cue, levels = c(
    "No Cue", 
    "Cue"))) |> 
  ## select vars; add lo + hi
  select(sample,
         dv,
         cue,
         estimate,
         std.error,
         p.value,
         lo = conf.low,
         hi = conf.high) |>
  left_join(lookup, by = c("dv" = "vars")) |> 
  ## classify question conditions
  mutate(
    target = if_else(sample == tops, 
                     "Focal", 
                     "Peripheral"),
    target = factor(target, levels = c(
      "Focal", 
      "Peripheral"))
  ) |> 
  ## organize the question ordering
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
  ))

# --- draw

## plot 1
p1 <- m_coef |>
  filter(sample == "Inequality") |>
  ggplot(aes(
    y = fct_rev(labs),
    x = estimate,
    xmin = lo,
    xmax = hi,
    col = target
  )) +
  facet_grid(target ~ cue, scales = "free") +
  geom_vline(xintercept = 0,
             linetype = "dashed",
             linewidth = 0.3) +
  geom_linerange(linewidth = 2, alpha = 0.75) +
  scale_color_manual(values = my_oka[1:2]) +
  geom_point(col = "black") +
  theme(legend.position = "none") +
  labs(x = "", 
       y = "", 
       title = "Inequality Treatment") +
  scale_x_continuous(limits = c(-0.2, 0.9),
                     breaks = c(-0.2, 0, 0.2, 0.4, 0.6, 0.8))

## plot 2
p2 <- m_coef |>
  filter(sample == "Social Mobility") |>
  mutate(target = fct_rev(target)) |> 
  ggplot(aes(
    y = fct_rev(labs),
    x = estimate,
    xmin = lo,
    xmax = hi,
    col = target
  )) +
  facet_grid(target ~ cue, scales = "free") +
  geom_vline(xintercept = 0,
             linetype = "dashed",
             linewidth = 0.3) +
  geom_linerange(linewidth = 2, alpha = 0.75) +
  scale_color_manual(values = my_oka[2:1]) +
  geom_point(col = "black") +
  theme(legend.position = "none") +
  labs(x = "Standardized Estimate", 
       y = "", 
       title = "Social Mobility Treatment") +
  scale_x_continuous(limits = c(-0.2, 0.9),
                     breaks = c(-0.2, 0, 0.2, 0.4, 0.6, 0.8))

## draw together
p1 + p2 + plot_layout(axes = "collect")
ggsave(
  "output/mainA.png",
  w = 13,
  h =  5,
  units = "in",
  bg = "white",
  dpi = 500
)

rm(m_ineq, m_mobl, m_coef, p1, p2) # clean-up

# ---------------------------------------------------------------------------- #
# PART 3: PREFERENCES -------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- construct the scale

## alpha values
pref_I <- psych::alpha(
  d_ineq[, c("q3_1",
             "q3_2",
             "q3_3",
             "q3_4",
             "q3_5",
             "q3_6")]
) # ~ a raw alpha score of 0.88
pref_M <- psych::alpha(
  d_mobl[, c("q3_1",
             "q3_2",
             "q3_3",
             "q3_4",
             "q3_5",
             "q3_6")]
) # ~ a raw alpha score of 0.89

## append with the data
d_ineq$pref <- pref_I$scores
d_mobl$pref <- pref_M$scores

## standardized values
d_ineq <- d_ineq |> 
  mutate(pref = as.numeric(scale(pref)))
d_mobl <- d_mobl |> 
  mutate(pref = as.numeric(scale(pref)))

# --- models
m_ineq0 <- feols(
  pref ~ q1_1 +
    age + gender + race + educ + income + pid + att + pol,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
m_ineq1 <- feols(
  pref ~
    age + gender + race + educ + income + pid + att + pol |
    q1_1 ~ group,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
m_mobl0 <- feols(
  pref ~ q2_1 +
    age + gender + race + educ + income + pid + att + pol,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
m_mobl1 <- feols(
  pref ~
    age + gender + race + educ + income + pid + att + pol |
    q2_1 ~ group,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)

# --- coefficients
m_coef <- bind_rows(
  broom::tidy(m_ineq0) |> 
    filter(term == "q1_1") |> 
    mutate(sample = "Inequality",
           form = "OLS"),
  broom::tidy(m_ineq1) |> 
    filter(term == "fit_q1_1") |> 
    mutate(sample = "Inequality",
           form = "IV"),
  broom::tidy(m_mobl0) |> 
    filter(term == "q2_1") |> 
    mutate(sample = "Mobility",
           form = "OLS"),
  broom::tidy(m_mobl1) |> 
    filter(term == "fit_q2_1") |> 
    mutate(sample = "Mobility",
           form = "IV")) |> 
  ## select vars; add lo + hi
  select(sample, form, estimate, std.error) |> 
  mutate(lo = estimate - 1.96 * std.error,
         hi = estimate + 1.96 * std.error)

# --- draw
m_coef |>
  mutate(form = factor(form, levels = c("OLS", "IV"))) |>
  ggplot(aes(
    x = form,
    y = estimate,
    ymin = lo,
    ymax = hi,
    col = form
  )) +
  facet_wrap( ~ sample) +
  geom_hline(yintercept = 0,
             linetype = "dashed",
             linewidth = 0.3) +
  geom_linerange(linewidth = 2, alpha = 0.75) +
  scale_color_manual(values = my_oka[1:2]) +
  geom_point(col = "black") +
  scale_y_continuous(limits = c(-0.75, 1.25)) +
  theme(legend.position = "none") +
  labs(y = "The Estimates", x = "")
ggsave(
  "output/mainB.png",
  w = 8,
  h = 3,
  units = "in",
  bg = "white",
  dpi = 500
)

rm(m_ineq0, m_ineq1, m_mobl0, m_mobl1, m_coef) # clean-up

# ---------------------------------------------------------------------------- #
