
# - dynamic constraint ------------------------------------------------------- #
# - 1 | clean-up ------------------------------------------------------------- #

### note: this script
###       (a) loads `Qualtrics` data, collected in April 2025 from `Prolific,`
###       (b) cleans-up the dataframe for further study.

# ---------------------------------------------------------------------------- #

rm(list = ls()) # clean-up
pacman::p_load(
  haven,
  janitor,
  stringr,
  tidyverse)
`%nin%` = Negate(`%in%`)

# --- data file
d <- read_sav("./data/source_files/dat.sav")

# ---------------------------------------------------------------------------- #
# PART 1: QUALITY CHECKS ----------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- step 1: flag
d <- d |> ## start with a datafile with 2,550 rows.
  mutate(
    quality_flag = case_when(
      ## a score of less than 0.5 = a likely bot
      Q_RecaptchaScore < 0.5 ~ 1,
      ## a score of 75 or more means it's likely a duplicate
      Q_RelevantIDDuplicate == "true" ~ 1,
      ## a score of 30 or more means it's likely a bot
      Q_RelevantIDFraudScore >= 30 ~ 1,
      ## pre-registered attention check question
      attention_check == 1 ~ 1,
      ## pre-registered difference in age checks
      age_difference %nin% c("0", "1")  ~ 1,
      TRUE ~ 0
    )
  ) ## this flags 114 unique respondents (4.5% of the data)

# --- step 2: analyze
lm(q1_1 ~ Group * quality_flag, data = d)
lm(q2_1 ~ Group * quality_flag, data = d)
## these responses do not generate meaningful differences
## as to how treatment conditions relate to the outcomes.

# --- step 3: purify
d <- d |> filter(quality_flag == 0) # final N = 2,436

# ---------------------------------------------------------------------------- #
# PART 2: SUBSET ------------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

d <- d |>
  ## clean-up
  janitor::clean_names() |>
  ## collect vars
  select(
    time = end_date, # take end date as time
    duration = duration_in_seconds,
    group,
    q_order,
    q1_1,
    q1_2,
    q1_3,
    q2_1,
    q2_2,
    q2_3,
    q3_1,
    q3_2,
    q3_3,
    q3_4,
    q3_5,
    q3_6,
    oe_1,
    oe_2,
    age,
    gender,
    race,
    educ,
    income,
    pid = partyid,
    att = attention,
    pol = polviews
  ) ## I am dropping knowledge questions as % answering correct was very high.

# ---------------------------------------------------------------------------- #
# PART 3: WRANGLING ---------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- clean-up
d <- d |>
  ## zap labels
  haven::zap_labels() |> 
  ## demographics
  mutate(
    gender = case_match(
      gender,
      9 ~ "Male", 
      10 ~ "Female",
      .default = "Female" ## collapse these categories
    ),
    gender = factor(
      gender,
      levels = c("Male", "Female")
    ),
    race = case_match(
      race,
      9 ~ "White",
      10 ~ "Black",
      11 ~ "Hispanic",
      .default = "Other"
    ),
    race = factor(
      race,
      levels = c("White",
                 "Black",
                 "Hispanic",
                 "Other")
    ),
    educ = case_match(
      educ,
      1 ~ "HS or Less",
      2 ~ "HS or Less",
      3 ~ "Some College",
      4 ~ "College",
      5 ~ "College",
      6 ~ "Post-Graduate"
    ),
    educ = factor(
      educ,
      levels = c("HS or Less",
                 "Some College",
                 "College",
                 "Post-Graduate")
    ),
    # get the mid-point in income categories
    income = case_match(
      income,
      1 ~ (0 + 9999) / 2,
      2 ~ (10000 + 14999) / 2,
      3 ~ (15000 + 19999) / 2,
      4 ~ (20000 + 29999) / 2,
      5 ~ (30000 + 39999) / 2,
      6 ~ (40000 + 49999) / 2,
      7 ~ (50000 + 69999) / 2,
      8 ~ (70000 + 89999) / 2,
      9 ~ (90000 + 109999) / 2,
      10 ~ (110000 + 149999) / 2,
      11 ~ (150000 + 199999) / 2,
      12 ~ 200000,
      .default = NA_real_
    )
  ) |>
  ## political identity
  mutate(
    att = case_match(
      att,
      1 ~ 1,
      2 ~ 3/4,
      3 ~ 2/4,
      4 ~ 1/4,
      5 ~ 0,
      .default = NA_real_
    ),
    pid = case_when(
      pid == 1 ~ "Democrat",
      pid %in% c(3, 4) ~ "Independent",
      pid == 2 ~ "Republican",
    ),
    pid = factor(
      pid,
      levels = c("Democrat",
                 "Independent",
                 "Republican")
    ),
    pol = case_match(
      pol,
      1 ~ 1,
      2 ~ 2,
      3 ~ 3,
      9 ~ 4,
      10 ~ 5,
      11 ~ 6,
      12 ~ 7,
      .default = NA_real_
    ),
    pol = (pol - 1) / 6 ## normalize
  )

# --- treatment status
d <- d |>
  mutate(group = factor(
    group,
    levels = c("Control", "T1", "T2", "T3", "T4"),
    labels = c(
      "Control",
      "Inequality",
      "Mobility",
      "Inequality + Cue",
      "Mobility + Cue"
    )
  )) |> 
  mutate(q_order = factor(
    q_order,
    levels = c("", "Order1", "Order2"),
    labels = c("Baseline",
               "Order 1",
               "Order 2")
  ))

# ---------------------------------------------------------------------------- #
# PART 4: OUTCOMES ----------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- directions
# --- higher values indicate liberal positions
d <- d |>
  mutate(
    q1_3 = 6 - q1_3,
    q2_1 = 6 - q2_1,
    q2_2 = 6 - q2_2,
    q3_1 = 8 - q3_1,
    q3_2 = 8 - q3_2
  )

# --- normalized
# --- all variables range from 0 to 1
d <- d |> 
  mutate_at(
    .vars = c("q1_1", "q1_2", "q1_3",
              "q2_1", "q2_2", "q2_3"),
    .funs = ~ (. - 1) / 4) |>
  mutate_at(
    .vars = c("q3_1", "q3_2", "q3_3",
              "q3_4", "q3_5", "q3_6"),
    .funs = ~ (. - 1) / 6) |> 
  drop_na() ## 22 individuals have missing values; drop them for ease.

# --- save
write_rds(d, file = "./data/output/dat.rds")

# ---------------------------------------------------------------------------- #
