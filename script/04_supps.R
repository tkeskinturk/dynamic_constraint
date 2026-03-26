
# - dynamic constraint ------------------------------------------------------- #
# - 4 | supps ---------------------------------------------------------------- #

### note: this script
###       (a) looks at self-reported consistency measure across pid,
###       (b) provides a summary diagram of the experimental set-up,
###       (c) performs several moderation analyses specified in the pre-plan,
###       (d) shows the comparative search decision rule in the main model.

# ---------------------------------------------------------------------------- #

rm(list = ls()) # clean-up

pacman::p_load(
  fixest,
  tinytable,
  hrbrthemes,
  patchwork,
  tidyverse,
  DiagrammeR)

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

# --- datafile
d <- readRDS("./data/output/dat.rds")

# ---------------------------------------------------------------------------- #
# PART 1: OEs ---------------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- plot 1
p1 <- d |>
  mutate(oe_1 = factor(
    oe_1,
    levels = c(1, 2, 3),
    labels = c("Consistent", 
               "Somwhere in-between", 
               "Inconsistent")
  )) |>
  ggplot(aes(x = oe_1, 
             y = after_stat(prop), 
             group = 1)) +
  geom_bar(fill = my_oka[1]) +
  scale_y_continuous(
    limits = c(0, 0.75),
    breaks = c(0, 0.25, 0.5, 0.75),
    labels = scales::percent_format()
  ) +
  labs(x = "", y = "%", 
       title = "Self-Perception on Personal Beliefs")

# --- plot 2
p2 <- d |>
  summarize(y = mean(oe_1 != 1), 
            .by = "group") |>
  ggplot(aes(x = fct_rev(group), y = y)) +
  geom_col(fill = my_oka[2]) +
  scale_y_continuous(
    limits = c(0, 0.4),
    breaks = c(0, 0.2, 0.4),
    labels = scales::percent_format()
  ) +
  coord_flip() +
  labs(x = "",
       title = "Distribution Across Conditions",
       y = "% In-Betwen or Inconsistent")

## draw together
p1 + p2 + 
  plot_layout(width = c(0.5, 0.5))
ggsave(
  "output/mainC.png",
  w = 12,
  h =  4,
  units = "in",
  bg = "white",
  dpi = 500
)

# ---------------------------------------------------------------------------- #
# PART 2: PROTOCOL ----------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

DAG <- grViz("
digraph DAG {
  rankdir = LR
  node [shape = box, 
        fontname = 'Roboto Condensed',
        style = filled, 
        fillcolor = White]
  
  // ----- columns ------------------------------------
  { rank = same;  C }
  { rank = same;  CF IF IC MF MC }
  { rank = same;  Q1 Q2 }
  { rank = same;  Q3 }
  // --------------------------------------------------
  
  // 3. declare labels
  C     [label = 'Conditions']
  CF    [label = 'Control']
  IF    [label = 'Inequality']
  IC    [label = 'Inequality + Cue']
  MF    [label = 'Social Mobility']
  MC    [label = 'Social Mobility + Cue']
  Q1    [label = 'Inequality Beliefs']
  Q2    [label = 'Social Mobility Beliefs']
  Q3    [label = 'Economic Preferences']

  // 4. causal paths
  C -> CF [style = dashed]
  C -> IF [style = dashed]
  C -> IC [style = dashed]
  C -> MF [style = dashed]
  C -> MC [style = dashed]
  CF -> Q1 -> Q2 -> Q3
  CF -> Q2 -> Q1 -> Q3
  IF -> Q1 -> Q2 -> Q3
  IC -> Q1 -> Q2 -> Q3
  MF -> Q2 -> Q1 -> Q3
  MC -> Q2 -> Q1 -> Q3
}
")

DAG_txt = DiagrammeRsvg::export_svg(DAG)
rsvg::rsvg_png(
  charToRaw(DAG_txt),
  file   = "./output/mainD.png",
  width  = 6000,
  height = 3000
)

# ---------------------------------------------------------------------------- #
# PART 3: MODERATION \ PREP -------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- data arm
ineq <- c("Control", 
          "Inequality", 
          "Inequality + Cue")
mobl <- c("Control", 
          "Mobility", 
          "Mobility + Cue")
d_ineq <- d |>
  filter(group %in% ineq) |>
  mutate(group = factor(group, levels = ineq)) |> 
  mutate(q1_1 = as.numeric(scale(q1_1)),
         q2_1 = as.numeric(scale(q2_1)))
d_mobl <- d |>
  filter(group %in% mobl) |>
  mutate(group = factor(group, levels = mobl)) |> 
  mutate(q1_1 = as.numeric(scale(q1_1)),
         q2_1 = as.numeric(scale(q2_1)))

# ---------------------------------------------------------------------------- #
# PART 4: MODERATION \ ATTENTION --------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- main effects

## ineq
m_ineq0 <- feols(
  q1_1 ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
m_ineq1 <- feols(
  q1_1 ~ group +
    age + gender + race + educ + income + pid + pol +
    group * att,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
BIC(m_ineq0) ## BIC = 4,083
BIC(m_ineq1) ## BIC = 4,097

## mobl
m_mobl0 <- feols(
  q2_1 ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
m_mobl1 <- feols(
  q2_1 ~ group +
    age + gender + race + educ + income + pid + pol +
    group * att,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
BIC(m_mobl0) ## BIC = 3,972
BIC(m_mobl1) ## BIC = 3,982

rm(m_ineq0, m_ineq1, m_mobl0, m_mobl1)

# --- cue effects

## ineq
m_ineq0 <- feols(
  q2_1 ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
m_ineq1 <- feols(
  q2_1 ~ group +
    age + gender + race + educ + income + pid + pol +
    group * att,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
BIC(m_ineq0) ## BIC = 3,977
BIC(m_ineq1) ## BIC = 3,990

## mobl
m_mobl0 <- feols(
  q1_1 ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
m_mobl1 <- feols(
  q1_1 ~ group +
    age + gender + race + educ + income + pid + pol +
    group * att,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
BIC(m_mobl0) ## BIC = 4,045
BIC(m_mobl1) ## BIC = 4,058

rm(m_ineq0, m_ineq1, m_mobl0, m_mobl1)

# ---------------------------------------------------------------------------- #
# PART 4: MODERATION \ PARTY ------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- main effects

## ineq
m_ineq0 <- feols(
  q1_1 ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
m_ineq1 <- feols(
  q1_1 ~ group +
    age + gender + race + educ + income + pid + pol +
    group * pid,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
BIC(m_ineq0) ## BIC = 4,083
BIC(m_ineq1) ## BIC = 4,100

## mobl
m_mobl0 <- feols(
  q2_1 ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
m_mobl1 <- feols(
  q2_1 ~ group +
    age + gender + race + educ + income + pid + pol +
    group * pid,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
BIC(m_mobl0) ## BIC = 3,972
BIC(m_mobl1) ## BIC = 3,984

rm(m_ineq0, m_ineq1, m_mobl0, m_mobl1)

# --- cue effects

## ineq
m_ineq0 <- feols(
  q2_1 ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
m_ineq1 <- feols(
  q2_1 ~ group +
    age + gender + race + educ + income + pid + pol +
    group * pid,
  data = d_ineq,
  vcov = "HC1" ## robust errors
)
BIC(m_ineq0) ## BIC = 3,977
BIC(m_ineq1) ## BIC = 3,995

## mobl
m_mobl0 <- feols(
  q1_1 ~ group +
    age + gender + race + educ + income + pid + att + pol,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
m_mobl1 <- feols(
  q1_1 ~ group +
    age + gender + race + educ + income + pid + pol +
    group * pid,
  data = d_mobl,
  vcov = "HC1" ## robust errors
)
BIC(m_mobl0) ## BIC = 4,045
BIC(m_mobl1) ## BIC = 4,060

rm(m_ineq0, m_ineq1, m_mobl0, m_mobl1)

# ---------------------------------------------------------------------------- #
# PART 5: DECISION RULE ------------------------------------------------------ #
# ---------------------------------------------------------------------------- #

# --- parameters
lambda <- 1 ## say it's 1
k      <- 1 ## say it's 1

# --- construct the dataframe
df <- tibble(
  delta = seq(0, 1, length.out = 501),
  cstar = pmax(0, pmin(1, 1 - (lambda/k) * delta^2)) ## boundary
)

# ---- draw the decision rule
df |>
  ggplot(aes(x = delta, y = cstar)) +
  geom_ribbon(aes(ymin = 0, ymax = cstar),
              fill = my_oka[2],
              alpha = 0.7) +
  geom_ribbon(aes(ymax = 1, ymin = cstar),
              fill = my_oka[1],
              alpha = 0.7) +
  geom_line(size = 1) +
  annotate(
    "text",
    x = 0.8,
    y = 0.75,
    label = "Search",
    size = 5,
    family = "Roboto Condensed"
  ) +
  annotate(
    "text",
    x = 0.3,
    y = 0.4,
    label = "No Search",
    size = 5,
    family = "Roboto Condensed"
  ) +
  scale_x_continuous(
    limits = c(0, 1), 
    breaks = seq(0, 1, 0.2),
    name = 
      expression(paste("Belief Distance  ", "|", rho[i]-rho[j], "|"))) +
  scale_y_continuous(
    limits = c(0, 1), 
    breaks = seq(0, 1, 0.2),
    name = expression(paste("Cue Strength  ", c))) +
  labs(caption = expression(paste("Assuming ", lambda, " = 1 and k = 1")))
ggsave(
  "output/mainE.png",
  w = 8,
  h = 4,
  units = "in",
  bg = "white",
  dpi = 500
)

# ---------------------------------------------------------------------------- #
