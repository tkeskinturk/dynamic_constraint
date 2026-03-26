
# - dynamic constraint ------------------------------------------------------- #
# - treatment viz ------------------------------------------------------------ #

### note: this script
###       (a) creates the plot for Gini Coefficient with a wide y-axis,
###       (b) creates the plot for Gini Coefficient with a long y-axis.

rm(list = ls()) # clean-up

pacman::p_load(
  hrbrthemes,
  patchwork,
  tidyverse)

# --- helpers
theme_set(theme_ipsum_rc(
  grid = "Y",
  axis_title_size = 10,
  plot_margin =
    margin(10, 10, 10, 10)
))
`%nin%` = Negate(`%in%`)

# --- data files
d <- read_csv("./studies/treatment_A/us_gini.csv")

# ---------------------------------------------------------------------------- #
# - PART 1: VIZ -------------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- figure 1
p1 <- d |>
  ggplot(aes(x = year, y = gini * 100)) +
  scale_x_continuous(limits = c(1967,
                                2023),
                     breaks = scales::pretty_breaks(n = 7)) +
  scale_y_continuous(limits = c(0, 100),
                     breaks = c(0, 25, 50, 75, 100)) +
  geom_line(linewidth = 2, col = "royalblue3") +
  labs(x = "Year",
       y = "Gini Coefficient",
       title = "United States: Income Inequality Over Time")

# --- figure 2
p2 <- d |>
  ggplot(aes(x = year, y = gini * 100)) +
  scale_x_continuous(limits = c(1967,
                                2023),
                     breaks = scales::pretty_breaks(n = 7)) +
  scale_y_continuous(limits = c(35, 50),
                     breaks = c(35, 40, 45, 50)) +
  geom_line(linewidth = 2, col = "royalblue3") +
  labs(x = "Year",
       y = "Gini Coefficient",
       title = "United States: Income Inequality Over Time")

# --- draw 1
png(
  "studies/treatment_A/T1A.png",
  w = 8,
  h = 4,
  units = "in",
  res = 500
)
p1
dev.off()

# --- draw 2
png(
  "studies/treatment_A/T1B.png",
  w = 8,
  h = 4,
  units = "in",
  res = 500
)
p2
dev.off()

# --- draw 3
png(
  "studies/treatment_A/T1.png",
  w = 12,
  h = 4,
  units = "in",
  res = 500
)
p1 + p2
dev.off()

# ---------------------------------------------------------------------------- #
