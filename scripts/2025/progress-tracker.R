# Program: Table tracking Advent of Code progress
# Date Created: 2025-12-08

library(tidyverse)
library(gt)
library(gtExtras)

aoc_days_2025 <- 12
aoc_progress_2025 <- tibble(
  day = c(1:aoc_days_2025),
  date = seq(ymd("2025-12-01"), ymd("2025-12-12")),
  part_1 = rep(0, aoc_days_2025),
  part_2 = rep(0, aoc_days_2025),
  attempts_1 = rep(0, aoc_days_2025),
  attempts_2 = rep(0, aoc_days_2025)
)
aoc_progress_2025[c(1:2, 4, 6:9, 11), 3] <- 1
aoc_progress_2025[c(3:6, 8), 3:4] <- matrix(rep(1, 10), ncol = 2)
aoc_progress_2025[c(1:8, 11, 9), "attempts_1"] <- c(rep(1, 9), 2)
aoc_progress_2025[c(1:6, 8), "attempts_2"] <- c(4, 0, 1, 1, 1, 2, 1)

aoc_progress_2025 <- aoc_progress_2025 |> 
  mutate(
    star_num = part_1 + part_2,
    star_icon = case_when(
      star_num == 0 ~ strrep("far fa-star,", 2),
      star_num == 1 ~ paste("fas fa-star,", "far fa-star"),
      star_num == 2 ~ strrep("fas fa-star,", 2)
    ),
    dot_1 = case_when(
      attempts_1 == 0 ~ "",
      .default = strrep("far fa-circle,", attempts_1)
    ),
    dot_2 = case_when(
      attempts_2 == 0 ~ "",
      .default = strrep("far fa-circle,", attempts_2)
    )
  ) |> 
  filter(date <= today())

# Like a geometric distribution, attempts are all failures except for the last
#  if there was a success.
substr(aoc_progress_2025$dot_1[aoc_progress_2025$part_1 == 1],
       nchar(aoc_progress_2025$dot_1[aoc_progress_2025$part_1 == 1]) - 13, 
       nchar(aoc_progress_2025$dot_1[aoc_progress_2025$part_1 == 1])
       ) <- "fas fa-circle,"

substr(aoc_progress_2025$dot_2[aoc_progress_2025$part_2 == 1],
       nchar(aoc_progress_2025$dot_2[aoc_progress_2025$part_2 == 1]) - 13, 
       nchar(aoc_progress_2025$dot_2[aoc_progress_2025$part_2 == 1])
      ) <- "fas fa-circle,"

aoc_progress_2025 |> 
  select(day, star_icon, dot_1, dot_2) |> 
  gt() |> 
  fmt_icon(
    star_icon, 
    fill_color = "#EDDC2C",
    height = "1.5em"
  ) |> 
  fmt_icon(
    dot_1,
    rows = dot_1 != "",
    fill_color = "#343E55"
  ) |> 
  fmt_icon(
    dot_2,
    rows = dot_2 != "",
    fill_color = "#343E55"
  ) |> 
  tab_spanner(
    label = "# of Attempts",
    columns = c(dot_1, dot_2)
  ) |> 
  cols_label(
    day = "Day",
    star_icon = "Stars",
    dot_1 = "Part 1",
    dot_2 = "Part 2"
  ) |> 
  gt_theme_538(quiet = TRUE) |> 
  tab_header(
    title = md("**Advent of Code 2025**")
  ) |> 
  cols_align("center", columns = star_icon) |> 
  cols_width(
    day ~ px(40),
    star_icon ~ px(100),
    dot_1 ~ px(100),
    dot_2 ~ px(100)
  ) |> 
  opt_horizontal_padding(scale = 2) |> 
  gtsave(filename = "images/aoc_progress_table.png")