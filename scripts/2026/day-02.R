# Program: Advent of Code Day 02
# Date Created: 2026-12-04

# Part 1 -----------------------------------------------------------------------
# Read example input
example_input1 <- "obbvb"
example_input2 <- "roygbv"
example_input3 <- "vbgyor"
example_input4 <- "vvvvvv"

# Read real input
real_input <- readLines("data/2026/day-02_part1.txt")

waypoint <- paste0(rep("roygbv", 1000), collapse = "")


travel_waypoints <- function(input) {
  # Track positions
  counter <- data.frame(
    pos = rep(NA, nchar(input) + 1),
    w = rep(NA, nchar(input) + 1),
    rule = c(NA, unlist(strsplit(input, ""))),
    dist = rep(0, nchar(input) + 1)
  )

  for (i in 1:(nchar(input) + 1)) {
    # Initialize start
    if (i == 1) {
      counter$pos[i] <- i
      counter$w[i] <- substr(waypoint, 1, 1)
    } else if (i > 1) {
      # All matches for next rule
      all_match <- unlist(gregexpr(counter$rule[i], waypoint))
      # First match after current position
      counter$pos[i] <- all_match[all_match > counter$pos[i - 1]][1]
      counter$w[i] <- substr(waypoint, counter$pos[i], counter$pos[i])
    }
  }
  counter$dist[2:dim(counter)[1]] <-
    counter$pos[2:dim(counter)[1]] - counter$pos[1:dim(counter)[1] - 1]
  return(counter)
}

# Check against examples
check1 <- travel_waypoints(example_input1)
sum(check1$dist)

check2 <- travel_waypoints(example_input2)
sum(check1$dist)

check3 <- travel_waypoints(example_input3)
sum(check1$dist)

check4 <- travel_waypoints(example_input4)
sum(check1$dist)

# Apply to real input
real <- travel_waypoints(real_input)
sum(real$dist)

# Part 2 -----------------------------------------------------------------------
# Read example input
example_input1 <- "rybryb"
example_input2 <- "vrvbvg"
example_input3 <- "groovyyoyo"
example_input4 <- "roygbvroygbvroygbv"

order_rules <- function(input) {
  # Track positions
  counter <- data.frame(
    pos = rep(NA, nchar(input)),
    w = rep(NA, nchar(input)),
    rule = rep(NA, nchar(input)),
    dist = rep(0, nchar(input))
  )

  for (i in 1:nchar(input)) {
    if (i == 1) {
      # Input will slowly get rules removed
      new_input <- input

      # Initialize start
      counter$w[i] <- "r"
      counter$pos[i] <- i
    } else if (i > 1) {
      counter$w[i] <- counter$rule[i - 1]
      counter$pos[i] <- counter$pos[i - 1] + counter$dist[i - 1]
    }

    # Best moves, where 6 is the max distance and w is corresponding waypoint
    best <- data.frame(dist = 6:1)
    best$w <- sapply(
      best$dist,
      function(x) substr(waypoint, counter$pos[i] + x, counter$pos[i] + x)
    )

    # Best available moves
    best_avail <- unlist(
      sapply(best$w, function(x) unlist(grep(x, new_input)))
    )[1]
    counter$rule[i] <- names(best_avail)
    counter$dist[i] <- best$dist[best$w == names(best_avail)]

    # Remove best selection from input
    new_input <- sub(counter$rule[i], "", new_input)
  }
  return(counter)
}

# Check against examples
sum(order_rules(example_input1)$dist)
sum(order_rules(example_input2)$dist)
sum(order_rules(example_input3)$dist)
sum(order_rules(example_input4)$dist)

# Apply to real input
sum(order_rules(real_input)$dist)
