# Program: Advent of Code Day 01
# Date Created: 2026-12-03

# Part 1 -----------------------------------------------------------------------
# Read example input
example_input <- readLines("data/2026/day-01_part1_example.txt")

# Read real input
real_input <- readLines("data/2026/day-01_part1.txt")

# Check against example
counts <- as.data.frame(table(example_input))
counts <- sort_by(counts, counts$Freq, decreasing = TRUE)

prod(as.integer(as.character(counts$example_input[1:3])))

# Apply to real input
counts <- as.data.frame(table(real_input))
counts <- sort_by(counts, counts$Freq, decreasing = TRUE)

prod(as.integer(as.character(counts$real_input[1:3])))

# Part 2 -----------------------------------------------------------------------

# Check against example
counts <- as.data.frame(table(example_input))
counts <- sort_by(counts, counts$Freq)

prod(as.integer(as.character(counts$example_input[1:3])))

# Apply to real input
counts <- as.data.frame(table(real_input))
counts <- sort_by(counts, counts$Freq)

prod(as.integer(as.character(counts$real_input[1:3])))
