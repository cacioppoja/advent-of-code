# Program: Advent of Code Day 02
# Date Created: 2026-12-05

# Part 1 -----------------------------------------------------------------------

# Read example input
example_input_01a <- readLines("data/2026/day-03_part1_example-01a.txt")
example_input_01b <- readLines("data/2026/day-03_part1_example-01b.txt")
example_input_01c <- readLines("data/2026/day-03_part1_example-01c.txt")
example_input_01d <- readLines("data/2026/day-03_part1_example-01d.txt")
example_input_02a <- readLines("data/2026/day-03_part1_example-02a.txt")
example_input_02b <- readLines("data/2026/day-03_part1_example-02b.txt")
example_input_02c <- readLines("data/2026/day-03_part1_example-02c.txt")
example_input_02d <- readLines("data/2026/day-03_part1_example-02d.txt")
example_input_05 <- readLines("data/2026/day-03_part1_example-05.txt")
example_input_30 <- readLines("data/2026/day-03_part1_example-30.txt")


# Read real input
real_input <- readLines("data/2026/day-03_part1.txt")

# Find all squares by starting with top left most pound
find_squares <- function(input) {
  counter <- 0

  # Square with corners x1,y1 x1,y2 x2,y1 x2,y2
  for (y1 in 1:(length(input) - 1)) {
    # Row y1 all possible top left corners (x1,y1) and top right corners (x2, y1)
    top_left <- unlist(gregexpr("#", input)[y1])
    top_right <- top_left[-1]
    top_left <- top_left[-length(top_left)]
    if (
      all(
        any(length(top_left) > 1, (length(top_left) == 1 & top_left != -1)),
        length(top_right > 0)
      )
    ) {
      for (i in 1:length(top_left)) {
        # Possible square side lengths for all left corner right corner combos
        sq_len <- top_right[i:length(top_right)] - top_left[i]
        # Possible y2 with top_left[i], drop those out of range
        bottom_left <- y1 + sq_len
        bottom_left <- bottom_left[bottom_left <= length(input)]
        # Only keep matches
        left_index <-
          sapply(
            bottom_left,
            function(x) {
              substr(input[x], top_left[i], top_left[i])
            }
          ) ==
            "#"
        bottom_left <- bottom_left[left_index]
        if (length(bottom_left) > 0) {
          # Possible bottom right
          bottom_right <- substr(
            input[bottom_left],
            sq_len[left_index] + top_left[i],
            sq_len[left_index] + top_left[i]
          )
          counter <- counter + sum(bottom_right == "#")
        }
      }
    }
  }
  return(counter)
}

# Check against examples
find_squares(example_input_01a)
find_squares(example_input_01b)
find_squares(example_input_01c)
find_squares(example_input_01d)

find_squares(example_input_02a)
find_squares(example_input_02b)
find_squares(example_input_02c)
find_squares(example_input_02d)

find_squares(example_input_05)
find_squares(example_input_30)

# Apply to real input
find_squares(real_input)
