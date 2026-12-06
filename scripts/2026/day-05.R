# Program: Advent of Code Day 05
# Date Created: 2026-12-06

# Part 1 -----------------------------------------------------------------------
# Write the rules as functions

# [A]
f_append <- function(value, input) {
  if (value == 0) {
    return(input)
  } else {
    return(as.numeric(paste0(value, input)))
  }
}

# [*A] is just regular mult
f_mult <- function(value, input) {
  return(value * input)
}

# [/A]
f_divide <- function(value, input) {
  return(floor(value / input))
}

# [A->B]
f_replace <- function(value, input_a, input_b) {
  return(as.numeric(gsub(
    as.character(input_a),
    as.character(input_b),
    as.character(value)
  )))
}

# [oct]
oct <- function(value) {
  return(as.numeric(paste0(as.octmode(value), collapse = "")))
}

# [bksp]
bksp <- function(value) {
  if (nchar(value) == 1) {
    return(0)
  } else {
    return(as.numeric(substr(value, 1, nchar(value) - 1)))
  }
}

# Arbitrary function that does nothing
blank <- function(value) {
  return(value)
}

# Check functions against examples
f_append(0, 3)
f_append(f_append(0, 3), 3)
f_mult(0, 11)
f_mult(123, 11)
f_divide(118, 7)
f_divide(f_divide(118, 7), 7)
f_replace(101, 1, 8)
f_replace(0, 0, 8)
oct(123)
oct(oct(123))
bksp(26)
bksp(bksp(26))
bksp(bksp(bksp(26)))

# Read example input
example_input <- unlist(
  strsplit(readLines("data/2026/day-05_part1_example.txt"), " ")
)

# Read real input
real_input <- unlist(strsplit(readLines("data/2026/day-05_part1.txt"), " "))

# Create instructions:
#   Convert buttons to function calls
#   Get all permutations of at least 3 buttons, press 0, 1, 2, or 3
create_instructions <- function(input) {
  input[grep("\\[\\d\\]", input)] <- gsub(
    "\\[(\\d)\\]",
    "f_append\\(\\1\\)",
    input[grep("\\[\\d\\]", input)]
  )

  input[grep("\\[\\*\\d\\]", input)] <- gsub(
    "\\[\\*(\\d)\\]",
    "f_mult\\(\\1\\)",
    input[grep("\\[\\*\\d\\]", input)]
  )

  input[grep("\\[\\/\\d\\]", input)] <- gsub(
    "\\[\\/(\\d)\\]",
    "f_divide\\(\\1\\)",
    input[grep("\\[\\/\\d\\]", input)]
  )

  input[grep("\\[\\d->\\d]", input)] <- gsub(
    "\\[(\\d)->(\\d)\\]",
    "f_replace\\(\\1, \\2\\)",
    input[grep("\\[\\d->\\d]", input)]
  )

  input[grep("\\[oct\\]", input)] <- gsub(
    "\\[oct\\]",
    "oct\\(\\)",
    input[grep("\\[oct\\]", input)]
  )

  input[grep("\\[bksp\\]", input)] <- gsub(
    "\\[bksp\\]",
    "bksp\\(\\)",
    input[grep("\\[bksp\\]", input)]
  )

  p3 <- expand.grid(input, input, input)
  p2 <- expand.grid(input, input)
  p1 <- expand.grid(input)

  # Use arbitraty button when less than 3 are pressed
  p2$Var3 <- "blank()"
  p1$Var2 <- "blank()"
  p1$Var3 <- "blank()"
  instr <- rbind(p3, p2, p1)

  instr$instr <- paste("0", instr$Var1, instr$Var2, instr$Var3, sep = " |> ")
  return(instr)
}

## Run on example --------------------------------------------------------------
# Create the instructions
instr <- create_instructions(example_input)

# Run all instructions
instr$output <- NA
for (i in 1:dim(instr)[1]) {
  instr$output[i] <- eval(parse(text = instr$instr[i]))
}

# Unique outcomes
sort(unique(instr$output))

# Answer
sum(unique(instr$output))

## Run on real input -----------------------------------------------------------
# Create the instructions
instr <- create_instructions(real_input)

# Run all instructions
instr$output <- NA
for (i in 1:dim(instr)[1]) {
  instr$output[i] <- eval(parse(text = instr$instr[i]))
}

# Unique outcomes
sort(unique(instr$output))

# Answer
sum(unique(instr$output))
