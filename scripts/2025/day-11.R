# Program: Advent of Code Day 11
# Date Created: 2026-01-13

## Part 1 ----------------------------------------------------------------------
# Read in example input
example_input <- readLines("data/day-11_part1_example.txt")
# Real input
input <- readLines("data/day-11_part1.txt")

# Convert to list
convert_to_list <- function(input) {
  outputs <- gsub("([a-z]+): (.*)", "\\2", input, ignore.case = TRUE)
  server_list <- strsplit(outputs, " ")
  names(server_list) <- gsub(
    "([a-z]+): (.*)", "\\1", input, ignore.case = TRUE
  )
  return(server_list)
}

# Follow the paths from inputs to outputs
follow_path <- function(input_list, input_df, start, end){
  output_df <- input_df
  outputs <- input_list[[start]]
  i <- 1
  # Move through full circuit until end criteria is reached
  while(is.null(outputs) == FALSE) {
    outputs_old <- outputs
    # Count how many times get to the end
    outputs_increase <- table(outputs)
    output_df[names(outputs_increase), "count"] <- 
      output_df[names(outputs_increase), "count"] + outputs_increase
    
    # New outputs to enter loop with are all inputs except end criteria
    outputs <- outputs[outputs != end]
    outputs <- unlist(
      lapply(outputs, \(x) input_list[[x]])
    )
    i <- i + 1
  }
  return(output_df)
}

### Run on example -------------------------------------------------------------
example_list <- convert_to_list(example_input)
example_dataframe <- data.frame(
  count = rep(0, length(example_list) + 1)
)
rownames(example_dataframe) <- c(names(example_list), "out")

example_output <- follow_path(example_list, example_dataframe, "you", "out")
example_output[rownames(example_output) == "out", ] 

### Run on input ---------------------------------------------------------------
input_list <- convert_to_list(input)
input_dataframe <- data.frame(
  count = rep(0, length(input_list) + 1)
)
rownames(input_dataframe) <- c(names(input_list), "out")

input_output <- follow_path(input_list, input_dataframe, "you", "out")
input_output[rownames(input_output) == "out", ]

## Part 2 ----------------------------------------------------------------------
# Read in example input
example_input_part2 <- readLines("data/day-11_part2_example.txt")

example_list2 <- convert_to_list(example_input_part2)
example_dataframe2 <- data.frame(
  count = rep(0, length(example_list2) + 1)
)
rownames(example_dataframe2) <- c(names(example_list2), "out")

# Follow the paths from inputs to outputs
follow_path <- function(input_list, input_df, start, end){
  i <- 1
  path_list <- vector("list", 10)
  path_list[[i]] <- start
  output_df <- input_df
  outputs <- input_list[[start]]
  i <- i + 1
  path_list[[i]] <- outputs
  # Move through full circuit until end criteria is reached
  while(is.null(outputs) == FALSE) {
    
    # print("DF")
    # print(output_df)
    outputs_old <- outputs
    # Count how many times get to the end
    outputs_increase <- table(outputs)
    # print("Increase")
    # print(outputs_increase)
    output_df[names(outputs_increase), "count"] <- 
      output_df[names(outputs_increase), "count"] + outputs_increase
    
    # New outputs to enter loop with are all inputs except end criteria
    outputs <- outputs[outputs != end]
    i <- i + 1
    
    # if length(lapply(outputs, \(x) input_list[[x]])) == 1 then its a split
    # paste(path_list[[1]], unlist(lapply(outputs, \(x) input_list[[x]]))
    # else its a one to one
    outputs <- unlist(
      lapply(outputs, \(x) input_list[[x]])
    )
    path_list[[i]] <- outputs
    # print("Outputs Old")
    # print(outputs_old)
    # print("Outputs New")
    # print(outputs)
   
  }
  return(list(output_df, path_list))
}

debug(follow_path)

example_output2 <- follow_path(example_list2, example_dataframe2, "svr", "out")
example_output2[rownames(example_output2) == "out", ] 
