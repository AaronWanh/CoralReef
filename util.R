set.seed(221)
reef = matrix(0, nrow = 5, ncol = 5)

# number of random corals 
random_coral <- function(x) {
  total_rcoral <- sample(1:25, size = x)

  for (rc in total_rcoral) {
  rc_row <- (rc- 1) %/% 5 + 1
  rc_col <- (rc - 1) %% 5 + 1
  reef[rc_row, rc_col] <- 1  
  }
  return(reef)
}

growth <- function(reef, growth_roll, r, col) {
  growth_row_offset <- c(-1, -1, -1, 0, 1, 1, 1, 0)
  growth_col_offset <- c(-1, 0, 1, 1, 1, 0, -1, -1)

  growth_row <- r + growth_row_offset[growth_roll]
  growth_col <- col + growth_col_offset[growth_roll]

  in_bounds <- growth_row > 0 && 
  growth_row <= 5 && 
  growth_col > 0 &&
  growth_col <= 5

  if (in_bounds)  {
    reef[growth_row, growth_col] <- 1
  } 
  
  return(reef)
}

