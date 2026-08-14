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

reef <- random_coral(8)