source("c:/Users/aaron/Documents/eds221/eds221CoralReef/util.R")

# STEP 1: Initialize your reef
# reef = matrix(0, nrow = 5, ncol = 5)
# random_coral = sample(1:25, size = 8)
# for (rc in random_coral) {
#   rc_row <- (rc- 1) %/% 5 + 1
#   rc_col <- (rc - 1) %% 5 + 1
#   reef[rc_row, rc_col] <- 1
# }
reef <- random_coral(8)

# Your reef should look like this:
#      [,1] [,2] [,3] [,4] [,5]
# [1,]    0    1    1    1    0
# [2,]    0    1    0    1    0
# [3,]    1    0    0    1    0
# [4,]    0    0    0    0    0
# [5,]    0    0    0    1    0

# STEP 2: Create vectors `years` and `coral_cover_pct`
years = c(2004, 2006, 2008, 2010, 2012, 2014, 2016, 2018, 2020, 2022, 2024)
coral_cover_pct = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)

# Your vectors should look like this
# > years
#  [1] 2004 2006 2008 2010 2012 2014 2016 2018 2020 2022 2024
# > coral_cover_pct
#  [1] 0 0 0 0 0 0 0 0 0 0 0


# STEP 3: Calculate coral cover in the first year
# Hint: reef is all 1's and 0's, so the mean of the reef equals the percent cover.
x <- 0
for (r in 1:5) {
  for (col in 1:5) {
    if (reef[r, col] == 1) {
      x = x + 1
    }
  }
}
coral_cover_pct[1] = pct_cover <- x / length(reef) 
coral_cover_pct

# Your coral cover percent should be:
# > coral_cover_pct
#  [1] 0.32 0.00 0.00 0.00 0.00 0.00 0.00 0.00 0.00 0.00 0.00

# STEP 4: Loop over time. Call your iterator `t`. You've already calculated 
# percent cover for the first year, so start your sequence at 2. Fill in the 
# blank below.

for (t in 2:length(years)) {
  # STEP 5: Update current and previous reef
  # Copy reef to a new variable, prev_reef
  prev_reef <- reef
  # Wipe the new reef clean
  new_reef <- matrix(0, nrow = 5, ncol = 5)
  reef <- new_reef
  y = 0
  # STEP 6: Loop over the rows and columns. Call your iterators r and c.
  for (r in 1:5) {
    for (col in 1:5) {

      # STEP 7: Check for coral
      # Check if this cell had a coral in it in the previous reef
      if (prev_reef[r, col] == 1) {
        print(paste("Coral found at", r, col))
        
        # STEP 8: Determine coral's fate
        
        # Roll 2d6 for this coral
        coral_outcome <- sum(sample(1:6, size = 2, replace = TRUE))
        # Fill in the conditions below for mortality and survival
        # Update the reef accordingly
        if (coral_outcome <= 3) {
          # Mortality
          print("Coral died")
          # Update the reef
          reef[r, col] <- 0

        } else if (coral_outcome >= 6) {
          # Growth and Updated Reef
          print("Coral growth")
          # Update the reef
          reef[r, col] <- 1
          growth_roll <- sample(1:8, size = 1)
          reef <- growth(reef, growth_roll, r, col)

        } else {
        # Survival
          print("Coral survived")
          # Update the reef
          reef[r, col] <- 1
          y = y + 1
          }
        }
      }
    }
  print(paste("year:", years[t]))
  print(reef)

  # STEP 9: Update coral_cover_pct
      coral_cover_pct[t] <- y / length(reef) 
}
coral_cover_pct
# When correct, your code will produce this result for the coral cover percent:
#  [1] 0.32 0.32 0.32 0.32 0.32 0.32 0.24 0.20 0.16 0.16 0.12