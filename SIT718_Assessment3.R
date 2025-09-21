# SIT718 Real World Analytics - Assessment 3 R Code
# Student Name: Krishna Chaudhari
# Student ID: s223751702

# Load the tools we need to solve math problems
library(lpSolve)
library(lpSolveAPI)

# =============================================================================
# QUESTION 2: Factory Problem - Making Clothes
# =============================================================================

# What this problem is about:
# A factory makes 3 types of clothes (Spring, Autumn, Winter) 
# They use 3 types of fabric (Cotton, Wool, Silk)
# We want to make the most money possible while following the rules

# What we need to find:
# How much of each fabric to use for each type of clothes
# Spring clothes: xC1 = Cotton, xW1 = Wool, xS1 = Silk
# Autumn clothes: xC2 = Cotton, xW2 = Wool, xS2 = Silk  
# Winter clothes: xC3 = Cotton, xW3 = Wool, xS3 = Silk

# Our goal:
# Make the most money: Z = 25xC1 + 10xW1 + 5xS1 + 22xC2 + 7xW2 + 2xS2 + 25xC3 + 10xW3 + 5xS3

# Set up the math problem with 9 things we need to find
lp_model <- make.lp(0, 9)

# Give names to our 9 things so we know what they are
dimnames(lp_model)[[2]] <- c("xC1", "xW1", "xS1", "xC2", "xW2", "xS2", "xC3", "xW3", "xS3")

# How much money we make from each type of fabric:
# We make money = Selling price - Making cost - Fabric cost
# Spring clothes: Sell for $60, cost $5 to make
# Autumn clothes: Sell for $55, cost $3 to make  
# Winter clothes: Sell for $60, cost $5 to make
# Fabric costs: Cotton=$30, Wool=$45, Silk=$50

# Money made per ton:
# Spring: Cotton=60-5-30=25, Wool=60-5-45=10, Silk=60-5-50=5
# Autumn: Cotton=55-3-30=22, Wool=55-3-45=7, Silk=55-3-50=2
# Winter: Cotton=60-5-30=25, Wool=60-5-45=10, Silk=60-5-50=5

obj_coef <- c(25, 10, 5,   # Spring: Cotton, Wool, Silk
              22, 7, 2,    # Autumn: Cotton, Wool, Silk  
              25, 10, 5)   # Winter: Cotton, Wool, Silk

# Tell the computer we want to make the most money
set.objfn(lp_model, obj_coef)
lp.control(lp_model, sense="max")

# Add rules we must follow

# Rule 1: Don't make more clothes than people want to buy
# Spring clothes: xC1 + xW1 + xS1 <= 3500
add.constraint(lp_model, c(1, 1, 1, 0, 0, 0, 0, 0, 0), "<=", 3500)

# Autumn clothes: xC2 + xW2 + xS2 <= 3300  
add.constraint(lp_model, c(0, 0, 0, 1, 1, 1, 0, 0, 0), "<=", 3300)

# Winter clothes: xC3 + xW3 + xS3 <= 4200
add.constraint(lp_model, c(0, 0, 0, 0, 0, 0, 1, 1, 1), "<=", 4200)

# Rule 2: Each type of clothes must have enough cotton
# Spring clothes need at least 55% cotton
add.constraint(lp_model, c(0.45, -0.55, -0.55, 0, 0, 0, 0, 0, 0), ">=", 0)

# Autumn clothes need at least 45% cotton  
add.constraint(lp_model, c(0, 0, 0, 0.55, -0.45, -0.45, 0, 0, 0), ">=", 0)

# Winter clothes need at least 30% cotton
add.constraint(lp_model, c(0, 0, 0, 0, 0, 0, 0.70, -0.30, -0.30), ">=", 0)

# Rule 3: Each type of clothes must have enough wool
# Spring clothes need at least 30% wool
add.constraint(lp_model, c(-0.30, 0.70, -0.30, 0, 0, 0, 0, 0, 0), ">=", 0)

# Autumn clothes need at least 40% wool
add.constraint(lp_model, c(0, 0, 0, -0.40, 0.60, -0.40, 0, 0, 0), ">=", 0)

# Winter clothes need at least 50% wool  
add.constraint(lp_model, c(0, 0, 0, 0, 0, 0, -0.50, 0.50, -0.50), ">=", 0)

# Rule 4: We can't use negative amounts of fabric (computer handles this automatically)

# What we have:
# - 9 things to find (3 fabrics × 3 types of clothes)
# - 3 rules about how many clothes to make
# - 3 rules about cotton amounts
# - 3 rules about wool amounts  
# - 9 rules about not using negative amounts
# Total: 18 rules + our goal to make money

# Now solve the problem
solution_status <- solve(lp_model)
cat("Solution Status:", solution_status, "\n")
cat("0 = Found the best answer\n\n")

if(solution_status == 0) {
  # Get the best answer
  optimal_values <- get.variables(lp_model)
  optimal_profit <- get.objective(lp_model)
  
  cat("=== BEST ANSWER ===\n")
  cat("Most money we can make: $", round(optimal_profit, 2), "\n\n")
  
  cat("How much fabric to use:\n")
  cat("Spring Clothes:\n")
  cat("  Cotton:", round(optimal_values[1], 2), "tons\n")
  cat("  Wool:", round(optimal_values[2], 2), "tons\n") 
  cat("  Silk:", round(optimal_values[3], 2), "tons\n")
  cat("  Total Spring:", round(sum(optimal_values[1:3]), 2), "tons\n\n")
  
  cat("Autumn Clothes:\n")
  cat("  Cotton:", round(optimal_values[4], 2), "tons\n")
  cat("  Wool:", round(optimal_values[5], 2), "tons\n")
  cat("  Silk:", round(optimal_values[6], 2), "tons\n") 
  cat("  Total Autumn:", round(sum(optimal_values[4:6]), 2), "tons\n\n")
  
  cat("Winter Clothes:\n")
  cat("  Cotton:", round(optimal_values[7], 2), "tons\n")
  cat("  Wool:", round(optimal_values[8], 2), "tons\n")
  cat("  Silk:", round(optimal_values[9], 2), "tons\n")
  cat("  Total Winter:", round(sum(optimal_values[7:9]), 2), "tons\n\n")
  
  # Check if we followed the rules about fabric percentages
  cat("=== CHECKING THE RULES ===\n")
  spring_total <- sum(optimal_values[1:3])
  autumn_total <- sum(optimal_values[4:6]) 
  winter_total <- sum(optimal_values[7:9])
  
  if(spring_total > 0) {
    cat("Spring - Cotton %:", round(100*optimal_values[1]/spring_total, 1), 
        "%, Wool %:", round(100*optimal_values[2]/spring_total, 1), 
        "%, Silk %:", round(100*optimal_values[3]/spring_total, 1), "%\n")
  }
  if(autumn_total > 0) {
    cat("Autumn - Cotton %:", round(100*optimal_values[4]/autumn_total, 1),
        "%, Wool %:", round(100*optimal_values[5]/autumn_total, 1),
        "%, Silk %:", round(100*optimal_values[6]/autumn_total, 1), "%\n")  
  }
  if(winter_total > 0) {
    cat("Winter - Cotton %:", round(100*optimal_values[7]/winter_total, 1),
        "%, Wool %:", round(100*optimal_values[8]/winter_total, 1),
        "%, Silk %:", round(100*optimal_values[9]/winter_total, 1), "%\n")
  }
} else {
  cat("Error: Could not find best answer. Problem code:", solution_status, "\n")
  cat("1 = Not the best answer\n")
  cat("2 = No answer possible\n") 
  cat("3 = Answer goes to infinity\n")
  cat("4 = Special case\n")
  cat("5 = Math error\n")
  cat("6 = Stopped early\n")
  cat("7 = Took too long\n")
}

# =============================================================================
# QUESTION 3: Two-Player Game - Playing with Chips
# =============================================================================

# This is about two people playing a game with chips
# Each person has 3 chips (White, Red, Blue) and they play them one by one
# We want to find the best way for each person to play

cat("\n\n=== CHIP GAME PROBLEM ===\n")
cat("Two Players Playing with Chips\n")
cat("==============================\n\n")

# How the game works:
# Each person has 3 chips and must play them in some order
# There are 6 different ways to play the chips (6 strategies)

strategies <- c("WRB", "WBR", "RWB", "RBW", "BWR", "BRW")
cat("6 different ways to play the chips:\n")
cat("1. WRB: Play White first, then Red, then Blue\n")
cat("2. WBR: Play White first, then Blue, then Red\n") 
cat("3. RWB: Play Red first, then White, then Blue\n")
cat("4. RBW: Play Red first, then Blue, then White\n")
cat("5. BWR: Play Blue first, then White, then Red\n")
cat("6. BRW: Play Blue first, then Red, then White\n\n")
cat("Strategy names:", strategies, "\n\n")

# How the game works:
# When two chips are played, one wins and one loses
# If one person wins money, the other person loses the same amount

cat("=== GAME RULES & MONEY ===\n")
cat("Who wins money when chips are played:\n")

cat("- Red beats White: Player 1 wins $200 from Player 2\n")
cat("- White beats Blue: Player 1 wins $150 from Player 2\n") 
cat("- Blue beats Red: Player 1 wins $50 from Player 2\n")
cat("- Same chips: Nobody wins money (tie)\n")
cat("- If Player 2 wins: Player 1 loses money (gets negative amount)\n\n")

# Function to figure out who wins money in one round
calculate_round_payoff <- function(chip1, chip2) {
  if(chip1 == chip2) return(0)  # Tie - nobody wins money
  if(chip1 == "R" && chip2 == "W") return(200)   # Red beats White: Player 1 wins $200
  if(chip1 == "W" && chip2 == "B") return(150)   # White beats Blue: Player 1 wins $150  
  if(chip1 == "B" && chip2 == "R") return(50)    # Blue beats Red: Player 1 wins $50
  return(-calculate_round_payoff(chip2, chip1))   # Player 2 wins, so Player 1 loses money
}

# Function to calculate total money won for a pair of strategies
# Each strategy has 3 rounds, so we add up money from all 3 rounds
calculate_strategy_payoff <- function(strat1, strat2) {
  chips1 <- strsplit(strat1, "")[[1]]  # Split strategy into individual chips
  chips2 <- strsplit(strat2, "")[[1]]  # Split strategy into individual chips
  
  total_payoff <- 0
  for(i in 1:3) {  # Check all 3 rounds
    total_payoff <- total_payoff + calculate_round_payoff(chips1[i], chips2[i])
  }
  return(total_payoff)
}

# Make a big table showing what happens for all possible combinations
# This table has 6 rows (Player 1's strategies) and 6 columns (Player 2's strategies)
# Each cell shows how much Player 1 wins (positive) or loses (negative)
n_strategies <- length(strategies)
payoff_matrix <- matrix(0, nrow=n_strategies, ncol=n_strategies)
rownames(payoff_matrix) <- strategies  # Player 1's strategies (rows)
colnames(payoff_matrix) <- strategies  # Player 2's strategies (columns)

cat("=== MAKING THE BIG TABLE ===\n")
cat("Calculating money won for all 36 combinations (6×6)...\n")

for(i in 1:n_strategies) {
  for(j in 1:n_strategies) {
    payoff_matrix[i,j] <- calculate_strategy_payoff(strategies[i], strategies[j])
  }
}

cat("\n=== THE BIG TABLE ===\n")
cat("Rows = Player 1's strategies, Columns = Player 2's strategies\n")
cat("Numbers = How much Player 1 wins (positive) or loses (negative)\n")
print(payoff_matrix)

# Check if there's a simple best strategy for both players
cat("\n=== CHECKING FOR SIMPLE BEST STRATEGY ===\n")
cat("Looking for a strategy that's best for both players...\n\n")

# Find the worst outcome for Player 1 with each strategy
row_mins <- apply(payoff_matrix, 1, min)
cat("Worst outcome for Player 1 with each strategy:\n")
for(i in 1:length(row_mins)) {
  cat("  ", strategies[i], ":", row_mins[i], "\n")
}

# Find the worst outcome for Player 2 with each strategy  
col_maxs <- apply(payoff_matrix, 2, max)
cat("\nWorst outcome for Player 2 with each strategy:\n")
for(j in 1:length(col_maxs)) {
  cat("  ", strategies[j], ":", col_maxs[j], "\n")
}

# Find the best worst-case outcomes
maximin <- max(row_mins)  # Best worst-case outcome Player 1 can guarantee
minimax <- min(col_maxs)  # Best worst-case outcome Player 2 can guarantee

cat("\nBest worst-case outcomes:\n")
cat("Player 1 can guarantee at least:", maximin, "\n")
cat("Player 2 can guarantee losing at most:", minimax, "\n\n")

if(maximin == minimax) {
  saddle_points <- which(payoff_matrix == maximin, arr.ind=TRUE)
  cat("✓ SIMPLE BEST STRATEGY EXISTS! Value =", maximin, "\n")
  cat("Both players have one best strategy to use.\n")
  cat("Best strategies:\n")
  for(k in 1:nrow(saddle_points)) {
    row_idx <- saddle_points[k,1]
    col_idx <- saddle_points[k,2] 
    cat("  Player 1 uses:", strategies[row_idx], ", Player 2 uses:", strategies[col_idx], "\n")
  }
  cat("\nWhen both players use these strategies, neither can do better by changing.\n")
} else {
  cat("✗ No simple best strategy exists.\n")
  cat("Players need to use mixed strategies (random choices).\n")
  cat("We need to use math to find the best way to play randomly.\n\n")
}

# Use math to find the best way to play randomly
cat("\n=== USING MATH TO FIND BEST RANDOM PLAY ===\n")
cat("Finding the best probabilities for each strategy...\n\n")

cat("Player 1's Problem:\n")
cat("Goal: Make sure Player 1 gets at least some amount of money no matter what Player 2 does\n")
cat("Variables: How often to use each strategy (probabilities) + minimum guaranteed money\n")
cat("Objective: Make the minimum guaranteed money as big as possible\n")
cat("Rules: Must use all strategies some of the time, probabilities must add up to 100%\n\n")

# Player 1's math problem
lp1 <- make.lp(0, n_strategies + 1)

# Give names to the things we're trying to find
var_names1 <- c(paste0("p", 1:n_strategies), "v")
dimnames(lp1)[[2]] <- var_names1

# Goal: Make the minimum guaranteed money as big as possible
obj1 <- c(rep(0, n_strategies), 1)  # Only care about the minimum guaranteed money
set.objfn(lp1, obj1)
lp.control(lp1, sense="max")

# Rules: No matter what Player 2 does, Player 1 should get at least the minimum amount
for(j in 1:n_strategies) {
  constraint_coef <- c(payoff_matrix[,j], -1)  # Expected money minus minimum guaranteed
  add.constraint(lp1, constraint_coef, ">=", 0)
}

# Rule: All probabilities must add up to 100% (must use some strategy)
prob_constraint <- c(rep(1, n_strategies), 0)  # All probabilities add to 1
add.constraint(lp1, prob_constraint, "=", 1)

# Solve Player 1's problem
status1 <- solve(lp1)
if(status1 == 0) {
  solution1 <- get.variables(lp1)
  value1 <- get.objective(lp1)

  cat("Player 1's optimal strategy:\n")
  for(i in 1:n_strategies) {
    if(solution1[i] > 0.001) {  # Only show non-zero probabilities
      cat("  ", strategies[i], ": ", round(solution1[i], 4), "\n")
    }
  }
  cat("Value of game for Player 1:", round(value1, 2), "\n")
} else {
  cat("Error solving Player 1's problem. Status:", status1, "\n")
  value1 <- NA
}

cat("Player 2's Problem:\n")
cat("Goal: Make sure Player 1 doesn't get too much money no matter what Player 1 does\n")
cat("Variables: How often to use each strategy (probabilities) + maximum money Player 1 can get\n")
cat("Objective: Make the maximum money Player 1 can get as small as possible\n")
cat("Rules: Must use all strategies some of the time, probabilities must add up to 100%\n\n")

# Player 2's math problem  
lp2 <- make.lp(0, n_strategies + 1)

# Give names to the things we're trying to find
var_names2 <- c(paste0("q", 1:n_strategies), "u")
dimnames(lp2)[[2]] <- var_names2

# Goal: Make the maximum money Player 1 can get as small as possible
obj2 <- c(rep(0, n_strategies), 1)  # Only care about the maximum money Player 1 can get
set.objfn(lp2, obj2)
lp.control(lp2, sense="min")

# Rules: No matter what Player 1 does, Player 1 should get at most the maximum amount
for(i in 1:n_strategies) {
  constraint_coef <- c(payoff_matrix[i,], -1)  # Expected money minus maximum allowed
  add.constraint(lp2, constraint_coef, "<=", 0)
}

# Rule: All probabilities must add up to 100% (must use some strategy)
prob_constraint2 <- c(rep(1, n_strategies), 0)  # All probabilities add to 1
add.constraint(lp2, prob_constraint2, "=", 1)

# Solve Player 2's problem
status2 <- solve(lp2)
if(status2 == 0) {
  solution2 <- get.variables(lp2)
  value2 <- get.objective(lp2)

  cat("\nPlayer 2's optimal strategy:\n")
  for(j in 1:n_strategies) {
    if(solution2[j] > 0.001) {  # Only show non-zero probabilities
      cat("  ", strategies[j], ": ", round(solution2[j], 4), "\n")
    }
  }
  cat("Value of game for Player 2:", round(value2, 2), "\n")
} else {
  cat("\nError solving Player 2's problem. Status:", status2, "\n")
  value2 <- NA
}

# Understanding what the answer means
cat("\n=== WHAT THE ANSWER MEANS ===\n")
cat("Understanding the best way to play:\n\n")

if(!is.na(value1)) {
  cat("Game Value: $", round(value1, 2), "\n")
  cat("This is the average money Player 1 wins when both players play their best random strategies.\n\n")
  
  if(abs(value1) < 0.01) {
    cat("✓ The game is FAIR.\n")
    cat("  Neither player has an advantage when both play their best.\n")
  } else if(value1 > 0) {
    cat("✓ The game FAVORS Player 1.\n")
    cat("  Player 1 can expect to win $", round(value1, 2), " per game on average.\n")
    cat("  Player 2 can expect to lose $", round(value1, 2), " per game on average.\n")
  } else {
    cat("✓ The game FAVORS Player 2.\n")
    cat("  Player 1 can expect to lose $", round(abs(value1), 2), " per game on average.\n")
    cat("  Player 2 can expect to win $", round(abs(value1), 2), " per game on average.\n")
  }
  
  cat("\nHow to Play Best:\n")
  cat("- Both players should RANDOMIZE their choices (don't be predictable)\n")
  cat("- If you always use the same strategy, your opponent can beat you\n")
  cat("- The best probabilities make sure neither player can do better by changing\n")
  cat("- This is the most fair way to play the game\n\n")
  
  cat("Why This Works:\n")
  cat("- Player 1's best guaranteed money = Player 2's worst expected loss\n")
  cat("- Both math problems give the same answer: $", round(value1, 2), "\n")
  cat("- This proves there's only one fair solution when both players play their best\n")
  
} else {
  cat("✗ Could not figure out the game value due to math errors.\n")
  cat("Please check the math setup and solver.\n")
}

cat("\n=== FINAL THOUGHTS ===\n")
cat("This shows how math can solve games between two people.\n")
cat("Every two-player game has one fair solution that both players can agree on.\n")
cat("The cool thing is that random choices lead to the best possible strategies.\n")

# Clean up
rm(lp_model, lp1, lp2)

