# Julio Emilio Torres Corea
# Final Stats Project - MATH 4200
# Does Hosting the FIFA World Cup Provide a Competitive Advantage?

# Importing the datasets
tournaments = read.csv("tournaments_curated.csv")
hosts = read.csv("host_countries_curated.csv")
teams = read.csv("qualified_teams_curated.csv")
matches = read.csv("team_appearances_curated.csv")

# Selecting men's tournaments
men_tournaments = subset(tournaments, men == TRUE)

# Getting the IDs of men's tournaments
men_ids = men_tournaments$tournament_id

# Filtering the other datasets.
# The %in% operator checks if elements from one vector exist inside another vector,
# returning a logical vector of TRUE or FALSE values.
men_hosts = subset(hosts, tournament_id %in% men_ids)
men_teams = subset(teams, tournament_id %in% men_ids)
men_matches = subset(matches, tournament_id %in% men_ids)

# Checking the number of observations
nrow(men_tournaments)
nrow(men_hosts)
nrow(men_teams)
nrow(men_matches)

# Exploring tournament information
head(men_tournaments)

# Exploring tournament progression
table(men_teams$progress)

# Sorting tournaments by year
men_tournaments = men_tournaments[order(men_tournaments$year), ]

# Displaying the main columns
men_tournaments[, c("year", "host_country", "host_won", "count_teams")]

# Identify host teams
men_hosts$is_host = TRUE

# Combine team information with host status
team_data = merge(
  men_teams,
  men_hosts[, c("tournament_id", "team_id", "is_host")],
  by = c("tournament_id", "team_id"),
  all.x = TRUE
)

# Assign FALSE to non-host teams
team_data$is_host[is.na(team_data$is_host)] = FALSE

# Count host and non-host teams
table(team_data$is_host)

# ============================================================================
# TOPIC 1 — TOURNAMENT PROGRESSION (TOP 4)
# Research question: Do host nations advance further in the World Cup?
# ============================================================================

# Tournament progression of host nations
host_progress = table(team_data$progress[team_data$is_host])

# Adjust graph margins
par(mar = c(5, 12, 4, 2))

# Create horizontal bar chart
barplot(host_progress,
        horiz = TRUE,
        main = "Tournament Progression of Host Nations",
        xlab = "Number of Host Teams",
        las = 1,
        cex.names = 0.8)

# Identify teams that reached the final four
team_data$top4 = team_data$progress %in% c(
  "final",
  "final round",
  "semi-finals",
  "third-place match"
)

# Calculate percentages within each group
top4_table = table(team_data$is_host, team_data$top4)

top4_percent = prop.table(top4_table, 1) * 100

round(top4_percent, 2)

# Percentage of teams reaching the Top 4
top4_host_percent = top4_percent[, "TRUE"]

# Create bar chart
barplot(top4_host_percent,
        names.arg = c("Non-host", "Host"),
        main = "World Cup Final Four: Host vs Non-Host",
        xlab = "Host Status",
        ylab = "Percentage Reaching Top 4",
        ylim = c(0, 100))

# ============================================================================
# TOPIC 2 — GOAL DIFFERENCE PER MATCH
# Research question: Do host nations have a higher goal difference per match
# than non-host nations?
# ============================================================================

# Calculate average goal difference for each team in each tournament
goal_stats = aggregate(
  goal_differential ~ tournament_id + team_id,
  data = men_matches,
  FUN = mean
)

# Rename the new variable
names(goal_stats)[3] = "goal_diff_per_match"

# Display the first six rows
head(goal_stats)

# Add goal difference statistics to team data
team_data = merge(
  team_data,
  goal_stats,
  by = c("tournament_id", "team_id"),
  all.x = TRUE
)

# Check the number of observations
nrow(team_data)

# Check for missing values
sum(is.na(team_data$goal_diff_per_match))

# Compare goal difference distributions
boxplot(goal_diff_per_match ~ is_host,
        data = team_data,
        names = c("Non-host", "Host"),
        main = "Goal Difference per Match",
        xlab = "Host Status",
        ylab = "Average Goal Difference")

# Identify the host team with the lowest goal difference, just out of curiosity
subset(team_data,
       is_host == TRUE & goal_diff_per_match < -1.5,
       select = c(team_name, tournament_name, goal_diff_per_match))

# Mean goal difference by host status
aggregate(goal_diff_per_match ~ is_host,
          data = team_data,
          FUN = mean)

# Median goal difference by host status
aggregate(goal_diff_per_match ~ is_host,
          data = team_data,
          FUN = median)

# Standard deviation by host status
aggregate(goal_diff_per_match ~ is_host,
          data = team_data,
          FUN = sd)

# Average goal difference of hosts in each tournament
host_means = aggregate(
  goal_diff_per_match ~ tournament_id,
  data = subset(team_data, is_host == TRUE),
  FUN = mean
)

names(host_means)[2] = "host_avg"

# Average goal difference of non-hosts in each tournament
nonhost_means = aggregate(
  goal_diff_per_match ~ tournament_id,
  data = subset(team_data, is_host == FALSE),
  FUN = mean
)

names(nonhost_means)[2] = "nonhost_avg"

# Combine both averages
tournament_comparison = merge(
  host_means,
  nonhost_means,
  by = "tournament_id"
)

# Calculate the difference
tournament_comparison$difference =
  tournament_comparison$host_avg -
  tournament_comparison$nonhost_avg

# Explore the differences
summary(tournament_comparison$difference)

# Count tournaments
nrow(tournament_comparison)

# Histogram of tournament differences
hist(tournament_comparison$difference,
     main = "Host Advantage Across World Cups",
     xlab = "Difference in Average Goal Difference",
     ylab = "Frequency")

# Add a reference line at zero
abline(v = 0, lty = 2)

# Check approximate normality
qqnorm(tournament_comparison$difference,
       main = "Normal Q-Q Plot of Tournament Differences")

qqline(tournament_comparison$difference)

# Number of tournaments with host advantage
sum(tournament_comparison$difference > 0)

# Number of tournaments without host advantage
sum(tournament_comparison$difference < 0)

# One-sample t-test for host advantage
t.test(tournament_comparison$difference,
       mu = 0,
       alternative = "greater")

# Sign test for positive tournament differences
binom.test(
  sum(tournament_comparison$difference > 0),
  sum(tournament_comparison$difference != 0),
  p = 0.5,
  alternative = "greater"
)

# 95% two-sided confidence interval
t.test(tournament_comparison$difference,
       mu = 0,
       alternative = "two.sided",
       conf.level = 0.95)

# ============================================================================
# TOPIC 3 — POINTS PER MATCH
# Research question: Do host nations earn more points per match than
# non-host nations?
# ============================================================================

# Assign standardized points to each match
men_matches$points = 0

# Three points for a win
men_matches$points[men_matches$goals_for >
                     men_matches$goals_against] = 3

# One point for a draw
men_matches$points[men_matches$goals_for ==
                     men_matches$goals_against] = 1

# Average points per match for each team and tournament
points_stats = aggregate(
  points ~ tournament_id + team_id,
  data = men_matches,
  FUN = mean
)

names(points_stats)[3] = "points_per_match"

# Add results to our main dataset
team_data = merge(
  team_data,
  points_stats,
  by = c("tournament_id", "team_id"),
  all.x = TRUE
)

# Compare average points per match
aggregate(points_per_match ~ is_host,
          data = team_data,
          FUN = mean)

# Average points of host teams
host_points = aggregate(
  points_per_match ~ tournament_id,
  data = subset(team_data, is_host == TRUE),
  FUN = mean
)

names(host_points)[2] = "host_avg"

# Average points of non-host teams
nonhost_points = aggregate(
  points_per_match ~ tournament_id,
  data = subset(team_data, is_host == FALSE),
  FUN = mean
)

names(nonhost_points)[2] = "nonhost_avg"

# Combine both averages
points_comparison = merge(
  host_points,
  nonhost_points,
  by = "tournament_id"
)

# Calculate the host advantage
points_comparison$difference =
  points_comparison$host_avg -
  points_comparison$nonhost_avg

# Explore the differences
summary(points_comparison$difference)

# Number of tournaments
nrow(points_comparison)

# World Cups with a positive host advantage
sum(points_comparison$difference > 0)

# World Cups with a negative host advantage
sum(points_comparison$difference < 0)

# World Cups with no difference
sum(points_comparison$difference == 0)

# Histogram of differences in points per match
hist(points_comparison$difference,
     main = "Host Advantage in Points per Match",
     xlab = "Difference in Points per Match",
     ylab = "Frequency")

# Reference line for no difference
abline(v = 0, lty = 2)

# Check approximate normality
qqnorm(points_comparison$difference,
       main = "Normal Q-Q Plot of Points Differences")

qqline(points_comparison$difference)

# Sign test for points per match
binom.test(
  sum(points_comparison$difference > 0),
  sum(points_comparison$difference != 0),
  p = 0.5,
  alternative = "greater"
)

# One-sample t-test for points per match
t.test(points_comparison$difference,
       mu = 0,
       alternative = "greater")

# 95% two-sided confidence interval
t.test(points_comparison$difference,
       mu = 0,
       alternative = "two.sided",
       conf.level = 0.95)

# CONTINUING TOPIC 1 — TOURNAMENT PROGRESSION: PERMUTATION TEST
# We now test whether host nations reach the Top 4 more often than expected.

# Count host teams that reached the Top 4
observed_top4 = sum(team_data$is_host & team_data$top4)

observed_top4

# Proportion of teams reaching Top 4 in each tournament
top4_rates = aggregate(
  top4 ~ tournament_id,
  data = team_data,
  FUN = mean
)

# Number of host teams in each tournament
host_counts_table = aggregate(
  is_host ~ tournament_id,
  data = team_data,
  FUN = sum
)

# Combine the results
expected_table = merge(
  top4_rates,
  host_counts_table,
  by = "tournament_id"
)

# Expected number of hosts reaching Top 4
expected_top4 = sum(
  expected_table$top4 * expected_table$is_host
)

expected_top4

# Prepare tournament data for the permutation test
tournament_top4 = split(team_data$top4,
                        team_data$tournament_id)

host_counts_vector = tapply(team_data$is_host,
                     team_data$tournament_id,
                     sum)

# Run 10,000 simulations
set.seed(2026)

B = 10000
simulated_top4 = numeric(B)

for (b in 1:B) {
  total = 0
  
  for (id in names(tournament_top4)) {
    random_hosts = sample(tournament_top4[[id]],
                          size = host_counts_vector[[id]],
                          replace = FALSE)
    
    total = total + sum(random_hosts)
  }
  
  simulated_top4[b] = total
}

# Calculate the simulated p-value
p_value = (sum(simulated_top4 >= observed_top4) + 1) / (B + 1)

p_value

# Plot the simulated distribution
hist(simulated_top4,
     main = "Permutation Test: Host Nations Reaching Top 4",
     xlab = "Number of Hosts Reaching Top 4",
     ylab = "Frequency")

# Show the observed number
abline(v = observed_top4, col = "red", lwd = 2)

# Add year and host country to goal difference results
results = merge(
  men_tournaments[, c("tournament_id", "year", "host_country")],
  tournament_comparison[, c("tournament_id", "difference")],
  by = "tournament_id"
)

names(results)[4] = "goal_diff_advantage"

# Add points per match results
results = merge(
  results,
  points_comparison[, c("tournament_id", "difference")],
  by = "tournament_id"
)

names(results)[5] = "points_advantage"

# Top 4 rate for host teams
host_top4 = aggregate(
  top4 ~ tournament_id,
  data = subset(team_data, is_host == TRUE),
  FUN = mean
)

names(host_top4)[2] = "host_top4_rate"

# Top 4 rate for non-host teams
nonhost_top4 = aggregate(
  top4 ~ tournament_id,
  data = subset(team_data, is_host == FALSE),
  FUN = mean
)

names(nonhost_top4)[2] = "nonhost_top4_rate"

# Add Top 4 statistics
results = merge(results, host_top4, by = "tournament_id")
results = merge(results, nonhost_top4, by = "tournament_id")

# Calculate Top 4 advantage
results$top4_advantage =
  results$host_top4_rate - results$nonhost_top4_rate

# Sort by year
results = results[order(results$year), ]

# World Cups without a host advantage in at least one indicator
subset(results,
       goal_diff_advantage < 0 |
         points_advantage < 0 |S
         top4_advantage <= 0,
       select = c(year, host_country,
                  goal_diff_advantage,
                  points_advantage,
                  top4_advantage))

# Count tournaments with positive host advantage
positive_counts = c(
  "Goal Difference" = sum(results$goal_diff_advantage > 0),
  "Points per Match" = sum(results$points_advantage > 0),
  "Top 4" = sum(results$top4_advantage > 0)
)

positive_counts

# Visualize positive host advantages
barplot(positive_counts,
        main = "World Cups with a Positive Host Advantage",
        ylab = "Number of World Cups",
        ylim = c(0, 22),
        las = 2)

# Summarize the three statistical tests
# t-test p-values are two-sided; Top 4 p-value is one-sided permutation.
summary_results = data.frame(
  Indicator = c("Goal Difference", "Points per Match", "Top 4"),
  Result = c(
    round(mean(tournament_comparison$difference), 3),
    round(mean(points_comparison$difference), 3),
    observed_top4
  ),
  P_Value = c(
    t.test(tournament_comparison$difference)$p.value,
    t.test(points_comparison$difference)$p.value,
    p_value
  )
)

# Display the results
print(summary_results, row.names = FALSE)
