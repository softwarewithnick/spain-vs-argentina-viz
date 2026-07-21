library(dplyr)
library(tidyr)
library(ggplot2)

# Read in relevant data
df_ts = read.csv("data/match_team_stats.csv")
df_m = read.csv("data/matches.csv")
df_t = read.csv('data/teams.csv')

# Identify the match_id for the championship match
final_match_id = tail(df_m$match_id, 1)

# Grab team_name associated with team_id for Spain/Argentina
df_t_f = df_t %>%
  filter(team_name %in% c("Argentina", "Spain")) %>%
  select(team_name, team_id)

# Filter team stats for the final match
df_ts_f = df_ts %>%
  filter(match_id == final_match_id)

# Join the team stats for the final match with the corresponding team names
df_joined = df_ts_f %>%
  left_join(df_t_f, by = "team_id")

# Make the data "long" for easy plotting
df_joined_long = df_joined %>%
  pivot_longer(
    cols = names(df_joined[3:9]),
    names_to = "stat",
    values_to = "value"
  )

# Basic Plot
p_basic = ggplot(data = df_joined_long %>% group_by(team_name), aes(x = stat, y = value, fill = team_name)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("Argentina" = "lightblue", "Spain" = "Red"))


# More Detailed Plot
p_detailed = ggplot(data = df_joined_long %>% group_by(team_name), aes(x = stat, y = value, fill = team_name)) +
  geom_histogram(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("Spain" = "red", "Argentina" = "lightblue"), name = "Country") +
  scale_x_discrete(
    labels = c("corners" = "Corners", "fouls" = "Fouls", "offsides" = "Offsides",
   "possession_pct" = "Possession %", "saves" = "Saves", "shots_on_target" = "Shots on Target",
   "total_shots" = "Total Shots")
  ) +
  geom_text(aes(label = value), position = position_dodge(width = 1), vjust = -0.5) +
  labs(
    title = "Spain vs Argentina",
    subtitle = "Match Summary Stats",
    x = "Stat",
    y = "Value"
  ) +
  theme(
    plot.title = element_text(size = 20, face = "bold"),
    axis.text = element_text(size = 15, angle = 45, hjust = 1),
    axis.title = element_text(size = 20, face = "bold"),
    legend.position = "top",
    legend.title = element_text(face = "bold", size = 15),
    legend.text = element_text(size = 15)
  )

p_detailed


# save output
ggsave(plot = p_basic, filename = "p_basic.png")
ggsave(plot = p_detailed, filename = "p_detailed.png")
