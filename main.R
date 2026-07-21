library(dplyr)
library(ggplot2)

df_players = read.csv("data/squads_and_players.csv")
df_teams = read.csv("data/teams.csv")

v = df_players %>%
  select(player_id, team_id, player_name, market_value_eur, goals)

t = df_teams %>%
  select(team_id, team_name, fifa_code)

j = v %>%
  left_join(t, by = "team_id") %>%
  group_by(team_name) %>%
  summarise(team_value = sum(market_value_eur)) %>%
  mutate(vs_cat = case_when(
    team_name == "France" ~ "FRA/MAR",
    team_name == "Morocco" ~ "FRA/MAR",
    team_name == "Spain" ~ "BEL/ESP",
    team_name == "Belgium" ~ "BEL/ESP",
    team_name == "England" ~ "ENG/NOR",
    team_name == "Norway" ~ "ENG/NOR",
    team_name == "Argentina" ~ "ARG/SUI",
    team_name == "Switzerland" ~ "ARG/SUI"
  )) %>%
  filter(!is.na(vs_cat))



ggplot(data = j, aes(x = vs_cat, y = team_value, fill = team_name)) +
  geom_bar(stat = "identity", position = "dodge") +
    scale_fill_manual(
    values = c(
        "France" = "#1e90ff",        
        "Morocco" = "#006233",       
        "Spain" = "#c60c1e",         
        "Belgium" = "#000000",       
        "England" = "#012169",       
        "Norway" = "#ba0c2f",        
        "Argentina" = "#74acdf",     
        "Switzerland" = "#da291c"    
    )
) +
  labs(
    title = "FIFA Team Market Value",
    subtitle = "Round of 8",
    x = "Team Matchups",
    y = "Team Market Value (euro)"
  ) +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 15),
    plot.title = element_text(size = 20),
    plot.subtitle = element_text(size = 15)
  ) +
  scale_y_continuous(labels = scales::label_number(big.mark=","))
