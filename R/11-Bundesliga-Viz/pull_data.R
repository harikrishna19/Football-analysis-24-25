

# Getting Bundesliga data for season 2022/23,2023/24,2024/25,2025/26,2026/27*
# 4 full seasons and the current season analysis

library(engsoccerdata)
library(dplyr)
library(purrr)

# 2022-2024: historical data
hist_tables <- map_dfr(2022:2024, function(s) {
  maketable(df = germany, Season = s, tier = 1) %>%
    mutate(Season = s)
})

# 2025: current data
t2025 <- maketable(df = germany_current(), Season = 2025, tier = 1) %>%
  mutate(Season = 2025)

# 2026: maketable() doesn't work for the ongoing season, so build the table from match results
calc_standings <- function(matches) {
  home <- matches %>% transmute(team = home,    gf = hgoal, ga = vgoal)
  away <- matches %>% transmute(team = visitor, gf = vgoal, ga = hgoal)
  
  bind_rows(home, away) %>%
    group_by(team) %>%
    summarise(
      GP   = n(),
      W   = sum(gf > ga),
      D   = sum(gf == ga),
      L   = sum(gf < ga),
      gf  = sum(gf),
      ga  = sum(ga),
      gd  = gf - ga,
      Pts = 3 * W + D,
      .groups = "drop"
    ) %>%
    arrange(desc(Pts), desc(gd), desc(gf)) %>%
    mutate(Pos = row_number())
}

cur <- germany_current(Season = 2026)
matches_2026 <- cur %>% filter(tier == 1)
t2026 <- calc_standings(matches_2026) %>%
  mutate(Season = 2026)

# Combine all seasons
t2026$Pos<-as.character(t2026$Pos)
final_df <- bind_rows(hist_tables, t2025,t2026)

write.csv(final_df, "standings.csv", row.names = FALSE)
