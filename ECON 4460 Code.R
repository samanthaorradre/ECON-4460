#upload NBA data from GitHub
install.packages(c("hoopR", "dplyr"))

library(hoopR)
library(dplyr)

seasons <- 2021:2025

schedule <- load_nba_schedule(seasons = seasons) %>%
  filter(season_type == 2) %>%  # regular season
  select(game_id, season, attendance)

team_games <- load_nba_team_box(seasons = seasons) %>%
  filter(season_type == 2) %>%
  left_join(schedule, by = c("game_id", "season"))

write.csv(team_games, "nba_team_games_2021_2025.csv", row.names = FALSE)

#view data
View(team_games)

#change datafile name
NBA_Data <- team_games
View(NBA_Data)

#upload WNBA datafile
WNBA_team_stats <- read.csv(file.choose())
View(WNBA_team_stats)

WNBA_team_stats <- read.csv(file.choose())
#accidentally uploaded wrong file, fix now
View(WNBA_team_stats)

#upload WNBA attendance records
install.packages("readxl")
library(readxl)

WNBA_attendance <- read_excel(
  file.choose(),
  sheet = "Clean_Data"
)

View(WNBA_attendance)

#rename WNBA team stat columns to be cohesive
#first install dplyr package
install.packages("dplyr")
library(dplyr)

WNBA_team_stats <- WNBA_team_stats %>%
  dplyr::rename(
    AST = Tm_AST,
    STL = Tm_STL,
    BLK = Tm_BLK,
    PF = Tm_PF,
    TPA = Tm_3PA,
    FTM = Tm_FT
  )
#view names to see changes
names(WNBA_team_stats)

#change NBA gameplay variable names to be cohesive
NBA_Data <- NBA_Data %>%
  dplyr::rename(
    AST = assists,
    STL = steals,
    BLK = blocks,
    PF = fouls,
    FTM = field_goals_made
  )

#view changed NBA names
names(NBA_Data)

#fix mixup between variables
NBA_Data <- NBA_Data %>%
  dplyr::rename(
    three_point_field_goals_attempted = FTM,
    FTM = free_throws_made,
  )
names(NBA_Data)
#finish changing last NBA variables
NBA_Data <- NBA_Data %>%
  dplyr::rename(
    Team = team_abbreviation,
    Season = season,
    Attendance = attendance
  )
names(NBA_Data)

#joining NBA_Data and NBA_Attendance records
#upload NBA_Clean stats
library(readxl)
NBA_attendance <- read_excel(
  file.choose(),
  sheet = "NBA Clean"
)

View(NBA_attendance)

#now join data sets together
library(readxl)
library(dplyr)

NBA_attendance <- read_excel(file.choose(), sheet = "NBA Clean")

capacity_lookup <- unique(
  NBA_attendance[c("Team", "Season", "ArenaCap")]
)
NBA_Data <- left_join(
  NBA_Data,
  capacity_lookup,
  by = c("Team","Season")
)

#calculate percent of arena filled
NBA_Data$PctFilled <- NBA_Data$Attendance / NBA_Data$ArenaCap

#double check
View(NBA_Data)

#add WinPct to NBA data set
NBA_WinPct <- unique(NBA_attendance[c("Team","Season","WinPct")])
NBA_Data <- dplyr::left_join(
  NBA_Data,
  NBA_WinPct,
  by = c("Team","Season")
)
View(NBA_Data)

#REDO WinPct from WNBA data so it is a running log before each game
library(dplyr)

#get game results
WNBA_game_stats <- WNBA_team_stats %>%
  mutate(
    Date = as.Date(Date),
    Season = as.integer(Season),
    GameWin = as.integer(Tm_Pts > Opp_Pts)
  )
#each team's final winpct from previous seasons
WNBA_season_record <- WNBA_game_stats %>%
  group_by(Team, Season) %>%
  summarise(
    FinalWinPct = mean(GameWin, na.rm = TRUE),
    .groups = "drop"
  )
#match the seasons to prior record
WNBA_prior_record <- WNBA_season_record %>%
  transmute(
    Team,
    Season = Season + 1L,
    PriorSeasonWinPct = FinalWinPct
  )
#calc pregame winpct before each game
WNBA_team_stats_running <- WNBA_game_stats %>%
  left_join(WNBA_prior_record, by = c("Team", "Season")) %>%
  arrange(Team, Season, Date) %>%
  group_by(Team, Season) %>%
  mutate(
    Games_Before = row_number() - 1L,
    Wins_Before = cumsum(GameWin) - GameWin,
    WinPct_PreGame = if_else(
      Games_Before == 0,
      PriorSeasonWinPct,
      Wins_Before / Games_Before
    )
  ) %>%
  ungroup()
#join winpct to WNBA_Home_Stats
WNBA_Home_Stats <- WNBA_team_stats_running %>%
  filter(Home == 1) %>%
  transmute(
    Date, Season, Team, TPA, FTM, AST, STL, BLK, PF,
    WinPct = WinPct_PreGame,
    Possessions = Tm_poss
  )
View(WNBA_Home_Stats)
#winpct is now running log
#previous seasons with no wins/losses = NA for first game

#join attendance records to WNBA_team_stats
library(dplyr)

WNBA_attendance <- WNBA_attendance %>%
  mutate(
    Year = as.integer(as.character(Year)),
    Day = as.integer(as.character(Day)),
    Month_text = tolower(trimws(as.character(Month))),
    Month_num = suppressWarnings(as.integer(Month_text)),
    Month_num = coalesce(
      Month_num,
      match(Month_text, tolower(month.name))
    ),
    Month_num = coalesce(
      Month_num,
      match(sub("\\.$", "", Month_text), tolower(month.abb))
    ),
    Date = lubridate::make_date(Year, Month_num, Day)
  )

#recalculate winpct to avoid 0
WNBA_WinPct <- WNBA_team_stats %>%
  mutate(Season = as.integer(Season)) %>%
  group_by(Team, Season) %>%
  summarise(
    WinPct = mean(Tm_Pts > Opp_Pts, na.rm = TRUE),
    .groups = "drop"
  )
#keep only the home team's game-log rows + gameplay variables
#for WNBA
WNBA_Home_Stats <- WNBA_team_stats %>%
  mutate(
    Date = as.Date(Date),
    Season = as.integer(Season)
  ) %>%
  filter(Home == 1) %>%
  left_join(WNBA_WinPct, by = c("Team", "Season")) %>%
  transmute(
    Date,
    WinPct
  )
#for NBA
NBA_Home_Stats <- NBA_Data %>%
  filter(team_home_away == "home")
View(NBA_Home_Stats)

#join the attendance log to WNBA_team_Stats
WNBA_Data <- WNBA_attendance %>%
  left_join(
    WNBA_Home_Stats,
    by = c("Date", "Season", "Team")
  )

#correcting abbreviations in WNBA_team_stats
#also changing home_abr to Team
WNBA_attendance <- WNBA_attendance %>%
  mutate(
    Home_Abbr = case_when(
      `Home Team` == "Atlanta Dream" ~ "ATL",
      `Home Team` == "Chicago Sky" ~ "CHI",
      `Home Team` == "Connecticut Sun" ~ "CON",
      `Home Team` == "Dallas Wings" ~ "DAL",
      `Home Team` == "Golden State Valkyries" ~ "GSV",
      `Home Team` == "Indiana Fever" ~ "IND",
      `Home Team` == "Las Vegas Aces" ~ "LVA",
      `Home Team` == "Los Angeles Sparks" ~ "LAS",
      `Home Team` == "Minnesota Lynx" ~ "MIN",
      `Home Team` == "New York Liberty" ~ "NYL",
      `Home Team` == "Phoenix Mercury" ~ "PHO",
      `Home Team` == "Seattle Storm" ~ "SEA",
      `Home Team` == "Washington Mystics" ~ "WAS",
      TRUE ~ NA_character_
    )
  )

#IGNORE THIS UNTIL YOU FIND REBUILD IN CODE
#fixing the dropped columns for variables
#add Tm_poss to transmute & reran join
WNBA_Home_Stats <- WNBA_team_stats %>%
  mutate(
    Date = as.Date(Date),
    Season = as.integer(Season)
  ) %>%
  filter(Home == 1) %>%
  left_join(WNBA_WinPct, by = c("Team", "Season")) %>%
  transmute(
    Date,
    Year = Season,
    Team,
    TPA,
    FTM,
    AST,
    STL,
    BLK,
    PF,
    WinPct,
    Possessions = Tm_poss
  )

WNBA_Data <- WNBA_attendance %>%
#rename "Home_Abbr" in each set to "Team"
  rename(Team = Home_Abbr)

WNBA_Data <- WNBA_attendance %>%
  left_join(
    WNBA_Home_Stats,
    by = c("Date", "Year", "Team")
  )

#left join the Home_Abbr from WNBA_attendance to Team in WNBA_Data
WNBA_Data <- WNBA_attendance %>%
  left_join(
    WNBA_Home_Stats,
    by = c("Date", "Year", "Home_Abbr" = "Team")
  )
#nowrerun transmute with Tm_poss
names(WNBA_attendance)

#check if Team is in both sets
names(WNBA_attendance)
names(WNBA_Home_Stats)

#change Home_Abbr in WNBA_attendance to Team
#also change Year to Season
if ("Year" %in% names(WNBA_attendance)) {
  WNBA_attendance <- WNBA_attendance %>%
    rename(Season = Year)
}

if (!"Team" %in% names(WNBA_attendance)) {
  if ("Home_Abbr" %in% names(WNBA_attendance)) {
    WNBA_attendance <- WNBA_attendance %>%
      rename(Team = Home_Abbr)
  } else if ("Home_Abr" %in% names(WNBA_attendance)) {
    WNBA_attendance <- WNBA_attendance %>%
      rename(Team = Home_Abr)
  }
}

#REBUILD WNBA_Home_Stats to have correct names (Season, Team) & gameplay variables
WNBA_Home_Stats <- WNBA_team_stats %>%
  mutate(
    Date = as.Date(Date),
    Season = as.integer(Season)
  ) %>%
  filter(Home == 1) %>%
  left_join(WNBA_WinPct, by = c("Team", "Season")) %>%
  transmute(
    Date,
    Season,
    Team,
    TPA,
    FTM,
    AST,
    STL,
    BLK,
    PF,
    WinPct,
    Possessions = Tm_poss
  )

WNBA_Data <- WNBA_attendance %>%
  left_join(
    WNBA_Home_Stats,
    by = c("Date", "Season", "Team")
  )

#renaming Year & Home_Abbr to Season & Team
WNBA_Data <- WNBA_attendance %>%
  left_join(
    WNBA_Home_Stats,
    by = c("Date", "Year", "Home_Abbr")
  ) %>%
  rename(
    Team = Home_Abbr,
    Season = Year
  )

View(WNBA_Home_Stats)
View(WNBA_team_stats)

#check everything is good
names(WNBA_Data)
View(WNBA_Data)

#fix Home_Abr in WNBA_attendance to match Home_Abbr in WNBA_team_stats & WNBA_Home_Stats
#so that Home_Abr is no longer "check team"
library(dplyr)

WNBA_attendance <- WNBA_attendance %>%
  mutate(
    Home_Abbr = case_when(
      trimws(`Home Team`) == "Atlanta Dream" ~ "ATL",
      trimws(`Home Team`) == "Chicago Sky" ~ "CHI",
      trimws(`Home Team`) == "Connecticut Sun" ~ "CON",
      trimws(`Home Team`) == "Dallas Wings" ~ "DAL",
      trimws(`Home Team`) == "Golden State Valkyries" ~ "GSV",
      trimws(`Home Team`) == "Indiana Fever" ~ "IND",
      trimws(`Home Team`) == "Las Vegas Aces" ~ "LVA",
      trimws(`Home Team`) == "Los Angeles Sparks" ~ "LAS",
      trimws(`Home Team`) == "Minnesota Lynx" ~ "MIN",
      trimws(`Home Team`) == "New York Liberty" ~ "NYL",
      trimws(`Home Team`) == "Phoenix Mercury" ~ "PHO",
      trimws(`Home Team`) == "Seattle Storm" ~ "SEA",
      trimws(`Home Team`) == "Washington Mystics" ~ "WAS",
      TRUE ~ NA_character_
    )
  ) %>%
  select(-any_of("Home_Abr"))

#check if the abbreviations match
#match because returned character(0)
setdiff(unique(WNBA_attendance$Home_Abbr),
        unique(WNBA_team_stats$Team))

#join WNBA_attendance to WNBA_Data
WNBA_Data <- WNBA_attendance %>%
  left_join(WNBA_Home_Stats, by = c("Date", "Year", "Home_Abbr"))

View(NBA_Data)
#estimate possessions for NBA
#multiply by 0.44 bc 2 FTA but 1 poss for typical 2 shot foul
NBA_Data <- NBA_Data %>%
  mutate(
    Possessions = field_goals_attempted + 0.44 * free_throws_attempted - offensive_rebounds + turnovers
  )

#normalize gameplay variables to per 100 possessions
#creates new columns for gameplay variables in WNBA_Data & NBA_Data
#ex: "TPA_per100, etc"
gameplay_vars <- c("TPA", "FTM", "AST", "STL", "BLK", "PF")

WNBA_Data <- WNBA_Data %>%
  mutate(
    across(
      all_of(gameplay_vars),
      ~ if_else(Possessions > 0, 100 * .x / Possessions, NA_real_),
      .names = "{.col}_per100"
    )
  )
View(WNBA_Data)

NBA_Data <- NBA_Data %>%
  mutate(
    across(
      all_of(gameplay_vars),
      ~ if_else(Possessions > 0, 100 * .x / Possessions, NA_real_),
      .names = "{.col}_per100"
    )
  )
#going forward have to us GV_per100 for regression

#histogram to show variance in attendance-rate per league
#using density & pctfilled
library(dplyr)
library(ggplot2)

fill_hist <- bind_rows(
  WNBA_Data %>% transmute(League = "WNBA", FillRate = Attendance / ArenaCap),
  NBA_Data  %>% transmute(League = "NBA", FillRate = Attendance / ArenaCap)
) %>%
  filter(!is.na(FillRate), is.finite(FillRate))

ggplot(fill_hist, aes(x = FillRate, fill = League)) +
  geom_histogram(
    aes(y = after_stat(density)),
    position = "identity",
    alpha = 0.45,
    bins = 30
  ) +
  scale_x_continuous(labels = scales::label_percent()) +
  coord_cartesian(xlim = c(0,1.5)) +
  labs(
    title = "Arena Fill Rate Distribution by League",
    x = "Percent of Arena Capacity Filled",
    y = "Density",
    fill = "League"
  ) +
  theme_minimal()

#WNBA & NBA Data summary stats
summary(WNBA_Data)
summary(NBA_Data)

#remove 14 observations from NBA dataset to make summary table
library(dplyr)

model_vars <- c(
  "PctFilled", "ArenaCap",
  "TPA_per100", "FTM_per100", "AST_per100",
  "STL_per100", "BLK_per100", "PF_per100",
  "WinPct", "Team", "Season"
)

NBA_Sample <- NBA_Home_Stats %>%
  filter(if_all(all_of(model_vars), ~ !is.na(.x)))

WNBA_Sample <- WNBA_Data %>%
  filter(if_all(all_of(model_vars), ~ !is.na(.x)))

#check how many obs were removed
c(
  Original = nrow(NBA_Home_Stats),
  Complete = nrow(NBA_Sample),
  Removed = nrow(NBA_Data) - nrow(NBA_Sample)
)

#create SUMMARY STAT table without the removed observations
library(dplyr)
library(tidyr)

install.packages("gt")
library(gt)

gameplay_vars <- c(
  "TPA_per100", "FTM_per100", "AST_per100",
  "STL_per100", "BLK_per100", "PF_per100"
)

variable_labels <- c(
  TPA_per100 = "Three-Point Attempts",
  FTM_per100 = "Free Throws Made",
  AST_per100 = "Assists",
  STL_per100 = "Steals",
  BLK_per100 = "Blocks",
  PF_per100 = "Personal Fouls"
)

make_summary <- function(data, league_name) {
  data %>%
    summarise(
      across(
        all_of(gameplay_vars),
        list(
          N = ~ sum(!is.na(.x)),
          Mean = ~ mean(.x, na.rm = TRUE),
          SD = ~ sd(.x, na.rm = TRUE),
          Min = ~ min(.x, na.rm = TRUE),
          Max = ~ max(.x, na.rm = TRUE)
        ),
        .names = "{.col}_{.fn}"
      )
    ) %>%
    pivot_longer(
      cols = everything(),
      names_to = c("Variable", ".value"),
      names_pattern = "^(.*)_(N|Mean|SD|Min|Max)$"
    ) %>%
    mutate(League = league_name)
}

#uses NBA_sample instead so that it is only the sample used in the regression
summary_table <- bind_rows(
  make_summary(NBA_Sample, "NBA"),
  make_summary(WNBA_Sample, "WNBA")
) %>%
  mutate(
    Variable = factor(
      Variable,
      levels = names(variable_labels),
      labels = unname(variable_labels)
    )
  ) %>%
  pivot_wider(
    names_from = League,
    values_from = c(N, Mean, SD, Min, Max),
    names_glue = "{League}_{.value}"
  ) %>%
  select(
    Variable,
    NBA_N, NBA_Mean, NBA_SD, NBA_Min, NBA_Max,
    WNBA_N, WNBA_Mean, WNBA_SD, WNBA_Min, WNBA_Max
  ) %>%
  gt(rowname_col = "Variable") %>%
  tab_spanner(label = "NBA", columns = starts_with("NBA_")) %>%
  tab_spanner(label = "WNBA", columns = starts_with("WNBA_")) %>%
  cols_label(
    NBA_N = "N", NBA_Mean = "Mean", NBA_SD = "SD",
    NBA_Min = "Min", NBA_Max = "Max",
    WNBA_N = "N", WNBA_Mean = "Mean", WNBA_SD = "SD",
    WNBA_Min = "Min", WNBA_Max = "Max"
  ) %>%
  fmt_number(
    columns = c(
      NBA_Mean, NBA_SD, NBA_Min, NBA_Max,
      WNBA_Mean, WNBA_SD, WNBA_Min, WNBA_Max
    ),
    decimals = 3
  )

summary_table

summary_table <- summary_table %>%
  gt::opt_table_font(font = c("Times New Roman", "Times", "serif"))
#download it
write.csv(
  summary_table,
  "~/Downloads/WNBA_NBA_summary_table.csv",
  row.names = FALSE
)

#WNBA regression model
WNBA_model <- fixest::feols(
  PctFilled ~ TPA_per100 + FTM_per100 + AST_per100 +
    STL_per100 + BLK_per100 + PF_per100 +
    WinPct + ArenaCap |
    Team + Season,
  data = WNBA_Data,
  vcov = ~Team
)

summary(WNBA_model)

#NBA regression model
NBA_model <- fixest::feols(
  PctFilled ~ TPA_per100 + FTM_per100 + AST_per100 +
    STL_per100 + BLK_per100 + PF_per100 +
    WinPct + ArenaCap |
    Team + Season,
  data = NBA_Sample,
  vcov = ~Team
)

summary(NBA_model)

#finding out which variables were removed because of collinearity
NBA_model$collin.var

used_rows <- fixest::obs(NBA_model)

removed_rows <- setdiff(
  seq_len(nrow(NBA_Sample)),
  used_rows
)

NBA_removed <- NBA_Sample[removed_rows, ]
View(NBA_removed)
#removed specific player stats that were put into dataset(shown in NBA_removed)
#did not align with the Team Abbreviations (lebron, durant, chuck, etc)
#only ArenaCap was removed - only irregular observations

#why is ArenaCap removed
library(fixest)
collinearity(NBA_model)
#ArenaCap is collinear with Teams fixed-effects

#removing ArenaCap from NBA data set because it was gobbled up by team fixed effects
#there is less variation in arena capacity in the NBA than WNBA since they increase in capacity throughout years/popularity
#verifying if the removal affected WNBA data set
library(dplyr)

NBA_Capacity_Check <- NBA_Sample %>%
  group_by(Team) %>%
  summarise(
    UniqueCapacities = n_distinct(ArenaCap, na.rm = TRUE),
    SD = sd(ArenaCap, na.rm = TRUE)
  )

WNBA_Capacity_Check <- WNBA_Sample %>%
  group_by(Team) %>%
  summarise(
    UniqueCapacities = n_distinct(ArenaCap, na.rm = TRUE),
    SD = sd(ArenaCap, na.rm = TRUE)
  )

View(NBA_Capacity_Check)
View(WNBA_Capacity_Check)

#histogram for arena capacity for each league
library(dplyr)
library(ggplot2)

capacity_data <- bind_rows(
  WNBA_Data %>%
    
    mutate(League = "WNBA"),
  NBA_Sample %>%
  
    mutate(League = "NBA")
) %>%
  filter(!is.na(ArenaCap))

ggplot(capacity_data, aes(x = ArenaCap, fill = League)) +
  geom_histogram(
    aes(y = after_stat(density)),
    position = "identity",
    alpha = 0.45,
    bins = 10
  ) +
  scale_x_continuous(labels = scales::label_comma()) +
  labs(
    title = "Arena Capacity by League",
    x = "Arena capacity",
    y = "Density",
    fill = "League"
  ) +
  theme_minimal()
#download histogram
ggplot2::ggsave(
  "~/Downloads/histogram_arena_capacity.png",
  plot = ggplot2::last_plot(),
  width = 10,
  height = 6,
  dpi = 300
)

#more consistent analysis between leagues
fixest::collinearity(NBA_model)
fixest::collinearity(WNBA_model)

#not an inherent issue - run a robust check to confirm
#ROBUST CHECK 1: remove arenacap
library(fixest)
WNBA_noCap <- feols(
  PctFilled ~ TPA_per100 + FTM_per100 +
    AST_per100 + STL_per100 + BLK_per100 +
    PF_per100 + WinPct |
    Team + Season,
  data = WNBA_Data,
  vcov = ~Team
)

NBA_noCap <- feols(
  PctFilled ~ TPA_per100 + FTM_per100 +
    AST_per100 + STL_per100 + BLK_per100 +
    PF_per100 + WinPct |
    Team + Season,
  data = NBA_Sample,
  vcov = ~Team
)
#compare no capacity to regular regressions
#both leagues
etable(
  "WNBA Baseline" = WNBA_model,
  "WNBA No Capacity" = WNBA_noCap,
  "NBA Baseline" = NBA_model,
  "NBA No Capacity" = NBA_noCap,
  digits = 4,
  digits.stats = 3,
  fitstat = ~ n + r2 + ar2 + wr2,
  vcov = ~Team
)

#ROBUST CHECK 2: exclude extremely high pctfilled
#bc of standing room, inaccurate, special events
WNBA_trim <- feols(
  PctFilled ~ TPA_per100 + FTM_per100 +
    AST_per100 + STL_per100 + BLK_per100 +
    PF_per100 + WinPct + ArenaCap |
    Team + Season,
  data = subset(
    WNBA_Data,
    PctFilled >= 0 & PctFilled <= 1.5
  ),
  vcov = ~Team
)

NBA_trim <- feols(
  PctFilled ~ TPA_per100 + FTM_per100 +
    AST_per100 + STL_per100 + BLK_per100 +
    PF_per100 + WinPct + ArenaCap |
    Team + Season,
  data = subset(
    NBA_Sample,
    PctFilled >= 0 & PctFilled <= 1.5
  ),
  vcov = ~Team
)

#ROBUST CHECK 3: use pctfilled in terms of log
#removed observations with 0 Attendance
WNBA_log <- feols(
  log(Attendance) ~ TPA_per100 + FTM_per100 +
    AST_per100 + STL_per100 + BLK_per100 +
    PF_per100 + WinPct + ArenaCap |
    Team + Season,
  data = subset(WNBA_Data, Attendance > 0),
  vcov = ~Team
)

NBA_log <- feols(
  log(Attendance) ~ TPA_per100 + FTM_per100 +
    AST_per100 + STL_per100 + BLK_per100 +
    PF_per100 + WinPct + ArenaCap |
    Team + Season,
  data = subset(NBA_Sample, Attendance > 0),
  vcov = ~Team
)

#compare ALL robust checks to baseline
#WNBA
etable(
  "WNBA Baseline" = WNBA_model,
  "WNBA No Capacity" = WNBA_noCap,
  "WNBA Log Attendance" = WNBA_log,
  "WNBA Trimmed Attendance Sample" = WNBA_trim,
  digits = 4,
  digits.stats = 3,
  fitstat = ~ n + r2 + ar2 + wr2
)
#NBA
etable(
  "NBA Baseline" = NBA_model,
  "NBA No Capacity" = NBA_noCap,
  "NBA Log Attendance" = NBA_log,
  "NBA Trimmed Attendance Sample" = NBA_trim,
  digits = 4,
  digits.stats = 3,
  fitstat = ~ n + r2 + ar2 + wr2
)

#WNBA & NBA summary stats of regression models
fixest::etable(
  "WNBA" = WNBA_model,
  "NBA" = NBA_model,
  digits = 3,
  digits.stats = 3
)

#CREATING CLEAN TABLE
#for the league model datas
install.packages("modelsummary")
library(modelsummary)

#clean up variable names to be more professional
modelsummary(
  list(
    "WNBA" = WNBA_model,
    "NBA" = NBA_model
  ),
  coef_map = c(
    "TPA_per100" = "Three-Point Attempts",
    "FTM_per100" = "Free Throws Made",
    "AST_per100" = "Assists",
    "STL_per100" = "Steals",
    "BLK_per100" = "Blocks",
    "PF_per100" = "Personal Fouls",
    "WinPct" = "Win Percentage",
    "ArenaCap" = "Arena Capacity"
  ),
  statistic = "({std.error})",
  stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  fmt = 4,
  vcov = ~Team,
  title = "Game Play Variables Effect On Arena Capacity",
  notes = c(
    "Dependent variable: Proportion of arena capacity filled.",
    "Gameplay variables are measured per 100 possessions.",
    "Standard errors clustered by team in parentheses."
  ),
#download Regression Results
  output = "~/Downloads/Regression_Results.png"
)


#CLEAN robust table
#includes all robust checks

#WNBA
library(modelsummary)

modelsummary(
  list(
    "Baseline" = WNBA_model,
    "No Capacity" = WNBA_noCap,
    "Trimmed Attendance Sample" = WNBA_trim,
    "Log Attendance" = WNBA_log
  ),
  statistic = "({std.error})",
  stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  fmt = 4,
  vcov = ~Team,
  title = "WNBA Robustness Checks",
  output = "~/Downloads/WNBA_Robustness_Checks.docx"
)

#NBA
modelsummary(
  list(
    "Baseline" = NBA_model,
    "No Arena Capacity" = NBA_noCap,
    "Trimmed Attendance Sample" = NBA_trim,
    "Log Attendance" = NBA_log
  ),
  statistic = "({std.error})",
  stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  fmt = 4,
  vcov = ~Team,
  title = "NBA Robustness Checks",
  output = "~/Downloads/NBA_Robustness_Checks.docx"
)

#download No Cap REGRESSION v ROBUST table
library(modelsummary)

modelsummary(
  list(
    "WNBA Baseline" = WNBA_model,
    "WNBA No Capacity" = WNBA_noCap,
    "NBA Baseline" = NBA_model,
    "NBA No Capacity" = NBA_noCap
  ),
  statistic = "({std.error})",
  stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  fmt = 4,
  vcov = ~Team,
  title = "Robustness Check: Excluding Arena Capacity",
  notes = c(
    "Dependent variable: Proportion of arena capacity filled.",
    "Gameplay variables measured per 100 possessions.",
    "Standard errors clustered by team."
  ),
  output = "~/Downloads/Robustness_Check.docx"
)

#F-TEST
#combine data sets, separate by league (shown by TeamID)
library(dplyr)
library(fixest)

basketball <- bind_rows(
  WNBA_Data %>% mutate(League = "WNBA"),
  NBA_Sample %>% mutate(League = "NBA")
)

#NBA is reference group
basketball$League <- factor(
  basketball$League,
  levels = c("NBA", "WNBA")
)

basketball$TeamID <- interaction(
  basketball$League,
  basketball$Team,
  drop = TRUE
)

#create a pooled regression to compare results
pooled_model <- feols(
  PctFilled ~
    (TPA_per100 + FTM_per100 +
       AST_per100 + STL_per100 +
       BLK_per100 + PF_per100 +
       WinPct) * League |
    TeamID + League^Season,
  data = basketball,
  vcov = ~TeamID
)

summary(pooled_model)

#actually run F-test
#check names:
names(coef(pooled_model))

#pooled f test
fixest::wald(
  pooled_model,
  keep = "^(TPA_per100|FTM_per100|AST_per100|STL_per100|BLK_per100|PF_per100):LeagueWNBA$",
  vcov = ~TeamID
)

F_test
#p-value = 0.332772

#find which variables actually differ between leagues
library(fixest)

TPA_test <- wald(pooled_model,
                 keep = "^TPA_per100:LeagueWNBA$",
                 print = FALSE)
FTM_test <- wald(pooled_model,
                 keep = "^FTM_per100:LeagueWNBA$",
                 print = FALSE)
AST_test <- wald(pooled_model,
                 keep = "^AST_per100:LeagueWNBA$",
                 print = FALSE)
STL_test <- wald(pooled_model,
                 keep = "^STL_per100:LeagueWNBA$",
                 print = FALSE)
BLK_test <- wald(pooled_model,
                 keep = "^BLK_per100:LeagueWNBA$",
                 print = FALSE)
PF_test <- wald(pooled_model,
                keep = "^PF_per100:LeagueWNBA$",
                print = FALSE)
#compile into one table
library(dplyr)

Individual_F_Tests <- bind_rows(
  "Three-Point Attempts" = as.list(TPA_test),
  "Free Throws Made" = as.list(FTM_test),
  "Assists" = as.list(AST_test),
  "Steals" = as.list(STL_test),
  "Blocks" = as.list(BLK_test),
  "Personal Fouls" = as.list(PF_test),
  .id = "Variable"
) %>%
  select(Variable, stat, p, df1, df2) %>%
  rename(
    F_Statistic = stat,
    P_Value = p,
    DF1 = df1,
    DF2 = df2
  ) %>%
  mutate(
    Significance = case_when(
      P_Value < 0.01 ~ "***",
      P_Value < 0.05 ~ "**",
      P_Value < 0.10 ~ "*",
      TRUE ~ ""
    )
  )

View(Individual_F_Tests)

#adjust for multiple hypothesis testing
Individual_F_Tests <- Individual_F_Tests %>%
  mutate(
    Adjusted_P_Value = p.adjust(P_Value, method = "holm")
  )

View(Individual_F_Tests)

#EXPORT F-test results
#simple F-test between both leagues
F_test_table <- as.data.frame(F_test)
write.csv(
  F_test_table,
  "~/Downloads/New_Cross_League_F_Test.csv",
  row.names = FALSE
)

#individual tests
install.packages("flextable")
library(flextable)

F_Test_Table <- flextable(Individual_F_Tests) %>%
  colformat_double(digits = 4) %>%
  theme_booktabs() %>%
  autofit() %>%
  set_caption(
    "Individual F-Tests of Gameplay Coefficient Equality Across Leagues"
  ) %>%
  add_footer_lines(
    "* p < 0.10; ** p < 0.05; *** p < 0.01.
    Standard errors clustered by team."
  )
save_as_docx(
  F_Test_Table,
  path = "~/Downloads/Individual_F_Tests.docx"
)

View(NBA_Sample)
View(WNBA_Sample)