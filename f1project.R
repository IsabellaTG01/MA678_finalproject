# Install the package from CRAN
install.packages("f1dataR")

# Load the library
library(f1dataR)

# Retrieve results for the 2024 Monaco Grand Prix
monaco_results <- load_results(season = 2024, round = 8)

# View the top finishers
head(monaco_results[, c("position", "driver_id", "constructor_id", "points")])

# Load lap times for the 2024 Monaco Grand Prix
monaco_laps <- load_laps(season = 2024, round = 8)

# View the structure of the lap data
head(monaco_laps)

# Load telemetry for Charles Leclerc (LEC) at Monaco 2024
# Note: 'Q' specifies the Qualifying session
leclerc_telemetry <- load_driver_telemetry(
  season = 2024, 
  round = 8, 
  session = "Q", 
  driver = "LEC", 
  laps = "fastest"
)

# View telemetry metrics (Speed, RPM, Gear, Throttle, Brake, X/Y coordinates)
head(leclerc_telemetry)



# PCA 
# ============================================================
# F1 project — Exploratory PCA, seasons 2014–2020
# Unit of observation: one driver in one race (driver × race)
# Question: effect of starting one grid place further back on finish
# ============================================================

install.packages(c("tidyverse", "factoextra"))

library(tidyverse)
library(factoextra)

# Keep a cache in your project folder so the data downloads only once
dir.create("f1_cache", showWarnings = FALSE)
options(f1dataR.cache = "f1_cache")

seasons <- 2014:2020
max_gap <- 7   # quali gaps above 7% of pole (wet/broken laps) set to NA (107% rule)

# ------------------------------------------------------------
# 1. Race calendar
# ------------------------------------------------------------
sched <- map_dfr(seasons, load_schedule) %>%
  mutate(season = as.integer(season),
         round  = as.integer(round)) %>%
  select(season, round, race_name, circuit_id, circuit_name)

nrow(sched)   # should be ~138 races

# ------------------------------------------------------------
# 2. Download race results + qualifying for every race
# ------------------------------------------------------------
get_race <- function(season, round) {
  res <- load_results(season, round)
  Sys.sleep(0.5)                       # be polite to the API (rate limits)
  q   <- load_quali(season, round)
  Sys.sleep(0.5)
  if (is.null(res) || is.null(q)) return(NULL)
  
  res <- res %>%
    select(driver_id, constructor_id, grid, finish = position, laps, status)
  
  q <- q %>%
    select(driver_id, quali_pos = position, q1_sec, q2_sec, q3_sec)
  
  left_join(res, q, by = "driver_id") %>%
    mutate(season = season, round = round)
}

raw_file <- "f1_raw_2014_2020.rds"

if (file.exists(raw_file)) {
  raw <- readRDS(raw_file)
} else {
  raw <- map2(sched$season, sched$round,
              possibly(get_race, otherwise = NULL),
              .progress = TRUE) %>%
    bind_rows()
  saveRDS(raw, raw_file)
}

# check 
exists("raw_file") && is.data.frame(raw_file)

# Did any race fail to download? (should return 0 rows)
anti_join(sched, distinct(raw, season, round), by = c("season", "round"))

# RENAME BLOCK 2 
raw_file <- "f1_raw_2014_2020.rds"

if (file.exists(raw_file)) {
  f1_raw <- readRDS(raw_file)
} else {
  f1_raw <- map2(sched$season, sched$round,
                 possibly(get_race, otherwise = NULL),
                 .progress = TRUE) %>%
    bind_rows()
  saveRDS(f1_raw, raw_file)
}

nrow(f1_raw)   # expect roughly 2,700–2,800 rows (138 races x ~20 cars)

# Did any race fail to download? (0 rows = all good)
anti_join(sched, distinct(f1_raw, season, round), by = c("season", "round"))

# solving for code block 2 
packageVersion("purrr")      # needs to be 1.0.0 or higher
packageVersion("f1dataR")
nrow(sched)                  # should be about 138
exists("get_race")           # should be TRUE
test <- get_race(2014, 1)    # a single race, with no error hiding
test        

raw_file <- "f1_raw_2014_2020.rds"

if (file.exists(raw_file)) {
  f1_raw <- readRDS(raw_file)
} else {
  results_list <- list()
  
  for (i in seq_len(nrow(sched))) {
    s <- sched$season[i]
    r <- sched$round[i]
    cat("Downloading", s, "round", r, "\n")
    
    out <- tryCatch(
      get_race(s, r),
      error = function(e) {
        cat("  FAILED:", conditionMessage(e), "\n")
        NULL
      }
    )
    results_list[[i]] <- out
  }
  
  f1_raw <- bind_rows(results_list)
  saveRDS(f1_raw, raw_file)
}
# Helper: turn any time column (list, character or numeric) into plain seconds
to_seconds <- function(x) {
  x <- map_chr(x, ~ if (length(.x) == 0 || is.null(.x)) NA_character_
               else as.character(.x[[1]]))
  map_dbl(x, function(t) {
    if (is.na(t) || t == "") return(NA_real_)
    if (str_detect(t, ":")) {                      # "1:23.456" format
      p <- str_split(t, ":")[[1]]
      as.numeric(p[1]) * 60 + as.numeric(p[2])
    } else {
      as.numeric(t)                                 # already seconds
    }
  })
}

# Make every race table use the same column types
clean_race <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(NULL)
  d %>%
    mutate(
      across(c(driver_id, constructor_id, grid, finish, laps, status, quali_pos),
             ~ as.character(unlist(map(.x, ~ if (length(.x) == 0) NA else .x[[1]])))),
      q1_sec = to_seconds(q1_sec),
      q2_sec = to_seconds(q2_sec),
      q3_sec = to_seconds(q3_sec),
      season = as.integer(season),
      round  = as.integer(round)
    )
}

f1_raw <- results_list %>%
  map(clean_race) %>%
  bind_rows()

saveRDS(f1_raw, "f1_raw_2014_2020.rds")

nrow(f1_raw)    # expect ~2,700–2,800
anti_join(sched, distinct(f1_raw, season, round), by = c("season", "round"))




nrow(f1_raw)
anti_join(sched, distinct(f1_raw, season, round), by = c("season", "round"))



# ------------------------------------------------------------
# 3. Clean + build variables
# ------------------------------------------------------------
df <- f1_raw %>%
  left_join(sched, by = c("season", "round")) %>%
  # API returns positions as text -> numeric
  mutate(across(c(grid, finish, quali_pos, laps), as.numeric)) %>%
  # drop drivers who never started the race
  filter(!(laps == 0 & str_detect(status, "start|Withdrew|qualify"))) %>%
  group_by(season, round) %>%
  mutate(
    n_cars        = n(),
    pitlane_start = grid == 0,
    grid_clean    = if_else(grid == 0, n_cars, grid)   # pit lane = last place
  ) %>%
  ungroup() %>%
  mutate(
    # outcome flags
    finished = status == "Finished" | str_detect(status, "^\\+"),  # "+1 Lap" counts
    # penalty: positive = started further back than qualified
    penalty_places = grid_clean - quali_pos,
    penalty_flag   = penalty_places >= 3 | pitlane_start
  )

# ---- Pace from qualifying (pre-race, so not post-treatment) ----
df <- df %>%
  mutate(best_q = pmin(q1_sec, q2_sec, q3_sec, na.rm = TRUE)) %>%
  group_by(season, round) %>%
  mutate(
    pole_time = min(best_q, na.rm = TRUE),
    gap_pct   = (best_q - pole_time) / pole_time * 100,
    gap_pct   = if_else(gap_pct > max_gap, NA_real_, gap_pct)
  ) %>%
  group_by(season, round, constructor_id) %>%
  mutate(
    n_team      = sum(!is.na(gap_pct)),
    car_pace    = mean(gap_pct, na.rm = TRUE),                 # team avg gap
    mate_gap    = (sum(gap_pct, na.rm = TRUE) - gap_pct) / (n_team - 1),
    driver_pace = gap_pct - mate_gap                            # vs teammate
  ) %>%
  ungroup() %>%
  mutate(across(c(car_pace, driver_pace),
                ~ if_else(is.finite(.x), .x, NA_real_)))       # clean NaN/Inf

# ---- Track features ----
# (a) street circuit dummy — check/adjust this list
street_ids <- c("monaco", "marina_bay", "baku", "albert_park", "villeneuve", "sochi")
df <- df %>% mutate(street = as.integer(circuit_id %in% street_ids))

# (b) overtaking index: mean |grid - finish| at that circuit in OTHER seasons
#     (leave-one-season-out, so a race's own outcome is not used)
track_index <- df %>%
  filter(finished, !pitlane_start) %>%
  mutate(pos_change = abs(grid_clean - finish)) %>%
  group_by(circuit_id, season) %>%
  summarise(sum_change = sum(pos_change), n = n(), .groups = "drop") %>%
  group_by(circuit_id) %>%
  mutate(overtake_index = (sum(sum_change) - sum_change) / (sum(n) - n)) %>%
  ungroup() %>%
  mutate(overtake_index = if_else(is.finite(overtake_index), overtake_index, NA_real_)) %>%
  select(circuit_id, season, overtake_index)

df <- df %>% left_join(track_index, by = c("circuit_id", "season"))

# ------------------------------------------------------------
# 4. Sanity checks — look at these before the PCA
# ------------------------------------------------------------
glimpse(df)
summary(select(df, grid_clean, quali_pos, finish, gap_pct,
               car_pace, driver_pace, penalty_places, overtake_index))
table(df$penalty_flag, useNA = "ifany")
table(df$finished)
df %>% count(circuit_id, sort = TRUE)          # circuits with only 1 season -> NA index

# ------------------------------------------------------------
# 5. PCA A — pre-treatment covariates only (MAIN)
# ------------------------------------------------------------
vars_A <- c("car_pace", "driver_pace", "penalty_places", "overtake_index", "street")

df_A <- df %>% drop_na(all_of(vars_A))
cat("Rows used in PCA A:", nrow(df_A), "of", nrow(df), "\n")

X_A <- df_A %>% select(all_of(vars_A))
round(cor(X_A), 2)                             # correlation matrix first

pca_A <- prcomp(X_A, center = TRUE, scale. = TRUE)

summary(pca_A)                                 # variance explained
round(pca_A$rotation, 2)                       # loadings

fviz_eig(pca_A, addlabels = TRUE)
fviz_pca_var(pca_A, repel = TRUE, col.var = "contrib")
fviz_pca_ind(pca_A, geom = "point", alpha.ind = 0.4,
             col.ind = df_A$grid_clean) +
  scale_color_viridis_c(name = "Grid") +
  ggtitle("PCA A: drivers coloured by grid position")

# penalised vs not on the PC map
fviz_pca_ind(pca_A, geom = "point", alpha.ind = 0.4,
             habillage = factor(df_A$penalty_flag),
             addEllipses = TRUE) +
  ggtitle("PCA A: penalised starts vs others")

# ------------------------------------------------------------
# 6. PCA B — everything incl. treatment + outcome (DEMO of confounding)
# ------------------------------------------------------------
vars_B <- c(vars_A, "quali_pos", "grid_clean", "finish")

df_B <- df %>% filter(finished) %>% drop_na(all_of(vars_B))
X_B  <- df_B %>% select(all_of(vars_B))

pca_B <- prcomp(X_B, center = TRUE, scale. = TRUE)

summary(pca_B)
round(pca_B$rotation, 2)
fviz_eig(pca_B, addlabels = TRUE)
fviz_pca_var(pca_B, repel = TRUE, col.var = "contrib") +
  ggtitle("PCA B: grid, quali, finish and pace together")

# save
saveRDS(df, "f1_clean_2014_2020.rds")


# scores 
# ---- Scores + contributions per observation ----
ind_A <- get_pca_ind(pca_A)        # from factoextra

scores_A <- df_A %>%
  select(season, round, race_name, driver_id, constructor_id) %>%
  bind_cols(
    as_tibble(pca_A$x[, 1:3]),                       # scores PC1–PC3
    as_tibble(ind_A$contrib[, 1:3]) %>%
      rename_with(~ paste0("contrib_", .x))          # contrib_Dim.1, ...
  )

# ---- Summarise by driver ----
by_driver <- scores_A %>%
  group_by(driver_id) %>%
  summarise(
    n_races       = n(),
    mean_PC1      = mean(PC1),
    mean_PC2      = mean(PC2),
    mean_PC3      = mean(PC3),
    total_contrib_PC1 = sum(contrib_Dim.1),   # share of PC1 built by this driver
    total_contrib_PC2 = sum(contrib_Dim.2),
    total_contrib_PC3 = sum(contrib_Dim.3),
    .groups = "drop"
  )

# Top drivers by total contribution to PC1
by_driver %>% arrange(desc(total_contrib_PC1)) %>% head(10)

# Where drivers sit on average (extremes at both ends)
by_driver %>% filter(n_races >= 20) %>% arrange(mean_PC1)        # low end
by_driver %>% filter(n_races >= 20) %>% arrange(desc(mean_PC1))  # high end

# Single most extreme driver-races on PC1
scores_A %>% arrange(desc(contrib_Dim.1)) %>% head(10)

#plot
by_driver %>%
  filter(n_races >= 20) %>%
  ggplot(aes(mean_PC1, mean_PC2, label = driver_id)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_point(aes(size = n_races), alpha = 0.6) +
  ggrepel::geom_text_repel(size = 3) +
  labs(x = "Mean PC1 score", y = "Mean PC2 score",
       title = "Average driver position in PCA A space") +
  theme_minimal()

# plot 
plot(df$car_pace, df$penalty_places)




###############
# EDA 
###############
library(ggplot2)
library(purrr)

# ---- Colours (high contrast) ------------------------------------------------
f1_red    <- "#E10600"
f1_black  <- "#15151E"
f1_blue   <- "#0072B2"
f1_yellow <- "#F5C400"
f1_grey   <- "#9A9A9A"

theme_set(theme_minimal(base_size = 12) +
            theme(panel.grid.minor = element_blank(),
                  plot.title = element_text(face = "bold")))

dir.create("figs", showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)


#=============================================================================
  # 1. Pull data (runs once, then reads from data/f1_raw.rds)
  # =============================================================================
"f1dataR" %in% rownames(installed.packages())   # is it installed?
"f1dataR" %in% .packages() 
library(f1dataR)
seasons <- 2014:2020

get_race <- function(season, round) {
  res <- tryCatch(load_results(season = season, round = round),
                  error = function(e) NULL)
  qua <- tryCatch(load_quali(season = season, round = round),
                  error = function(e) NULL)
  Sys.sleep(0.5)                      # be polite to the API
  if (is.null(res)) return(NULL)
  
  res <- res %>% mutate(season = season, round = round)
  if (!is.null(qua)) {
    qua <- qua %>%
      select(driver_id, quali_pos = position)
    res <- left_join(res, qua, by = "driver_id")
  } else {
    res$quali_pos <- NA
  }
  res
}

raw_file <- "data/f1_raw.rds"
if (!file.exists(raw_file)) {
  schedule <- map_dfr(seasons, ~ load_schedule(season = .x)) %>%
    mutate(season = as.integer(season), round = as.integer(round))
  
  f1_raw <- map2_dfr(schedule$season, schedule$round, get_race) %>%
    left_join(schedule %>% select(season, round, race_name, circuit_id),
              by = c("season", "round"))
  saveRDS(f1_raw, raw_file)
} else {
  f1_raw <- readRDS(raw_file)
}

# Stop early if the pull returned nothing
stopifnot(is.data.frame(f1_raw), nrow(f1_raw) > 0)
cat("Rows pulled:", nrow(f1_raw), "\n")
names(f1_raw)

# =============================================================================
# 2. Clean
# =============================================================================
f1 <- f1_raw %>%
  mutate(
    across(c(position, grid, quali_pos, laps), as.numeric),
    # classified finish = "Finished" or "+n Lap(s)"; everything else = DNF
    dnf = !(status == "Finished" | grepl("^\\+\\d+ Lap", status)),
    finish = ifelse(dnf, NA, position)          # outcome is missing for DNFs
  ) %>%
  group_by(season, round) %>%
  mutate(
    n_starters = n(),
    pitlane    = grid == 0,
    grid       = ifelse(pitlane, n_starters, grid),   # pit lane = last place
    grid_gap   = grid - quali_pos                     # >0 = started behind quali spot
  ) %>%
  ungroup()

# Quick checks
glimpse(f1)
cat("Races:", n_distinct(paste(f1$season, f1$round)), "\n")
cat("Driver-race rows:", nrow(f1), "\n")
cat("DNF share:", round(mean(f1$dnf), 3), "\n")
cat("Pit lane starts:", sum(f1$pitlane), "\n")
cat("Missing quali_pos:", sum(is.na(f1$quali_pos)), "\n")
summary(select(f1, grid, quali_pos, finish, grid_gap))

# =============================================================================
# 3. Plots
# =============================================================================

# ---- Plot 1: Grid vs finish heatmap (finishers only) ------------------------
p1 <- f1 %>%
  filter(!dnf) %>%
  count(grid, finish) %>%
  ggplot(aes(grid, finish, fill = n)) +
  geom_tile() +
  geom_abline(slope = 1, intercept = 0, colour = f1_red, linewidth = 0.8) +
  scale_fill_gradient(low = "white", high = f1_black) +
  scale_x_continuous(breaks = seq(1, 22, 3)) +
  scale_y_reverse(breaks = seq(1, 22, 3)) +
  labs(title = "Grid position vs finishing position",
       subtitle = "Classified finishers, 2014-2020. Red line = finish where you started",
       x = "Grid position", y = "Finishing position", fill = "Count")
p1
ggsave("figs/01_grid_vs_finish_heatmap.png", p1, width = 7, height = 6)

# ---- Plot 2: Average finish by grid slot, with 95% CI -----------------------
p2 <- f1 %>%
  filter(!dnf) %>%
  group_by(grid) %>%
  summarise(mean_finish = mean(finish),
            se = sd(finish) / sqrt(n()),
            n = n(), .groups = "drop") %>%
  ggplot(aes(grid, mean_finish)) +
  geom_abline(slope = 1, intercept = 0, colour = f1_grey, linetype = "dashed") +
  geom_errorbar(aes(ymin = mean_finish - 1.96 * se,
                    ymax = mean_finish + 1.96 * se),
                width = 0.3, colour = f1_blue) +
  geom_point(colour = f1_red, size = 2.5) +
  scale_x_continuous(breaks = 1:22) +
  scale_y_reverse() +
  labs(title = "Average finishing position by grid slot",
       subtitle = "Finishers only; bars = 95% CI. Dashed = no change",
       x = "Grid position", y = "Mean finishing position")
p2
ggsave("figs/02_mean_finish_by_grid.png", p2, width = 8, height = 5)

# ---- Plot 3: Positions gained / lost ----------------------------------------
p3 <- f1 %>%
  filter(!dnf) %>%
  mutate(gained = grid - finish,
         direction = case_when(gained > 0 ~ "Gained",
                               gained < 0 ~ "Lost",
                               TRUE ~ "No change")) %>%
  ggplot(aes(gained, fill = direction)) +
  geom_histogram(binwidth = 1, colour = "white") +
  scale_fill_manual(values = c(Gained = f1_blue, Lost = f1_red,
                               "No change" = f1_black)) +
  labs(title = "Distribution of positions gained in the race",
       subtitle = "Grid minus finish, classified finishers",
       x = "Positions gained (negative = lost)", y = "Count", fill = NULL)
p3
ggsave("figs/03_positions_gained.png", p3, width = 7, height = 5)


# ---- Plot 4: DNF rate by grid position (missingness check) ------------------
p4 <- f1 %>%
  group_by(grid) %>%
  summarise(dnf_rate = mean(dnf), n = n(), .groups = "drop") %>%
  ggplot(aes(grid, dnf_rate)) +
  geom_col(fill = f1_yellow, colour = f1_black, linewidth = 0.3) +
  geom_hline(yintercept = mean(f1$dnf), colour = f1_red, linetype = "dashed") +
  scale_x_continuous(breaks = 1:22) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Retirement (DNF) rate by grid position",
       subtitle = "Red line = overall DNF rate. Uneven bars suggest DNFs are not MCAR",
       x = "Grid position", y = "DNF rate")
p4
ggsave("figs/04_dnf_by_grid.png", p4, width = 8, height = 5)

# ---- Plot 5: Grid vs quali gap (where penalties show up) --------------------
p5 <- f1 %>%
  filter(!is.na(grid_gap)) %>%
  mutate(type = case_when(grid_gap > 0 ~ "Started behind quali spot",
                          grid_gap < 0 ~ "Started ahead of quali spot",
                          TRUE ~ "Same as quali")) %>%
  ggplot(aes(grid_gap, fill = type)) +
  geom_histogram(binwidth = 1, colour = "white") +
  scale_fill_manual(values = c("Started behind quali spot" = f1_red,
                               "Started ahead of quali spot" = f1_blue,
                               "Same as quali" = f1_black)) +
  labs(title = "Grid position minus qualifying position",
       subtitle = "Non-zero values come from penalties (own or others') and pit lane starts",
       x = "Grid - quali (positive = dropped back)", y = "Count", fill = NULL)
p5
ggsave("figs/05_grid_minus_quali.png", p5, width = 8, height = 5)

# How much penalty variation is there?
f1 %>%
  summarise(n_dropped_back   = sum(grid_gap > 0, na.rm = TRUE),
            n_dropped_5plus  = sum(grid_gap >= 5, na.rm = TRUE),
            share_dropped    = mean(grid_gap > 0, na.rm = TRUE))

# ---- Plot 6: Grid-finish link by track --------------------------------------
# ---- Plot 6: Grid-finish link by track --------------------------------------
track_cor <- f1 %>%
  filter(!dnf) %>%
  group_by(circuit_id) %>%
  filter(n_distinct(season) >= 3) %>%          # tracks used in 3+ seasons
  summarise(rho = cor(grid, finish, method = "spearman"),
            races = n_distinct(season), .groups = "drop") %>%
  mutate(group = case_when(rho >= quantile(rho, 0.75) ~ "Strongest link (top 25%)",
                           rho <= quantile(rho, 0.25) ~ "Weakest link (bottom 25%)",
                           TRUE ~ "Middle"))

p6 <- ggplot(track_cor, aes(rho, reorder(circuit_id, rho), colour = group)) +
  geom_segment(aes(x = 0, xend = rho, yend = reorder(circuit_id, rho)),
               colour = f1_grey) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("Strongest link (top 25%)" = f1_red,
                                 "Weakest link (bottom 25%)" = f1_blue,
                                 "Middle" = f1_black)) +
  labs(title = "How strongly grid predicts finish, by track",
       subtitle = "Spearman correlation, finishers, tracks used in 3+ seasons",
       x = "Spearman correlation (grid, finish)", y = NULL, colour = NULL) +
  theme(legend.position = "bottom")
p6
ggsave("figs/06_track_correlation.png", p6, width = 7, height = 8)

# Save cleaned data for the modelling step
saveRDS(f1, "data/f1_clean.rds")


# MODEL
# =============================================================================
# F1 project: Main models and coefficient results
# Run after f1_eda.R (uses data/f1_clean.rds)
# =============================================================================

pkgs <- c("dplyr", "ggplot2", "fixest")
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)

library(dplyr)
library(ggplot2)
library(fixest)

f1_red    <- "#E10600"
f1_black  <- "#15151E"
f1_blue   <- "#0072B2"
f1_yellow <- "#F5C400"

theme_set(theme_minimal(base_size = 12) +
            theme(panel.grid.minor = element_blank(),
                  plot.title = element_text(face = "bold")))

dir.create("figs", showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)

# ---- Data -------------------------------------------------------------------
f1 <- readRDS("data/f1_clean.rds")

# Model sample: finishers with a known qualifying position (complete cases)
dat <- f1 %>%
  filter(!dnf, !is.na(quali_pos)) %>%
  mutate(race_id = paste(season, round, sep = "_"),
         constructor_season = paste(constructor_id, season, sep = "_"))

cat("Model sample:", nrow(dat), "driver-races in", n_distinct(dat$race_id), "races\n")

# How much do grid and quali differ? (beta_1 is identified from these cases)
cat("Correlation grid vs quali:", round(cor(dat$grid, dat$quali_pos), 3), "\n")
cat("Rows where grid != quali:", sum(dat$grid != dat$quali_pos), "\n")

# =============================================================================
# Models (standard errors clustered by race)
# =============================================================================

# M0: naive -- grid only
m0 <- feols(finish ~ grid, data = dat, cluster = ~race_id)

# M1: add qualifying position (pace that weekend)
m1 <- feols(finish ~ grid + quali_pos, data = dat, cluster = ~race_id)

# M2: add circuit fixed effects
m2 <- feols(finish ~ grid + quali_pos | circuit_id,
            data = dat, cluster = ~race_id)

# M3 (main): add constructor x season fixed effects (car pace)
m3 <- feols(finish ~ grid + quali_pos | circuit_id + constructor_season,
            data = dat, cluster = ~race_id)

# ---- Table ------------------------------------------------------------------
dict <- c(grid = "Grid position", quali_pos = "Qualifying position",
          circuit_id = "Circuit", constructor_season = "Constructor x season",
          finish = "Finishing position")

etable(m0, m1, m2, m3,
       headers = c("Naive", "+ Quali", "+ Circuit FE", "+ Car FE (main)"),
       dict = dict, se.below = TRUE)

# LaTeX version for Overleaf / Beamer
etable(m0, m1, m2, m3,
       headers = c("Naive", "+ Quali", "+ Circuit FE", "+ Car FE (main)"),
       dict = dict, tex = TRUE, file = "tables/main_models.tex", replace = TRUE)

# ---- Coefficient plot: how beta_1 (grid) changes across models --------------
get_grid <- function(model, label) {
  ci <- confint(model)["grid", ]
  data.frame(model = label,
             estimate = coef(model)["grid"],
             low = ci[[1]], high = ci[[2]])
}

coefs <- bind_rows(
  get_grid(m0, "Naive"),
  get_grid(m1, "+ Quali"),
  get_grid(m2, "+ Circuit FE"),
  get_grid(m3, "+ Car FE (main)")
) %>%
  mutate(model = factor(model, levels = rev(c("Naive", "+ Quali",
                                              "+ Circuit FE", "+ Car FE (main)"))),
         main = model == "+ Car FE (main)")

p_coef <- ggplot(coefs, aes(estimate, model, colour = main)) +
  geom_vline(xintercept = 0, colour = "grey60", linetype = "dashed") +
  geom_errorbarh(aes(xmin = low, xmax = high), height = 0.2, linewidth = 0.8) +
  geom_point(size = 3.5) +
  scale_colour_manual(values = c(`TRUE` = f1_red, `FALSE` = f1_black),
                      guide = "none") +
  labs(title = "Effect of grid position on finishing position",
       subtitle = "Coefficient on grid with 95% CI (SEs clustered by race)",
       x = "Finishing places lost per grid place further back", y = NULL)
p_coef
ggsave("figs/07_grid_coefficient.png", p_coef, width = 7, height = 4)

# ---- Plain-language readout for the slide -----------------------------------
b0 <- coef(m0)["grid"]
b3 <- coef(m3)["grid"]
ci3 <- confint(m3)["grid", ]
cat(sprintf(
  "Naive: one grid place further back -> %.2f places further back at the finish.\n", b0))
cat(sprintf(
  "Main model: holding pace and track fixed -> %.2f places (95%% CI %.2f to %.2f).\n",
  b3, ci3[[1]], ci3[[2]]))
cat(sprintf("Starting 5 places further back -> about %.1f places worse at the finish.\n",
            5 * b3))
cat(sprintf("Share of naive slope left after adjustment: %.0f%%\n", 100 * b3 / b0))



