## R code 678 final project
# final version 
# Code corrected and improved by Claude AI

# F1 project: Does starting further back on the grid cause a worse finish?
# Seasons 2014-2020. Unit of observation: one driver in one race.

# ==========
# 0. Setup
pkgs <- c("f1dataR", "tidyverse", "factoextra", "fixest")
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)

# required packages
library(f1dataR)
library(tidyverse)
library(factoextra)
library(fixest)

# set color palette 
# High-contrast colours
f1_red    <- "#E10600"
f1_black  <- "#15151E"
f1_blue   <- "#0072B2"
f1_yellow <- "#F5C400"
f1_grey   <- "#9A9A9A"

# one theme for plots
theme_set(theme_minimal(base_size = 12) +
            theme(panel.grid.minor = element_blank(),
                  plot.title = element_text(face = "bold")))

# save
for (d in c("data", "figs", "tables", "f1_cache")) dir.create(d, showWarnings = FALSE)
options(f1dataR.cache = "f1_cache")   # f1dataR's own API cache


# limit seasons to 2014-2020 
# one regulation era (V6 hybrid engines, same aerodynamics rules)
seasons <- 2014:2020
# F1 owns 107% rule: A driver whose Q1 lap is slower than 107% of the fastest time doesn't
# automatically qualify. normal gap between 0-4%
max_gap <- 7   # quali gaps above 7% of pole (wet / broken laps) set to NA (107% rule)

#=============
# 1. Data pull
# Turn a lap-time value ("1:23.456", "83.456", numeric, list) into seconds
to_seconds <- function(x) {
  x <- map_chr(x, ~ if (length(.x) == 0 || is.null(.x[[1]])) NA_character_
               else as.character(.x[[1]]))
  map_dbl(x, function(t) {
    if (is.na(t) || t == "") return(NA_real_)
    if (str_detect(t, ":")) {
      p <- str_split(t, ":")[[1]]
      as.numeric(p[1]) * 60 + as.numeric(p[2])
    } else {
      suppressWarnings(as.numeric(t))
    }
  })
}

# Claude's recommendation of how to work the data 
# Flatten a possibly list-valued column to character so races bind cleanly
flat_chr <- function(x) {
  map_chr(x, ~ if (length(.x) == 0 || is.null(.x[[1]])) NA_character_
          else as.character(.x[[1]]))
}

# Pick the seconds column if the API gave one, else convert the raw time
q_time <- function(q, k) {
  sec_col <- paste0(k, "_sec")
  if (sec_col %in% names(q)) to_seconds(q[[sec_col]])
  else if (k %in% names(q))  to_seconds(q[[k]])
  else rep(NA_real_, nrow(q))
}

# One race: results + qualifying, with fixed column types
get_race <- function(season, round) {
  res <- tryCatch(load_results(season = season, round = round),
                  error = function(e) NULL)
  Sys.sleep(0.5)                       # be polite to the API (rate limits)
  qua <- tryCatch(load_quali(season = season, round = round),
                  error = function(e) NULL)
  Sys.sleep(0.5)
  if (is.null(res) || nrow(res) == 0) {
    message("  FAILED: ", season, " round ", round)
    return(NULL)
  }
  
  out <- tibble(
    season         = as.integer(season),
    round          = as.integer(round),
    driver_id      = flat_chr(res$driver_id),
    constructor_id = flat_chr(res$constructor_id),
    grid           = flat_chr(res$grid),
    position       = flat_chr(res$position),
    laps           = flat_chr(res$laps),
    status         = flat_chr(res$status)
  )
  
  if (!is.null(qua) && nrow(qua) > 0) {
    q <- tibble(driver_id = flat_chr(qua$driver_id),
                quali_pos = flat_chr(qua$position),
                q1_sec = q_time(qua, "q1"),
                q2_sec = q_time(qua, "q2"),
                q3_sec = q_time(qua, "q3"))
    out <- left_join(out, q, by = "driver_id")
  } else {
    out <- out %>% mutate(quali_pos = NA_character_,
                          q1_sec = NA_real_, q2_sec = NA_real_, q3_sec = NA_real_)
  }
  out
}

sched <- map_dfr(seasons, ~ load_schedule(season = .x)) %>%
  mutate(season = as.integer(season), round = as.integer(round)) %>%
  select(season, round, race_name, circuit_id)

raw_file <- "data/f1_raw_combined.rds"
if (file.exists(raw_file)) {
  f1_raw <- readRDS(raw_file)
} else {
  f1_raw <- map2(sched$season, sched$round, get_race, .progress = TRUE) %>%
    bind_rows()
  saveRDS(f1_raw, raw_file)
}

stopifnot(is.data.frame(f1_raw), nrow(f1_raw) > 0)
cat("Races in calendar:", nrow(sched), "| driver-race rows pulled:", nrow(f1_raw), "\n")

# Races that failed to download (0 rows = all good; delete raw_file to re-pull)
anti_join(sched, distinct(f1_raw, season, round), by = c("season", "round"))

# ===========
# 2. Cleaning
f1 <- f1_raw %>%
  left_join(sched, by = c("season", "round")) %>%
  mutate(
    across(c(position, grid, quali_pos, laps), as.numeric),
    # Classified finish = "Finished" or "+n Lap(s)"; everything else = DNF
    dnf    = !(status == "Finished" | grepl("^\\+\\d+ Lap", status)),
    finish = if_else(dnf, NA_real_, position)       # outcome missing for DNFs
  ) %>%
  group_by(season, round) %>%
  mutate(
    n_starters = n(),
    pitlane    = grid == 0,
    grid       = if_else(pitlane, as.numeric(n_starters), grid),  # pit lane = last
    grid_gap   = grid - quali_pos     # >0 = started behind quali spot (penalties)
  ) %>%
  ungroup()

# ---- Pace from qualifying (pre-race, so not post-treatment); used in PCA ----
f1 <- f1 %>%
  mutate(best_q = pmin(q1_sec, q2_sec, q3_sec, na.rm = TRUE)) %>%
  group_by(season, round) %>%
  mutate(
    pole_time = suppressWarnings(min(best_q, na.rm = TRUE)),
    gap_pct   = (best_q - pole_time) / pole_time * 100,
    gap_pct   = if_else(gap_pct > max_gap, NA_real_, gap_pct)
  ) %>%
  group_by(season, round, constructor_id) %>%
  mutate(
    n_team      = sum(!is.na(gap_pct)),
    car_pace    = mean(gap_pct, na.rm = TRUE),                  # team average gap
    mate_gap    = (sum(gap_pct, na.rm = TRUE) - gap_pct) / (n_team - 1),
    driver_pace = gap_pct - mate_gap                            # vs teammate
  ) %>%
  ungroup() %>%
  mutate(across(c(gap_pct, car_pace, driver_pace),
                ~ if_else(is.finite(.x), .x, NA_real_)))

# ---- Track features; used in PCA ----
# (a) street circuit dummy, here is harder to overtake
street_ids <- c("monaco", "marina_bay", "baku", "albert_park", "villeneuve", "sochi")
f1 <- f1 %>% mutate(street = as.integer(circuit_id %in% street_ids))

# (b) overtaking index: mean |grid - finish| at that circuit in OTHER seasons
#     (leave-one-season-out, so a race's own outcome is not used)
track_index <- f1 %>%
  filter(!dnf, !pitlane) %>%
  mutate(pos_change = abs(grid - finish)) %>%
  group_by(circuit_id, season) %>%
  summarise(sum_change = sum(pos_change), n = n(), .groups = "drop") %>%
  group_by(circuit_id) %>%
  mutate(overtake_index = (sum(sum_change) - sum_change) / (sum(n) - n)) %>%
  ungroup() %>%
  mutate(overtake_index = if_else(is.finite(overtake_index), overtake_index, NA_real_)) %>%
  select(circuit_id, season, overtake_index)

f1 <- f1 %>% left_join(track_index, by = c("circuit_id", "season"))

# ---- Summary of the cleaned data ----
cat("Races:", n_distinct(paste(f1$season, f1$round)), "\n")
cat("Driver-race rows:", nrow(f1), "\n")
cat("DNF share:", round(mean(f1$dnf), 3), "\n")
cat("Pit lane starts:", sum(f1$pitlane, na.rm = TRUE), "\n")
cat("Missing quali_pos:", sum(is.na(f1$quali_pos)), "\n")
summary(select(f1, grid, quali_pos, finish, grid_gap,
               car_pace, driver_pace, overtake_index))

saveRDS(f1, "data/f1_clean.rds")


# ======
# 3. EDA
# ---- Plot 1: Grid vs finish heatmap (finishers only) ------------------------
# ---- Plot 2: Average finish by grid slot, with 95% CI -----------------------
p1 <- f1 %>%
  filter(!dnf) %>%
  group_by(grid) %>%
  summarise(mean_finish = mean(finish),
            se = sd(finish) / sqrt(n()),
            n = n(), .groups = "drop") %>%
  ggplot(aes(grid, mean_finish)) +
  annotate("segment", x = 1, xend = 22, y = 1, yend = 22,
           colour = f1_grey, linetype = "dashed") +
  geom_errorbar(aes(ymin = mean_finish - 1.96 * se,
                    ymax = mean_finish + 1.96 * se),
                width = 0.3, colour = f1_blue) +
  geom_point(colour = f1_red, size = 2.5) +
  scale_x_continuous(breaks = 1:22) +
  scale_y_reverse() +
  labs(title = "Average finishing position by grid slot",
       subtitle = "Finishers only; bars = 95% CI. Dashed = no change",
       x = "Grid position", y = "Mean finishing position")
p1
ggsave("figs/01_mean_finish_by_grid.png", p1, width = 8, height = 5)


# ---- Plot 2: Positions gained / lost ----------------------------------------
p2 <- f1 %>%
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
p2
ggsave("figs/02_positions_gained.png", p2, width = 7, height = 5)


# ---- Plot 3: DNF rate by grid position (missingness check) ------------------
p3 <- f1 %>%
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
p3
ggsave("figs/03_dnf_by_grid.png", p3, width = 8, height = 5)

# ---- Plot 4: Grid minus quali (where penalties show up) ---------------------
p4 <- f1 %>%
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
p4
ggsave("figs/04_grid_minus_quali.png", p4, width = 8, height = 5)

# How much penalty variation is there?
f1 %>%
  summarise(n_dropped_back  = sum(grid_gap > 0, na.rm = TRUE),
            n_dropped_5plus = sum(grid_gap >= 5, na.rm = TRUE),
            share_dropped   = mean(grid_gap > 0, na.rm = TRUE))

# ---- Plot 5: Grid-finish link by track --------------------------------------
track_cor <- f1 %>%
  filter(!dnf) %>%
  group_by(circuit_id) %>%
  filter(n_distinct(season) >= 3) %>%          # tracks used in 3+ seasons
  summarise(rho = cor(grid, finish, method = "spearman"),
            races = n_distinct(season), .groups = "drop") %>%
  mutate(group = case_when(rho >= quantile(rho, 0.75) ~ "Strongest link (top 25%)",
                           rho <= quantile(rho, 0.25) ~ "Weakest link (bottom 25%)",
                           TRUE ~ "Middle"))

p5 <- ggplot(track_cor, aes(rho, reorder(circuit_id, rho), colour = group)) +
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
p5
ggsave("figs/05_track_correlation.png", p5, width = 7, height = 8)

# Basic PCA (exploratory)
#================
# 4. PCA (basics): pre-treatment covariates only
vars_pca <- c("car_pace", "driver_pace", "grid_gap", "overtake_index", "street")

df_pca <- f1 %>% drop_na(all_of(vars_pca))
cat("Rows used in PCA:", nrow(df_pca), "of", nrow(f1), "\n")

X <- df_pca %>% select(all_of(vars_pca))
round(cor(X), 2)                               # correlation matrix

pca <- prcomp(X, center = TRUE, scale. = TRUE)
summary(pca)                                   # variance explained
round(pca$rotation, 2)                         # loadings

p_scree <- fviz_eig(pca, addlabels = TRUE) +
  ggtitle("PCA: variance explained by each component")
p_scree
ggsave("figs/pca_scree.png", p_scree, width = 7, height = 5)

p_var <- fviz_pca_var(pca, repel = TRUE, col.var = "contrib") +
  ggtitle("PCA: variable loadings (PC1 vs PC2)")
p_var
ggsave("figs/pca_variables.png", p_var, width = 7, height = 6)

# added IPW for missingness MAR from race retirements/DNF's 
# 5. Models (standard errors clustered by race)

# ---- 5a. Inverse probability weights (IPW) for DNFs ------------------------
# Solved with Claude for mistakes
# finish is missing for DNFs, and plot 3 shows the DNF rate depends on grid, so
# finishers are not a random subset of starters. 
# We model P(classified finish) among starters from pre-race variables,
# then weight each finisher by
# 1 / P(finish) so the finishers stand in for all starters.
# Assumption: DNFs are missing at random (MAR) given grid, quali, car
# (constructor), season and track.
starters <- f1 %>%
  filter(!is.na(dnf), !is.na(grid), !is.na(quali_pos),
         !(laps == 0 & str_detect(status, "start|Withdrew|qualify"))) %>%  # drop non-starters
  mutate(finished = as.integer(!dnf))

ps_model <- glm(finished ~ grid + quali_pos + factor(season) +
                  factor(constructor_id) + factor(circuit_id),
                family = binomial, data = starters)
summary(ps_model)$coefficients[c("grid", "quali_pos"), ]   # log-odds of finishing

starters <- starters %>%
  mutate(p_finish = predict(ps_model, type = "response"),
         ipw_raw  = mean(finished) / p_finish)        # stabilised weight

# Model sample: finishers with a known qualifying position (complete cases)
dat <- f1 %>%
  filter(!dnf, !is.na(quali_pos)) %>%
  mutate(race_id = paste(season, round, sep = "_"),
         constructor_season = paste(constructor_id, season, sep = "_")) %>%
  left_join(starters %>% select(season, round, driver_id, p_finish, ipw_raw),
            by = c("season", "round", "driver_id")) %>%
  mutate(ipw = pmin(ipw_raw, quantile(ipw_raw, 0.99, na.rm = TRUE)))  # trim top 1%

cat("Model sample:", nrow(dat), "driver-races in", n_distinct(dat$race_id), "races\n")

# beta_1 (grid) is identified from cases where grid != quali
cat("Correlation grid vs quali:", round(cor(dat$grid, dat$quali_pos), 3), "\n")
cat("Rows where grid != quali:", sum(dat$grid != dat$quali_pos), "\n")

## Three main models 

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

## Extra models 
# ---- 5b. M4: main model + IPW (corrects for selection on finishing) --------
# Weight checks: weights should average about 1 with no huge values, and the
# weighted finishers should look like all starters on grid position.
summary(dat$ipw)
cat("Effective sample size:", round(sum(dat$ipw)^2 / sum(dat$ipw^2)), "of", nrow(dat), "\n")
cat(sprintf("Mean grid -- all starters: %.2f | finishers: %.2f | weighted finishers: %.2f\n",
            mean(starters$grid), mean(dat$grid), weighted.mean(dat$grid, dat$ipw)))

m4 <- feols(finish ~ grid + quali_pos | circuit_id + constructor_season,
            data = dat, weights = ~ipw, cluster = ~race_id)


# ---- 5c. M5: a separate grid slope for each track ----------------------------
# (i) Test: are the slopes equal across tracks? Grid main effect + deviations
#     from the most-raced track; the Wald test asks if all deviations are 0.
ref_track <- dat %>% count(circuit_id, sort = TRUE) %>% slice(1) %>% pull(circuit_id)
m5_test <- feols(finish ~ grid + i(circuit_id, grid, ref = ref_track) + quali_pos |
                   circuit_id + constructor_season,
                 data = dat, weights = ~ipw, cluster = ~race_id)
het_test <- wald(m5_test, keep = "^circuit_id::", print = FALSE)
het_test

# (ii) Same model written as one slope per track, for the plot
m5 <- feols(finish ~ i(circuit_id, grid) + quali_pos | circuit_id + constructor_season,
            data = dat, weights = ~ipw, cluster = ~race_id)

ct <- coeftable(m5)
track_seasons <- dat %>% group_by(circuit_id) %>%
  summarise(seasons = n_distinct(season), .groups = "drop")

track_slopes <- tibble(term = rownames(ct), estimate = ct[, 1], se = ct[, 2]) %>%
  filter(str_detect(term, "^circuit_id::")) %>%
  mutate(circuit_id = str_remove_all(term, "^circuit_id::|:grid$"),
         low  = estimate - 1.96 * se,
         high = estimate + 1.96 * se) %>%
  left_join(track_seasons, by = "circuit_id")

track_slopes %>% arrange(desc(estimate)) %>% select(circuit_id, seasons, estimate, se)

p_track <- track_slopes %>%
  filter(seasons >= 3) %>%                 # tracks used in 3+ seasons (as in plot 6)
  ggplot(aes(estimate, reorder(circuit_id, estimate))) +
  geom_vline(xintercept = 0, colour = "grey60", linetype = "dashed") +
  geom_vline(xintercept = coef(m4)[["grid"]], colour = f1_red) +
  geom_errorbarh(aes(xmin = low, xmax = high), height = 0, colour = f1_grey) +
  geom_point(size = 2.5, colour = f1_black) +
  labs(title = "Effect of grid position by track",
       subtitle = "Track-specific grid slope with 95% CI (IPW, car + track FE). Red = pooled IPW estimate",
       x = "Finishing places lost per grid place further back", y = NULL)
p_track
ggsave("figs/10_grid_slope_by_track.png", p_track, width = 7, height = 8)


# ---- Tables -----------------------------------------------------------------
model_names <- c("Naive", "+ Quali", "+ Circuit FE", "+ Car FE (main)", "+ IPW")
dict <- c(grid = "Grid position", quali_pos = "Qualifying position",
          circuit_id = "Circuit", constructor_season = "Constructor x season",
          finish = "Finishing position")

etable(m0, m1, m2, m3, m4, headers = model_names, dict = dict, se.below = TRUE)

# LaTeX version for Overleaf / Beamer
etable(m0, m1, m2, m3, m4, headers = model_names, dict = dict,
       tex = TRUE, file = "tables/main_models.tex", replace = TRUE)

# ---- Coefficient plot: how beta_1 (grid) changes across models --------------
get_grid <- function(model, label) {
  est <- coef(model)[["grid"]]
  ci  <- confint(model)["grid", ]
  tibble(model = label, estimate = est, low = ci[[1]], high = ci[[2]])
}

coefs <- bind_rows(
  get_grid(m0, model_names[1]),
  get_grid(m1, model_names[2]),
  get_grid(m2, model_names[3]),
  get_grid(m3, model_names[4]),
  get_grid(m4, model_names[5])
) %>%
  mutate(model = factor(model, levels = rev(model_names)),
         main  = model == "+ Car FE (main)")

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
ggsave("figs/07_grid_coefficient.png", p_coef, width = 7, height = 4.5)

# ---- Plain-language readout for the slides/report -----------------------------------
b0  <- coef(m0)[["grid"]]
b3  <- coef(m3)[["grid"]]
ci3 <- confint(m3)["grid", ]
cat(sprintf(
  "Naive: one grid place further back -> %.2f places further back at the finish.\n", b0))
cat(sprintf(
  "Main model: holding pace and track fixed -> %.2f places (95%% CI %.2f to %.2f).\n",
  b3, ci3[[1]], ci3[[2]]))
cat(sprintf("Starting 5 places further back -> about %.1f places worse at the finish.\n",
            5 * b3))
cat(sprintf("Share of naive slope left after adjustment: %.0f%%\n", 100 * b3 / b0))
b4  <- coef(m4)[["grid"]]
ci4 <- confint(m4)["grid", ]
cat(sprintf("With IPW for DNFs: %.2f places (95%% CI %.2f to %.2f).\n",
            b4, ci4[[1]], ci4[[2]]))
cat(sprintf("Do tracks differ? Wald test of equal grid slopes: F = %.2f, p = %.3f\n",
            het_test$stat, het_test$p))


# 6. Model criticism: residual diagnostics for the main model (m3)
diag_df <- tibble(fitted = fitted(m3), resid = resid(m3))

# Residuals vs fitted: look for curvature (non-linearity) or a fan shape
# (non-constant variance). Finishing position is bounded (1-20ish), so expect
# some compression at the edges.
p_rvf <- ggplot(diag_df, aes(fitted, resid)) +
  geom_hline(yintercept = 0, colour = f1_grey, linetype = "dashed") +
  geom_point(alpha = 0.25, colour = f1_black) +
  geom_smooth(method = "loess", se = FALSE, colour = f1_red) +
  labs(title = "Main model: residuals vs fitted",
       subtitle = "Red = loess smooth; a flat line at 0 means no missed trend",
       x = "Fitted finishing position", y = "Residual")
p_rvf
ggsave("figs/08_resid_vs_fitted.png", p_rvf, width = 7, height = 5)

# Normal QQ plot: heavy tails show up as points leaving the line at the ends.
# Inference uses clustered SEs, so normality matters less than the
# residuals-vs-fitted pattern.
p_qq <- ggplot(diag_df, aes(sample = resid)) +
  stat_qq(alpha = 0.3, colour = f1_black) +
  stat_qq_line(colour = f1_red) +
  labs(title = "Main model: normal QQ plot of residuals",
       x = "Theoretical quantiles", y = "Sample quantiles")
p_qq
ggsave("figs/09_resid_qq.png", p_qq, width = 6, height = 5)


# for LATEX retrive relevant numbers 
# saves them to tables/latex_numbers.txt.
# =============================================================================
f2 <- function(x, d = 2) formatC(x, format = "f", digits = d)
ci_txt <- function(m) {
  ci <- confint(m)["grid", ]
  sprintf("%s (95%% CI %s to %s)", f2(coef(m)[["grid"]]), f2(ci[[1]]), f2(ci[[2]]))
}
line <- function(label, value) cat(sprintf("%-45s %s\n", label, value))
head_ <- function(txt) cat("\n----", txt, "----\n")

sink("tables/latex_numbers.txt", split = TRUE)   # print AND save to file

# ---- Abstract + Results (main numbers) --------------------------------------
b0 <- coef(m0)[["grid"]]; b3 <- coef(m3)[["grid"]]
line("m0 naive beta_1:", ci_txt(m0))
line("m3 main beta_1:", ci_txt(m3))
line("m4 IPW beta_1:", ci_txt(m4))
line("5 places back (5 * b3):", f2(5 * b3, 1))
line("Share of naive slope left (b3/b0):", paste0(round(100 * b3 / b0), "%"))
line("Wald test equal track slopes:",
     sprintf("F = %s, p = %s", f2(het_test$stat), f2(het_test$p, 3)))

head_("Results: qualifying coefficient and fit (m3)")
line("m3 beta_2 (quali_pos), SE:",
     sprintf("%s (SE %s, p = %s)", f2(coef(m3)[["quali_pos"]]),
             f2(se(m3)[["quali_pos"]]), f2(pvalue(m3)[["quali_pos"]], 3)))
line("m3 within R2 / R2:", sprintf("%s / %s", f2(r2(m3, "wr2"), 3), f2(r2(m3, "r2"), 3)))
line("m3 observations:", nobs(m3))

# ---- Data section ------------------------------------------------------------
line("Races in calendar:", nrow(sched))
line("Driver-race rows pulled:", nrow(f1_raw))
line("Races that failed to download:",
     nrow(anti_join(sched, distinct(f1_raw, season, round), by = c("season", "round"))))

head_("Data: Table 2 sample summary")
line("Races:", n_distinct(paste(f1$season, f1$round)))
line("Driver-race rows:", nrow(f1))
line("DNF share:", paste0(f2(100 * mean(f1$dnf), 1), "%"))
line("Pit-lane starts:", sum(f1$pitlane, na.rm = TRUE))
line("Missing qualifying position:", sum(is.na(f1$quali_pos)))
line("Started behind quali slot:", sum(f1$grid_gap > 0, na.rm = TRUE))
line("  of which 5+ places:", sum(f1$grid_gap >= 5, na.rm = TRUE))
line("Model sample (rows):", nrow(dat))
line("Race clusters:", n_distinct(dat$race_id))

head_("Data: optional summary-statistics table (LaTeX rows: mean & SD & NAs)")
for (v in c("grid", "quali_pos", "finish", "grid_gap",
            "car_pace", "driver_pace", "overtake_index")) {
  x <- f1[[v]]
  cat(sprintf("\\texttt{%s} & %s & %s & %d \\\\\n", gsub("_", "\\\\_", v),
              f2(mean(x, na.rm = TRUE)), f2(sd(x, na.rm = TRUE)), sum(is.na(x))))
}

# ---- EDA ---------------------------------------------------------------------
head_("EDA: identifying variation (Fig. grid minus quali)")
line("Correlation grid vs quali (model sample):", f2(cor(dat$grid, dat$quali_pos), 3))
line("Rows where grid != quali:",
     sprintf("%d of %d (%s%%)", sum(dat$grid != dat$quali_pos), nrow(dat),
             f2(100 * mean(dat$grid != dat$quali_pos), 1)))
line("  of which moved exactly +-1 place:", sum(abs(dat$grid - dat$quali_pos) == 1))

head_("EDA: tracks with strongest / weakest grid-finish link (Spearman)")
print(track_cor %>% arrange(desc(rho)) %>% slice(c(1:3, (n() - 2):n())) %>%
        mutate(rho = round(rho, 2)) %>% select(circuit_id, rho, races))

# ---- PCA ---------------------------------------------------------------------
head_("PCA")
line("Rows used in PCA:", sprintf("%d of %d", nrow(df_pca), nrow(f1)))
pve <- summary(pca)$importance["Proportion of Variance", ]
line("Variance explained PC1 / PC2:",
     sprintf("%s%% / %s%%", f2(100 * pve[1], 1), f2(100 * pve[2], 1)))
cat("Loadings (PC1, PC2):\n"); print(round(pca$rotation[, 1:2], 2))
cat("Correlation matrix:\n");   print(round(cor(X), 2))


ld  <- pca$rotation[, 1:3]
pve <- summary(pca)$importance["Proportion of Variance", 1:3]
cat("Rows used:", nrow(df_pca), "of", nrow(f1), "\n\n")
for (v in rownames(ld))
  cat(sprintf("\\texttt{%s} & %.2f & %.2f & %.2f \\\\\n",
              gsub("_", "\\\\_", v), ld[v, 1], ld[v, 2], ld[v, 3]))
cat(sprintf("Variance explained & %.0f\\%% & %.0f\\%% & %.0f\\%% \\\\\n",
            100 * pve[1], 100 * pve[2], 100 * pve[3]))
# ---- Missingness / IPW -------------------------------------------------------
head_("Missingness: propensity model (log-odds and odds ratios)")
ps <- summary(ps_model)$coefficients[c("grid", "quali_pos"), ]
print(cbind(round(ps, 3), odds_ratio = round(exp(ps[, "Estimate"]), 3)))
line("Starters used in propensity model:", nrow(starters))

ps <- summary(ps_model)$coefficients[c("grid", "quali_pos"), ]
data.frame(coef = round(ps[, "Estimate"], 3),
           se   = round(ps[, "Std. Error"], 3),
           p    = signif(ps[, "Pr(>|z|)"], 2),
           odds_ratio = round(exp(ps[, "Estimate"]), 3),
           pct_change_odds = round(100 * (exp(ps[, "Estimate"]) - 1), 1))

head_("IPW diagnostics (Results: Correcting for DNFs)")
print(round(summary(dat$ipw), 3))
line("Effective sample size:",
     sprintf("%d of %d", round(sum(dat$ipw)^2 / sum(dat$ipw^2)), nrow(dat)))
line("Mean grid, all starters:", f2(mean(starters$grid)))
line("Mean grid, finishers:", f2(mean(dat$grid)))
line("Mean grid, weighted finishers:", f2(weighted.mean(dat$grid, dat$ipw)))

# ---- Track slopes (m5) -------------------------------------------------------
head_("m5: largest and smallest track slopes (tracks in 3+ seasons)")
print(track_slopes %>% filter(seasons >= 3) %>% arrange(desc(estimate)) %>%
        slice(c(1:3, (n() - 2):n())) %>%
        transmute(circuit_id, seasons, estimate = round(estimate, 2), se = round(se, 2)))

# table for latex (double check results)
# (a) check on screen first: grid row, SEs, N and R2 should look sensible
etable(m0, m1, m2, m3, m4, headers = model_names, dict = dict,
       se.below = TRUE, fitstat = ~ n + r2 + wr2)

# (b) save the LaTeX version (caption + label are added for you)
etable(m0, m1, m2, m3, m4, headers = model_names, dict = dict,
       fitstat = ~ n + r2 + wr2,
       title = "Regression of finishing position on grid position (models m0--m4)",
       label = "tab:main",
       notes = "Standard errors clustered by race in parentheses. m4 uses IPW weights for DNFs.",
       tex = TRUE, file = "tables/main_models.tex", replace = TRUE)

# (c) re-save the coefficient plot and confirm both files exist
ggsave("figs/07_grid_coefficient.png", p_coef, width = 7, height = 4.5)
file.exists(c("tables/main_models.tex", "figs/07_grid_coefficient.png"))  # should be TRUE TRUE
getwd()   # this is the folder where figs/ and tables/ are

# For results 
g  <- function(m) coef(m)[["grid"]]
ci <- function(m) round(unlist(confint(m)["grid", ]), 2)
b  <- sapply(list(m0, m1, m2, m3), g)

cat("A  m0 grid:", round(b[1], 2), " CI:", ci(m0), "\n")
cat("B  m3 grid:", round(b[4], 2), " CI:", ci(m3), "\n")
cat("C  5 places (5*b3):", round(5 * b[4], 1), "\n")
cat("D  share of naive left:", round(100 * b[4] / b[1]), "%\n")
cat("E  grid in m1, m2:", round(b[2], 2), round(b[3], 2), "\n")
cat("F  drop m0->m1, m1->m2, m2->m3:", round(-diff(b), 2), "\n")
cat("G  m3 quali coef, SE, p:", round(coef(m3)[["quali_pos"]], 2),
    round(se(m3)[["quali_pos"]], 2), signif(pvalue(m3)[["quali_pos"]], 2), "\n")
cat("H  m1 quali coef:", round(coef(m1)[["quali_pos"]], 2), "\n")
cat("I  m3 within R2, R2, N, races:", round(r2(m3, "wr2"), 3),
    round(r2(m3, "r2"), 3), nobs(m3), n_distinct(dat$race_id), "\n")

# double check 
w  <- dat$ipw
ci <- function(m) round(unlist(confint(m)["grid", ]), 2)
cat("A  weights min, mean, max:", round(min(w, na.rm = TRUE), 2),
    round(mean(w, na.rm = TRUE), 2), round(max(w, na.rm = TRUE), 2), "\n")
cat("B  99th pct trim value:", round(quantile(dat$ipw_raw, 0.99, na.rm = TRUE), 2), "\n")
cat("C  effective sample size:", round(sum(w, na.rm = TRUE)^2 / sum(w^2, na.rm = TRUE)),
    "of", nrow(dat), "\n")
cat("D  mean grid starters, finishers, weighted finishers:",
    round(mean(starters$grid), 2), round(mean(dat$grid), 2),
    round(weighted.mean(dat$grid, w, na.rm = TRUE), 2), "\n")
cat("E  m4 grid:", round(coef(m4)[["grid"]], 2), " CI:", ci(m4), "\n")
cat("F  m3 grid:", round(coef(m3)[["grid"]], 2), " CI:", ci(m3), "\n")
cat("G  m4 minus m3:", round(coef(m4)[["grid"]] - coef(m3)[["grid"]], 3), "\n")

# for tracks (double check and for latex)
b4 <- coef(m4)[["grid"]]
ts <- track_slopes %>% filter(seasons >= 3) %>% arrange(desc(estimate))

cat("A  Wald F, df1, df2, p:", round(het_test$stat, 2), het_test$df1,
    het_test$df2, signif(het_test$p, 2), "\n")
cat("B  reference track:", ref_track, "| tracks in model:", nrow(track_slopes),
    "| in plot (3+ seasons):", nrow(ts), "\n")
cat("C  range of slopes in plot:", round(min(ts$estimate), 2), "to",
    round(max(ts$estimate), 2), "| pooled m4:", round(b4, 2), "\n")
cat("D  tracks with CI above 0:", sum(ts$low > 0), "| CI includes 0:",
    sum(ts$low <= 0 & ts$high >= 0), "\n")
cat("E  tracks whose CI excludes the pooled estimate:",
    sum(ts$low > b4 | ts$high < b4), "\n")
cat("F  largest slopes:\n");  print(head(ts, 3) %>% select(circuit_id, seasons, estimate, low, high))
cat("G  smallest slopes:\n"); print(tail(ts, 3) %>% select(circuit_id, seasons, estimate, low, high))



