# BEGIN SHARED PREDICTION CSV CONTRACT
source(file.path(Sys.getenv("NORDIC_BLOG_ROOT", getwd()),
                 "content/post/shared/prediction_csv.R"))
# END SHARED PREDICTION CSV CONTRACT

nn_daily_event_field <- function(startlist, event_number, strict = identical(Sys.getenv("NORDIC_DAILY_STRICT_FIELD"), "true")) {
  if (!strict) return(startlist)
  if (length(event_number) != 1L || is.na(event_number) || event_number < 1L || event_number != as.integer(event_number)) stop("Invalid daily event number")
  key <- paste0("Race", event_number, "_Prob")
  if (!key %in% names(startlist)) stop("Missing daily event membership")
  membership <- suppressWarnings(as.numeric(as.character(startlist[[key]])))
  if (length(membership) != nrow(startlist) || anyNA(membership) || any(!is.finite(membership)) || any(!membership %in% c(0, 1))) stop("Invalid daily event membership")
  selected <- startlist[membership == 1, , drop = FALSE]
  if (!nrow(selected)) stop("No resolved official athletes for daily event")
  selected
}

# Cross-Country Race Day Predictions: Unified Simulation-Based Approach
#
# This is a unified script that handles ALL race types for daily World Cup predictions:
# - Individual races (distance, sprint)
# - Relay (4-leg)
# - Team Sprint (2-leg)
# - Mixed Relay (4-leg)
#
# Uses Monte Carlo simulation (same methodology as champs-predictions-simulation.R):
# 1. Build a points distribution for each athlete (history + GAM samples)
# 2. Simulate N races by sampling from distributions and ranking
# 3. Count position frequencies to get probabilities naturally
#
# Benefits:
# - No normalization needed (exactly 1 winner, 3 podium per simulation)
# - Large fields don't unfairly penalize top athletes
# - Field size handled naturally
# - Unified codebase for all race types

library(dplyr)
library(tidyr)
library(openxlsx)
library(mgcv)
library(leaps)
library(logger)
library(purrr)
library(lubridate)

BLOG_ROOT <- path.expand(Sys.getenv("NORDIC_BLOG_ROOT", "~/blog/daehl-e"))
SKI_DATA_ROOT <- path.expand(Sys.getenv(
  "NORDIC_SKI_DATA_ROOT",
  "~/ski/elo/python/ski/polars/excel365"
))
TEAM_DATA_ROOT <- path.expand(Sys.getenv(
  "NORDIC_TEAM_DATA_ROOT",
  "~/ski/elo/python/ski/polars/relay/excel365"
))
PREDICTION_OUTPUT_ROOT <- path.expand(Sys.getenv(
  "NORDIC_PREDICTION_OUTPUT_ROOT",
  file.path(BLOG_ROOT, "content/post/cross-country/drafts/race-picks")
))
LOG_ROOT <- path.expand(Sys.getenv(
  "NORDIC_LOG_ROOT",
  file.path(SKI_DATA_ROOT, "race-picks-simulation")
))
LOGICAL_DATE <- Sys.getenv("NORDIC_LOGICAL_DATE", "")
# Capture-only mode is opt-in; normal production continues to fit both sexes.
CAPTURE_ONLY <- identical(Sys.getenv("NORDIC_CAPTURE_ONLY", ""), "1")

source(file.path(BLOG_ROOT, "pipelines/model_run_evidence.R"))

ski_data_path <- function(filename) file.path(SKI_DATA_ROOT, filename)
team_data_path <- function(filename) file.path(TEAM_DATA_ROOT, filename)

# ============================================================================
# CONFIGURATION
# ============================================================================

# ===== TEST MODE (loaded from .env) =====
# Reads TEST_MODE from ~/ski/elo/.env for centralized pipeline configuration
# Set TEST_MODE=true in .env for EDA/sandbox testing, TEST_MODE=false for production
load_env <- function(env_path = Sys.getenv("NORDIC_ENV_FILE", "~/ski/elo/.env")) {
  env_file <- path.expand(env_path)
  if (file.exists(env_file)) {
    lines <- readLines(env_file, warn = FALSE)
    for (line in lines) {
      line <- trimws(line)
      if (nchar(line) > 0 && !startsWith(line, "#") && grepl("=", line)) {
        parts <- strsplit(line, "=", fixed = TRUE)[[1]]
        key <- trimws(parts[1])
        value <- trimws(paste(parts[-1], collapse = "="))
        value <- gsub("^[\"']|[\"']$", "", value)  # Remove quotes
        do.call(Sys.setenv, setNames(list(value), key))  # Dynamically set env var
      }
    }
    return(TRUE)
  }
  return(FALSE)
}

# Load .env file
env_loaded <- if (CAPTURE_ONLY) FALSE else load_env()

# Get TEST_MODE from environment (defaults to FALSE if not set)
TEST_MODE <- tolower(Sys.getenv("TEST_MODE", "false")) == "true"

# ===== LOAD SPORT-SPECIFIC PARAMETERS =====
# Source optimized parameters from sport_params.R
# These values are calibrated via param-optimizer.R using historical backtesting
sport_params_path <- file.path(BLOG_ROOT, "content/post/shared/sport_params.R")
if (file.exists(path.expand(sport_params_path))) {
  source(sport_params_path)
  DEFAULT_PARAMS <- get_sport_params("cross-country")
  RELAY_PARAMS <- get_sport_params("cross-country", "Relay")
  TEAM_SPRINT_PARAMS <- get_sport_params("cross-country", "Team_Sprint")
} else {
  # Fallback to hardcoded defaults if sport_params.R not available
  DEFAULT_PARAMS <- list(
    decay_lambda = 0.002,
    sd_scale_factor = 0.77,
    sd_min = 4,
    sd_max = 16,
    n_history_required = 10,
    gam_fill_weight_factor = 0.25
  )
  RELAY_PARAMS <- list(sd_scale_factor = 0.8, sd_min = 3, sd_max = 12)
  TEAM_SPRINT_PARAMS <- list(sd_scale_factor = 0.8, sd_min = 3, sd_max = 12)
}

# Simulation parameters (from optimized sport params)
N_HISTORY_REQUIRED <- DEFAULT_PARAMS$n_history_required
N_GAM_SAMPLES <- 0            # Number of GAM samples (equal total weight to history)
GAM_FILL_WEIGHT_FACTOR <- DEFAULT_PARAMS$gam_fill_weight_factor
N_SIMULATIONS <- 1000         # Number of Monte Carlo simulations per race
SIMULATION_SEED <- suppressWarnings(as.integer(Sys.getenv("NORDIC_SIMULATION_SEED", "20261129")))
if (length(SIMULATION_SEED) != 1 || is.na(SIMULATION_SEED) || SIMULATION_SEED < 0) {
  stop("NORDIC_SIMULATION_SEED must be a nonnegative integer")
}
set.seed(SIMULATION_SEED)
log_info(paste("Simulation seed:", SIMULATION_SEED))
DECAY_LAMBDA <- DEFAULT_PARAMS$decay_lambda

# Variance control parameters (from optimized sport params)
SD_SCALE_FACTOR <- DEFAULT_PARAMS$sd_scale_factor
SD_MIN <- DEFAULT_PARAMS$sd_min
SD_MAX <- DEFAULT_PARAMS$sd_max

# Relay variance control (from optimized team event params)
RELAY_SCORE_SD_MIN <- RELAY_PARAMS$sd_min / 10    # Scale for score-based simulation
RELAY_SCORE_SD_MAX <- RELAY_PARAMS$sd_max / 10    # Scale for score-based simulation

# Team Sprint variance control (from optimized team event params)
TS_SCORE_SD_MIN <- TEAM_SPRINT_PARAMS$sd_min / 10     # Scale for score-based simulation
TS_SCORE_SD_MAX <- TEAM_SPRINT_PARAMS$sd_max / 10     # Scale for score-based simulation

# Calibration settings
RUN_CALIBRATION <- FALSE              # Calibrate individual race parameters
RUN_RELAY_CALIBRATION <- FALSE        # Calibrate relay parameters (4 legs)
RUN_TEAM_SPRINT_CALIBRATION <- FALSE  # Calibrate team sprint parameters (2 legs)
CALIBRATION_START_SEASON <- 2018      # Calibrate on races from this season onward

# Position thresholds to track
POSITION_THRESHOLDS <- c(1, 3, 5, 10, 30)           # Distance races: Win, Podium, Top5, Top10, Top30
SPRINT_POSITION_THRESHOLDS <- c(1, 3, 6, 12, 30)    # Sprint races: Win, Podium, Final, Semifinal, Quarterfinal

# Relay data season cutoff
RELAY_SEASON_CUTOFF <- 2010

# Points systems
wc_points <- c(100,95,90,85,80,75,72,69,66,63,60,58,56,54,52,50,48,46,44,42,
               40,38,36,34,32,30,28,26,24,22,20,19,18,17,16,15,14,13,12,11,
               10,9,8,7,6,5,4,3,2,1)
stage_points <- c(50,47,44,41,38,35,32,30,28,26,24,22,20,18,16,15,14,13,12,11,
                  10,9,8,7,6,5,4,3,2,1)
relay_points <- c(200, 160, 120, 100, 90, 80, 72, 64, 58, 52, 48, 44, 40, 36,
                  32, 30, 28, 26, 24, 22, 20, 18, 16, 14, 12, 10, 8, 6, 4, 2)

# ============================================================================
# LOGGING SETUP
# ============================================================================

# Try to load enhanced logging utilities (optional, falls back to basic if not available)
ENHANCED_LOGGING <- FALSE
logging_utils_path <- file.path(BLOG_ROOT, "content/post/shared/logging-utils.R")
if (!CAPTURE_ONLY && file.exists(path.expand(logging_utils_path))) {
  tryCatch({
    source(logging_utils_path)
    ENHANCED_LOGGING <- TRUE
    init_logging("cross-country", "race-picks")
    log_config(list(
      TEST_MODE = TEST_MODE,
      N_HISTORY_REQUIRED = N_HISTORY_REQUIRED,
      N_GAM_SAMPLES = N_GAM_SAMPLES,
      N_SIMULATIONS = N_SIMULATIONS,
      DECAY_LAMBDA = DECAY_LAMBDA,
      SD_SCALE_FACTOR = SD_SCALE_FACTOR,
      SD_MIN = SD_MIN,
      SD_MAX = SD_MAX
    ))
  }, error = function(e) {
    ENHANCED_LOGGING <- FALSE
  })
}

# Fallback to basic logging if enhanced not available
if (!ENHANCED_LOGGING) {
  log_dir <- LOG_ROOT
  if (!dir.exists(log_dir)) {
    dir.create(log_dir, recursive = TRUE)
  }
  log_threshold(DEBUG)
  log_appender(appender_file(file.path(log_dir, "race_picks_simulation.log")))
}

log_info("============================================================")
log_info("Starting Cross-Country race day predictions (UNIFIED SIMULATION approach)")
log_info(paste("Config: N_HISTORY =", N_HISTORY_REQUIRED,
               ", N_GAM_SAMPLES =", N_GAM_SAMPLES,
               ", N_SIMULATIONS =", N_SIMULATIONS,
               ", TEST_MODE =", TEST_MODE))
log_info(paste("Enhanced logging:", ENHANCED_LOGGING))
log_info("============================================================")

# ============================================================================
# HELPER FUNCTIONS
# ============================================================================

get_points <- function(place, points_list = wc_points) {
  if (is.na(place) || place < 1 || place > length(points_list)) {
    return(0)
  } else {
    return(points_list[place])
  }
}

replace_na_with_quartile <- function(x) {
  if(all(is.na(x))) return(rep(0, length(x)))
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  ifelse(is.na(x), q1, x)
}

# Filter features to keep only those with positive coefficients
# Iteratively removes features with negative coefficients until all are positive
filter_positive_coefficients <- function(data, response_var, candidate_vars, family = "gaussian") {
  if (length(candidate_vars) == 0) return(character(0))

  current_vars <- candidate_vars
  max_iterations <- length(candidate_vars)

  for (iter in 1:max_iterations) {
    if (length(current_vars) == 0) break

    formula_str <- paste(response_var, "~", paste(current_vars, collapse = " + "))

    model <- tryCatch({
      if (family == "binomial") {
        glm(as.formula(formula_str), data = data, family = binomial())
      } else {
        lm(as.formula(formula_str), data = data)
      }
    }, error = function(e) NULL)

    if (is.null(model)) {
      log_warn("Model fitting failed in positive coefficient filter, returning remaining vars")
      break
    }

    coefs <- coef(model)
    coefs <- coefs[names(coefs) != "(Intercept)"]

    negative_vars <- names(coefs[coefs < 0])

    if (length(negative_vars) == 0) {
      break
    }

    log_info(paste("  Removing features with negative coefficients:", paste(negative_vars, collapse = ", ")))
    current_vars <- setdiff(current_vars, negative_vars)
  }

  if (length(current_vars) > 0) {
    log_info(paste("  Final positive-coefficient features:", paste(current_vars, collapse = ", ")))
  } else {
    log_warn("  No features with positive coefficients remaining")
  }

  return(current_vars)
}

# Function to get leg-specific explanatory variables
get_relay_explanatory_vars <- function(leg_number, n_legs = 4, technique = NULL) {
  base_vars <- c("prev_points_weighted", "Pelo_pct")

  if (n_legs == 4) {
    # 4-leg relay: legs 1-2 classic, legs 3-4 freestyle
    if (leg_number == 1) {
      return(c(base_vars, "Distance_Pelo_pct", "Distance_C_Pelo_pct",
               "Sprint_Pelo_pct", "Sprint_C_Pelo_pct", "Classic_Pelo_pct"))
    } else if (leg_number == 2) {
      return(c(base_vars, "Distance_Pelo_pct", "Distance_C_Pelo_pct", "Classic_Pelo_pct"))
    } else if (leg_number == 3) {
      return(c(base_vars, "Distance_Pelo_pct", "Distance_F_Pelo_pct", "Freestyle_Pelo_pct"))
    } else if (leg_number == 4) {
      return(c(base_vars, "Distance_Pelo_pct", "Distance_F_Pelo_pct",
               "Sprint_Pelo_pct", "Sprint_F_Pelo_pct", "Freestyle_Pelo_pct"))
    }
  } else if (n_legs == 2) {
    # 2-leg team sprint: technique-specific features
    if (!is.null(technique) && technique == "C") {
      return(c(base_vars, "Sprint_Pelo_pct", "Sprint_C_Pelo_pct", "Classic_Pelo_pct",
               "Distance_Pelo_pct", "Distance_C_Pelo_pct"))
    } else if (!is.null(technique) && technique == "F") {
      return(c(base_vars, "Sprint_Pelo_pct", "Sprint_F_Pelo_pct", "Freestyle_Pelo_pct",
               "Distance_Pelo_pct", "Distance_F_Pelo_pct"))
    } else {
      return(c(base_vars, "Sprint_Pelo_pct", "Sprint_C_Pelo_pct", "Sprint_F_Pelo_pct",
               "Classic_Pelo_pct", "Freestyle_Pelo_pct", "Distance_Pelo_pct",
               "Distance_C_Pelo_pct", "Distance_F_Pelo_pct"))
    }
  }

  # Fallback: all variables
  return(c(base_vars, "Distance_Pelo_pct", "Distance_C_Pelo_pct", "Distance_F_Pelo_pct",
           "Sprint_Pelo_pct", "Sprint_C_Pelo_pct", "Sprint_F_Pelo_pct",
           "Classic_Pelo_pct", "Freestyle_Pelo_pct"))
}

# ============================================================================
# RACE TYPE DEFINITIONS AND EXPLANATORY VARIABLES
# ============================================================================

# Race type definitions for individual races
# Race type definitions for GAM training
# Note: GAM training filters match the distribution building filters exactly
# This ensures consistency between model training and prediction contexts
# Pursuit/Skiathlon (Technique == 'P') races use Distance_Ms since they're rarely raced
race_types <- list(
  "Sprint_C" = list(filter = "Distance == 'Sprint' & Technique == 'C'", name = "Sprint Classic"),
  "Sprint_F" = list(filter = "Distance == 'Sprint' & Technique == 'F'", name = "Sprint Freestyle"),
  "Distance_C_Ind" = list(filter = "Distance != 'Sprint' & Technique == 'C' & MS == 0", name = "Distance Classic Individual"),
  "Distance_C_Ms" = list(filter = "Distance != 'Sprint' & Technique == 'C' & MS == 1", name = "Distance Classic Mass Start"),
  "Distance_F_Ind" = list(filter = "Distance != 'Sprint' & Technique == 'F' & MS == 0", name = "Distance Freestyle Individual"),
  "Distance_F_Ms" = list(filter = "Distance != 'Sprint' & Technique == 'F' & MS == 1", name = "Distance Freestyle Mass Start"),
  "Distance_Ind" = list(filter = "Distance != 'Sprint' & MS == 0", name = "Distance Individual"),
  "Distance_Ms" = list(filter = "Distance != 'Sprint' & MS == 1", name = "Distance Mass Start")
)

# Get technique-dependent explanatory variables for individual races
get_explanatory_vars <- function(race_type_key) {
  base_vars <- c("prev_points_weighted", "Pelo_pct")

  if (grepl("Sprint_C", race_type_key)) {
    return(c(base_vars, "Sprint_Pelo_pct", "Sprint_C_Pelo_pct", "Classic_Pelo_pct"))
  } else if (grepl("Sprint_F", race_type_key)) {
    return(c(base_vars, "Sprint_Pelo_pct", "Sprint_F_Pelo_pct", "Freestyle_Pelo_pct"))
  } else if (grepl("Distance.*_C", race_type_key)) {
    return(c(base_vars, "Distance_Pelo_pct", "Distance_C_Pelo_pct", "Classic_Pelo_pct"))
  } else if (grepl("Distance.*_F", race_type_key)) {
    return(c(base_vars, "Distance_Pelo_pct", "Distance_F_Pelo_pct", "Freestyle_Pelo_pct"))
  } else {
    return(c(base_vars, "Distance_Pelo_pct", "Distance_C_Pelo_pct", "Distance_F_Pelo_pct",
             "Sprint_Pelo_pct", "Sprint_C_Pelo_pct", "Sprint_F_Pelo_pct",
             "Classic_Pelo_pct", "Freestyle_Pelo_pct"))
  }
}

validate_official_identities <- function(startlist) {
  if (!"In_FIS_List" %in% names(startlist)) return(invisible(TRUE))
  official <- !is.na(startlist$In_FIS_List) & tolower(as.character(startlist$In_FIS_List)) == "true"
  missing <- official & (is.na(startlist$ID) | trimws(as.character(startlist$ID)) == "")
  if (any(missing)) {
    stop("Unmatched official roster athletes: ", paste(startlist$Skier[missing], collapse = ", "))
  }
  invisible(TRUE)
}

# Determine race type key from race characteristics
determine_race_type_key <- function(distance, technique, ms = 0) {
  if (distance == "Sprint" && technique == "C") return("Sprint_C")
  if (distance == "Sprint" && technique == "F") return("Sprint_F")
  if (distance != "Sprint" && technique == "C" && ms == 1) return("Distance_C_Ms")
  if (distance != "Sprint" && technique == "C" && ms == 0) return("Distance_C_Ind")
  if (distance != "Sprint" && technique == "F" && ms == 1) return("Distance_F_Ms")
  if (distance != "Sprint" && technique == "F" && ms == 0) return("Distance_F_Ind")
  if (distance != "Sprint" && technique == "P") return("Distance_Ms")
  if (distance != "Sprint" && ms == 1) return("Distance_Ms")
  if (distance != "Sprint" && ms == 0) return("Distance_Ind")
  return(NA)
}

# ============================================================================
# DATA PREPROCESSING FUNCTIONS
# ============================================================================

# Calculate exponential decay weighted prev_points
calculate_weighted_prev_points <- function(chrono_data, decay_lambda = DECAY_LAMBDA) {
  log_info("Calculating weighted prev_points with exponential decay...")

  chrono_data <- chrono_data %>% arrange(ID, Date)

  n_rows <- nrow(chrono_data)
  if (n_rows == 0) {
    chrono_data$prev_points_weighted <- numeric(0)
    return(chrono_data)
  }

  points_col <- if ("points" %in% names(chrono_data)) "points" else "Points"
  prev_points_weighted <- numeric(n_rows)
  athlete_row_groups <- split(seq_len(n_rows), chrono_data$ID)

  for (row_idx in athlete_row_groups) {
    if (length(row_idx) <= 1) {
      next
    }

    athlete_points <- chrono_data[[points_col]][row_idx]
    athlete_dates <- chrono_data$Date[row_idx]
    athlete_distances <- chrono_data$Distance[row_idx]
    athlete_techniques <- chrono_data$Technique[row_idx]

    for (local_idx in 2:length(row_idx)) {
      prev_local_idx <- seq_len(local_idx - 1)
      current_distance <- athlete_distances[local_idx]
      current_technique <- athlete_techniques[local_idx]

      if (current_distance == "Sprint" && current_technique == "C") {
        matching <- athlete_distances[prev_local_idx] == "Sprint" &
          athlete_techniques[prev_local_idx] == "C"
      } else if (current_distance == "Sprint" && current_technique == "F") {
        matching <- athlete_distances[prev_local_idx] == "Sprint" &
          athlete_techniques[prev_local_idx] == "F"
      } else if (current_distance != "Sprint" && current_technique == "C") {
        matching <- athlete_distances[prev_local_idx] != "Sprint" &
          athlete_techniques[prev_local_idx] == "C"
      } else if (current_distance != "Sprint" && current_technique == "F") {
        matching <- athlete_distances[prev_local_idx] != "Sprint" &
          athlete_techniques[prev_local_idx] == "F"
      } else if (current_distance != "Sprint") {
        matching <- athlete_distances[prev_local_idx] != "Sprint"
      } else {
        next
      }

      if (!any(matching)) {
        next
      }

      matching_points <- athlete_points[prev_local_idx][matching]
      matching_dates <- athlete_dates[prev_local_idx][matching]
      days_ago <- as.numeric(difftime(athlete_dates[local_idx], matching_dates, units = "days"))
      weights <- exp(-decay_lambda * days_ago)

      prev_points_weighted[row_idx[local_idx]] <- weighted.mean(matching_points, weights, na.rm = TRUE)
    }
  }

  chrono_data$prev_points_weighted <- prev_points_weighted
  chrono_data
}

# Calculate PELO percentage columns (normalized within each race)
calculate_percentage_columns <- function(chrono_data) {
  chrono_data %>%
    group_by(Season, Race) %>%
    mutate(
      Pelo_pct = Pelo / max(Pelo, na.rm = TRUE),
      Distance_Pelo_pct = Distance_Pelo / max(Distance_Pelo, na.rm = TRUE),
      Distance_C_Pelo_pct = Distance_C_Pelo / max(Distance_C_Pelo, na.rm = TRUE),
      Distance_F_Pelo_pct = Distance_F_Pelo / max(Distance_F_Pelo, na.rm = TRUE),
      Sprint_Pelo_pct = Sprint_Pelo / max(Sprint_Pelo, na.rm = TRUE),
      Sprint_C_Pelo_pct = Sprint_C_Pelo / max(Sprint_C_Pelo, na.rm = TRUE),
      Sprint_F_Pelo_pct = Sprint_F_Pelo / max(Sprint_F_Pelo, na.rm = TRUE),
      Classic_Pelo_pct = Classic_Pelo / max(Classic_Pelo, na.rm = TRUE),
      Freestyle_Pelo_pct = Freestyle_Pelo / max(Freestyle_Pelo, na.rm = TRUE)
    ) %>%
    ungroup()
}

# Add Period column to chrono data (season phases)
add_period_column <- function(chrono_data) {
  chrono_data %>%
    group_by(Season) %>%
    mutate(
      Num_Races = max(Race, na.rm = TRUE),
      Period = case_when(
        Num_Races <= 5 ~ 1,
        Num_Races <= 10 ~ 2,
        Num_Races <= 15 ~ 3,
        Num_Races <= 20 ~ 4,
        Num_Races <= 25 ~ 5,
        TRUE ~ ceiling((Race / (Num_Races / 5)))
      )
    ) %>%
    ungroup() %>%
    select(-Num_Races)
}

# Add AltitudeCategory column (high >= 1300m, low < 1300m)
add_altitude_category <- function(chrono_data) {
  chrono_data %>%
    mutate(AltitudeCategory = ifelse(!is.na(Elevation) & Elevation >= 1300, 1, 0))
}

# NOTE: Condition-specific adjustments (altitude, period, MS) are now calculated
# INSIDE build_athlete_distribution() using the same decay-weighted approach
# as the distribution mean. This ensures adjustments are relative to what's
# actually used for predictions.

# ============================================================================
# GAM MODEL TRAINING
# ============================================================================

# Train GAM for POINTS prediction
train_points_gam <- function(chrono_data, race_type_key, gender) {
  race_info <- race_types[[race_type_key]]
  if (is.null(race_info)) {
    log_warn(paste("Unknown race type:", race_type_key))
    return(NULL)
  }

  log_info(paste("Training", gender, race_info$name, "POINTS GAM"))

  filtered_data <- chrono_data %>%
    filter(eval(parse(text = race_info$filter)))

  log_info(paste("Filtered to", nrow(filtered_data), "records"))

  if (nrow(filtered_data) < 50) {
    log_warn(paste("Insufficient data for", race_info$name))
    return(NULL)
  }

  explanatory_vars <- get_explanatory_vars(race_type_key)

  tryCatch({
    # Feature selection via BIC
    formula <- as.formula(paste("points ~", paste(explanatory_vars, collapse = " + ")))
    feature_selection <- regsubsets(formula, data = filtered_data, nbest = 1, method = "exhaustive")
    feature_summary <- summary(feature_selection)
    best_bic_vars <- names(coef(feature_selection, which.min(feature_summary$bic)))[-1]

    log_info(paste("BIC selected features:", paste(best_bic_vars, collapse = ", ")))

    # Filter to keep only features with positive coefficients
    positive_vars <- filter_positive_coefficients(filtered_data, "points", best_bic_vars, family = "gaussian")

    if (length(positive_vars) == 0) {
      log_warn("No positive coefficient features - using prev_points_weighted only")
      positive_vars <- "prev_points_weighted"
    }

    # GAM for points
    smooth_terms <- paste("s(", positive_vars, ")", collapse = " + ")
    gam_formula <- as.formula(paste("points ~", smooth_terms))

    points_model <- gam(gam_formula, data = filtered_data, method = "REML")

    if (NN_EVIDENCE_ENABLED) nn_evidence_safe(nn_evidence_fit(
      gender, race_type_key, points_model, positive_vars, filtered_data, explanatory_vars))

    # Get residual SD for distribution building
    residual_sd <- sqrt(points_model$sig2)
    if (is.null(residual_sd) || is.na(residual_sd)) {
      residual_sd <- sqrt(points_model$deviance / points_model$df.residual)
    }
    residual_sd <- max(residual_sd, 5)

    # Comprehensive GAM training logging
    if (ENHANCED_LOGGING) {
      log_gam_training(points_model, positive_vars, residual_sd, race_type_key, gender)
    } else {
      log_info(paste("GAM trained. Residual SD:", round(residual_sd, 2)))
      log_info(paste("Final features:", paste(positive_vars, collapse = ", ")))
    }

    return(list(
      model = points_model,
      residual_sd = residual_sd,
      features = positive_vars,
      race_type = race_type_key
    ))

  }, error = function(e) {
    log_error(paste("Error training GAM:", e$message))
    return(NULL)
  })
}

# ============================================================================
# SIMULATION FUNCTIONS
# ============================================================================

# Build athlete distribution combining history + GAM samples
# Calculates condition-specific adjustments (altitude/period/MS) using same decay weighting
build_athlete_distribution <- function(athlete_id, race_type_key, chrono_data,
                                        gam_prediction, gam_residual_sd,
                                        n_history = N_HISTORY_REQUIRED,
                                        n_gam_samples = N_GAM_SAMPLES,
                                        gam_fill_weight_factor = GAM_FILL_WEIGHT_FACTOR,
                                        decay_lambda = DECAY_LAMBDA,
                                        reference_date = NULL,
                                        today_race = NULL,
                                        min_samples_for_adjustment = 3) {

  # Define race filter
  race_filter <- switch(race_type_key,
    "Sprint_C" = quote(Distance == "Sprint" & Technique == "C"),
    "Sprint_F" = quote(Distance == "Sprint" & Technique == "F"),
    "Distance_C_Ind" = quote(Distance != "Sprint" & Technique == "C" & MS == 0),
    "Distance_C_Ms" = quote(Distance != "Sprint" & Technique == "C" & MS == 1),
    "Distance_F_Ind" = quote(Distance != "Sprint" & Technique == "F" & MS == 0),
    "Distance_F_Ms" = quote(Distance != "Sprint" & Technique == "F" & MS == 1),
    "Distance_Ind" = quote(Distance != "Sprint" & MS == 0),
    "Distance_Ms" = quote(Distance != "Sprint" & MS == 1),
    quote(TRUE)
  )

  # Get athlete's historical results (most recent first)
  athlete_history <- chrono_data %>%
    filter(ID == athlete_id, City != "Summer", City != "Tour De Ski", eval(race_filter)) %>%
    arrange(desc(Date)) %>%
    head(n_history)

  n_actual_races <- nrow(athlete_history)

  all_points <- c()
  all_weights <- c()
  history_points <- c()
  history_weights <- c()

  # Part 1: Historical races with exponential decay weighting
  if (n_actual_races > 0) {
    history_points <- sapply(athlete_history$Place, function(p) get_points(p, wc_points))

    if (is.null(reference_date)) {
      reference_date <- max(chrono_data$Date, na.rm = TRUE)
    }

    days_ago <- as.numeric(reference_date - athlete_history$Date)
    history_weights <- exp(-decay_lambda * days_ago)

    all_points <- c(all_points, history_points)
    all_weights <- c(all_weights, history_weights)
  }

  # Part 2: GAM fill for missing history
  n_missing_history <- n_history - n_actual_races

  if (n_missing_history > 0) {
    gam_fill_points <- rnorm(n_missing_history, mean = gam_prediction, sd = gam_residual_sd)
    gam_fill_points <- pmax(0, pmin(100, gam_fill_points))

    if (n_actual_races > 0) {
      median_weight <- median(all_weights) * gam_fill_weight_factor
    } else {
      median_weight <- exp(-decay_lambda * 365) * gam_fill_weight_factor
    }
    gam_fill_weights <- rep(median_weight, n_missing_history)

    all_points <- c(all_points, gam_fill_points)
    all_weights <- c(all_weights, gam_fill_weights)
  }

  # Part 3: GAM samples spanning variance
  if (n_gam_samples > 0) {
    total_history_weight <- sum(all_weights)
    gam_sample_weight <- total_history_weight / n_gam_samples

    gam_samples <- rnorm(n_gam_samples, mean = gam_prediction, sd = gam_residual_sd)
    gam_samples <- pmax(0, pmin(100, gam_samples))

    gam_sample_weights <- rep(gam_sample_weight, n_gam_samples)

    all_points <- c(all_points, gam_samples)
    all_weights <- c(all_weights, gam_sample_weights)
  }

  # Calculate base distribution parameters (before adjustments)
  weighted_mean <- weighted.mean(all_points, all_weights, na.rm = TRUE)
  weighted_var <- sum(all_weights * (all_points - weighted_mean)^2) / sum(all_weights)
  weighted_sd <- sqrt(weighted_var)
  weighted_sd <- max(weighted_sd, 5)

  # ============================================================================
  # CONDITION-SPECIFIC ADJUSTMENTS
  # Calculate using same decay-weighted approach on historical races only
  # Adjustment = condition_weighted_mean - overall_weighted_mean (from history)
  # ============================================================================

  adjustment <- 0
  altitude_adj <- 0
  period_adj <- 0

  # Only calculate adjustments if we have enough historical races AND today_race info
  if (n_actual_races >= 2 * min_samples_for_adjustment && !is.null(today_race)) {

    # Calculate overall weighted mean from HISTORY ONLY (not GAM fill)
    history_weighted_mean <- weighted.mean(history_points, history_weights, na.rm = TRUE)

    # Get today's race conditions
    today_altitude_cat <- if (!is.null(today_race$Elevation) && !is.na(today_race$Elevation)) {
      ifelse(today_race$Elevation >= 1300, 1, 0)
    } else 0

    today_period <- if (!is.null(today_race$Period) && !is.na(today_race$Period)) {
      today_race$Period
    } else 3

    # --- ALTITUDE ADJUSTMENT ---
    if ("AltitudeCategory" %in% names(athlete_history)) {
      high_idx <- athlete_history$AltitudeCategory == 1
      low_idx <- athlete_history$AltitudeCategory == 0

      if (sum(high_idx) >= min_samples_for_adjustment && sum(low_idx) >= min_samples_for_adjustment) {
        high_points <- history_points[high_idx]
        high_weights <- history_weights[high_idx]
        low_points <- history_points[low_idx]
        low_weights <- history_weights[low_idx]

        # T-test on points
        t_result <- tryCatch({
          t.test(high_points, low_points)
        }, error = function(e) NULL)

        if (!is.null(t_result) && !is.na(t_result$p.value) && t_result$p.value < 0.05) {
          high_wmean <- weighted.mean(high_points, high_weights, na.rm = TRUE)
          low_wmean <- weighted.mean(low_points, low_weights, na.rm = TRUE)

          if (today_altitude_cat == 1) {
            altitude_adj <- high_wmean - history_weighted_mean
          } else {
            altitude_adj <- low_wmean - history_weighted_mean
          }
        }
      }
    }

    # --- PERIOD ADJUSTMENT ---
    if ("Period" %in% names(athlete_history)) {
      same_idx <- athlete_history$Period == today_period
      diff_idx <- athlete_history$Period != today_period

      if (sum(same_idx) >= min_samples_for_adjustment && sum(diff_idx) >= min_samples_for_adjustment) {
        same_points <- history_points[same_idx]
        same_weights <- history_weights[same_idx]
        diff_points <- history_points[diff_idx]

        # T-test on points
        t_result <- tryCatch({
          t.test(same_points, diff_points)
        }, error = function(e) NULL)

        if (!is.null(t_result) && !is.na(t_result$p.value) && t_result$p.value < 0.05) {
          same_wmean <- weighted.mean(same_points, same_weights, na.rm = TRUE)
          period_adj <- same_wmean - history_weighted_mean
        }
      }
    }

    # Note: MS adjustment removed - race type filters now separate mass start from individual
    # races, so athlete history is already filtered to the appropriate race format.
    # This eliminates the need for a post-hoc adjustment.

    # Total adjustment (sum of condition effects)
    adjustment <- altitude_adj + period_adj
  }

  # Apply adjustment to the weighted mean
  adjusted_mean <- weighted_mean + adjustment

  # Ensure adjusted mean stays in reasonable bounds (0-100 points)
  adjusted_mean <- pmax(0, pmin(100, adjusted_mean))

  # Handle invalid distributions - use GAM prediction as fallback
  if (is.na(adjusted_mean) || is.na(weighted_sd)) {
    log_warn(paste("Invalid distribution for athlete:", athlete_id, "- using GAM fallback"))
    # Use GAM prediction as mean, and a reasonable default SD
    adjusted_mean <- if (!is.na(gam_prediction)) gam_prediction else 25
    weighted_sd <- if (!is.na(gam_residual_sd)) gam_residual_sd else 15
    adjustment <- 0
    altitude_adj <- 0
    period_adj <- 0
    weighted_mean <- adjusted_mean
  }

  if (NN_EVIDENCE_ENABLED) nn_evidence_safe(nn_evidence_distribution(
    athlete_id, athlete_history, all_points, all_weights, n_history, n_missing_history,
    n_gam_samples, adjusted_mean, weighted_sd, weighted_mean, period_adj, altitude_adj,
    adjustment, today_race))

  return(list(
    athlete_id = athlete_id,
    mean = adjusted_mean,
    sd = weighted_sd,
    n_actual_races = n_actual_races,
    n_gam_fill = n_missing_history,
    adjustment = adjustment,
    altitude_adj = altitude_adj,
    period_adj = period_adj,
    unadjusted_mean = weighted_mean
  ))
}

# Simulate race positions using Monte Carlo (vectorized for performance)
simulate_race_positions <- function(athlete_distributions, n_simulations = N_SIMULATIONS,
                                     position_thresholds = POSITION_THRESHOLDS,
                                     sd_scale_factor = SD_SCALE_FACTOR,
                                     sd_min = SD_MIN, sd_max = SD_MAX,
                                     max_points = 100) {

  # Filter out invalid distributions (NA mean or sd)
  valid_distributions <- Filter(function(dist) {
    !is.null(dist) &&
    !is.null(dist$athlete_id) && !is.na(dist$athlete_id) &&
    !is.null(dist$mean) && !is.na(dist$mean) &&
    !is.null(dist$sd) && !is.na(dist$sd)
  }, athlete_distributions)

  if (length(valid_distributions) == 0) {
    log_error("No valid athlete distributions to simulate")
    return(data.frame())
  }

  if (length(valid_distributions) < length(athlete_distributions)) {
    log_info(paste("Filtered out", length(athlete_distributions) - length(valid_distributions),
                   "invalid distributions, keeping", length(valid_distributions), "valid"))
  }

  n_athletes <- length(valid_distributions)
  athlete_ids <- sapply(valid_distributions, function(x) x$athlete_id)

  # Extract means and sds as vectors for vectorized operations
  means <- sapply(valid_distributions, function(x) x$mean)
  sds <- sapply(valid_distributions, function(x) x$sd)

  # Safety check: ensure no NA values in means/sds after extraction
  valid_idx <- !is.na(means) & !is.na(sds) & sds > 0
  if (sum(valid_idx) < n_athletes) {
    log_warn(paste("Removing", n_athletes - sum(valid_idx), "additional athletes with NA mean/sd"))
    means <- means[valid_idx]
    sds <- sds[valid_idx]
    athlete_ids <- athlete_ids[valid_idx]
    valid_distributions <- valid_distributions[valid_idx]
    n_athletes <- length(athlete_ids)
  }

  # Final check: need at least 1 athlete
  if (n_athletes == 0) {
    log_error("No valid athletes remaining after NA filtering")
    return(data.frame())
  }

  # Apply SD scaling and bounds
  scaled_sds <- pmax(sd_min, pmin(sd_max, sds * sd_scale_factor))

  # Generate all simulations at once (n_athletes x n_simulations matrix)
  log_info(paste("Simulating", n_athletes, "athletes x", n_simulations, "simulations"))

  # Debug: check for any issues with vectors
  if (length(means) == 0 || length(scaled_sds) == 0) {
    log_error(paste("Empty vectors - means:", length(means), "sds:", length(scaled_sds)))
    return(data.frame())
  }

  # Check for infinite/NaN values
  if (any(!is.finite(means)) || any(!is.finite(scaled_sds))) {
    log_warn(paste("Non-finite values found - means:", sum(!is.finite(means)),
                   "sds:", sum(!is.finite(scaled_sds))))
    # Remove non-finite values
    finite_idx <- is.finite(means) & is.finite(scaled_sds)
    if (sum(finite_idx) == 0) {
      log_error("No finite values remaining")
      return(data.frame())
    }
    means <- means[finite_idx]
    scaled_sds <- scaled_sds[finite_idx]
    athlete_ids <- athlete_ids[finite_idx]
    valid_distributions <- valid_distributions[finite_idx]
    n_athletes <- length(athlete_ids)
    log_info(paste("After removing non-finite:", n_athletes, "athletes remaining"))
  }

  # Create simulation matrix with robust error handling
  log_info(paste("Creating matrix:", n_athletes, "x", n_simulations,
                 "| means:", length(means), "| sds:", length(scaled_sds)))

  # Generate random draws
  if (NN_EVIDENCE_ENABLED && !is.null(NN_EVIDENCE$event))
    nn_evidence_safe(nn_evidence_rng_before())
  random_draws <- rnorm(n_athletes * n_simulations)

  # Create matrix
  all_sims <- matrix(random_draws, nrow = n_athletes, ncol = n_simulations)
  log_info(paste("Raw matrix created:", nrow(all_sims), "x", ncol(all_sims)))

  # Apply scaling - need to replicate vectors for proper matrix multiplication
  all_sims <- sweep(all_sims, 1, scaled_sds, "*")  # multiply each row by its SD
  all_sims <- sweep(all_sims, 1, means, "+")       # add each row's mean
  log_info(paste("After scaling:", nrow(all_sims), "x", ncol(all_sims)))

  # Check for NaN/Inf values
  nan_count <- sum(is.nan(all_sims))
  inf_count <- sum(is.infinite(all_sims))
  if (nan_count > 0 || inf_count > 0) {
    log_warn(paste("NaN:", nan_count, "Inf:", inf_count, "- replacing with bounds"))
    all_sims[is.nan(all_sims)] <- 50
    all_sims[is.infinite(all_sims) & all_sims > 0] <- max_points
    all_sims[is.infinite(all_sims) & all_sims < 0] <- 0
  }

  # Apply bounds (preserve matrix structure)
  all_sims[all_sims < 0] <- 0
  all_sims[all_sims > max_points] <- max_points

  # Final dimension check
  if (is.null(dim(all_sims)) || nrow(all_sims) == 0 || ncol(all_sims) == 0) {
    log_error(paste("Invalid matrix after processing:",
                    "dim=", paste(dim(all_sims), collapse="x"),
                    "class=", class(all_sims)))
    return(data.frame())
  }

  log_info(paste("Final matrix:", nrow(all_sims), "x", ncol(all_sims)))

  # Rank each simulation (column) - higher points = better = rank 1
  ranks_matrix <- apply(all_sims, 2, function(x) rank(-x, ties.method = "random"))

  # Count position achievements using vectorized rowSums
  position_counts <- matrix(0, nrow = n_athletes, ncol = length(position_thresholds))
  for (t_idx in seq_along(position_thresholds)) {
    threshold <- position_thresholds[t_idx]
    position_counts[, t_idx] <- rowSums(ranks_matrix <= threshold)
  }

  if (NN_EVIDENCE_ENABLED && !is.null(NN_EVIDENCE$event)) nn_evidence_safe(
    nn_evidence_counts(athlete_ids, means, scaled_sds, position_counts,
                       position_thresholds, n_simulations))

  # Convert to probabilities
  position_probs <- position_counts / n_simulations

  # Build results dataframe
  results <- data.frame(
    athlete_id = athlete_ids,
    mean_points = means,
    sd_points = sds,
    simulation_sd = scaled_sds,
    unadjusted_mean = sapply(valid_distributions, function(x) x$unadjusted_mean),
    period_adjustment = sapply(valid_distributions, function(x) x$period_adj),
    altitude_adjustment = sapply(valid_distributions, function(x) x$altitude_adj),
    n_gam_fill = sapply(valid_distributions, function(x) x$n_gam_fill),
    n_actual_races = sapply(valid_distributions, function(x) x$n_actual_races),
    adjustment = sapply(valid_distributions, function(x) {
      if(!is.null(x$adjustment)) x$adjustment else 0
    }),
    stringsAsFactors = FALSE
  )

  # Add probability columns
  for (t_idx in seq_along(position_thresholds)) {
    col_name <- paste0("prob_top_", position_thresholds[t_idx])
    results[[col_name]] <- position_probs[, t_idx]
  }

  results <- results %>% arrange(desc(mean_points))
  return(results)
}

# ============================================================================
# RELAY/TEAM SPRINT HELPER FUNCTIONS
# ============================================================================

# Get race-specific prev_points_weighted using exponential decay
get_race_prev_points <- function(chrono_data, athlete_id, race_type, reference_date = NULL) {
  if (race_type == "Sprint_C" || race_type == "Sprint_Classic") {
    races <- chrono_data %>% filter(ID == athlete_id, Distance == "Sprint", Technique == "C")
  } else if (race_type == "Sprint_F" || race_type == "Sprint_Freestyle") {
    races <- chrono_data %>% filter(ID == athlete_id, Distance == "Sprint", Technique == "F")
  } else if (race_type == "Sprint") {
    races <- chrono_data %>% filter(ID == athlete_id, Distance == "Sprint")
  } else if (grepl("Distance_C", race_type)) {
    races <- chrono_data %>% filter(ID == athlete_id, Distance != "Sprint", Technique == "C")
  } else if (grepl("Distance_F", race_type)) {
    races <- chrono_data %>% filter(ID == athlete_id, Distance != "Sprint", Technique == "F")
  } else {
    races <- chrono_data %>% filter(ID == athlete_id, Distance != "Sprint")
  }

  if (nrow(races) == 0) return(0)

  if (is.null(reference_date)) {
    reference_date <- max(chrono_data$Date, na.rm = TRUE)
  }

  races <- races %>%
    arrange(desc(Date)) %>%
    mutate(
      days_ago = as.numeric(difftime(reference_date, Date, units = "days")),
      weight = exp(-DECAY_LAMBDA * days_ago)
    )

  weighted.mean(races$points, races$weight, na.rm = TRUE)
}

# Calculate leg importance based on model deviance explained
calculate_leg_importance_from_models <- function(relay_chrono, individual_chrono, n_legs = 4,
                                                   event_type = "Relay", technique = NULL) {
  if (is.null(relay_chrono) || nrow(relay_chrono) == 0 || !"Leg" %in% names(relay_chrono)) {
    log_warn(paste("No leg data available for", event_type, "- using equal weights"))
    return(rep(1/n_legs, n_legs))
  }

  # Calculate prev_points_weighted from individual chrono
  if (!is.null(individual_chrono) && nrow(individual_chrono) > 0 && "ID" %in% names(relay_chrono)) {
    log_info(paste("Calculating prev_points_weighted for", event_type))

    calc_exp_decay_prev_points <- function(athlete_id, reference_date, chrono_subset) {
      athlete_races <- chrono_subset %>%
        filter(ID == athlete_id, Date < reference_date) %>%
        arrange(desc(Date))

      if (nrow(athlete_races) == 0) return(0)

      days_ago <- as.numeric(difftime(reference_date, athlete_races$Date, units = "days"))
      weights <- exp(-DECAY_LAMBDA * days_ago)

      weighted.mean(athlete_races$points, weights, na.rm = TRUE)
    }

    classic_chrono <- individual_chrono %>% filter(Distance != "Sprint", Technique == "C")
    freestyle_chrono <- individual_chrono %>% filter(Distance != "Sprint", Technique == "F")
    sprint_chrono <- individual_chrono %>% filter(Distance == "Sprint")

    relay_chrono$prev_points_weighted <- sapply(1:nrow(relay_chrono), function(i) {
      row <- relay_chrono[i, ]
      if (n_legs == 2) {
        calc_exp_decay_prev_points(row$ID, row$Date, sprint_chrono)
      } else if (row$Leg %in% c(1, 2)) {
        calc_exp_decay_prev_points(row$ID, row$Date, classic_chrono)
      } else {
        calc_exp_decay_prev_points(row$ID, row$Date, freestyle_chrono)
      }
    })
  } else {
    relay_chrono$prev_points_weighted <- 25
  }

  # Calculate PELO_pct columns if not present
  pelo_cols <- c("Pelo", "Distance_Pelo", "Distance_C_Pelo", "Distance_F_Pelo",
                 "Sprint_Pelo", "Sprint_C_Pelo", "Sprint_F_Pelo", "Classic_Pelo", "Freestyle_Pelo")

  for (col in pelo_cols) {
    pct_col <- paste0(col, "_pct")
    if (col %in% names(relay_chrono) && !pct_col %in% names(relay_chrono)) {
      relay_chrono <- relay_chrono %>%
        group_by(Season, Race) %>%
        mutate(!!pct_col := {
          max_val <- max(.data[[col]], na.rm = TRUE)
          if (is.na(max_val) || max_val == 0) rep(0.5, n()) else .data[[col]] / max_val
        }) %>%
        ungroup()
    }
  }

  leg_data <- relay_chrono %>%
    filter(!is.na(Leg), Leg >= 1, Leg <= n_legs, !is.na(Place), Place > 0)

  if (nrow(leg_data) < 50) {
    log_warn(paste("Insufficient leg data for", event_type, "- using equal weights"))
    return(rep(1/n_legs, n_legs))
  }

  log_info(paste("Training leg-specific models for", event_type, "with", nrow(leg_data), "records"))

  leg_deviances <- numeric(n_legs)

  for (leg in 1:n_legs) {
    leg_subset <- leg_data %>% filter(Leg == leg)

    if (nrow(leg_subset) < 20) {
      leg_deviances[leg] <- 0
      next
    }

    leg_subset <- leg_subset %>%
      mutate(podium = as.numeric(Place <= 3))

    explanatory_vars <- get_relay_explanatory_vars(leg, n_legs, technique)
    available_vars <- explanatory_vars[explanatory_vars %in% names(leg_subset)]

    if (length(available_vars) < 2) {
      leg_deviances[leg] <- 0
      next
    }

    for (var in available_vars) {
      leg_subset[[var]] <- replace_na_with_quartile(leg_subset[[var]])
    }

    positive_vars <- filter_positive_coefficients(leg_subset, "podium", available_vars, family = "binomial")

    if (length(positive_vars) == 0) {
      positive_vars <- "prev_points_weighted"
    }

    leg_model <- NULL
    tryCatch({
      smooth_terms <- paste("s(", positive_vars, ", k=3)", collapse = " + ")
      gam_formula <- as.formula(paste("podium ~", smooth_terms))
      leg_model <- gam(gam_formula, data = leg_subset, family = binomial(), method = "REML")
    }, error = function(e) NULL)

    if (is.null(leg_model)) {
      tryCatch({
        linear_terms <- paste(positive_vars, collapse = " + ")
        gam_formula <- as.formula(paste("podium ~", linear_terms))
        leg_model <- gam(gam_formula, data = leg_subset, family = binomial(), method = "REML")
      }, error = function(e) NULL)
    }

    if (!is.null(leg_model)) {
      leg_deviances[leg] <- summary(leg_model)$dev.expl
      log_info(paste("  Leg", leg, ": deviance explained =", round(leg_deviances[leg] * 100, 1), "%"))
    }
  }

  total_deviance <- sum(leg_deviances, na.rm = TRUE)

  if (total_deviance > 0) {
    importance <- leg_deviances / total_deviance
  } else {
    importance <- rep(1/n_legs, n_legs)
  }

  importance <- importance / sum(importance)

  log_info(paste(event_type, "leg importance weights:"))
  for (i in 1:n_legs) {
    log_info(paste("  Leg", i, ":", round(importance[i] * 100, 1), "%"))
  }

  return(importance)
}

# Train leg-specific binomial GAMs for relay simulation
train_relay_leg_models_for_simulation <- function(relay_chrono, individual_chrono, n_legs = 4,
                                                    gender = "men", technique = NULL) {
  if (is.null(relay_chrono) || nrow(relay_chrono) == 0 || !"Leg" %in% names(relay_chrono)) {
    log_warn(paste("No relay data for", gender, "leg-specific models"))
    return(NULL)
  }

  log_info(paste("Training", gender, "leg-specific models for simulation"))

  # Calculate prev_points_weighted
  if (!is.null(individual_chrono) && nrow(individual_chrono) > 0 && "ID" %in% names(relay_chrono)) {
    calc_exp_decay_prev_points <- function(athlete_id, reference_date, chrono_subset) {
      athlete_races <- chrono_subset %>%
        filter(ID == athlete_id, Date < reference_date) %>%
        arrange(desc(Date))

      if (nrow(athlete_races) == 0) return(0)
      days_ago <- as.numeric(difftime(reference_date, athlete_races$Date, units = "days"))
      weights <- exp(-DECAY_LAMBDA * days_ago)
      weighted.mean(athlete_races$points, weights, na.rm = TRUE)
    }

    if (n_legs == 4) {
      classic_chrono <- individual_chrono %>% filter(Distance != "Sprint", Technique == "C")
      freestyle_chrono <- individual_chrono %>% filter(Distance != "Sprint", Technique == "F")

      relay_chrono$prev_points_weighted <- sapply(1:nrow(relay_chrono), function(i) {
        row <- relay_chrono[i, ]
        if (row$Leg %in% c(1, 2)) {
          calc_exp_decay_prev_points(row$ID, row$Date, classic_chrono)
        } else {
          calc_exp_decay_prev_points(row$ID, row$Date, freestyle_chrono)
        }
      })
    } else if (n_legs == 2 && !is.null(technique)) {
      sprint_chrono <- individual_chrono %>% filter(Distance == "Sprint", Technique == technique)

      relay_chrono$prev_points_weighted <- sapply(1:nrow(relay_chrono), function(i) {
        row <- relay_chrono[i, ]
        calc_exp_decay_prev_points(row$ID, row$Date, sprint_chrono)
      })
    }
  }

  # Calculate PELO_pct columns
  pelo_cols <- c("Pelo", "Distance_Pelo", "Distance_C_Pelo", "Distance_F_Pelo",
                 "Sprint_Pelo", "Sprint_C_Pelo", "Sprint_F_Pelo", "Classic_Pelo", "Freestyle_Pelo")

  for (col in pelo_cols) {
    pct_col <- paste0(col, "_pct")
    if (col %in% names(relay_chrono) && !pct_col %in% names(relay_chrono)) {
      relay_chrono <- relay_chrono %>%
        group_by(Season, Race) %>%
        mutate(!!pct_col := {
          max_val <- max(.data[[col]], na.rm = TRUE)
          if (is.na(max_val) || max_val == 0) rep(0.5, n()) else .data[[col]] / max_val
        }) %>%
        ungroup()
    }
  }

  relay_data <- relay_chrono %>%
    filter(!is.na(Leg), Leg >= 1, Leg <= n_legs, !is.na(Place), Place > 0)

  if (nrow(relay_data) < 50) {
    log_warn(paste("Insufficient data for", gender, "leg-specific models"))
    return(NULL)
  }

  leg_models <- list()

  for (leg in 1:n_legs) {
    leg_subset <- relay_data %>% filter(Leg == leg)

    if (nrow(leg_subset) < 30) {
      next
    }

    leg_subset <- leg_subset %>%
      mutate(is_podium = as.numeric(Place <= 3), is_win = as.numeric(Place == 1))

    explanatory_vars <- get_relay_explanatory_vars(leg, n_legs, technique)
    available_vars <- explanatory_vars[explanatory_vars %in% names(leg_subset)]

    if (length(available_vars) < 2) {
      next
    }

    for (var in available_vars) {
      leg_subset[[var]] <- replace_na_with_quartile(leg_subset[[var]])
    }

    positive_vars <- filter_positive_coefficients(leg_subset, "is_podium", available_vars, family = "binomial")

    if (length(positive_vars) == 0) {
      positive_vars <- "prev_points_weighted"
    }

    podium_model <- NULL
    win_model <- NULL

    tryCatch({
      smooth_terms <- paste("s(", positive_vars, ", k=3)", collapse = " + ")
      gam_formula <- as.formula(paste("is_podium ~", smooth_terms))
      podium_model <- gam(gam_formula, data = leg_subset, family = binomial(), method = "REML")
    }, error = function(e) NULL)

    if (is.null(podium_model)) {
      tryCatch({
        linear_terms <- paste(positive_vars, collapse = " + ")
        gam_formula <- as.formula(paste("is_podium ~", linear_terms))
        podium_model <- gam(gam_formula, data = leg_subset, family = binomial(), method = "REML")
      }, error = function(e) NULL)
    }

    tryCatch({
      smooth_terms <- paste("s(", positive_vars, ", k=3)", collapse = " + ")
      gam_formula <- as.formula(paste("is_win ~", smooth_terms))
      win_model <- gam(gam_formula, data = leg_subset, family = binomial(), method = "REML")
    }, error = function(e) NULL)

    if (is.null(win_model)) {
      tryCatch({
        linear_terms <- paste(positive_vars, collapse = " + ")
        gam_formula <- as.formula(paste("is_win ~", linear_terms))
        win_model <- gam(gam_formula, data = leg_subset, family = binomial(), method = "REML")
      }, error = function(e) NULL)
    }

    if (!is.null(podium_model)) {
      dev_explained <- summary(podium_model)$dev.expl
      log_info(paste("  Leg", leg, ": n=", nrow(leg_subset), ", features=", length(positive_vars),
                     ", deviance=", round(dev_explained * 100, 1), "%"))

      leg_models[[paste0("leg_", leg)]] <- list(
        podium_model = podium_model,
        win_model = win_model,
        model = podium_model,
        features = positive_vars,
        deviance_explained = dev_explained,
        n_training = nrow(leg_subset)
      )
    }
  }

  if (length(leg_models) == 0) {
    log_warn(paste("No successful leg models for", gender))
    return(NULL)
  }

  log_info(paste("Trained", length(leg_models), "leg-specific models for", gender))

  return(list(models = leg_models, n_legs = n_legs, gender = gender))
}

# Calculate team points for a given team assignment
calculate_team_points <- function(team_members, leg_models, chrono_data, n_members,
                                   leg_importance = NULL, technique = NULL, opt_type = "podium") {
  if (is.null(team_members) || nrow(team_members) < n_members) {
    return(list(total_points = 0, weighted_points = 0, member_points = rep(0, n_members)))
  }

  if (is.null(leg_importance) || length(leg_importance) != n_members) {
    leg_importance <- rep(1/n_members, n_members)
  }

  member_probs <- numeric(n_members)

  for (i in 1:n_members) {
    member <- team_members[i, , drop = FALSE]
    member_id <- member$ID
    leg_key <- paste0("leg_", i)

    if (n_members == 4) {
      if (i <= 2) {
        prev_pts <- get_race_prev_points(chrono_data, member_id, "Distance_C")
      } else {
        prev_pts <- get_race_prev_points(chrono_data, member_id, "Distance_F")
      }
    } else {
      if (!is.null(technique) && technique == "C") {
        prev_pts <- get_race_prev_points(chrono_data, member_id, "Sprint_C")
      } else if (!is.null(technique) && technique == "F") {
        prev_pts <- get_race_prev_points(chrono_data, member_id, "Sprint_F")
      } else {
        prev_pts <- get_race_prev_points(chrono_data, member_id, "Sprint")
      }
    }
    if (is.na(prev_pts) || prev_pts == 0) prev_pts <- 25
    member$prev_points_weighted <- prev_pts

    if (!is.null(leg_models) && leg_key %in% names(leg_models$models)) {
      if (opt_type == "win" && !is.null(leg_models$models[[leg_key]]$win_model)) {
        leg_model <- leg_models$models[[leg_key]]$win_model
      } else {
        leg_model <- leg_models$models[[leg_key]]$podium_model
        if (is.null(leg_model)) {
          leg_model <- leg_models$models[[leg_key]]$model
        }
      }
      pred <- tryCatch({
        p <- predict(leg_model, newdata = member, type = "response")
        pmax(0.01, pmin(0.99, p))
      }, error = function(e) {
        pmax(0.01, pmin(0.8, prev_pts / 100))
      })
    } else {
      pred <- pmax(0.01, pmin(0.8, prev_pts / 100))
    }

    member_probs[i] <- as.numeric(pred)
  }

  weighted_score <- sum(member_probs * leg_importance, na.rm = TRUE)
  total_score <- sum(member_probs, na.rm = TRUE)

  return(list(total_points = total_score, weighted_points = weighted_score, member_points = member_probs))
}

# Select best team for a nation by optimizing predicted score
select_relay_team <- function(nation_athletes, n_members = 4, leg_models = NULL, chrono_data = NULL,
                               optimize = TRUE, leg_importance = NULL, technique = NULL) {
  n_athletes <- nrow(nation_athletes)

  if (n_athletes < n_members) {
    return(NULL)
  }

  if (is.null(leg_importance) || length(leg_importance) != n_members) {
    leg_importance <- rep(1/n_members, n_members)
  }

  if (!optimize || is.null(leg_models) || length(leg_models$models) == 0) {
    if (n_members == 4) {
      classic_athletes <- nation_athletes %>%
        arrange(desc(Classic_Elo)) %>%
        head(2)
      freestyle_athletes <- nation_athletes %>%
        filter(!ID %in% classic_athletes$ID) %>%
        arrange(desc(Freestyle_Elo)) %>%
        head(2)
      fallback_team <- bind_rows(classic_athletes, freestyle_athletes)
    } else {
      if (!is.null(technique) && technique == "C") {
        fallback_team <- nation_athletes %>%
          arrange(desc(Classic_Elo)) %>%
          head(2)
      } else {
        fallback_team <- nation_athletes %>%
          arrange(desc(Freestyle_Elo)) %>%
          head(2)
      }
    }
    return(list(
      podium_team = fallback_team,
      win_team = fallback_team,
      podium_member_points = rep(0.5, n_members),
      win_member_points = rep(0.5, n_members),
      podium_weighted_points = 0.5,
      win_weighted_points = 0.5
    ))
  }

  best_podium_weighted <- 0
  best_podium_team <- NULL
  best_podium_member_points <- NULL

  best_win_weighted <- 0
  best_win_team <- NULL
  best_win_member_points <- NULL

  if (n_members == 4) {
    if (n_athletes > 8) {
      nation_athletes <- nation_athletes %>%
        mutate(combined_elo = Classic_Elo + Freestyle_Elo) %>%
        arrange(desc(combined_elo)) %>%
        head(8)
      n_athletes <- 8
    }

    for (leg1 in 1:n_athletes) {
      for (leg2 in setdiff(1:n_athletes, leg1)) {
        for (leg3 in setdiff(1:n_athletes, c(leg1, leg2))) {
          for (leg4 in setdiff(1:n_athletes, c(leg1, leg2, leg3))) {
            team <- nation_athletes[c(leg1, leg2, leg3, leg4), ]

            podium_result <- calculate_team_points(team, leg_models, chrono_data,
                                                    n_members, leg_importance, technique, opt_type = "podium")
            if (podium_result$weighted_points > best_podium_weighted) {
              best_podium_weighted <- podium_result$weighted_points
              best_podium_team <- team
              best_podium_member_points <- podium_result$member_points
            }

            win_result <- calculate_team_points(team, leg_models, chrono_data,
                                                 n_members, leg_importance, technique, opt_type = "win")
            if (win_result$weighted_points > best_win_weighted) {
              best_win_weighted <- win_result$weighted_points
              best_win_team <- team
              best_win_member_points <- win_result$member_points
            }
          }
        }
      }
    }
  } else {
    for (leg1 in 1:n_athletes) {
      for (leg2 in setdiff(1:n_athletes, leg1)) {
        team <- nation_athletes[c(leg1, leg2), ]

        podium_result <- calculate_team_points(team, leg_models, chrono_data,
                                                n_members, leg_importance, technique, opt_type = "podium")
        if (podium_result$weighted_points > best_podium_weighted) {
          best_podium_weighted <- podium_result$weighted_points
          best_podium_team <- team
          best_podium_member_points <- podium_result$member_points
        }

        win_result <- calculate_team_points(team, leg_models, chrono_data,
                                             n_members, leg_importance, technique, opt_type = "win")
        if (win_result$weighted_points > best_win_weighted) {
          best_win_weighted <- win_result$weighted_points
          best_win_team <- team
          best_win_member_points <- win_result$member_points
        }
      }
    }
  }

  return(list(
    podium_team = best_podium_team,
    win_team = best_win_team,
    podium_member_points = best_podium_member_points,
    win_member_points = best_win_member_points,
    podium_weighted_points = best_podium_weighted,
    win_weighted_points = best_win_weighted,
    leg_importance = leg_importance
  ))
}

# Build team distribution using leg-specific models (hybrid approach)
build_team_distribution_hybrid <- function(team_members, leg_models, leg_importance,
                                            chrono_data = NULL, n_members = 4, technique = NULL) {

  if (is.null(team_members) || nrow(team_members) < n_members) {
    return(NULL)
  }

  team_members_prepared <- team_members

  if (!is.null(chrono_data) && "ID" %in% names(team_members_prepared)) {
    for (i in 1:nrow(team_members_prepared)) {
      member_id <- team_members_prepared$ID[i]
      if (n_members == 4) {
        if (i <= 2) {
          team_members_prepared$prev_points_weighted[i] <- get_race_prev_points(chrono_data, member_id, "Distance_C")
        } else {
          team_members_prepared$prev_points_weighted[i] <- get_race_prev_points(chrono_data, member_id, "Distance_F")
        }
      } else {
        if (!is.null(technique) && technique == "C") {
          team_members_prepared$prev_points_weighted[i] <- get_race_prev_points(chrono_data, member_id, "Sprint_C")
        } else if (!is.null(technique) && technique == "F") {
          team_members_prepared$prev_points_weighted[i] <- get_race_prev_points(chrono_data, member_id, "Sprint_F")
        } else {
          team_members_prepared$prev_points_weighted[i] <- get_race_prev_points(chrono_data, member_id, "Sprint")
        }
      }
    }
    valid_pts <- team_members_prepared$prev_points_weighted[team_members_prepared$prev_points_weighted > 0]
    q1 <- if (length(valid_pts) > 0) quantile(valid_pts, 0.25, na.rm = TRUE) else 25
    team_members_prepared$prev_points_weighted[is.na(team_members_prepared$prev_points_weighted) |
                                                team_members_prepared$prev_points_weighted == 0] <- q1
  }

  if (is.null(leg_importance) || length(leg_importance) != n_members) {
    leg_importance <- rep(1/n_members, n_members)
  }

  leg_probs <- numeric(n_members)
  leg_sds <- numeric(n_members)

  for (i in 1:n_members) {
    member <- team_members_prepared[i, , drop = FALSE]
    leg_key <- paste0("leg_", i)

    if (!is.null(leg_models) && leg_key %in% names(leg_models$models)) {
      leg_model <- leg_models$models[[leg_key]]$model

      pred_prob <- tryCatch({
        p <- predict(leg_model, newdata = member, type = "response")
        pmax(0.01, pmin(0.99, p))
      }, error = function(e) {
        if ("prev_points_weighted" %in% names(member)) {
          pmax(0.01, pmin(0.8, member$prev_points_weighted / 100))
        } else {
          0.25
        }
      })

      leg_probs[i] <- pred_prob
      leg_sds[i] <- sqrt(pred_prob * (1 - pred_prob))
    } else {
      if ("prev_points_weighted" %in% names(member) && !is.na(member$prev_points_weighted)) {
        leg_probs[i] <- pmax(0.01, pmin(0.8, member$prev_points_weighted / 100))
      } else {
        leg_probs[i] <- 0.25
      }
      leg_sds[i] <- 0.2
    }
  }

  team_prob <- sum(leg_probs * leg_importance)
  team_score <- log(team_prob / (1 - team_prob))

  team_sd <- sqrt(sum((leg_importance * leg_sds)^2))
  score_sd <- team_sd / (team_prob * (1 - team_prob))

  if (n_members == 4) {
    score_sd <- pmax(RELAY_SCORE_SD_MIN, pmin(RELAY_SCORE_SD_MAX, score_sd))
  } else {
    score_sd <- pmax(TS_SCORE_SD_MIN, pmin(TS_SCORE_SD_MAX, score_sd))
  }

  return(list(
    mean = team_score,
    sd = score_sd,
    team_prob = team_prob,
    leg_probs = leg_probs,
    leg_importance = leg_importance,
    member_ids = team_members$ID,
    member_names = team_members$Skier,
    member_nations = team_members$Nation,
    member_predictions = leg_probs,
    member_sds = leg_sds,
    team_members = team_members
  ))
}

# Simulate team race positions
simulate_team_race <- function(team_distributions, n_simulations = N_SIMULATIONS) {
  n_teams <- length(team_distributions)
  team_names <- names(team_distributions)

  thresholds <- c(1, 3, 5, 10)
  position_counts <- matrix(0, nrow = n_teams, ncol = length(thresholds),
                            dimnames = list(team_names, paste0("top_", thresholds)))

  for (sim in 1:n_simulations) {
    simulated_points <- sapply(team_distributions, function(dist) {
      if (is.null(dist)) return(-Inf)
      rnorm(1, mean = dist$mean, sd = dist$sd)
    })

    ranks <- rank(-simulated_points, ties.method = "random")

    for (t_idx in seq_along(thresholds)) {
      threshold <- thresholds[t_idx]
      achieved <- ranks <= threshold
      position_counts[achieved, t_idx] <- position_counts[achieved, t_idx] + 1
    }
  }

  position_probs <- position_counts / n_simulations

  results <- data.frame(
    Nation = team_names,
    mean_score = sapply(team_distributions, function(d) if(is.null(d)) 0 else d$mean),
    team_prob = sapply(team_distributions, function(d) if(is.null(d)) 0 else d$team_prob),
    prob_top_1 = position_probs[, 1],
    prob_top_3 = position_probs[, 2],
    prob_top_5 = position_probs[, 3],
    prob_top_10 = position_probs[, 4],
    stringsAsFactors = FALSE
  ) %>%
    arrange(desc(prob_top_1))

  return(results)
}

# ============================================================================
# PART 1: LOAD RACE SCHEDULE AND DETERMINE TODAY'S RACES
# ============================================================================

if (ENHANCED_LOGGING) phase_start("Load Race Schedule")
log_info("=== PART 1: LOADING RACE SCHEDULE ===")

# Read race schedule
races_file <- if(TEST_MODE) {
  ski_data_path("test_races.csv")
} else {
  ski_data_path("races.csv")
}
log_info(paste("Reading races from:", races_file))

races <- read_prediction_csv(races_file, stringsAsFactors = FALSE,
                  colClasses = c(Technique = "character")) %>%
  mutate(Date = mdy(Date))

# Find races happening TODAY
current_date <- if (nzchar(LOGICAL_DATE)) {
  as.Date(LOGICAL_DATE)
} else {
  as.Date(format(Sys.time(), tz = "UTC"), "%Y-%m-%d")
}
log_info(paste("Current date (UTC):", current_date))

# Filter races for today only
today_races <- races %>%
  filter(Date == current_date)

if(nrow(today_races) == 0) {
  log_info("No races scheduled for today. Exiting.")
  cat("No races scheduled for today:", format(current_date, "%Y-%m-%d"), "\n")
  quit(save = "no", status = 0)
}

log_info(paste("Found", nrow(today_races), "races scheduled for today"))
print(today_races)

# Categorize today's races by type
individual_races <- today_races %>%
  filter(!Distance %in% c("Rel", "Ts"))

relay_races <- today_races %>%
  filter(Distance == "Rel", Sex != "Mixed")

team_sprint_races <- today_races %>%
  filter(Distance == "Ts")

mixed_relay_races <- today_races %>%
  filter(Distance == "Rel", Sex == "Mixed")

log_info(paste("Race breakdown:"))
log_info(paste("  - Individual races:", nrow(individual_races)))
log_info(paste("  - Relay races:", nrow(relay_races)))
log_info(paste("  - Team sprint races:", nrow(team_sprint_races)))
log_info(paste("  - Mixed relay races:", nrow(mixed_relay_races)))

# Determine which race types to process
PROCESS_INDIVIDUAL <- nrow(individual_races) > 0
PROCESS_RELAY <- nrow(relay_races) > 0
PROCESS_TEAM_SPRINT <- nrow(team_sprint_races) > 0
PROCESS_MIXED_RELAY <- nrow(mixed_relay_races) > 0

# Check if any races to process
if(!PROCESS_INDIVIDUAL && !PROCESS_RELAY && !PROCESS_TEAM_SPRINT && !PROCESS_MIXED_RELAY) {
  log_info("No recognized race types for today. Exiting.")
  quit(save = "no", status = 0)
}

# Determine if today is a stage race (affects points system)
is_stage_today <- any(!is.na(today_races$Stage) & today_races$Stage == 1)
points_system <- if(is_stage_today) stage_points else wc_points
log_info(paste("Points system:", if(is_stage_today) "STAGE" else "WORLD CUP"))

# ============================================================================
# PART 2: LOAD CHRONOLOGICAL DATA
# ============================================================================

if (ENHANCED_LOGGING) {
  phase_end("Load Race Schedule", sprintf("%d races for today", nrow(today_races)))
  phase_start("Load Chronological Data")
}
log_info("=== PART 2: LOADING CHRONOLOGICAL DATA ===")

# Load individual chrono data
men_chrono <- read_prediction_csv(ski_data_path("men_chrono_elevation.csv"),
                       stringsAsFactors = FALSE) %>%
  mutate(Date = as.Date(Date))

ladies_chrono <- read_prediction_csv(ski_data_path("ladies_chrono_elevation.csv"),
                          stringsAsFactors = FALSE) %>%
  mutate(Date = as.Date(Date))

log_info(paste("Loaded", nrow(men_chrono), "men's chronological records"))
log_info(paste("Loaded", nrow(ladies_chrono), "ladies' chronological records"))

# Data quality logging for chrono data
if (ENHANCED_LOGGING) {
  log_data_quality(men_chrono, "Men's Chrono (raw)",
                   key_columns = c("ID", "Date", "Place", "Pelo", "Distance", "Technique"))
  log_data_quality(ladies_chrono, "Ladies' Chrono (raw)",
                   key_columns = c("ID", "Date", "Place", "Pelo", "Distance", "Technique"))
}

# Add points column and filter out non-race rows
# - Place == 0: offseason ELO reset rows
# - Distance == "0": tour/event overall standings (TdS, Nordic Opening, WC Final, etc.)
men_chrono <- men_chrono %>%
  mutate(points = sapply(Place, function(p) get_points(p, wc_points))) %>%
  filter(Place != 0, Distance != "0")

ladies_chrono <- ladies_chrono %>%
  mutate(points = sapply(Place, function(p) get_points(p, wc_points))) %>%
  filter(Place != 0, Distance != "0")

# Preprocess individual chrono data for simulation
if(PROCESS_INDIVIDUAL) {
  log_info("Preprocessing chrono data for individual race simulation...")

  # Calculate weighted prev_points
  men_chrono <- calculate_weighted_prev_points(men_chrono)
  ladies_chrono <- calculate_weighted_prev_points(ladies_chrono)

  # Filter to last 10 seasons
  current_season <- max(men_chrono$Season, na.rm = TRUE)
  season_cutoff <- current_season - 10
  men_chrono <- men_chrono %>% filter(Season >= season_cutoff)
  ladies_chrono <- ladies_chrono %>% filter(Season >= season_cutoff)
  log_info(paste("Filtered to seasons", season_cutoff, "to", current_season))

  # Calculate PELO percentage columns
  men_chrono <- calculate_percentage_columns(men_chrono)
  ladies_chrono <- calculate_percentage_columns(ladies_chrono)

  # Add Period column for season-phase adjustments
  men_chrono <- add_period_column(men_chrono)
  ladies_chrono <- add_period_column(ladies_chrono)
  log_info("Added Period column for season-phase adjustments")

  # Add AltitudeCategory for elevation-based adjustments
  men_chrono <- add_altitude_category(men_chrono)
  ladies_chrono <- add_altitude_category(ladies_chrono)
  log_info("Added AltitudeCategory column for elevation adjustments")

  # Quartile imputation for PELO columns
  pelo_cols <- c("Pelo", "Distance_Pelo", "Distance_C_Pelo", "Distance_F_Pelo",
                 "Sprint_Pelo", "Sprint_C_Pelo", "Sprint_F_Pelo", "Classic_Pelo", "Freestyle_Pelo")
  for (col in pelo_cols) {
    if (col %in% names(men_chrono)) {
      men_chrono[[col]] <- replace_na_with_quartile(men_chrono[[col]])
    }
    if (col %in% names(ladies_chrono)) {
      ladies_chrono[[col]] <- replace_na_with_quartile(ladies_chrono[[col]])
    }
  }

  log_info("Individual chrono preprocessing complete")

  # Data quality logging after preprocessing
  if (ENHANCED_LOGGING) {
    log_info("  [POST-PREPROCESSING DATA QUALITY]")
    log_data_quality(men_chrono, "Men's Chrono (preprocessed)",
                     key_columns = c("prev_points_weighted", "Pelo_pct", "Period", "AltitudeCategory"))
    log_data_quality(ladies_chrono, "Ladies' Chrono (preprocessed)",
                     key_columns = c("prev_points_weighted", "Pelo_pct", "Period", "AltitudeCategory"))

    # Log unique athlete counts
    log_info(sprintf("    Unique men athletes: %d", n_distinct(men_chrono$ID)))
    log_info(sprintf("    Unique ladies athletes: %d", n_distinct(ladies_chrono$ID)))

    # Log race type distribution
    log_info("    Men's race type distribution:")
    men_race_types <- men_chrono %>%
      mutate(race_type = paste(Distance, Technique, ifelse(MS == 1, "MS", "Ind"))) %>%
      count(race_type) %>%
      arrange(desc(n))
    for (j in 1:min(6, nrow(men_race_types))) {
      log_info(sprintf("      %s: %d races", men_race_types$race_type[j], men_race_types$n[j]))
    }
  }
}

# Load relay chrono data (for relay, team sprint, mixed relay)
if(PROCESS_RELAY || PROCESS_TEAM_SPRINT || PROCESS_MIXED_RELAY) {
  log_info("Loading relay chronological data...")

  men_relay_chrono <- tryCatch({
    read_prediction_csv(team_data_path("men_chrono.csv"),
             stringsAsFactors = FALSE) %>%
      mutate(Date = as.Date(Date))
  }, error = function(e) {
    log_warn(paste("Could not load men's relay chrono:", e$message))
    data.frame()
  })

  ladies_relay_chrono <- tryCatch({
    read_prediction_csv(team_data_path("ladies_chrono.csv"),
             stringsAsFactors = FALSE) %>%
      mutate(Date = as.Date(Date))
  }, error = function(e) {
    log_warn(paste("Could not load ladies' relay chrono:", e$message))
    data.frame()
  })

  log_info(paste("Loaded", nrow(men_relay_chrono), "men's relay chronological records"))
  log_info(paste("Loaded", nrow(ladies_relay_chrono), "ladies' relay chronological records"))

  # Data quality logging for relay chrono
  if (ENHANCED_LOGGING) {
    if (nrow(men_relay_chrono) > 0) {
      log_data_quality(men_relay_chrono, "Men's Relay Chrono",
                       key_columns = c("ID", "Date", "Nation", "Distance", "Leg"))
    }
    if (nrow(ladies_relay_chrono) > 0) {
      log_data_quality(ladies_relay_chrono, "Ladies' Relay Chrono",
                       key_columns = c("ID", "Date", "Nation", "Distance", "Leg"))
    }
  }

  # Filter to season cutoff
  if (nrow(men_relay_chrono) > 0 && "Season" %in% names(men_relay_chrono)) {
    men_relay_chrono <- men_relay_chrono %>% filter(Season >= RELAY_SEASON_CUTOFF)
  }
  if (nrow(ladies_relay_chrono) > 0 && "Season" %in% names(ladies_relay_chrono)) {
    ladies_relay_chrono <- ladies_relay_chrono %>% filter(Season >= RELAY_SEASON_CUTOFF)
  }

  # Separate team sprint and relay data
  if (nrow(men_relay_chrono) > 0) {
    men_team_sprint_chrono <- men_relay_chrono %>% filter(Distance == "Ts")
    men_relay_only_chrono <- men_relay_chrono %>% filter(Distance == "Rel")
    log_info(paste("Men's team sprint records:", nrow(men_team_sprint_chrono)))
    log_info(paste("Men's relay records:", nrow(men_relay_only_chrono)))
  } else {
    men_team_sprint_chrono <- data.frame()
    men_relay_only_chrono <- data.frame()
  }

  if (nrow(ladies_relay_chrono) > 0) {
    ladies_team_sprint_chrono <- ladies_relay_chrono %>% filter(Distance == "Ts")
    ladies_relay_only_chrono <- ladies_relay_chrono %>% filter(Distance == "Rel")
    log_info(paste("Ladies' team sprint records:", nrow(ladies_team_sprint_chrono)))
    log_info(paste("Ladies' relay records:", nrow(ladies_relay_only_chrono)))
  } else {
    ladies_team_sprint_chrono <- data.frame()
    ladies_relay_only_chrono <- data.frame()
  }
}

# ============================================================================
# PART 3: LOAD STARTLISTS
# ============================================================================

if (ENHANCED_LOGGING) {
  phase_end("Load Chronological Data")
  phase_start("Load Startlists")
}
log_info("=== PART 3: LOADING STARTLISTS ===")

# Individual startlists
if(PROCESS_INDIVIDUAL) {
  men_startlist <- if(file.exists(ski_data_path("startlist_races_men.csv"))) {
    read_prediction_csv(ski_data_path("startlist_races_men.csv"),
             stringsAsFactors = FALSE)
  } else {
    data.frame(Skier = character(0))
  }

  ladies_startlist <- if(file.exists(ski_data_path("startlist_races_ladies.csv"))) {
    read_prediction_csv(ski_data_path("startlist_races_ladies.csv"),
             stringsAsFactors = FALSE)
  } else {
    data.frame(Skier = character(0))
  }

  log_info(paste("Loaded individual startlists:", nrow(men_startlist), "men,", nrow(ladies_startlist), "ladies"))

  # Data quality logging for individual startlists
  if (ENHANCED_LOGGING) {
    if (nrow(men_startlist) > 0) {
      log_data_quality(men_startlist, "Men's Individual Startlist",
                       key_columns = c("ID", "Skier", "Nation"))
      log_categorical_summary(men_startlist, c("Nation"))
    }
    if (nrow(ladies_startlist) > 0) {
      log_data_quality(ladies_startlist, "Ladies' Individual Startlist",
                       key_columns = c("ID", "Skier", "Nation"))
      log_categorical_summary(ladies_startlist, c("Nation"))
    }
  }
}

# Relay startlists
if(PROCESS_RELAY) {
  men_relay_startlist <- if(file.exists(team_data_path("startlist_races_men.csv"))) {
    read_prediction_csv(team_data_path("startlist_races_men.csv"),
             stringsAsFactors = FALSE)
  } else {
    data.frame()
  }

  ladies_relay_startlist <- if(file.exists(team_data_path("startlist_races_ladies.csv"))) {
    read_prediction_csv(team_data_path("startlist_races_ladies.csv"),
             stringsAsFactors = FALSE)
  } else {
    data.frame()
  }

  log_info(paste("Loaded relay startlists:", nrow(men_relay_startlist), "men teams,", nrow(ladies_relay_startlist), "ladies teams"))

  # Data quality logging for relay startlists
  if (ENHANCED_LOGGING) {
    if (nrow(men_relay_startlist) > 0) {
      log_data_quality(men_relay_startlist, "Men's Relay Startlist",
                       key_columns = c("Nation", "Leg_1", "Leg_2", "Leg_3", "Leg_4"))
      log_info(sprintf("      Teams by nation: %s", paste(unique(men_relay_startlist$Nation), collapse = ", ")))
    }
    if (nrow(ladies_relay_startlist) > 0) {
      log_data_quality(ladies_relay_startlist, "Ladies' Relay Startlist",
                       key_columns = c("Nation", "Leg_1", "Leg_2", "Leg_3", "Leg_4"))
      log_info(sprintf("      Teams by nation: %s", paste(unique(ladies_relay_startlist$Nation), collapse = ", ")))
    }
  }
}

# Team sprint startlists
if(PROCESS_TEAM_SPRINT) {
  men_ts_startlist <- if(file.exists(team_data_path("startlist_ts_men.csv"))) {
    read_prediction_csv(team_data_path("startlist_ts_men.csv"),
             stringsAsFactors = FALSE)
  } else {
    data.frame()
  }

  ladies_ts_startlist <- if(file.exists(team_data_path("startlist_ts_ladies.csv"))) {
    read_prediction_csv(team_data_path("startlist_ts_ladies.csv"),
             stringsAsFactors = FALSE)
  } else {
    data.frame()
  }

  log_info(paste("Loaded team sprint startlists:", nrow(men_ts_startlist), "men teams,", nrow(ladies_ts_startlist), "ladies teams"))

  # Data quality logging for team sprint startlists
  if (ENHANCED_LOGGING) {
    if (nrow(men_ts_startlist) > 0) {
      log_data_quality(men_ts_startlist, "Men's Team Sprint Startlist",
                       key_columns = c("Nation", "Team_Name", "Leg_1", "Leg_2"))
      log_info(sprintf("      Teams: %d from %d nations",
                       nrow(men_ts_startlist), n_distinct(men_ts_startlist$Nation)))
    }
    if (nrow(ladies_ts_startlist) > 0) {
      log_data_quality(ladies_ts_startlist, "Ladies' Team Sprint Startlist",
                       key_columns = c("Nation", "Team_Name", "Leg_1", "Leg_2"))
      log_info(sprintf("      Teams: %d from %d nations",
                       nrow(ladies_ts_startlist), n_distinct(ladies_ts_startlist$Nation)))
    }
  }
}

# Mixed relay startlists
if(PROCESS_MIXED_RELAY) {
  mixed_relay_startlist <- if(file.exists(team_data_path("startlist_mixed_relay.csv"))) {
    read_prediction_csv(team_data_path("startlist_mixed_relay.csv"),
             stringsAsFactors = FALSE)
  } else {
    data.frame()
  }

  log_info(paste("Loaded mixed relay startlist:", nrow(mixed_relay_startlist), "teams"))

  # Data quality logging for mixed relay startlist
  if (ENHANCED_LOGGING && nrow(mixed_relay_startlist) > 0) {
    log_data_quality(mixed_relay_startlist, "Mixed Relay Startlist",
                     key_columns = c("Nation", "Leg_1", "Leg_2", "Leg_3", "Leg_4"))
    log_info(sprintf("      Nations: %s", paste(unique(mixed_relay_startlist$Nation), collapse = ", ")))
  }
}

log_info("=== DATA LOADING COMPLETE ===")
if (ENHANCED_LOGGING) phase_end("Load Startlists")

# ============================================================================
# INITIALIZE TRACER ATHLETES/TEAMS
# ============================================================================
# Tracer logging follows one athlete (or team) through the entire pipeline
# to provide end-to-end visibility. Uses first athlete/team from each startlist.

if (ENHANCED_LOGGING) {
  log_info("")
  log_info("=== INITIALIZING TRACER LOGGING ===")

  # Individual race tracers
  if (PROCESS_INDIVIDUAL && nrow(men_startlist) > 0) {
    init_tracer(men_startlist, "men", "individual")
  }
  if (PROCESS_INDIVIDUAL && nrow(ladies_startlist) > 0) {
    init_tracer(ladies_startlist, "ladies", "individual")
  }

  # Relay team tracers
  if (PROCESS_RELAY && exists("men_relay_startlist") && nrow(men_relay_startlist) > 0) {
    init_tracer(men_relay_startlist, "men", "team")
  }
  if (PROCESS_RELAY && exists("ladies_relay_startlist") && nrow(ladies_relay_startlist) > 0) {
    init_tracer(ladies_relay_startlist, "ladies", "team")
  }

  # Team sprint tracers
  if (PROCESS_TEAM_SPRINT && exists("men_ts_startlist") && nrow(men_ts_startlist) > 0) {
    init_tracer(men_ts_startlist, "men", "team")
  }
  if (PROCESS_TEAM_SPRINT && exists("ladies_ts_startlist") && nrow(ladies_ts_startlist) > 0) {
    init_tracer(ladies_ts_startlist, "ladies", "team")
  }

  # Mixed relay tracer
  if (PROCESS_MIXED_RELAY && exists("mixed_relay_startlist") && nrow(mixed_relay_startlist) > 0) {
    init_tracer(mixed_relay_startlist, "mixed", "team")
  }
}

# ============================================================================
# INDIVIDUAL RACE SIMULATION
# ============================================================================

individual_results <- list()

if(PROCESS_INDIVIDUAL) {
  if (ENHANCED_LOGGING) phase_start("Individual Race Simulation")
  log_info("=== INDIVIDUAL RACE SIMULATION ===")

  # Determine race types for today's individual races
  men_individual <- individual_races %>% filter(Sex == "M")
  ladies_individual <- individual_races %>% filter(Sex == "L")

  # Get race type keys for today's races
  today_race_types <- individual_races %>%
    mutate(race_type_key = mapply(determine_race_type_key, Distance, Technique, MS)) %>%
    filter(!is.na(race_type_key)) %>%
    pull(race_type_key) %>%
    unique()

  log_info(paste("Today's individual race types:", paste(today_race_types, collapse = ", ")))

  # Train GAM models for required race types
  log_info("Training GAM models for today's race types...")
  men_models <- list()
  ladies_models <- list()

  if (CAPTURE_ONLY && (nrow(individual_races) != 1 || PROCESS_RELAY || PROCESS_TEAM_SPRINT || PROCESS_MIXED_RELAY)) {
    stop("Capture-only scope requires exactly one individual event")
  }
  for (race_type_key in today_race_types) {
    if (!CAPTURE_ONLY || nrow(men_individual) > 0) men_models[[race_type_key]] <- train_points_gam(men_chrono, race_type_key, "men")
    if (!CAPTURE_ONLY || nrow(ladies_individual) > 0) ladies_models[[race_type_key]] <- train_points_gam(ladies_chrono, race_type_key, "ladies")
  }

  log_info(paste("Trained", sum(!sapply(men_models, is.null)), "men's models"))
  log_info(paste("Trained", sum(!sapply(ladies_models, is.null)), "ladies' models"))

  # Process each individual race
  for (i in 1:nrow(individual_races)) {
    race <- individual_races[i, ]
    race_type_key <- determine_race_type_key(race$Distance, race$Technique, race$MS)

    if (is.na(race_type_key)) {
      log_warn(paste("Could not determine race type for race", i))
      next
    }

    # Get race-type-specific optimized parameters
    race_params <- get_sport_params("cross-country", race_type_key)
    log_info(sprintf("Using optimized params for %s: decay=%.4f, sd_scale=%.2f, sd_min=%d, sd_max=%d",
                     race_type_key, race_params$decay_lambda, race_params$sd_scale_factor,
                     race_params$sd_min, race_params$sd_max))

    gender <- if(race$Sex == "M") "men" else "ladies"

    # Comprehensive race start logging
    if (ENHANCED_LOGGING) {
      log_race_start(
        race_num = i,
        total_races = nrow(individual_races),
        gender = gender,
        race_type = race_types[[race_type_key]]$name,
        city = race$City,
        n_athletes = if(gender == "men") nrow(men_startlist) else nrow(ladies_startlist)
      )
      log_info(sprintf("    Date: %s | Distance: %s | Technique: %s | MS: %s",
                       race$Date, race$Distance, race$Technique, race$MS))
      log_info(sprintf("    Elevation: %sm | Period: %s | Stage: %s",
                       ifelse(is.na(race$Elevation), "N/A", race$Elevation),
                       ifelse(is.na(race$Period), "N/A", race$Period),
                       ifelse(is.na(race$Stage) || race$Stage == 0, "No", "Yes")))
    } else {
      log_info(paste("Processing", gender, race_types[[race_type_key]]$name))
    }

    # Get appropriate model and data
    model_list <- if(gender == "men") men_models else ladies_models
    chrono_data <- if(gender == "men") men_chrono else ladies_chrono
    startlist <- if(gender == "men") men_startlist else ladies_startlist

    model_info <- model_list[[race_type_key]]

    if (is.null(model_info)) {
      log_warn(paste("No model available for", race_type_key))
      next
    }

    # Log today's race conditions for adjustments
    log_info(paste("Race conditions - Elevation:", race$Elevation, "m, MS:", race$MS, ", Period:", race$Period))

    # Get athletes from startlist - filter to FIS startlist only
    if (nrow(startlist) == 0 || !"ID" %in% names(startlist)) {
      log_warn(paste("No startlist data for", gender))
      next
    }

    validate_official_identities(startlist)

    # Prefer the published FIS startlist. Before FIS publishes it, the
    # startlist builder supplies a deterministic current-season fallback;
    # retain that fallback instead of producing an empty prediction field.
    if ("In_FIS_List" %in% names(startlist)) {
      startlist_filtered <- startlist %>% filter(In_FIS_List == TRUE | In_FIS_List == "True")
      if (nrow(startlist_filtered) > 0) {
        log_info(paste("Filtered startlist from", nrow(startlist), "to", nrow(startlist_filtered), "athletes (FIS list)"))
        startlist <- startlist_filtered
      } else {
        log_info(paste("No published FIS startlist for", gender, "- using", nrow(startlist), "fallback athletes"))
      }
    }

    if (nrow(startlist) == 0) {
      log_warn(paste("No athletes in FIS startlist for", gender))
      next
    }

    daily_event_number <- sum(individual_races$Sex[seq_len(i)] == race$Sex)
    startlist <- nn_daily_event_field(startlist, daily_event_number)

    if (NN_EVIDENCE_ENABLED) nn_evidence_safe(nn_evidence_begin_event(
      race, gender, race_type_key, race_params, startlist))

    athlete_ids <- unique(startlist$ID)
    log_info(paste("Building distributions for", length(athlete_ids), "athletes (with condition adjustments)"))

    # Build distributions for each athlete
    # Adjustments (altitude/period/MS) are calculated inside build_athlete_distribution
    # using the same decay-weighted approach as the distribution mean
    athlete_distributions <- list()
    n_athletes <- length(athlete_ids)

    for (idx in seq_along(athlete_ids)) {
      athlete_id <- athlete_ids[idx]

      # Progress logging
      if (ENHANCED_LOGGING) {
        log_progress(idx, n_athletes, "Building distributions", every = 20)
      }

      # Get athlete's current features for GAM prediction
      athlete_features <- chrono_data %>%
        filter(ID == athlete_id) %>%
        arrange(desc(Date)) %>%
        slice(1)

      if (nrow(athlete_features) == 0) {
        # No history - use median values
        gam_prediction <- median(chrono_data$points, na.rm = TRUE)
      } else {
        # Predict from GAM
        gam_prediction <- tryCatch({
          pred <- predict(model_info$model, newdata = athlete_features, type = "response")
          # Check if prediction is NA (can happen with missing features)
          if (is.na(pred) || is.null(pred) || length(pred) == 0) {
            median(chrono_data$points, na.rm = TRUE)
          } else {
            pred
          }
        }, error = function(e) {
          median(chrono_data$points, na.rm = TRUE)
        })
      }

      # Final safety check for gam_prediction
      if (is.na(gam_prediction) || is.null(gam_prediction)) {
        gam_prediction <- median(chrono_data$points, na.rm = TRUE)
        log_warn(paste("GAM prediction fallback to median for athlete:", athlete_id))
      }

      # Tracer logging: data load (wrapped in tryCatch to avoid breaking pipeline)
      tryCatch({
        if (ENHANCED_LOGGING && isTRUE(is_tracer(athlete_id, gender))) {
          # Get tracer athlete's full history for logging
          tracer_history <- chrono_data %>%
            filter(ID == athlete_id) %>%
            arrange(desc(Date)) %>%
            head(N_HISTORY_REQUIRED)
          log_tracer_data_load(tracer_history, gender)
        }
      }, error = function(e) NULL)

      # Tracer logging: GAM prediction (wrapped in tryCatch to avoid breaking pipeline)
      tryCatch({
        if (ENHANCED_LOGGING && isTRUE(is_tracer(athlete_id, gender))) {
          log_tracer_gam(athlete_id, gender, race_type_key, athlete_features, gam_prediction, model_info$residual_sd)
        }
      }, error = function(e) NULL)

      if (NN_EVIDENCE_ENABLED) nn_evidence_safe(nn_evidence_input(
        athlete_id, athlete_features, gam_prediction, model_info$residual_sd, model_info$features))

      # Build distribution with condition-specific adjustments calculated internally
      # Uses race-type-specific optimized parameters
      dist <- build_athlete_distribution(
        athlete_id = athlete_id,
        race_type_key = race_type_key,
        chrono_data = chrono_data,
        gam_prediction = gam_prediction,
        gam_residual_sd = model_info$residual_sd,
        reference_date = current_date,
        today_race = race,
        n_history = race_params$n_history_required,
        gam_fill_weight_factor = race_params$gam_fill_weight_factor,
        decay_lambda = race_params$decay_lambda
      )

      # Tracer logging: distribution building (wrapped in tryCatch)
      tryCatch({
        if (ENHANCED_LOGGING && isTRUE(is_tracer(athlete_id, gender))) {
          log_tracer_distribution(athlete_id, gender, dist)
        }
      }, error = function(e) NULL)

      athlete_distributions[[as.character(athlete_id)]] <- dist
    }

    # Log comprehensive distribution statistics
    if (ENHANCED_LOGGING) {
      log_distribution_stats(athlete_distributions, sprintf("%s %s", gender, race_types[[race_type_key]]$name))

      # Additional distribution diagnostics
      gam_fill_counts <- sapply(athlete_distributions, function(d) d$n_gam_fill)
      adjustment_counts <- sapply(athlete_distributions, function(d) abs(d$adjustment) > 0.1)
      log_info(sprintf("    Athletes needing GAM fill: %d (median fill: %.0f slots)",
                       sum(gam_fill_counts > 0), median(gam_fill_counts)))
      log_info(sprintf("    Athletes with condition adjustments: %d",
                       sum(adjustment_counts, na.rm = TRUE)))

      # Log distribution outliers (very high or low means)
      means <- sapply(athlete_distributions, function(d) d$mean)
      if (any(means > 90)) {
        high_mean_athletes <- names(athlete_distributions)[means > 90]
        log_info(sprintf("    High-mean athletes (>90 pts): %d", length(high_mean_athletes)))
      }
      if (any(means < 5)) {
        low_mean_athletes <- names(athlete_distributions)[means < 5]
        log_info(sprintf("    Low-mean athletes (<5 pts): %d", length(low_mean_athletes)))
      }
    }

    # Run Monte Carlo simulation with race-type-specific thresholds
    is_sprint <- grepl("^Sprint", race_type_key)
    race_thresholds <- if(is_sprint) SPRINT_POSITION_THRESHOLDS else POSITION_THRESHOLDS

    # Debug: check distribution validity before simulation
    valid_dists <- sum(sapply(athlete_distributions, function(d) {
      !is.null(d) && !is.na(d$mean) && !is.na(d$sd) && is.finite(d$mean) && is.finite(d$sd)
    }))
    log_info(paste("Distributions:", length(athlete_distributions), "total,", valid_dists, "valid"))

    log_info(paste("Running", N_SIMULATIONS, "Monte Carlo simulations (",
                   ifelse(is_sprint, "sprint", "distance"), "thresholds)"))
    # Use race-type-specific optimized SD parameters
    race_results <- simulate_race_positions(athlete_distributions,
                                            position_thresholds = race_thresholds,
                                            sd_scale_factor = race_params$sd_scale_factor,
                                            sd_min = race_params$sd_min,
                                            sd_max = race_params$sd_max)

    # Check if simulation returned valid results
    if (nrow(race_results) == 0 || !"athlete_id" %in% names(race_results)) {
      log_warn(paste("Simulation returned no results for", gender, race_type_key, "- skipping"))
      next
    }

    if (NN_EVIDENCE_ENABLED) nn_evidence_safe(nn_evidence_end_event())

    # Preserve the calculation before the website's narrower column selection.
    audit <- race_results %>%
      left_join(startlist %>% select(ID, Skier, Nation) %>% distinct(),
                by = c("athlete_id" = "ID")) %>%
      mutate(race_type = race_type_key, simulation_seed = SIMULATION_SEED,
             simulations = N_SIMULATIONS, decay_lambda = race_params$decay_lambda,
             reference_date = as.character(current_date))
    audit_dir <- file.path(PREDICTION_OUTPUT_ROOT, format(current_date, "%Y%m%d"))
    dir.create(audit_dir, recursive = TRUE, showWarnings = FALSE)
    write.csv(audit, file.path(audit_dir, paste0(gender, "_", race_type_key,
                                               "_calculation_audit.csv")), row.names = FALSE)

    # Add athlete names and other info
    race_results <- race_results %>%
      left_join(
        startlist %>% select(ID, Skier, Nation) %>% distinct(),
        by = c("athlete_id" = "ID")
      ) %>%
      rename(ID = athlete_id) %>%
      select(Skier, Nation, ID, mean_points, sd_points, adjustment, n_actual_races,
             starts_with("prob_top_")) %>%
      arrange(desc(prob_top_1))

    # Tracer logging: simulation results (wrapped in tryCatch)
    tryCatch({
      if (ENHANCED_LOGGING) {
        tracer_id <- if(gender == "men") .tracer_state$men_id else .tracer_state$ladies_id
        if (!is.null(tracer_id)) {
          log_tracer_simulation(tracer_id, gender, race_results)
        }
      }
    }, error = function(e) NULL)

    # Log adjustment summary for this race
    n_with_adj <- sum(race_results$adjustment != 0, na.rm = TRUE)
    if (n_with_adj > 0) {
      log_info(paste("Athletes with adjustments:", n_with_adj, "of", nrow(race_results)))
      top_adj <- race_results %>%
        filter(adjustment != 0) %>%
        arrange(desc(abs(adjustment))) %>%
        head(5)
      if (nrow(top_adj) > 0) {
        log_info("Top 5 adjustments:")
        for (j in 1:nrow(top_adj)) {
          log_info(paste("  ", top_adj$Skier[j], ":", round(top_adj$adjustment[j], 2), "points"))
        }
      }
    }

    # Store results with race number for sheet naming
    race_key <- paste(gender, race_type_key, sep = "_")
    individual_results[[race_key]] <- list(
      race_info = race,
      predictions = race_results,
      gender = gender,
      race_type = race_type_key,
      is_sprint = is_sprint,
      race_number = i  # Track race number for sheet naming
    )

    # Comprehensive race results logging
    if (ENHANCED_LOGGING) {
      log_race_results(race_results, race_types[[race_type_key]]$name)
      validate_probabilities(race_results)

      # Additional result diagnostics
      log_info(sprintf("    Field size: %d athletes", nrow(race_results)))
      log_info(sprintf("    Mean predicted points: %.1f (SD: %.1f)",
                       mean(race_results$mean_points, na.rm = TRUE),
                       sd(race_results$mean_points, na.rm = TRUE)))

      # Favorite concentration check
      top5_win_prob <- sum(head(race_results$prob_top_1, 5))
      log_info(sprintf("    Top 5 athletes hold %.1f%% of win probability", top5_win_prob * 100))
    }

    log_info(paste("Completed", race_key, "- Top 3:"))
    print(head(race_results %>% select(Skier, Nation, prob_top_1, prob_top_3), 3))
  }

  log_info(paste("Individual race simulation complete.", length(individual_results), "races processed"))
  if (ENHANCED_LOGGING) phase_end("Individual Race Simulation", sprintf("%d races", length(individual_results)))
}

# ============================================================================
# RELAY SIMULATION (4-leg)
# ============================================================================

relay_results <- list()

if(PROCESS_RELAY) {
  if (ENHANCED_LOGGING) phase_start("Relay Simulation")
  log_info("=== RELAY SIMULATION ===")

  # Calculate leg importance from historical data
  log_info("Calculating relay leg importance weights...")
  men_relay_leg_importance <- calculate_leg_importance_from_models(
    men_relay_only_chrono, men_chrono, n_legs = 4, event_type = "Men's Relay"
  )
  ladies_relay_leg_importance <- calculate_leg_importance_from_models(
    ladies_relay_only_chrono, ladies_chrono, n_legs = 4, event_type = "Ladies' Relay"
  )

  # Train leg-specific models
  log_info("Training relay leg-specific models...")
  men_relay_leg_models <- train_relay_leg_models_for_simulation(
    men_relay_only_chrono, men_chrono, n_legs = 4, gender = "men"
  )
  ladies_relay_leg_models <- train_relay_leg_models_for_simulation(
    ladies_relay_only_chrono, ladies_chrono, n_legs = 4, gender = "ladies"
  )

  # Process each relay race
  for (i in 1:nrow(relay_races)) {
    race <- relay_races[i, ]
    gender <- if(race$Sex == "M") "men" else "ladies"

    # Comprehensive relay race start logging
    if (ENHANCED_LOGGING) {
      log_race_start(
        race_num = i,
        total_races = nrow(relay_races),
        gender = gender,
        race_type = "4x Relay",
        city = race$City,
        n_athletes = if(gender == "men") nrow(men_relay_startlist) else nrow(ladies_relay_startlist)
      )
      log_info(sprintf("    Date: %s | Technique: Classic + Freestyle (legs 1-2 C, legs 3-4 F)",
                       race$Date))
    } else {
      log_info(paste("Processing", gender, "relay"))
    }

    if (gender == "men") {
      startlist <- men_relay_startlist
      chrono_data <- men_chrono
      leg_importance <- men_relay_leg_importance
      relay_leg_models <- men_relay_leg_models
    } else {
      startlist <- ladies_relay_startlist
      chrono_data <- ladies_chrono
      leg_importance <- ladies_relay_leg_importance
      relay_leg_models <- ladies_relay_leg_models
    }

    if (nrow(startlist) == 0) {
      log_warn(paste("No startlist for", gender, "relay"))
      next
    }

    log_info(paste("Using leg importance weights:", paste(round(leg_importance * 100, 1), "%", collapse = ", ")))

    # Build teams for each nation
    nations <- unique(startlist$Nation[!is.na(startlist$Nation)])
    team_distributions <- list()

    log_info(paste("Optimizing relay teams for", length(nations), "nations..."))
    n_nations <- length(nations)

    for (nation_idx in seq_along(nations)) {
      nation <- nations[nation_idx]

      # Progress logging for team building
      if (ENHANCED_LOGGING) {
        log_progress(nation_idx, n_nations, "Building relay teams", every = 5)
      }
      nation_athletes <- startlist %>% filter(Nation == nation)

      if (nrow(nation_athletes) >= 4) {
        team_result <- select_relay_team(
          nation_athletes, n_members = 4,
          leg_models = relay_leg_models,
          chrono_data = chrono_data,
          optimize = TRUE,
          leg_importance = leg_importance
        )

        if (!is.null(team_result) && !is.null(team_result$podium_team)) {
          dist <- build_team_distribution_hybrid(
            team_result$podium_team, relay_leg_models, leg_importance,
            chrono_data = chrono_data, n_members = 4
          )
          dist$podium_team <- team_result$podium_team
          dist$win_team <- team_result$win_team
          team_distributions[[nation]] <- dist

          # Tracer logging: team distribution (wrapped in tryCatch)
          tryCatch({
            if (ENHANCED_LOGGING && isTRUE(is_tracer_team(nation, gender))) {
              log_tracer_team(nation, gender, dist)
            }
          }, error = function(e) NULL)
        }
      }
    }

    log_info(paste("Built distributions for", length(team_distributions), "national teams"))

    # Log comprehensive team distribution statistics
    if (ENHANCED_LOGGING && length(team_distributions) > 0) {
      team_means <- sapply(team_distributions, function(d) if(!is.null(d)) d$mean else NA)
      team_sds <- sapply(team_distributions, function(d) if(!is.null(d)) d$sd else NA)
      log_info(sprintf("    [TEAM DISTRIBUTIONS] %s Relay", gender))
      log_info(sprintf("      Teams: %d", length(team_distributions)))
      log_info(sprintf("      Team mean scores: min=%.2f, median=%.2f, max=%.2f",
                       min(team_means, na.rm = TRUE),
                       median(team_means, na.rm = TRUE),
                       max(team_means, na.rm = TRUE)))
      log_info(sprintf("      Team SD scores: min=%.2f, median=%.2f, max=%.2f",
                       min(team_sds, na.rm = TRUE),
                       median(team_sds, na.rm = TRUE),
                       max(team_sds, na.rm = TRUE)))

      # Log top 3 favorites by mean
      top_teams <- names(sort(team_means, decreasing = TRUE)[1:min(3, length(team_means))])
      log_info(sprintf("      Top 3 by mean score: %s", paste(top_teams, collapse = ", ")))
    }

    # Simulate relay
    if (length(team_distributions) > 1) {
      race_results <- simulate_team_race(team_distributions, N_SIMULATIONS)

      # Tracer logging: team simulation results (wrapped in tryCatch)
      tryCatch({
        if (ENHANCED_LOGGING) {
          tracer_team <- if(gender == "men") .tracer_state$men_team else .tracer_state$ladies_team
          if (!is.null(tracer_team) && tracer_team %in% names(team_distributions)) {
            log_tracer_team(tracer_team, gender, team_distributions[[tracer_team]], race_results)
          }
        }
      }, error = function(e) NULL)

      race_key <- paste(gender, "Relay")
      relay_results[[race_key]] <- list(
        race_info = race,
        predictions = race_results,
        team_distributions = team_distributions,
        gender = gender,
        race_type = "Relay",
        n_legs = 4
      )

      # Comprehensive relay results logging
      if (ENHANCED_LOGGING) {
        log_info("")
        log_info(sprintf("    [RELAY RESULTS] %s Relay", gender))
        log_info("    Top 3 predictions:")
        for (j in 1:min(3, nrow(race_results))) {
          log_info(sprintf("      %d. %s (Win: %.1f%%, Podium: %.1f%%)",
                           j, race_results$Nation[j],
                           race_results$prob_top_1[j] * 100,
                           race_results$prob_top_3[j] * 100))
        }
        validate_probabilities(race_results)

        # Field competitiveness
        top3_win_prob <- sum(head(race_results$prob_top_1, 3))
        log_info(sprintf("    Top 3 teams hold %.1f%% of win probability", top3_win_prob * 100))
      } else {
        log_info(paste("Relay simulation complete - Top 3:", paste(head(race_results$Nation, 3), collapse = ", ")))
        log_info(paste("Win probs:", paste(round(head(race_results$prob_top_1, 3) * 100, 1), "%", collapse = ", ")))
      }
    }
  }

  log_info(paste("Relay simulation complete.", length(relay_results), "races processed"))
  if (ENHANCED_LOGGING) phase_end("Relay Simulation", sprintf("%d races", length(relay_results)))
}

# ============================================================================
# TEAM SPRINT SIMULATION (2-leg)
# ============================================================================

team_sprint_results <- list()

if(PROCESS_TEAM_SPRINT) {
  if (ENHANCED_LOGGING) phase_start("Team Sprint Simulation")
  log_info("=== TEAM SPRINT SIMULATION ===")

  # Process each team sprint race
  for (i in 1:nrow(team_sprint_races)) {
    race <- team_sprint_races[i, ]
    gender <- if(race$Sex == "M") "men" else "ladies"
    technique <- race$Technique

    # Comprehensive team sprint race start logging
    if (ENHANCED_LOGGING) {
      log_race_start(
        race_num = i,
        total_races = nrow(team_sprint_races),
        gender = gender,
        race_type = paste("Team Sprint", technique),
        city = race$City,
        n_athletes = if(gender == "men") nrow(men_ts_startlist) else nrow(ladies_ts_startlist)
      )
      log_info(sprintf("    Date: %s | Technique: %s | Format: 2-leg team sprint",
                       race$Date, technique))
    } else {
      log_info(paste("Processing", gender, "team sprint", technique))
    }

    if (gender == "men") {
      startlist <- men_ts_startlist
      chrono_data <- men_chrono
      ts_chrono <- men_team_sprint_chrono %>% filter(Technique == technique)
    } else {
      startlist <- ladies_ts_startlist
      chrono_data <- ladies_chrono
      ts_chrono <- ladies_team_sprint_chrono %>% filter(Technique == technique)
    }

    if (nrow(startlist) == 0) {
      log_warn(paste("No startlist for", gender, "team sprint"))
      next
    }

    # Calculate leg importance for team sprint
    log_info("Calculating team sprint leg importance weights...")
    ts_leg_importance <- calculate_leg_importance_from_models(
      ts_chrono, chrono_data, n_legs = 2,
      event_type = paste(gender, "Team Sprint", technique),
      technique = technique
    )

    # Train leg-specific models for team sprint
    log_info("Training team sprint leg-specific models...")
    ts_leg_models <- train_relay_leg_models_for_simulation(
      ts_chrono, chrono_data, n_legs = 2,
      gender = gender, technique = technique
    )

    log_info(paste("Using team sprint leg importance weights:", paste(round(ts_leg_importance * 100, 1), "%", collapse = ", ")))

    # Build teams for each nation
    nations <- unique(startlist$Nation[!is.na(startlist$Nation)])
    team_distributions <- list()

    log_info(paste("Optimizing team sprint teams for", length(nations), "nations (technique:", technique, ")..."))
    n_nations <- length(nations)

    for (nation_idx in seq_along(nations)) {
      nation <- nations[nation_idx]

      # Progress logging for team sprint team building
      if (ENHANCED_LOGGING) {
        log_progress(nation_idx, n_nations, "Building team sprint teams", every = 5)
      }

      nation_athletes <- startlist %>% filter(Nation == nation)

      if (nrow(nation_athletes) >= 2) {
        team_result <- select_relay_team(
          nation_athletes, n_members = 2,
          leg_models = ts_leg_models,
          chrono_data = chrono_data,
          optimize = TRUE,
          leg_importance = ts_leg_importance,
          technique = technique
        )

        if (!is.null(team_result) && !is.null(team_result$podium_team)) {
          dist <- build_team_distribution_hybrid(
            team_result$podium_team, ts_leg_models, ts_leg_importance,
            chrono_data = chrono_data, n_members = 2,
            technique = technique
          )
          dist$podium_team <- team_result$podium_team
          dist$win_team <- team_result$win_team
          team_distributions[[nation]] <- dist

          # Tracer logging: team sprint distribution
          # Tracer logging: team sprint distribution (wrapped in tryCatch)
          tryCatch({
            if (ENHANCED_LOGGING && isTRUE(is_tracer_team(nation, gender))) {
              log_tracer_team(nation, gender, dist)
            }
          }, error = function(e) NULL)

          log_info(paste("  ", nation, ":", paste(team_result$podium_team$Skier, collapse = " + "),
                         "score:", round(team_result$podium_weighted_points, 3)))
        }
      }
    }

    log_info(paste("Built distributions for", length(team_distributions), "team sprint teams"))

    # Log comprehensive team sprint distribution statistics
    if (ENHANCED_LOGGING && length(team_distributions) > 0) {
      team_means <- sapply(team_distributions, function(d) if(!is.null(d)) d$mean else NA)
      team_sds <- sapply(team_distributions, function(d) if(!is.null(d)) d$sd else NA)
      log_info(sprintf("    [TEAM DISTRIBUTIONS] %s Team Sprint %s", gender, technique))
      log_info(sprintf("      Teams: %d", length(team_distributions)))
      log_info(sprintf("      Team mean scores: min=%.2f, median=%.2f, max=%.2f",
                       min(team_means, na.rm = TRUE),
                       median(team_means, na.rm = TRUE),
                       max(team_means, na.rm = TRUE)))
      log_info(sprintf("      Team SD scores: min=%.2f, median=%.2f, max=%.2f",
                       min(team_sds, na.rm = TRUE),
                       median(team_sds, na.rm = TRUE),
                       max(team_sds, na.rm = TRUE)))

      # Log top 3 favorites by mean
      top_teams <- names(sort(team_means, decreasing = TRUE)[1:min(3, length(team_means))])
      log_info(sprintf("      Top 3 by mean score: %s", paste(top_teams, collapse = ", ")))
    }

    # Simulate team sprint
    if (length(team_distributions) > 1) {
      race_results <- simulate_team_race(team_distributions, N_SIMULATIONS)

      # Tracer logging: team sprint simulation results (wrapped in tryCatch)
      tryCatch({
        if (ENHANCED_LOGGING) {
          tracer_team <- if(gender == "men") .tracer_state$men_team else .tracer_state$ladies_team
          if (!is.null(tracer_team) && tracer_team %in% names(team_distributions)) {
            log_tracer_team(tracer_team, gender, team_distributions[[tracer_team]], race_results)
          }
        }
      }, error = function(e) NULL)

      race_key <- paste(gender, "Team Sprint", technique)
      team_sprint_results[[race_key]] <- list(
        race_info = race,
        predictions = race_results,
        team_distributions = team_distributions,
        gender = gender,
        race_type = paste("Team Sprint", technique),
        n_legs = 2,
        technique = technique
      )

      # Comprehensive team sprint results logging
      if (ENHANCED_LOGGING) {
        log_info("")
        log_info(sprintf("    [TEAM SPRINT RESULTS] %s %s", gender, technique))
        log_info("    Top 3 predictions:")
        for (j in 1:min(3, nrow(race_results))) {
          log_info(sprintf("      %d. %s (Win: %.1f%%, Podium: %.1f%%)",
                           j, race_results$Nation[j],
                           race_results$prob_top_1[j] * 100,
                           race_results$prob_top_3[j] * 100))
        }
        validate_probabilities(race_results)

        # Field competitiveness
        top3_win_prob <- sum(head(race_results$prob_top_1, 3))
        log_info(sprintf("    Top 3 teams hold %.1f%% of win probability", top3_win_prob * 100))
      } else {
        log_info(paste("Team sprint simulation complete - Top 3:", paste(head(race_results$Nation, 3), collapse = ", ")))
        log_info(paste("Win probs:", paste(round(head(race_results$prob_top_1, 3) * 100, 1), "%", collapse = ", ")))
      }
    }
  }

  log_info(paste("Team sprint simulation complete.", length(team_sprint_results), "races processed"))
  if (ENHANCED_LOGGING) phase_end("Team Sprint Simulation", sprintf("%d races", length(team_sprint_results)))
}

# ============================================================================
# MIXED RELAY SIMULATION (4-leg: Ladies legs 1-2, Men legs 3-4)
# ============================================================================

mixed_relay_results <- list()

if(PROCESS_MIXED_RELAY) {
  if (ENHANCED_LOGGING) phase_start("Mixed Relay Simulation")
  log_info("=== MIXED RELAY SIMULATION ===")

  # For mixed relay, we need to combine ladies (legs 1-2) and men (legs 3-4)
  # Each nation needs at least 2 ladies + 2 men

  # Calculate leg importance for each gender's legs
  # Ladies legs 1-2 use ladies relay data
  # Men legs 3-4 use men relay data
  log_info("Calculating mixed relay leg importance weights...")

  # Use existing relay importance or calculate fresh
  if (!exists("men_relay_leg_importance")) {
    men_relay_leg_importance <- calculate_leg_importance_from_models(
      men_relay_only_chrono, men_chrono, n_legs = 4, event_type = "Men's Relay"
    )
  }
  if (!exists("ladies_relay_leg_importance")) {
    ladies_relay_leg_importance <- calculate_leg_importance_from_models(
      ladies_relay_only_chrono, ladies_chrono, n_legs = 4, event_type = "Ladies' Relay"
    )
  }

  # Mixed relay importance: ladies legs 1-2 from ladies importance, men legs 3-4 from men importance
  mixed_relay_leg_importance <- c(
    ladies_relay_leg_importance[1:2],  # Ladies classic, Ladies freestyle (or legs 1-2)
    men_relay_leg_importance[3:4]       # Men classic, Men freestyle (or legs 3-4)
  )
  mixed_relay_leg_importance <- mixed_relay_leg_importance / sum(mixed_relay_leg_importance)  # Re-normalize

  log_info(paste("Mixed relay leg importance:", paste(round(mixed_relay_leg_importance * 100, 1), "%", collapse = ", ")))

  # Train leg-specific models if not already done
  if (!exists("men_relay_leg_models")) {
    men_relay_leg_models <- train_relay_leg_models_for_simulation(
      men_relay_only_chrono, men_chrono, n_legs = 4, gender = "men"
    )
  }
  if (!exists("ladies_relay_leg_models")) {
    ladies_relay_leg_models <- train_relay_leg_models_for_simulation(
      ladies_relay_only_chrono, ladies_chrono, n_legs = 4, gender = "ladies"
    )
  }

  # Process each mixed relay race
  for (i in 1:nrow(mixed_relay_races)) {
    race <- mixed_relay_races[i, ]

    # Comprehensive mixed relay race start logging
    if (ENHANCED_LOGGING) {
      log_race_start(
        race_num = i,
        total_races = nrow(mixed_relay_races),
        gender = "Mixed",
        race_type = "Mixed Relay",
        city = race$City,
        n_athletes = nrow(mixed_relay_startlist)
      )
      log_info(sprintf("    Date: %s | Format: 4-leg (Ladies legs 1-2, Men legs 3-4)",
                       race$Date))
    } else {
      log_info("Processing mixed relay")
    }

    # Load mixed relay startlist if available
    if (nrow(mixed_relay_startlist) == 0) {
      log_warn("No startlist for mixed relay")
      next
    }

    # Get nations that have both men and ladies athletes
    nations <- unique(mixed_relay_startlist$Nation[!is.na(mixed_relay_startlist$Nation)])

    team_distributions <- list()

    log_info(paste("Building mixed relay teams for", length(nations), "nations..."))
    n_nations <- length(nations)

    for (nation_idx in seq_along(nations)) {
      nation <- nations[nation_idx]

      # Progress logging for mixed relay team building
      if (ENHANCED_LOGGING) {
        log_progress(nation_idx, n_nations, "Building mixed relay teams", every = 5)
      }

      # Get nation athletes from mixed startlist (should have both genders)
      nation_athletes <- mixed_relay_startlist %>% filter(Nation == nation)

      # Separate by gender (assuming Sex column exists)
      ladies_athletes <- nation_athletes %>% filter(Sex == "L")
      men_athletes <- nation_athletes %>% filter(Sex == "M")

      if (nrow(ladies_athletes) < 2 || nrow(men_athletes) < 2) {
        log_info(paste("  ", nation, ": skipping - need at least 2 ladies and 2 men"))
        next
      }

      # Build optimal team
      # For mixed relay: select best 2 ladies for legs 1-2, best 2 men for legs 3-4

      # Select ladies team (legs 1-2 using ladies relay models/importance)
      ladies_team_result <- select_relay_team(
        ladies_athletes, n_members = 2,
        leg_models = ladies_relay_leg_models,
        chrono_data = ladies_chrono,
        optimize = TRUE,
        leg_importance = ladies_relay_leg_importance[1:2] / sum(ladies_relay_leg_importance[1:2])
      )

      # Select men team (legs 3-4 using men relay models/importance)
      men_team_result <- select_relay_team(
        men_athletes, n_members = 2,
        leg_models = men_relay_leg_models,
        chrono_data = men_chrono,
        optimize = TRUE,
        leg_importance = men_relay_leg_importance[3:4] / sum(men_relay_leg_importance[3:4])
      )

      if (is.null(ladies_team_result) || is.null(men_team_result)) {
        log_info(paste("  ", nation, ": could not form complete team"))
        next
      }

      # Combine into 4-member team
      mixed_team <- bind_rows(
        ladies_team_result$podium_team,
        men_team_result$podium_team
      )

      if (nrow(mixed_team) < 4) {
        next
      }

      # Build team distribution for mixed relay
      # Manual calculation since we mix gender-specific models

      leg_probs <- numeric(4)
      leg_sds <- numeric(4)

      # Legs 1-2: Ladies
      for (leg in 1:2) {
        member <- mixed_team[leg, , drop = FALSE]
        leg_key <- paste0("leg_", leg)

        if (!is.null(ladies_relay_leg_models) && leg_key %in% names(ladies_relay_leg_models$models)) {
          pred_prob <- tryCatch({
            p <- predict(ladies_relay_leg_models$models[[leg_key]]$model,
                         newdata = member, type = "response")
            pmax(0.01, pmin(0.99, p))
          }, error = function(e) 0.25)
        } else {
          pred_prob <- 0.25
        }

        leg_probs[leg] <- pred_prob
        leg_sds[leg] <- sqrt(pred_prob * (1 - pred_prob))
      }

      # Legs 3-4: Men
      for (leg in 3:4) {
        member <- mixed_team[leg, , drop = FALSE]
        leg_key <- paste0("leg_", leg)

        if (!is.null(men_relay_leg_models) && leg_key %in% names(men_relay_leg_models$models)) {
          pred_prob <- tryCatch({
            p <- predict(men_relay_leg_models$models[[leg_key]]$model,
                         newdata = member, type = "response")
            pmax(0.01, pmin(0.99, p))
          }, error = function(e) 0.25)
        } else {
          pred_prob <- 0.25
        }

        leg_probs[leg] <- pred_prob
        leg_sds[leg] <- sqrt(pred_prob * (1 - pred_prob))
      }

      # Calculate team score
      team_prob <- sum(leg_probs * mixed_relay_leg_importance)
      team_score <- log(team_prob / (1 - team_prob))
      team_sd <- sqrt(sum((mixed_relay_leg_importance * leg_sds)^2))
      score_sd <- team_sd / (team_prob * (1 - team_prob))
      score_sd <- pmax(RELAY_SCORE_SD_MIN, pmin(RELAY_SCORE_SD_MAX, score_sd))

      team_distributions[[nation]] <- list(
        mean = team_score,
        sd = score_sd,
        team_prob = team_prob,
        leg_probs = leg_probs,
        leg_importance = mixed_relay_leg_importance,
        member_ids = mixed_team$ID,
        member_names = mixed_team$Skier,
        team_members = mixed_team,
        member_predictions = leg_probs,
        member_sds = leg_sds
      )

      # Tracer logging: mixed relay team distribution (wrapped in tryCatch)
      tryCatch({
        if (ENHANCED_LOGGING && isTRUE(is_tracer_team(nation, "mixed"))) {
          log_info("")
          log_info(sprintf("[TRACER TEAM %s] MIXED RELAY COMPOSITION", nation))
          log_info(sprintf("  Leg 1 (L): %s", mixed_team$Skier[1]))
          log_info(sprintf("  Leg 2 (L): %s", mixed_team$Skier[2]))
          log_info(sprintf("  Leg 3 (M): %s", mixed_team$Skier[3]))
          log_info(sprintf("  Leg 4 (M): %s", mixed_team$Skier[4]))
          log_info(sprintf("  Team probability: %.3f", team_prob))
          log_info(sprintf("  Team score: %.2f, SD: %.2f", team_score, score_sd))
        }
      }, error = function(e) NULL)

      log_info(paste("  ", nation, ": L1=", mixed_team$Skier[1], "+ L2=", mixed_team$Skier[2],
                     "+ M1=", mixed_team$Skier[3], "+ M2=", mixed_team$Skier[4],
                     "prob:", round(team_prob, 3)))
    }

    log_info(paste("Built distributions for", length(team_distributions), "mixed relay teams"))

    # Log comprehensive mixed relay distribution statistics
    if (ENHANCED_LOGGING && length(team_distributions) > 0) {
      team_means <- sapply(team_distributions, function(d) if(!is.null(d)) d$mean else NA)
      team_sds <- sapply(team_distributions, function(d) if(!is.null(d)) d$sd else NA)
      team_probs <- sapply(team_distributions, function(d) if(!is.null(d)) d$team_prob else NA)
      log_info(sprintf("    [TEAM DISTRIBUTIONS] Mixed Relay"))
      log_info(sprintf("      Teams: %d", length(team_distributions)))
      log_info(sprintf("      Team mean scores: min=%.2f, median=%.2f, max=%.2f",
                       min(team_means, na.rm = TRUE),
                       median(team_means, na.rm = TRUE),
                       max(team_means, na.rm = TRUE)))
      log_info(sprintf("      Team probabilities: min=%.3f, median=%.3f, max=%.3f",
                       min(team_probs, na.rm = TRUE),
                       median(team_probs, na.rm = TRUE),
                       max(team_probs, na.rm = TRUE)))

      # Log top 3 favorites by team probability
      top_teams <- names(sort(team_probs, decreasing = TRUE)[1:min(3, length(team_probs))])
      log_info(sprintf("      Top 3 by team probability: %s", paste(top_teams, collapse = ", ")))
    }

    # Simulate mixed relay
    if (length(team_distributions) > 1) {
      race_results <- simulate_team_race(team_distributions, N_SIMULATIONS)

      # Tracer logging: mixed relay simulation results (wrapped in tryCatch)
      tryCatch({
        if (ENHANCED_LOGGING) {
          tracer_team <- .tracer_state$mixed_team
          if (!is.null(tracer_team) && tracer_team %in% names(team_distributions)) {
            team_result <- race_results %>% filter(Nation == tracer_team)
            if (nrow(team_result) > 0) {
              log_info("")
              log_info(sprintf("[TRACER TEAM %s] MIXED RELAY RESULTS", tracer_team))
              log_info(sprintf("  Predicted rank: %d of %d",
                               which(race_results$Nation == tracer_team), nrow(race_results)))
              log_info(sprintf("  Win probability: %.1f%%", team_result$prob_top_1 * 100))
              log_info(sprintf("  Podium probability: %.1f%%", team_result$prob_top_3 * 100))
            }
          }
        }
      }, error = function(e) NULL)

      mixed_relay_results[["Mixed Relay"]] <- list(
        race_info = race,
        predictions = race_results,
        team_distributions = team_distributions,
        gender = "Mixed",
        race_type = "Mixed Relay",
        n_legs = 4
      )

      # Comprehensive mixed relay results logging
      if (ENHANCED_LOGGING) {
        log_info("")
        log_info(sprintf("    [MIXED RELAY RESULTS]"))
        log_info("    Top 3 predictions:")
        for (j in 1:min(3, nrow(race_results))) {
          log_info(sprintf("      %d. %s (Win: %.1f%%, Podium: %.1f%%)",
                           j, race_results$Nation[j],
                           race_results$prob_top_1[j] * 100,
                           race_results$prob_top_3[j] * 100))
        }
        validate_probabilities(race_results)

        # Field competitiveness
        top3_win_prob <- sum(head(race_results$prob_top_1, 3))
        log_info(sprintf("    Top 3 teams hold %.1f%% of win probability", top3_win_prob * 100))
      } else {
        log_info(paste("Mixed relay simulation complete - Top 3:", paste(head(race_results$Nation, 3), collapse = ", ")))
        log_info(paste("Win probs:", paste(round(head(race_results$prob_top_1, 3) * 100, 1), "%", collapse = ", ")))
      }
    }
  }

  log_info(paste("Mixed relay simulation complete.", length(mixed_relay_results), "races processed"))
  if (ENHANCED_LOGGING) phase_end("Mixed Relay Simulation", sprintf("%d races", length(mixed_relay_results)))
}

# ============================================================================
# OUTPUT: GENERATE EXCEL FILES
# ============================================================================

if (ENHANCED_LOGGING) phase_start("Output Generation")
log_info("=== OUTPUT GENERATION ===")

# Output directory with date folder
utc_date <- if (nzchar(LOGICAL_DATE)) {
  format(as.Date(LOGICAL_DATE), "%Y%m%d")
} else {
  format(Sys.time(), "%Y%m%d", tz = "UTC")
}
output_dir <- file.path(PREDICTION_OUTPUT_ROOT, utc_date)
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# Helper function to format individual race results for Excel
format_individual_results <- function(results_list) {
  formatted <- list()

  # Track race numbers per gender for sheet naming
  men_race_num <- 0
  ladies_race_num <- 0

  for (race_key in names(results_list)) {
    entry <- results_list[[race_key]]
    predictions <- entry$predictions
    is_sprint <- entry$is_sprint

    # Format probabilities as percentages based on race type
    if (is_sprint) {
      # Sprint: Win, Podium, Final (top6), Semifinal (top12), Quarterfinal (top30)
      output_data <- predictions %>%
        mutate(
          Win = round(prob_top_1 * 100, 1),
          Podium = round(prob_top_3 * 100, 1),
          Final = round(prob_top_6 * 100, 1),
          Semifinal = round(prob_top_12 * 100, 1),
          Quarterfinal = round(prob_top_30 * 100, 1)
        ) %>%
        select(Skier, ID, Nation, Win, Podium, Final, Semifinal, Quarterfinal) %>%
        arrange(desc(Win))
    } else {
      # Distance: Win, Podium, Top-5, Top-10, Top-30
      output_data <- predictions %>%
        mutate(
          Win = round(prob_top_1 * 100, 1),
          Podium = round(prob_top_3 * 100, 1),
          `Top-5` = round(prob_top_5 * 100, 1),
          `Top-10` = round(prob_top_10 * 100, 1),
          `Top-30` = round(prob_top_30 * 100, 1)
        ) %>%
        select(Skier, ID, Nation, Win, Podium, `Top-5`, `Top-10`, `Top-30`) %>%
        arrange(desc(Win))
    }

    # Create sheet name matching race-picks.R format: "Men Race 1", "Ladies Race 1", etc.
    if (entry$gender == "men") {
      men_race_num <- men_race_num + 1
      sheet_name <- paste("Men Race", men_race_num)
    } else {
      ladies_race_num <- ladies_race_num + 1
      sheet_name <- paste("Ladies Race", ladies_race_num)
    }

    formatted[[sheet_name]] <- output_data
  }

  return(formatted)
}

# Helper function to format team race results for Excel
format_team_results <- function(results_list) {
  formatted <- list()

  for (race_key in names(results_list)) {
    entry <- results_list[[race_key]]
    predictions <- entry$predictions
    team_distributions <- entry$team_distributions

    # Format probabilities as percentages
    output_data <- predictions %>%
      mutate(
        Win = round(prob_top_1 * 100, 1),
        Podium = round(prob_top_3 * 100, 1),
        `Top-5` = round(prob_top_5 * 100, 1),
        `Top-10` = round(prob_top_10 * 100, 1)
      )

    # Add team members column
    output_data$Team <- sapply(output_data$Nation, function(nation) {
      if (nation %in% names(team_distributions)) {
        dist <- team_distributions[[nation]]
        if (!is.null(dist$member_names)) {
          return(paste(dist$member_names, collapse = " + "))
        }
      }
      return("")
    })

    output_data <- output_data %>%
      select(Nation, Team, Win, Podium, `Top-5`, `Top-10`) %>%
      arrange(desc(Win))

    formatted[[race_key]] <- output_data
  }

  return(formatted)
}

# Generate output files
# File names match production conventions (no timestamp in filename - directory has date)

# Individual races
if (length(individual_results) > 0) {
  individual_formatted <- format_individual_results(individual_results)

  # Separate by gender
  men_individual <- individual_formatted[grep("^men", names(individual_formatted), ignore.case = TRUE)]
  ladies_individual <- individual_formatted[grep("^ladies", names(individual_formatted), ignore.case = TRUE)]

  if (length(men_individual) > 0) {
    men_file <- file.path(output_dir, "men_position_probabilities.xlsx")
    write.xlsx(men_individual, men_file)
    log_info(paste("Saved men's individual predictions to", men_file))
  }

  if (length(ladies_individual) > 0) {
    ladies_file <- file.path(output_dir, "ladies_position_probabilities.xlsx")
    write.xlsx(ladies_individual, ladies_file)
    log_info(paste("Saved ladies' individual predictions to", ladies_file))
  }
}

# Relay races
if (length(relay_results) > 0) {
  relay_formatted <- format_team_results(relay_results)

  men_relay <- relay_formatted[grep("^men", names(relay_formatted), ignore.case = TRUE)]
  ladies_relay <- relay_formatted[grep("^ladies", names(relay_formatted), ignore.case = TRUE)]

  if (length(men_relay) > 0) {
    men_relay_file <- file.path(output_dir, "men_relay_position_probabilities.xlsx")
    write.xlsx(men_relay, men_relay_file)
    log_info(paste("Saved men's relay predictions to", men_relay_file))
  }

  if (length(ladies_relay) > 0) {
    ladies_relay_file <- file.path(output_dir, "ladies_relay_position_probabilities.xlsx")
    write.xlsx(ladies_relay, ladies_relay_file)
    log_info(paste("Saved ladies' relay predictions to", ladies_relay_file))
  }
}

# Team sprint races
if (length(team_sprint_results) > 0) {
  ts_formatted <- format_team_results(team_sprint_results)

  men_ts <- ts_formatted[grep("^men", names(ts_formatted), ignore.case = TRUE)]
  ladies_ts <- ts_formatted[grep("^ladies", names(ts_formatted), ignore.case = TRUE)]

  if (length(men_ts) > 0) {
    men_ts_file <- file.path(output_dir, "men_team_sprint_position_probabilities.xlsx")
    write.xlsx(men_ts, men_ts_file)
    log_info(paste("Saved men's team sprint predictions to", men_ts_file))
  }

  if (length(ladies_ts) > 0) {
    ladies_ts_file <- file.path(output_dir, "ladies_team_sprint_position_probabilities.xlsx")
    write.xlsx(ladies_ts, ladies_ts_file)
    log_info(paste("Saved ladies' team sprint predictions to", ladies_ts_file))
  }
}

# Mixed relay races
if (length(mixed_relay_results) > 0) {
  mixed_formatted <- format_team_results(mixed_relay_results)
  mixed_relay_file <- file.path(output_dir, "mixed_relay_position_probabilities.xlsx")
  write.xlsx(mixed_formatted, mixed_relay_file)
  log_info(paste("Saved mixed relay predictions to", mixed_relay_file))
}

# Print summary to console
cat("\n=== RACE PICKS SIMULATION COMPLETE ===\n")
cat(paste("Date:", current_date, "\n"))

if (length(individual_results) > 0) {
  cat(paste("Individual races processed:", length(individual_results), "\n"))
  for (race_key in names(individual_results)) {
    entry <- individual_results[[race_key]]
    top_pred <- entry$predictions[1, ]
    cat(paste("  ", race_key, "- Winner pick:", top_pred$Skier, "(", round(top_pred$prob_top_1 * 100, 1), "%)\n"))
  }
}

if (length(relay_results) > 0) {
  cat(paste("Relay races processed:", length(relay_results), "\n"))
  for (race_key in names(relay_results)) {
    entry <- relay_results[[race_key]]
    top_pred <- entry$predictions[1, ]
    cat(paste("  ", race_key, "- Winner pick:", top_pred$Nation, "(", round(top_pred$prob_top_1 * 100, 1), "%)\n"))
  }
}

if (length(team_sprint_results) > 0) {
  cat(paste("Team sprint races processed:", length(team_sprint_results), "\n"))
  for (race_key in names(team_sprint_results)) {
    entry <- team_sprint_results[[race_key]]
    top_pred <- entry$predictions[1, ]
    cat(paste("  ", race_key, "- Winner pick:", top_pred$Nation, "(", round(top_pred$prob_top_1 * 100, 1), "%)\n"))
  }
}

if (length(mixed_relay_results) > 0) {
  cat(paste("Mixed relay races processed:", length(mixed_relay_results), "\n"))
  for (race_key in names(mixed_relay_results)) {
    entry <- mixed_relay_results[[race_key]]
    top_pred <- entry$predictions[1, ]
    cat(paste("  ", race_key, "- Winner pick:", top_pred$Nation, "(", round(top_pred$prob_top_1 * 100, 1), "%)\n"))
  }
}

cat(paste("\nOutput directory:", output_dir, "\n"))

if (ENHANCED_LOGGING) {
  phase_end("Output Generation")

  # Calculate total races processed
  total_races <- length(individual_results) + length(relay_results) +
                 length(team_sprint_results) + length(mixed_relay_results)

  # List files saved (use correct variable names from earlier in script)
  files_saved <- c()
  if (exists("men_file") && file.exists(men_file)) files_saved <- c(files_saved, men_file)
  if (exists("ladies_file") && file.exists(ladies_file)) files_saved <- c(files_saved, ladies_file)
  if (exists("men_relay_file") && file.exists(men_relay_file)) files_saved <- c(files_saved, men_relay_file)
  if (exists("ladies_relay_file") && file.exists(ladies_relay_file)) files_saved <- c(files_saved, ladies_relay_file)
  if (exists("men_ts_file") && file.exists(men_ts_file)) files_saved <- c(files_saved, men_ts_file)
  if (exists("ladies_ts_file") && file.exists(ladies_ts_file)) files_saved <- c(files_saved, ladies_ts_file)
  if (exists("mixed_relay_file") && file.exists(mixed_relay_file)) files_saved <- c(files_saved, mixed_relay_file)

  # Final summary statistics
  log_info("")
  log_info("=== FINAL SUMMARY ===")
  log_info(sprintf("  Individual races: %d", length(individual_results)))
  log_info(sprintf("  Relay races: %d", length(relay_results)))
  log_info(sprintf("  Team sprint races: %d", length(team_sprint_results)))
  log_info(sprintf("  Mixed relay races: %d", length(mixed_relay_results)))
  log_info(sprintf("  Total races processed: %d", total_races))
  log_info(sprintf("  Files saved: %d", length(files_saved)))

  log_script_complete(races_processed = total_races, files_saved = files_saved)
}

log_info("=== RACE-PICKS-SIMULATION.R COMPLETE ===")

# Final side-channel status; does not consume or restore RNG state.
if (NN_EVIDENCE_ENABLED) nn_evidence_safe(nn_evidence_finish())
