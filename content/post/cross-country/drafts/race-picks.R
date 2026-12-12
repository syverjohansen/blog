# BEGIN SHARED PREDICTION CSV CONTRACT
source(file.path(Sys.getenv("NORDIC_BLOG_ROOT", getwd()),
                 "content/post/shared/prediction_csv.R"))
# END SHARED PREDICTION CSV CONTRACT

# Race Day Predictions: Enhanced with Position Probabilities
library(dplyr)
library(tidyr)
library(openxlsx)
library(arrow)
library(mgcv)
library(leaps)
library(logger)
library(purrr)
library(lubridate)
library(slider)

# ===== TEST MODE (loaded from .env) =====
# Reads TEST_MODE from ~/ski/elo/.env for centralized pipeline configuration
load_env <- function(env_path = "~/ski/elo/.env") {
  env_file <- path.expand(env_path)
  if (file.exists(env_file)) {
    lines <- readLines(env_file, warn = FALSE)
    for (line in lines) {
      line <- trimws(line)
      if (nchar(line) > 0 && !startsWith(line, "#") && grepl("=", line)) {
        parts <- strsplit(line, "=", fixed = TRUE)[[1]]
        key <- trimws(parts[1])
        value <- trimws(paste(parts[-1], collapse = "="))
        value <- gsub("^[\"']|[\"']$", "", value)
        do.call(Sys.setenv, setNames(list(value), key))  # Dynamically set env var
      }
    }
  }
}
load_env()
TEST_MODE <- tolower(Sys.getenv("TEST_MODE", "false")) == "true"

# Define points systems
wc_points <- c(100,95,90,85,80,75,72,69,66,63,60,58,56,54,52,50,48,46,44,42,40,38,36,34,32,30,28,26,24,22,20,19,18,17,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1)
stage_points <- c(50,47,44,41,38,35,32,30,28,26,24,22,20,18,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1)
tds_points <- c(300,285,270,255,240,216,207,198,189,180,174,168,162,156,150,144,138,132,126,120,114,108,102,96,90,84,78,72,66,60,57,54,51,48,45,42,39,36,33,30,27,24,21,18,15,12,9,6,3)

# Function to replace NAs with first quartile value
replace_na_with_quartile <- function(x) {
  if(all(is.na(x))) return(rep(0, length(x)))
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  ifelse(is.na(x), q1, x)
}

# Function to calculate race participation probabilities using exponential decay
calculate_participation_probabilities <- function(startlist, chrono_data, races) {
  log_info("Calculating realistic participation probabilities using exponential decay")
  
  # Check which race probability columns exist in the startlist
  race_prob_cols <- grep("^Race\\d+_Prob$", names(startlist), value = TRUE)
  log_info(paste("Found race probability columns:", paste(race_prob_cols, collapse = ", ")))
  
  if(length(race_prob_cols) == 0) {
    log_info("No race probability columns found, skipping probability calculation")
    return(startlist)
  }
  
  # Create a copy of startlist to modify
  startlist_with_probs <- startlist
  
  # Process each race probability column
  for(i in seq_along(race_prob_cols)) {
    prob_col <- race_prob_cols[i]
    race_num <- as.numeric(gsub("Race(\\d+)_Prob", "\\1", prob_col))
    
    log_info(paste("Processing", prob_col, "for race", race_num))
    
    # Get race characteristics for this race
    if(race_num <= nrow(races)) {
      race_distance <- races$distance[race_num]
      race_technique <- races$technique[race_num]
      
      log_info(paste("Race", race_num, "characteristics:", race_distance, race_technique))
      
      # Handle In_FIS_List logic: if any athletes have True, set True=1.0 and False=0
      # If no athletes have True, calculate participation probabilities for all
      if("In_FIS_List" %in% names(startlist_with_probs)) {
        # Convert In_FIS_List to logical if it's character
        if(is.character(startlist_with_probs$In_FIS_List)) {
          startlist_with_probs$In_FIS_List <- startlist_with_probs$In_FIS_List %in% c("True", "TRUE", "true", "1")
        }
        
        # Debug: log the In_FIS_List values
        fis_summary <- table(startlist_with_probs$In_FIS_List, useNA = "always")
        log_info(paste("In_FIS_List summary:", paste(names(fis_summary), fis_summary, sep="=", collapse=", ")))
        
        fis_athletes_exist <- any(startlist_with_probs$In_FIS_List == TRUE, na.rm = TRUE)
        
        if(fis_athletes_exist) {
          log_info("FIS athletes found - setting In_FIS_List=True to 100% and In_FIS_List=False to 0%")
          # Set FIS athletes to 100% probability
          startlist_with_probs[[prob_col]][startlist_with_probs$In_FIS_List == TRUE] <- 100.0
          # Set non-FIS athletes to 0% probability  
          startlist_with_probs[[prob_col]][startlist_with_probs$In_FIS_List == FALSE] <- 0.0
          next  # Skip to next race - no probability calculation needed
        } else {
          log_info("No FIS athletes found - proceeding with participation probability calculation")
        }
      }
      
      # For skiers with probability = 0, calculate realistic participation probability
      zero_prob_skiers <- which(startlist_with_probs[[prob_col]] == 0)
      
      if(length(zero_prob_skiers) > 0) {
        log_info(paste("Calculating probabilities for", length(zero_prob_skiers), "skiers with 0 probability"))
        
        # Calculate participation probabilities for these skiers
        for(skier_idx in zero_prob_skiers) {
          skier_name <- startlist_with_probs$Skier[skier_idx]
          
          # Get this skier's race history from chrono data
          skier_data <- chrono_data %>%
            filter(Skier == skier_name) %>%
            arrange(Date, Season, Race)
          
          if(nrow(skier_data) > 0) {
            # Filter for similar races (same distance and technique if specified)
            similar_races <- skier_data
            
            # Filter by distance
            if(race_distance == "Sprint") {
              similar_races <- similar_races %>% filter(Distance == "Sprint")
            } else {
              similar_races <- similar_races %>% filter(Distance != "Sprint")
            }
            
            # Filter by technique if specified
            if(race_technique != "" && !is.na(race_technique)) {
              similar_races <- similar_races %>% filter(Technique == race_technique)
            }
            
            if(nrow(similar_races) > 0) {
              # Calculate exponential decay probability
              total_races <- nrow(similar_races)
              
              if(total_races > 0) {
                # Create exponential decay weights (α = 0.1)
                race_weights <- exp(-0.1 * ((total_races-1):0))
                
                # Create participation vector (1 if skier participated, 0 if not)
                # Since they're all in the chronos data, they all participated
                participation <- rep(1, total_races)
                
                # Calculate weighted probability
                weighted_participation <- sum(participation * race_weights)
                total_weight <- sum(race_weights)
                prob <- weighted_participation / total_weight
                
                # Convert to percentage and apply to this race
                startlist_with_probs[[prob_col]][skier_idx] <- round(prob * 100, 1)
                
                if(skier_idx <= 5) {  # Log first few for debugging
                  log_info(sprintf("Skier %s: calculated %.1f%% participation probability based on %d races", 
                                   skier_name, prob * 100, total_races))
                }
              }
            }
          }
        }
      } else {
        log_info(paste("All skiers in", prob_col, "already have non-zero probabilities"))
      }
    }
  }
  
  log_info("Completed participation probability calculation")

  return(startlist_with_probs)
}

# Set up logging
log_dir <- "~/ski/elo/python/ski/polars/excel365/race-day-predictions"
if (!dir.exists(log_dir)) {
  dir.create(log_dir, recursive = TRUE)
}

log_threshold(DEBUG)
log_appender(appender_file(file.path(log_dir, "race_day_processing.log")))
log_info("Starting enhanced race day predictions process")

# Read in the race schedule from races.csv with proper date parsing
races_file <- if(TEST_MODE) {
  "~/ski/elo/python/ski/polars/excel365/test_races.csv"
} else {
  "~/ski/elo/python/ski/polars/excel365/races.csv"
}
log_info(paste("Reading races from:", races_file))
weekends <- read_prediction_csv(races_file, stringsAsFactors = FALSE) %>%
  mutate(Date = mdy(Date))

# Find races happening TODAY
current_date <- as.Date(format(Sys.time(), tz = "UTC"), "%Y-%m-%d")
log_info(paste("Current date:", current_date))

# Filter races for today only
today_races <- weekends %>%
  filter(Date == current_date)

if(nrow(today_races) == 0) {
  log_info("No races scheduled for today. Exiting.")
  cat("No races scheduled for today:", format(current_date, "%Y-%m-%d"), "\n")
  quit(save = "no", status = 0)
}

log_info(paste("Found", nrow(today_races), "races scheduled for today"))
print(today_races)

# Create race dataframes for men and ladies
men_races <- today_races %>%
  filter(Sex == "M") %>%
  dplyr::select(Distance, Technique, MS, Elevation, Period, Pursuit) %>%
  rename(distance = Distance, technique = Technique, 
         ms = MS, altitude = Elevation, period = Period)

ladies_races <- today_races %>%
  filter(Sex == "L") %>%
  dplyr::select(Distance, Technique, MS, Elevation, Period, Pursuit) %>%
  rename(distance = Distance, technique = Technique, 
         ms = MS, altitude = Elevation, period = Period)

log_info(paste("Found", nrow(men_races), "men's races and", nrow(ladies_races), "ladies races for today"))

# Check if we have any races to process
if(nrow(men_races) == 0 && nrow(ladies_races) == 0) {
  log_info("No races found for either gender today. Exiting.")
  cat("No races found for either gender today:", format(current_date, "%Y-%m-%d"), "\n")
  quit(save = "no", status = 0)
}

# Read startlists
log_info("Reading startlists")
men_startlist <- if(file.exists("~/ski/elo/python/ski/polars/excel365/startlist_races_men.csv")) {
  read_prediction_csv("~/ski/elo/python/ski/polars/excel365/startlist_races_men.csv", 
           stringsAsFactors = FALSE)
} else {
  data.frame(Skier = character(0))
}

ladies_startlist <- if(file.exists("~/ski/elo/python/ski/polars/excel365/startlist_races_ladies.csv")) {
  read_prediction_csv("~/ski/elo/python/ski/polars/excel365/startlist_races_ladies.csv", 
           stringsAsFactors = FALSE)
} else {
  data.frame(Skier = character(0))
}

# Check if startlists are empty
if(nrow(men_startlist) == 0 && nrow(ladies_startlist) == 0) {
  log_info("Both startlists are empty. Exiting.")
  cat("No startlist data available for today's races. Exiting.\n")
  quit(save = "no", status = 0)
}
men_startlist$Sex = "M"
ladies_startlist$Sex = "L"

log_info(paste("Loaded", nrow(men_startlist), "men and", nrow(ladies_startlist), "ladies from startlists"))

# Calculate realistic participation probabilities using exponential decay
if(nrow(men_startlist) > 0) {
  # Read men's chronological data for probability calculation
  men_chrono_path <- "~/ski/elo/python/ski/polars/excel365/men_chrono_elevation.csv"
  if(file.exists(men_chrono_path)) {
    men_chrono <- read_prediction_csv(men_chrono_path, stringsAsFactors = FALSE) %>%
      mutate(Date = as.Date(Date))
    men_startlist <- calculate_participation_probabilities(men_startlist, men_chrono, men_races)
    log_info("Updated men's startlist with realistic participation probabilities")
  }
}

if(nrow(ladies_startlist) > 0) {
  # Read ladies' chronological data for probability calculation
  ladies_chrono_path <- "~/ski/elo/python/ski/polars/excel365/ladies_chrono_elevation.csv"
  if(file.exists(ladies_chrono_path)) {
    ladies_chrono <- read_prediction_csv(ladies_chrono_path, stringsAsFactors = FALSE) %>%
      mutate(Date = as.Date(Date))
    ladies_startlist <- calculate_participation_probabilities(ladies_startlist, ladies_chrono, ladies_races)
    log_info("Updated ladies' startlist with realistic participation probabilities")
  }
}

# Utility functions
get_points <- function(place, points_list) {
  if (place >= 1 && place <= length(points_list)) {
    return(points_list[place])
  }
  return(0)
}

# Data preprocessing function
preprocess_data <- function(df) {
  # Load races data to determine points systems for historical races
  races_file_preprocess <- if(TEST_MODE) {
    "~/ski/elo/python/ski/polars/excel365/test_races.csv"
  } else {
    "~/ski/elo/python/ski/polars/excel365/races.csv"
  }
  races_data <- read_prediction_csv(races_file_preprocess, stringsAsFactors = FALSE) %>%
    mutate(Date = mdy(Date))
  
  # Determine points system based on today's race
  current_date <- as.Date(format(Sys.time(), tz = "UTC"), "%Y-%m-%d")
  today_weekend <- races_data %>%
    filter(Date == current_date) %>%
    dplyr::slice(1)
  
  # Check if today's race is a stage race
  is_stage_today <- !is.na(today_weekend$Stage) && today_weekend$Stage == 1
  
  # Select the appropriate points system for ALL races
  global_points_system <- if(is_stage_today) {
    log_info("Using STAGE points system for today's races")
    stage_points
  } else {
    log_info("Using WORLD CUP points system for today's races") 
    wc_points
  }
  
  # First calculate points using historical data but with the GLOBAL points system
  df_with_points <- df %>%
    # Add points based on the global points system determined by today's races
    mutate(
      Points = mapply(function(place) {
        if (place >= 1 && place <= length(global_points_system)) {
          return(global_points_system[place])
        }
        return(0)
      }, Place)
    ) %>%
    # Sort
    arrange(Season, Race, Place)
  
  # Calculate weighted previous points separately for each race type/technique combination
  df_with_points <- df_with_points %>%
    # First, create a race type column that distinguishes between sprint and distance
    mutate(RaceType = ifelse(Distance == "Sprint", "Sprint", "Distance")) %>%
    # Group by ID and the broader race type category
    group_by(ID, RaceType, Technique) %>%
    arrange(Season, Race) %>%
    mutate(Prev_Points_Weighted = sapply(1:n(), function(j) {
      if (j == 1) return(0)
      start_index <- max(1, j - 5)
      num_races <- j - start_index
      weights <- seq(1, num_races)
      weighted.mean(Points[start_index:(j-1)], w = weights, na.rm = TRUE)
    })) %>%
    ungroup()
  
  # Check if Pelo columns exist, if not create them
  pelo_cols <- c("Distance_Pelo", "Distance_C_Pelo", "Distance_F_Pelo",
                 "Pelo", "Sprint_Pelo", "Sprint_C_Pelo", "Sprint_F_Pelo",
                 "Freestyle_Pelo", "Classic_Pelo")
  
  # Make sure these columns exist (create if missing)
  for (col in pelo_cols) {
    if (!col %in% names(df_with_points)) {
      log_info(paste("Creating missing column:", col))
      df_with_points[[col]] <- 0
    }
  }
  
  # Now apply other preprocessing steps and filter for recent data
  processed_df <- df_with_points %>%
    # Add period
    group_by(Season) %>%
    mutate(
      Num_Races = max(Race),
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
    # Filter relevant races and add cumulative points
    filter(
      Season >= max(Season-10),
      Event %in% c("World Cup", "Nordic Opening", "Tour de Ski", 
                   "Olympic Winter Games", "World Championship", 
                   "World Cup Final", "Ski Tour Canada")
    ) %>%
    group_by(ID, Season) %>%
    mutate(Cumulative_Points = cumsum(Points)) %>%
    ungroup() %>%
    # Handle NAs and calculate percentages
    group_by(Season, Race) %>%
    mutate(
      across(
        all_of(pelo_cols),
        ~replace_na_with_quartile(.x)
      )
    ) %>%
    # Calculate percentages for each Pelo column
    mutate(
      across(
        all_of(pelo_cols),
        ~{
          max_val <- max(.x, na.rm = TRUE)
          if (max_val == 0) return(rep(0, length(.x)))
          .x / max_val
        },
        .names = "{.col}_Pct"
      )
    ) %>%
    ungroup() %>%
    # Filter out team sprint and relay
    filter(!Distance %in% c("Ts", "Rel"))
  
  # Ensure all required Pelo_Pct columns exist
  pct_cols <- paste0(pelo_cols, "_Pct")
  for (col in pct_cols) {
    if (!col %in% names(processed_df)) {
      log_info(paste("Creating missing percentage column:", col))
      processed_df[[col]] <- 0
    }
  }
  
  return(processed_df)
}

# Function to prepare startlist data with ELO information
prepare_startlist_data <- function(startlist, race_df, pelo_col, gender) {

  log_info(paste("Preparing startlist data for", pelo_col))
  startlist$Sex <- ifelse(gender == "men", "M", "L")
 
  # Get all required Elo columns and their corresponding Pelo names
  elo_cols <- c("Distance_Elo", "Distance_C_Elo", "Distance_F_Elo",
                "Elo", "Sprint_Elo", "Sprint_C_Elo", "Sprint_F_Elo",
                "Freestyle_Elo", "Classic_Elo")

  pelo_cols <- c("Distance_Pelo", "Distance_C_Pelo", "Distance_F_Pelo",
                 "Pelo", "Sprint_Pelo", "Sprint_C_Pelo", "Sprint_F_Pelo",
                 "Freestyle_Pelo", "Classic_Pelo")

  # Keep essential columns from startlist including Elo columns (already from chrono_pred via Python)
  available_elo_cols <- intersect(elo_cols, names(startlist))
  log_info(paste("Using Elo columns from startlist:", paste(available_elo_cols, collapse=", ")))

  base_df <- startlist %>%
    dplyr::select(Skier, ID, Nation, Price, Sex, matches("^Race\\d+_Prob$"), any_of(elo_cols))

  # Filter out athletes with zero race probability at the very beginning
  race_prob_cols <- grep("^Race\\d+_Prob$", names(base_df), value = TRUE)
  if(length(race_prob_cols) > 0) {
    initial_count <- nrow(base_df)
    # Keep athletes who have > 0 in any race probability column
    base_df <- base_df %>%
      filter(if_any(all_of(race_prob_cols), ~ .x > 0))
    final_count <- nrow(base_df)
    log_info(paste("Filtered startlist from", initial_count, "to", final_count, "athletes with race probability > 0"))
  }

  # Get recent points for specific race type
  recent_points <- race_df %>%
    filter(Skier %in% base_df$Skier) %>%
    filter(
      if(grepl("^Sprint", pelo_col)) {
        Distance == "Sprint" & 
          Technique == substr(pelo_col, 8, 8)
      } else {
        Distance != "Sprint" & 
          (Technique == substr(pelo_col, 10, 10) | substr(pelo_col, 10, 10) == "")
      }
    ) %>%
    group_by(Skier) %>%
    arrange(Season, Race) %>%
    slice_tail(n = 5) %>%
    summarise(
      Prev_Points_Weighted = if(n() > 0) 
        weighted.mean(Points, w = seq_len(n()), na.rm = TRUE) 
      else 0
    )
  
  # Combine all data (Elos already in base_df from startlist, just add points)
  result_df <- base_df %>%
    left_join(recent_points, by = "Skier")
  
  # Ensure we have all the required Pelo_Pct columns for model prediction
  for(i in seq_along(pelo_cols)) {
    pelo_pct_col <- paste0(pelo_cols[i], "_Pct")
    if(!pelo_pct_col %in% names(result_df)) {
      log_info(paste("Creating missing Pelo Pct column:", pelo_pct_col))
      result_df[[pelo_pct_col]] <- replace_na_with_quartile(rep(NA, nrow(result_df)))  # Default to first quartile
    }
  }
  
  # Calculate max values for normalization using startlist data (like Alpine's approach)
  # This matches how training data is normalized (by race maximum)
  available_elo_cols <- intersect(names(result_df), elo_cols)
  
  # Calculate both Elo and Pelo percentages for available columns
  for(i in seq_along(elo_cols)) {
    elo_col <- elo_cols[i]
    pelo_col_i <- pelo_cols[i]
    
    # Check if column exists in startlist data
    if(elo_col %in% names(result_df)) {
      # Use maximum from current startlist (consistent with training normalization)
      max_val <- max(result_df[[elo_col]], na.rm = TRUE)
      
      # Only calculate if max value is not zero or NA
      if(!is.na(max_val) && max_val > 0) {
        # Calculate the percentage
        pct_value <- result_df[[elo_col]] / max_val
        
        # Assign to both Elo and Pelo percentage columns
        result_df[[paste0(elo_col, "_Pct")]] <- pct_value
        result_df[[paste0(pelo_col_i, "_Pct")]] <- pct_value
        
        log_info(paste("Calculated", elo_col, "percentage using startlist max:", max_val))
      } else {
        # Fallback to default middle value
        result_df[[paste0(elo_col, "_Pct")]] <- replace_na_with_quartile(rep(NA, nrow(result_df)))
        result_df[[paste0(pelo_col_i, "_Pct")]] <- replace_na_with_quartile(rep(NA, nrow(result_df)))
        log_info(paste("Using default 0.5 for", elo_col, "percentage (max value issue)"))
      }
    }
  }
  
  # Replace NAs with first quartile
  result_df <- result_df %>%
    mutate(
      across(
        ends_with("_Pct"),
        ~replace_na_with_quartile(.x)
      ),
      Prev_Points_Weighted = replace_na(Prev_Points_Weighted, 0)
    )
  
  return(result_df)
}

# Two-phase normalization helper function
# Phase A: Scale proportionally to target sum first
# Phase B: Cap at max_prob and redistribute excess iteratively
normalize_with_cap <- function(probs, target_sum, max_prob = 100, max_iterations = 100) {
  if (sum(probs, na.rm = TRUE) == 0) {
    return(rep(target_sum / length(probs), length(probs)))
  }

  # Phase A: Scale proportionally to target sum first (no capping)
  current_sum <- sum(probs, na.rm = TRUE)
  if (current_sum > 0) {
    probs <- probs * (target_sum / current_sum)
  }

  # Phase B: Cap at max_prob and redistribute excess (iterative)
  for (iter in 1:max_iterations) {
    above_cap <- probs > max_prob

    if (!any(above_cap, na.rm = TRUE)) {
      break
    }

    probs[above_cap] <- max_prob

    capped_total <- sum(above_cap) * max_prob
    remaining_target <- target_sum - capped_total
    uncapped_sum <- sum(probs[!above_cap], na.rm = TRUE)

    if (remaining_target <= 0) {
      probs[!above_cap] <- 0
      break
    }

    if (uncapped_sum <= 0) {
      n_uncapped <- sum(!above_cap)
      if (n_uncapped > 0) {
        probs[!above_cap] <- remaining_target / n_uncapped
      }
      break
    }

    scaling_factor <- remaining_target / uncapped_sum
    probs[!above_cap] <- probs[!above_cap] * scaling_factor
  }

  return(probs)
}

# Normalization function for position probabilities
normalize_position_probabilities <- function(predictions, position_thresholds, race_prob_col = NULL) {
  normalized <- predictions

  # Log initial sums before any modifications
  log_info("Position probability sums BEFORE normalization:")
  for(threshold in position_thresholds) {
    prob_col <- paste0("prob_top", threshold)
    if(prob_col %in% names(normalized)) {
      initial_sum <- sum(normalized[[prob_col]], na.rm = TRUE)
      log_info(sprintf("  %s: %.2f%% (target: %d%%)",
                       prob_col, initial_sum, 100 * threshold))
    }
  }

  # For each threshold, normalize probabilities using two-phase approach
  for(threshold in position_thresholds) {
    prob_col <- paste0("prob_top", threshold)

    if(prob_col %in% names(normalized)) {
      target_sum <- 100 * threshold

      # Apply two-phase normalization with cap
      normalized[[prob_col]] <- normalize_with_cap(normalized[[prob_col]], target_sum = target_sum, max_prob = 100)

      log_info(sprintf("  %s normalization complete (target: %.0f%%)", prob_col, target_sum))

      # Final check to ensure we're close to the target sum
      final_sum <- sum(normalized[[prob_col]], na.rm = TRUE)
      if(abs(final_sum - target_sum) > 1) {
        log_warn(sprintf("  %s sum after normalization: %.2f%% (target: %.2f%%)",
                         prob_col, final_sum, target_sum))
      }
    }
  }
  
  # APPLY MONOTONIC CONSTRAINTS: Ensure Win <= Podium <= Top5 <= Top10 <= Top30
  log_info("Applying monotonic constraints...")
  
  # Get available probability columns in ascending order
  prob_cols <- paste0("prob_top", sort(position_thresholds))
  prob_cols <- prob_cols[prob_cols %in% names(normalized)]
  
  # For each skier, ensure probabilities are monotonically non-decreasing
  for(i in 1:nrow(normalized)) {
    probs <- numeric(length(prob_cols))
    for(j in 1:length(prob_cols)) {
      probs[j] <- normalized[[prob_cols[j]]][i]
    }
    
    # Apply monotonic adjustment: each probability should be >= previous one
    for(j in 2:length(probs)) {
      if(probs[j] < probs[j-1]) {
        probs[j] <- probs[j-1]  # Set to previous value
      }
    }
    
    # Update the normalized dataframe
    for(j in 1:length(prob_cols)) {
      normalized[[prob_cols[j]]][i] <- probs[j]
    }
  }
  
  # RE-NORMALIZE after monotonic adjustment to maintain target sums
  log_info("Re-normalizing after monotonic constraints...")
  for(threshold in position_thresholds) {
    prob_col <- paste0("prob_top", threshold)

    if(prob_col %in% names(normalized)) {
      target_sum <- 100 * threshold
      normalized[[prob_col]] <- normalize_with_cap(normalized[[prob_col]], target_sum = target_sum, max_prob = 100)
    }
  }

  # FINAL MONOTONIC CONSTRAINT CHECK after re-normalization
  # This ensures no inversions were introduced by the re-normalization step
  log_info("Applying final monotonic constraints after re-normalization...")
  for(i in 1:nrow(normalized)) {
    probs <- numeric(length(prob_cols))
    for(j in 1:length(prob_cols)) {
      probs[j] <- normalized[[prob_cols[j]]][i]
    }

    # Apply monotonic adjustment: each probability should be >= previous one
    for(j in 2:length(probs)) {
      if(probs[j] < probs[j-1]) {
        probs[j] <- probs[j-1]  # Set to previous value
      }
    }

    # Update the normalized dataframe
    for(j in 1:length(prob_cols)) {
      normalized[[prob_cols[j]]][i] <- probs[j]
    }
  }

  # FINAL CAP AT START_PROB: No probability should exceed participation probability
  if(!is.null(race_prob_col) && race_prob_col %in% names(normalized)) {
    log_info("Applying final cap at start probability...")
    for(prob_col in prob_cols) {
      if(prob_col %in% names(normalized)) {
        # Cap each probability at the participant's start probability (converted to percentage)
        start_probs <- normalized[[race_prob_col]] * 100
        normalized[[prob_col]] <- pmin(normalized[[prob_col]], start_probs)
      }
    }
  }

  # Log final sums after all adjustments
  log_info("Position probability sums AFTER normalization and monotonic constraints:")
  for(threshold in position_thresholds) {
    prob_col <- paste0("prob_top", threshold)
    if(prob_col %in% names(normalized)) {
      final_sum <- sum(normalized[[prob_col]], na.rm = TRUE)
      log_info(sprintf("  %s: %.2f%% (target: %d%%)", 
                       prob_col, final_sum, 100 * threshold))
    }
  }
  
  return(normalized)
}

# Function to combine race predictions (points only)
combine_predictions <- function(race_dfs, startlist) {
  log_info("Combining race predictions")
  
  # Start with first race
  final_predictions <- race_dfs[[1]] %>%
    rename(
      Race1_Base = Base_Prediction,
      Race1_Altitude = altitude_adjustment,
      Race1_Period = period_adjustment,
      Race1_MS = ms_adjustment,
      Race1_Points = Final_Prediction,
      Race1_Safe = Safe_Prediction,
      Race1_Upside = Upside_Prediction,
      Race1_Volatility = prediction_volatility,
      Race1_Ratio = volatility_ratio,
      Race1_Confidence = confidence_factor,
      Race1_Probability = Race_Prob
    ) %>%
    left_join(
      startlist %>% dplyr::select(Skier, ID, Price, Sex),
      by = "Skier"
    )
  
  # Add remaining races dynamically
  if(length(race_dfs) > 1) {
    for(i in 2:length(race_dfs)) {
      log_info(paste("Adding race", i, "to combined predictions"))
      
      final_predictions <- final_predictions %>%
        left_join(
          race_dfs[[i]] %>%
            rename(
              !!paste0("Race", i, "_Base") := Base_Prediction,
              !!paste0("Race", i, "_Altitude") := altitude_adjustment,
              !!paste0("Race", i, "_Period") := period_adjustment,
              !!paste0("Race", i, "_MS") := ms_adjustment,
              !!paste0("Race", i, "_Points") := Final_Prediction,
              !!paste0("Race", i, "_Safe") := Safe_Prediction,
              !!paste0("Race", i, "_Upside") := Upside_Prediction,
              !!paste0("Race", i, "_Volatility") := prediction_volatility,
              !!paste0("Race", i, "_Ratio") := volatility_ratio,
              !!paste0("Race", i, "_Confidence") := confidence_factor,
              !!paste0("Race", i, "_Probability") := Race_Prob
            ) %>%
            dplyr::select(Skier, 
                          !!paste0("Race", i, "_Base"),
                          !!paste0("Race", i, "_Altitude"),
                          !!paste0("Race", i, "_Period"),
                          !!paste0("Race", i, "_MS"),
                          !!paste0("Race", i, "_Points"),
                          !!paste0("Race", i, "_Safe"),
                          !!paste0("Race", i, "_Upside"),
                          !!paste0("Race", i, "_Volatility"),
                          !!paste0("Race", i, "_Ratio"),
                          !!paste0("Race", i, "_Confidence"),
                          !!paste0("Race", i, "_Probability")),
          by = "Skier"
        )
    }
  }
  
  # Create expressions for summing columns dynamically
  sum_expr <- function(prefix, n_races) {
    syms <- paste0("Race", 1:n_races, "_", prefix)
    parse(text = paste(syms, collapse = " + "))
  }
  
  avg_expr <- function(prefix, n_races) {
    syms <- paste0("Race", 1:n_races, "_", prefix)
    parse(text = paste0("(", paste(syms, collapse = " + "), ")/", n_races))
  }
  
  # Calculate totals dynamically based on number of races
  log_info("Calculating totals")
  final_predictions <- final_predictions %>%
    mutate(
      # Sum all race predictions
      Total_Points = eval(sum_expr("Points", length(race_dfs))),
      Total_Altitude = eval(sum_expr("Altitude", length(race_dfs))),
      Total_Period = eval(sum_expr("Period", length(race_dfs))),
      Total_MS = eval(sum_expr("MS", length(race_dfs))),
      Total_Safe = eval(sum_expr("Safe", length(race_dfs))),
      Total_Upside = eval(sum_expr("Upside", length(race_dfs))),
      Avg_Volatility = eval(avg_expr("Volatility", length(race_dfs))),
      Avg_Confidence = eval(avg_expr("Confidence", length(race_dfs)))
    ) %>%
    arrange(desc(Total_Points))
  
  # Select columns dynamically based on number of races
  select_cols <- c("Skier", "ID", "Nation", "Price")
  for(i in 1:length(race_dfs)) {
    select_cols <- c(select_cols,
                     paste0("Race", i, "_Base"),
                     paste0("Race", i, "_Altitude"),
                     paste0("Race", i, "_Period"),
                     paste0("Race", i, "_MS"),
                     paste0("Race", i, "_Points"),
                     paste0("Race", i, "_Safe"),
                     paste0("Race", i, "_Upside"),
                     paste0("Race", i, "_Volatility"),
                     paste0("Race", i, "_Ratio"),
                     paste0("Race", i, "_Confidence"),
                     paste0("Race", i, "_Probability"))
  }
  select_cols <- c(select_cols,
                   "Total_Points", "Total_Safe", "Total_Upside",
                   "Total_Altitude", 
                   "Total_Period", "Total_MS",
                   "Avg_Volatility", "Avg_Confidence")
  
  return(final_predictions %>% dplyr::select(all_of(select_cols)))
}

# Function to create post predictions for blog
create_post_predictions <- function(final_predictions, n_races, gender=NULL) {
  # Select columns dynamically based on number of races
  select_cols <- c("Skier", "ID", "Nation")
  if("Sex" %in% names(final_predictions)) {
    select_cols <- c(select_cols, "Sex")
  }
  
  # Add race probability columns 
  for(i in 1:n_races) {
    race_prob_col <- paste0("Race", i, "_Probability")
    if(race_prob_col %in% names(final_predictions)) {
      select_cols <- c(select_cols, race_prob_col)
      log_info(paste("Including", race_prob_col, "in output"))
    } else {
      log_info(paste("Missing", race_prob_col, "in final_predictions"))
    }
  }
  
  for(i in 1:n_races) {
    select_cols <- c(select_cols, paste0("Race", i, "_Points"))
  }
  select_cols <- c(select_cols, "Total_Points")
  
  post_predictions <- final_predictions %>%
    dplyr::select(all_of(intersect(select_cols, names(.)))) %>%
    # Add Sex if not present
    mutate(
      Sex = if("Sex" %in% names(.)) {
        Sex
      } else {
        ifelse(gender == "men", "M", "L")
      }
    ) %>%
    # Make sure Sex is in the right position (after Nation)
    dplyr::select(Skier, ID, Nation, Sex, everything()) %>%
    # Arrange by total points
    arrange(desc(Total_Points))
  
  # Replace underscores with spaces in column names
  post_predictions <- post_predictions %>%
    rename_with(~ gsub("_", " ", .x), .cols = contains("_"))
  
  return(post_predictions)
}

# Function to format position probability results
format_position_results <- function(position_results, current_date, gender, races) {
  # Split by race and apply different column headers based on race distance
  race_list <- list()
  
  for(race_num in unique(position_results$Race)) {
    race_data <- position_results %>% filter(Race == race_num)
    
    # Determine if this is a sprint race
    is_sprint <- races$distance[race_num] == "Sprint"
    
    # Create appropriate column headers based on race type
    if(is_sprint) {
      # Sprint race: Win, Podium, Final, Semifinal, Quarterfinal
      # For sprints: thresholds are [1, 3, 6, 12, 30] so columns are prob_top6, prob_top12
      formatted_race <- race_data %>%
        dplyr::select(Skier, ID, Nation, Sex, Race,
                      Win = prob_top1, Podium = prob_top3, 
                      Final = prob_top6, Semifinal = prob_top12, 
                      Quarterfinal = prob_top30) %>%
        arrange(desc(Win))
    } else {
      # Distance race: Win, Podium, Top5, Top10, Top30
      # For distance: thresholds are [1, 3, 5, 10, 30] so columns are prob_top5, prob_top10
      formatted_race <- race_data %>%
        dplyr::select(Skier, ID, Nation, Sex, Race,
                      Win = prob_top1, Podium = prob_top3, 
                      Top5 = prob_top5, Top10 = prob_top10, 
                      Top30 = prob_top30) %>%
        arrange(desc(Win))
    }
    
    race_list[[race_num]] <- formatted_race
  }
  
  # Combine all races
  formatted_results <- bind_rows(race_list)
  
  today_folder <- format(current_date, "%Y%m%d")
  dir_path <- paste0("~/blog/daehl-e/content/post/cross-country/drafts/race-picks/", today_folder)
  
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE)
  }
  
  # Split by race
  races <- unique(formatted_results$Race)
  race_dfs <- list()
  
  for(race_num in races) {
    race_df <- formatted_results %>%
      filter(Race == race_num) %>%
      dplyr::select(-Race)
    
    sheet_name <- paste0(
      ifelse(gender == "men", "Men", "Ladies"),
      " Race ", race_num
    )
    
    race_dfs[[sheet_name]] <- race_df
  }
  
  # Save to Excel
  output_file <- file.path(
    dir_path,
    paste0(ifelse(gender == "men", "men", "ladies"), "_position_probabilities.xlsx")
  )
  
  write.xlsx(race_dfs, output_file)
  
  log_info(paste("Formatted position probabilities saved to", output_file))
  
  return(race_dfs)
}

# Enhanced predict_races function with position probabilities
predict_races <- function(gender) {
  # Load chronological data
  chrono_path <- ifelse(gender == "men", 
                        "~/ski/elo/python/ski/polars/excel365/men_chrono_elevation.csv",
                        "~/ski/elo/python/ski/polars/excel365/ladies_chrono_elevation.csv")
  
  # Get appropriate startlist and races
  startlist <- if(gender == "men") men_startlist else ladies_startlist
  races <- if(gender == "men") men_races else ladies_races
  
  # Skip if no startlist or no races
  if(nrow(startlist) == 0 || nrow(races) == 0) {
    log_info(paste("No", gender, "startlist or races found. Skipping."))
    return(NULL)
  }
  
  log_info(paste("Processing", gender, "data"))
  
  # Read chronos
  df <- read_prediction_csv(chrono_path, stringsAsFactors = FALSE) %>%
    mutate(Date = as.Date(Date)) %>%
    preprocess_data()
  
  # Initialize results lists
  race_dfs <- list()
  position_predictions <- list()
  
  # Define position thresholds (keeping consistent column names)
  position_thresholds <- c(1, 3, 5, 10, 30)  # Win, Podium, Top 5, Top 10, Top 30
  
  # Process each race
  for(i in 1:nrow(races)) {
    log_info(sprintf("Processing %s race %d: %s %s", gender, i, races$distance[i], races$technique[i]))
    
    # Override thresholds for Sprint races (but keep same column names for consistency)
    if(races$distance[i] == "Sprint") {
      position_thresholds <- c(1, 3, 6, 12, 30)  # Win, Podium, Final, Semifinal, Quarterfinal
    } else {
      position_thresholds <- c(1, 3, 5, 10, 30)   # Win, Podium, Top 5, Top 10, Top 30
    }
    
    race_info <- today_races %>%
      filter(Sex == ifelse(gender == "men", "M", "L")) %>%
      dplyr::slice(i)
    
    # Check if this is a stage race
    is_stage_race <- !is.null(race_info$Stage) && race_info$Stage == 1
    
    # Use the appropriate points system
    points_system <- if(is_stage_race) stage_points else wc_points
    
    log_info(paste("Using", if(is_stage_race) "stage points" else "World Cup points", "for this race"))
    
    # Filter base dataset for race type
    race_df <- df %>%
      {if(races$distance[i] == "Sprint") {
        if(races$technique[i] == "") {
          filter(., Distance == "Sprint")  # Don't filter by technique if it's empty
        } else {
          filter(., Distance == "Sprint", Technique == races$technique[i])
        }
      } else {
        if(races$technique[i] == "") {
          filter(., Distance != "Sprint")  # Don't filter by technique if it's empty
        } else {
          filter(., Distance != "Sprint", Technique == races$technique[i])
        }
      }}
    
    # Add altitude categories for historical data
    race_df <- race_df %>%
      mutate(
        AltitudeCategory = ifelse(Elevation >= 1300, 1, 0)
      )        
    
    # Get relevant Pelo column
    pelo_col <- case_when(
      races$distance[i] == "Sprint" & races$technique[i] == "C" ~ "Sprint_C_Pelo_Pct",
      races$distance[i] == "Sprint" & races$technique[i] == "F" ~ "Sprint_F_Pelo_Pct",
      races$distance[i] != "Sprint" & races$technique[i] == "C" ~ "Distance_C_Pelo_Pct",
      races$distance[i] != "Sprint" & races$technique[i] == "F" ~ "Distance_F_Pelo_Pct",
      races$distance[i] != "Sprint" & races$technique[i] == "" ~ "Distance_Pelo_Pct",
      races$distance[i] == "Sprint" & races$technique[i] == "" ~ "Sprint_Pelo_Pct",
      TRUE ~ "Pelo_Pct"
    )
    
    # Filter for top performers and add previous points
    race_df_75 <- race_df %>%
      filter(get(pelo_col) > 0.75) %>%
      group_by(ID) %>%
      arrange(Season, Race) %>%
      ungroup()
    
    # Feature selection and model fitting for points prediction
    response_variable <- "Points"
    explanatory_vars <- c("Prev_Points_Weighted", "Distance_Pelo_Pct", "Sprint_Pelo_Pct", 
                          "Sprint_C_Pelo_Pct", "Distance_F_Pelo_Pct", "Distance_C_Pelo_Pct", 
                          "Classic_Pelo_Pct", "Freestyle_Pelo_Pct", "Sprint_F_Pelo_Pct", "Pelo_Pct")
    
    # Apply quartile imputation to the selected explanatory variables
    for(var in explanatory_vars) {
      if(var %in% names(race_df_75)) {
        race_df_75[[var]] <- replace_na_with_quartile(race_df_75[[var]])
      }
    }
    
    # Create and fit model for points
    formula <- as.formula(paste(response_variable, "~", paste(explanatory_vars, collapse = " + ")))
    exhaustive_selection <- regsubsets(formula, data = race_df_75, nbest = 1, method = "exhaustive")
    summary_exhaustive <- summary(exhaustive_selection)
    best_bic_vars <- names(coef(exhaustive_selection, which.min(summary_exhaustive$bic)))
    smooth_terms <- paste("s(", best_bic_vars[-1], ")", collapse=" + ")
    gam_formula <- as.formula(paste("Points ~", smooth_terms))
    
    model <- gam(gam_formula, data = race_df_75)
    
    # Calculate adjustments for historical data step by step
    race_df_75 <- race_df_75 %>%
      arrange(Date) %>%
      group_by(Skier) %>%
      mutate(
        row_id = row_number()
      ) %>%
      ungroup() %>%
      # Step 1: Initial predictions
      mutate(
        Initial_Prediction = predict(model, newdata = .)
      ) %>%
      group_by(Skier) %>%
      mutate(
        Prediction_Diff = Points - Initial_Prediction
      ) %>%
      # Step 2: Calculate altitude p-values and effects
      mutate(
        altitude_p = purrr::map_dbl(row_id, function(r) {
          if(r <= 1) return(1)
          prior_alt_curr <- Prediction_Diff[AltitudeCategory == AltitudeCategory[r] & row_id < r]
          prior_alt_other <- Prediction_Diff[AltitudeCategory != AltitudeCategory[r] & row_id < r]
          if(length(prior_alt_curr) < 3 || length(prior_alt_other) < 3) return(1)
          tryCatch({
            t.test(prior_alt_curr, prior_alt_other)$p.value
          }, error = function(e) 1)
        }),
        altitude_correction = ifelse(altitude_p < 0.05,
                                     mean(Prediction_Diff[AltitudeCategory == AltitudeCategory], na.rm = TRUE),
                                     0)
      ) %>%
      # Step 3: Calculate course-adjusted predictions
      mutate(
        Course_Adjusted = Initial_Prediction + altitude_correction,
        Course_Diff = Points - Course_Adjusted
      ) %>%
      # Step 4: Calculate Period adjustments
      mutate(
        period_p = purrr::map_dbl(row_id, function(r) {
          if(r <= 1) return(1)
          prior_period_curr <- Course_Diff[Period == Period[r] & row_id < r]
          prior_period_other <- Course_Diff[Period != Period[r] & row_id < r]
          if(length(prior_period_curr) < 3 || length(prior_period_other) < 3) return(1)
          tryCatch({
            t.test(prior_period_curr, prior_period_other)$p.value
          }, error = function(e) 1)
        }),
        period_correction = ifelse(period_p < 0.05,
                                   mean(Course_Diff[Period == Period], na.rm = TRUE),
                                   0),
        Period_Adjusted = Course_Adjusted + period_correction,
        Period_Diff = Points - Period_Adjusted
      ) %>%
      # Step 5: Calculate Mass Start adjustments
      mutate(
        ms_p = purrr::map_dbl(row_id, function(r) {
          if(r <= 1) return(1)
          prior_ms_curr <- Period_Diff[MS == MS[r] & row_id < r]
          prior_ms_other <- Period_Diff[MS != MS[r] & row_id < r]
          if(length(prior_ms_curr) < 3 || length(prior_ms_other) < 3) return(1)
          tryCatch({
            t.test(prior_ms_curr, prior_ms_other)$p.value
          }, error = function(e) 1)
        }),
        ms_correction = ifelse(ms_p < 0.05,
                               mean(Period_Diff[MS == MS], na.rm = TRUE),
                               0),
      ) %>%
      ungroup()
    
    # NEW: Create position probability models
    position_models <- list()
    position_adjustments <- list()
    
    # Feature selection - use the same explanatory variables as the points model
    position_feature_vars <- explanatory_vars
    
    # Create models for each position threshold
    for(threshold in position_thresholds) {
      log_info(paste("Creating model for top", threshold, "positions"))
      
      # Create binary outcome variable for position threshold
      race_df$position_achieved <- race_df$Place <= threshold
      
      # Create formula for regsubsets
      pos_formula <- as.formula(paste("position_achieved ~", paste(position_feature_vars, collapse = " + ")))
      
      tryCatch({
        pos_selection <- regsubsets(pos_formula, data = race_df, nbest = 1, method = "exhaustive")
        pos_summary <- summary(pos_selection)
        pos_best_bic_vars <- names(coef(pos_selection, which.min(pos_summary$bic)))
        
        # Create smooth terms for GAM using best BIC variables (remove intercept)
        pos_smooth_terms <- paste("s(", pos_best_bic_vars[-1], ")", collapse=" + ")
        pos_gam_formula <- as.formula(paste("position_achieved ~", pos_smooth_terms))
        
        # Fit the position model with binomial family
        position_model <- gam(pos_gam_formula,
                              data = race_df,
                              family = binomial,
                              method = "REML")
        
        # Calculate Brier score for model evaluation
        predicted_probs <- predict(position_model, newdata = race_df, type = "response")
        brier_score <- mean((race_df$position_achieved - predicted_probs)^2, na.rm = TRUE)
        log_info(paste("Brier score for threshold", threshold, ":", round(brier_score, 4)))
        
        # Store the model
        position_models[[paste0("threshold_", threshold)]] <- position_model
        
        # Calculate adjustments for altitude, period, and mass start for this threshold
        position_df <- race_df %>%
          arrange(Date) %>%
          group_by(Skier) %>%
          mutate(
            row_id = row_number()
          ) %>%
          ungroup()
        
        # Add predictions separately (outside of mutate)
        position_df$initial_prob <- predict(position_model, newdata = position_df, type = "response")
        
        # Calculate adjustments
        position_df <- position_df %>%
          group_by(Skier) %>%
          mutate(
            prob_diff = as.numeric(position_achieved) - initial_prob,
            
            # Calculate altitude adjustments
            altitude_p = purrr::map_dbl(row_id, function(r) {
              if(r <= 1) return(1)
              prior_alt_curr <- prob_diff[AltitudeCategory == AltitudeCategory[r] & row_id < r]
              prior_alt_other <- prob_diff[AltitudeCategory != AltitudeCategory[r] & row_id < r]
              if(length(prior_alt_curr) < 3 || length(prior_alt_other) < 3) return(1)
              tryCatch({
                t.test(prior_alt_curr, prior_alt_other)$p.value
              }, error = function(e) 1)
            }),
            altitude_correction = ifelse(altitude_p < 0.05,
                                         mean(prob_diff[AltitudeCategory == AltitudeCategory], na.rm = TRUE),
                                         0),
            altitude_adjusted = pmin(pmax(initial_prob + altitude_correction, 0), 1),
            altitude_diff = as.numeric(position_achieved) - altitude_adjusted
          ) %>%
          # Calculate period adjustments
          mutate(
            period_p = purrr::map_dbl(row_id, function(r) {
              if(r <= 1) return(1)
              prior_period_curr <- altitude_diff[Period == Period[r] & row_id < r]
              prior_period_other <- altitude_diff[Period != Period[r] & row_id < r]
              if(length(prior_period_curr) < 3 || length(prior_period_other) < 3) return(1)
              tryCatch({
                t.test(prior_period_curr, prior_period_other)$p.value
              }, error = function(e) 1)
            }),
            period_correction = ifelse(period_p < 0.05,
                                       mean(altitude_diff[Period == Period], na.rm = TRUE),
                                       0),
            period_adjusted = pmin(pmax(altitude_adjusted + period_correction, 0), 1),
            period_diff = as.numeric(position_achieved) - period_adjusted
          ) %>%
          # Calculate mass start adjustments
          mutate(
            ms_p = purrr::map_dbl(row_id, function(r) {
              if(r <= 1) return(1)
              prior_ms_curr <- period_diff[MS == MS[r] & row_id < r]
              prior_ms_other <- period_diff[MS != MS[r] & row_id < r]
              if(length(prior_ms_curr) < 3 || length(prior_ms_other) < 3) return(1)
              tryCatch({
                t.test(prior_ms_curr, prior_ms_other)$p.value
              }, error = function(e) 1)
            }),
            ms_correction = ifelse(ms_p < 0.05,
                                   mean(period_diff[MS == MS], na.rm = TRUE),
                                   0)
          ) %>%
          ungroup()
        
        # Get final adjustments for each skier
        skier_pos_adjustments <- position_df %>%
          group_by(Skier) %>%
          summarise(
            altitude_effect = last(altitude_correction),
            period_effect = last(period_correction),
            ms_effect = last(ms_correction)
          )
        
        # Store adjustments for this threshold
        position_adjustments[[paste0("threshold_", threshold)]] <- skier_pos_adjustments
        
      }, error = function(e) {
        log_warn(paste("Error in position model for threshold", threshold, ":", e$message))
        
        # Create a simpler fallback model
        fallback_vars <- c("Prev_Points_Weighted", pelo_col)
        fallback_vars <- fallback_vars[fallback_vars %in% names(race_df)]
        
        if(length(fallback_vars) > 0) {
          fallback_terms <- paste("s(", fallback_vars, ")", collapse=" + ")
          fallback_formula <- as.formula(paste("position_achieved ~", fallback_terms))
          
          position_models[[paste0("threshold_", threshold)]] <- gam(
            fallback_formula,
            data = race_df,
            family = binomial,
            method = "REML"
          )
          
          # Create empty adjustments object
          empty_adjustments <- data.frame(Skier = unique(race_df$Skier))
          empty_adjustments$altitude_effect <- 0
          empty_adjustments$period_effect <- 0
          empty_adjustments$ms_effect <- 0
          position_adjustments[[paste0("threshold_", threshold)]] <- empty_adjustments
          
          log_info(paste("Created fallback model for threshold", threshold))
        }
      })
    }
    
    # Calculate volatility metrics using recent races
    race_df_75 <- race_df_75 %>%
      group_by(Skier) %>%
      arrange(Date) %>%
      mutate(
        # Create rolling window calculations for last 10 races
        recent_prediction_volatility = slider::slide_dbl(
          Points - Initial_Prediction,
          sd,
          .before = 9,
          .complete = FALSE
        ),
        
        recent_consistency_score = slider::slide_dbl(
          abs(Points - Initial_Prediction),
          mean,
          .before = 9,
          .complete = FALSE
        ),
        
        recent_upside_potential = slider::slide_dbl(
          Points - Initial_Prediction,
          ~quantile(.x, 0.9, na.rm = TRUE),
          .before = 9,
          .complete = FALSE
        ),
        
        recent_downside_risk = slider::slide_dbl(
          Points - Initial_Prediction,
          ~quantile(.x, 0.1, na.rm = TRUE),
          .before = 9,
          .complete = FALSE
        )
      ) %>%
      mutate(
        recent_volatility_ratio = recent_upside_potential / abs(recent_downside_risk)
      ) %>%
      ungroup()
    
    # Get final adjustments for each skier
    skier_adjustments <- race_df_75 %>%
      group_by(Skier) %>%
      summarise(
        altitude_effect = last(altitude_correction),
        period_effect = last(period_correction),
        ms_effect = last(ms_correction),
        
        # Recent volatility metrics
        prediction_volatility = last(recent_prediction_volatility),
        consistency_score = last(recent_consistency_score),
        upside_potential = last(recent_upside_potential),
        downside_risk = last(recent_downside_risk),
        volatility_ratio = last(recent_volatility_ratio),
        
        # Add number of recent races for confidence
        n_recent_races = sum(!is.na(tail(Points, 10)))
      )
    
    # Prepare startlist data
    startlist_prepared <- prepare_startlist_data(startlist, race_df, pelo_col, gender)

    # Keep all athletes for predictions - filtering happens at the end like Alpine
    
    # NEW: Make position probability predictions with adjustments  
    # (startlist already filtered to racing athletes in prepare_startlist_data)
    position_preds <- data.frame(
      Skier = startlist_prepared$Skier,
      ID = startlist_prepared$ID,
      Nation = startlist_prepared$Nation,
      Sex = startlist_prepared$Sex,
      Race = i
    )
    
    # Add race probability column to position_preds
    race_prob_col <- paste0("Race", i, "_Prob")
    if(race_prob_col %in% names(startlist_prepared)) {
      position_preds[[race_prob_col]] <- startlist_prepared[[race_prob_col]]
    }
    
    # Make predictions for each threshold
    for(threshold in position_thresholds) {
      model_name <- paste0("threshold_", threshold)
      adj_name <- paste0("threshold_", threshold)
      prob_col <- paste0("prob_top", threshold)
      
      if(model_name %in% names(position_models)) {
        tryCatch({
          # Get the model
          pos_model <- position_models[[model_name]]
          
          # Check what variables the model actually needs
          model_vars <- names(pos_model$var.summary)
          
          # Create a clean subset of prediction data with only required variables
          prediction_subset <- startlist_prepared
          
          # Ensure all required variables exist
          for(var in model_vars) {
            if(!(var %in% names(prediction_subset))) {
              log_warn(paste("Missing required variable:", var, "- adding with default values"))
              prediction_subset[[var]] <- 0
            } else {
              # Handle NAs
              if(any(is.na(prediction_subset[[var]]))) {
                if(is.numeric(prediction_subset[[var]])) {
                  prediction_subset[[var]] <- replace_na_with_quartile(prediction_subset[[var]])
                }
              }
            }
          }
          
          # Make predictions
          base_predictions <- mgcv::predict.gam(pos_model, newdata = prediction_subset, type = "response")
          
          # Store predictions
          position_preds[[paste0(prob_col, "_base")]] <- base_predictions
          
          # Apply adjustments if available
          if(adj_name %in% names(position_adjustments)) {
            # Get adjustments
            pos_adj <- position_adjustments[[adj_name]]
            
            # Join with predictions
            position_preds <- position_preds %>%
              left_join(pos_adj, by = "Skier") %>%
              mutate(
                # Replace NAs with zeros
                altitude_effect = replace_na(altitude_effect, 0),
                period_effect = replace_na(period_effect, 0),
                ms_effect = replace_na(ms_effect, 0),
                
                # Apply adjustments
                altitude_adjustment = altitude_effect,
                period_adjustment = period_effect,
                ms_adjustment = ms_effect,
                
                # Calculate adjusted probabilities
                adjusted_prob = get(paste0(prob_col, "_base")) + 
                  altitude_adjustment + period_adjustment + ms_adjustment,
                
                # Ensure probabilities are between 0 and 1
                adjusted_prob = pmin(pmax(adjusted_prob, 0), 1)
              )
            
            # Use adjusted probability as final
            position_preds[[prob_col]] <- position_preds$adjusted_prob
            
            # Clean up temporary columns
            position_preds <- position_preds %>%
              dplyr::select(-altitude_effect, -period_effect, -ms_effect,
                            -altitude_adjustment, -period_adjustment, -ms_adjustment, -adjusted_prob)
          } else {
            # Use base prediction if no adjustments
            position_preds[[prob_col]] <- position_preds[[paste0(prob_col, "_base")]]
          }
          
          # Clean up base prediction column
          position_preds <- position_preds %>%
            dplyr::select(-paste0(prob_col, "_base"))

          # Apply race participation probability weighting to position probabilities
          if(paste0("Race", i, "_Prob") %in% names(startlist_prepared)) {
            race_prob <- startlist_prepared[[paste0("Race", i, "_Prob")]] / 100  # Convert to decimal
            position_preds[[prob_col]] <- position_preds[[prob_col]] * race_prob
            log_info(paste("Applied race participation probability weighting to", prob_col))
          }
          
          # Convert to percentage and round
          position_preds[[prob_col]] <- round(position_preds[[prob_col]] * 100, 1)
          
          log_info(paste("Made predictions with adjustments for position threshold", threshold))
          
        }, error = function(e) {
          log_warn(paste("Complete failure for threshold", threshold, ":", e$message))
          # Set a reasonable default based on threshold
          position_preds[[prob_col]] <- rep(threshold, nrow(position_preds))
        })
      } else {
        log_warn(paste("No model found for threshold", threshold))
        position_preds[[prob_col]] <- NA
      }
    }
    
    # Normalize position probabilities to ensure they sum to the correct totals
    position_preds <- normalize_position_probabilities(position_preds, position_thresholds, race_prob_col)
    
    # Store position predictions for this race
    position_predictions[[i]] <- position_preds

    # Prepare startlist points predictions (original functionality)
    race_dfs[[i]] <- startlist_prepared %>%
      mutate(
        Base_Prediction = predict(model, newdata = .),
        # Preserve race probability before any joins that might affect column access
        Race_Prob_Raw = if(paste0("Race", i, "_Prob") %in% names(.)) {
          get(paste0("Race", i, "_Prob"))
        } else {
          100.0  # Default to 100% if missing
        }
      ) %>%
      left_join(skier_adjustments, by = "Skier") %>%
      mutate(
        # Regular adjustments
        altitude_effect = replace_na(altitude_effect, 0),
        period_effect = replace_na(period_effect, 0),
        ms_effect = replace_na(ms_effect, 0),
        
        # Volatility metrics
        prediction_volatility = replace_na(prediction_volatility, 0),
        consistency_score = replace_na(consistency_score, 0),
        upside_potential = replace_na(upside_potential, 0),
        downside_risk = replace_na(downside_risk, 0),
        volatility_ratio = replace_na(volatility_ratio, 1),
        n_recent_races = replace_na(n_recent_races, 0),
        
        # Adjustments
        altitude_adjustment = altitude_effect,
        period_adjustment = period_effect,
        ms_adjustment = ms_effect,
        
        # Base prediction and adjustments
        Predicted_Points = Base_Prediction + altitude_adjustment + 
          period_adjustment + ms_adjustment,
        Predicted_Points = pmax(pmin(Predicted_Points, 100), 0),
        
        # Apply race participation probability weighting
        Race_Prob = Race_Prob_Raw / 100,  # Convert percentage to decimal
        Race_Prob = pmax(pmin(Race_Prob, 1.0), 0.0),  # Ensure between 0 and 1
        
        # Final prediction weighted by participation probability
        Final_Prediction = Predicted_Points * Race_Prob,
        
        # Different scoring scenarios
        confidence_factor = pmin(n_recent_races / 10, 1),
        scaled_upside_potential = upside_potential * (Predicted_Points/100),
        scaled_downside_potential = downside_risk * (Predicted_Points/100),
        
        # Safe prediction (downside) - also weighted by participation probability
        Safe_Prediction_Base = pmax(
          Predicted_Points - (abs(scaled_downside_potential) * volatility_ratio * confidence_factor), 
          0
        ),
        Safe_Prediction = Safe_Prediction_Base * Race_Prob,
        
        # Upside prediction - also weighted by participation probability
        Upside_Prediction_Base = pmin(
          Predicted_Points + (scaled_upside_potential * volatility_ratio * confidence_factor), 
          100
        ),
        Upside_Prediction = Upside_Prediction_Base * Race_Prob
      ) %>%
      dplyr::select(Skier, Nation, 
                    Base_Prediction, altitude_adjustment, 
                    period_adjustment, ms_adjustment,
                    Race_Prob, prediction_volatility, volatility_ratio, confidence_factor,
                    Predicted_Points, Safe_Prediction_Base, Upside_Prediction_Base,
                    Final_Prediction, Safe_Prediction, Upside_Prediction,
                    matches("^Race\\d+_Prob$"))  # Include original race probability columns

    # Apply pursuit handling if needed
    if(races$Pursuit[i] == 1) {
      # Get startlist points
      startlist_points <- startlist %>%
        mutate(
          # Use the appropriate points system based on the Stage flag
          startlist_points = case_when(
            row_number() <= length(if(is_stage_race) stage_points else wc_points) ~ 
              (if(is_stage_race) stage_points else wc_points)[row_number()],
            TRUE ~ 0
          )
        ) %>%
        dplyr::select(Skier, startlist_points)
      
      # Apply pursuit logic - average predicted points with startlist points, then apply race probability
      race_dfs[[i]] <- race_dfs[[i]] %>%
        left_join(startlist_points, by = "Skier") %>%
        mutate(
          startlist_points = replace_na(startlist_points, 0),
          # Weighted average of predicted points and startlist points, then apply race probability
          Final_Prediction = ((Predicted_Points + startlist_points) / 2) * Race_Prob,
          Safe_Prediction = ((Safe_Prediction_Base + startlist_points) / 2) * Race_Prob,
          Upside_Prediction = ((Upside_Prediction_Base + startlist_points) / 2) * Race_Prob
        ) %>%
        dplyr::select(-startlist_points)
      
      log_info(paste("Applied pursuit logic to race", i))
    }
  }
  
  # Get number of races from races dataframe
  n_races <- nrow(races)
  
  # Debug: Log startlist columns before combining
  log_info(paste("Startlist columns before combining:", paste(names(startlist), collapse=", ")))
  
  # Combine all race predictions
  final_predictions <- combine_predictions(race_dfs, startlist)
  
  # Debug: Log final_predictions columns after combining
  log_info(paste("Final predictions columns:", paste(names(final_predictions), collapse=", ")))
  
  log_info(paste("Final predictions calculated for", gender))
  
  # Create post predictions for blog
  post_predictions <- create_post_predictions(final_predictions, n_races, gender)
  
  # Filter out athletes with zero race probability at the end (Alpine approach)
  if("Race1 Prob" %in% names(post_predictions)) {
    initial_count <- nrow(post_predictions)
    post_predictions <- post_predictions %>% 
      filter(`Race1 Prob` > 0)
    final_count <- nrow(post_predictions)
    log_info(paste("Final filtering: reduced from", initial_count, "to", final_count, "athletes with non-zero race probability"))
  }
  
  # NEW: Combine all position predictions into one dataframe
  all_position_predictions <- bind_rows(position_predictions)
  
  # Filter position predictions to match filtered athletes (Alpine approach)
  if(exists("final_count") && final_count < initial_count) {
    active_skiers <- post_predictions$Skier
    all_position_predictions <- all_position_predictions %>%
      filter(Skier %in% active_skiers)
    log_info(paste("Filtered position predictions to", length(unique(all_position_predictions$Skier)), "active athletes"))
  }
  
  # NEW: Create formatted position probabilities
  formatted_position_results <- format_position_results(all_position_predictions, current_date, gender, races)
  
  # Create folder path based on today's date
  today_folder <- format(current_date, "%Y%m%d")
  dir_path <- paste0("~/blog/daehl-e/content/post/cross-country/drafts/race-picks/", today_folder)
  
  # Create directory if it doesn't exist
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE)
  }
  
  # Save predictions to Excel
  file_path <- file.path(dir_path, paste0(ifelse(gender == "men", "men", "ladies"), ".xlsx"))
  write.xlsx(post_predictions, file = file_path)
  
  log_info(paste("Saved", gender, "race day predictions to", file_path))
  
  # Return both points and position predictions
  return(list(
    full_predictions = final_predictions,
    post_predictions = post_predictions,
    position_predictions = all_position_predictions,
    formatted_position_results = formatted_position_results
  ))
}

# Function to create top contenders summary
create_top_contenders_summary <- function(men_results, ladies_results) {
  today_folder <- format(current_date, "%Y%m%d")
  dir_path <- paste0("~/blog/daehl-e/content/post/cross-country/drafts/race-picks/", today_folder)
  
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE)
  }
  
  top_contenders <- list()
  
  # Process men's results if available
  if(!is.null(men_results) && !is.null(men_results$position_predictions)) {
    men_positions <- men_results$position_predictions
    men_races <- unique(men_positions$Race)
    
    for(race_num in men_races) {
      race_df <- men_positions %>%
        filter(Race == race_num)
      
      # Top 5 for win probability
      win_contenders <- race_df %>%
        arrange(desc(prob_top1)) %>%
        head(5) %>%
        dplyr::select(Skier, Nation, prob_top1) %>%
        rename(`Win%` = prob_top1)
      
      top_contenders[[paste0("Men Race ", race_num, " - Win")]] <- win_contenders
      
      # Top 5 for podium probability
      podium_contenders <- race_df %>%
        arrange(desc(prob_top3)) %>%
        head(5) %>%
        dplyr::select(Skier, Nation, prob_top3) %>%
        rename(`Podium%` = prob_top3)
      
      top_contenders[[paste0("Men Race ", race_num, " - Podium")]] <- podium_contenders
    }
  }
  
  # Process ladies' results if available
  if(!is.null(ladies_results) && !is.null(ladies_results$position_predictions)) {
    ladies_positions <- ladies_results$position_predictions
    ladies_races <- unique(ladies_positions$Race)
    
    for(race_num in ladies_races) {
      race_df <- ladies_positions %>%
        filter(Race == race_num)
      
      # Top 5 for win probability
      win_contenders <- race_df %>%
        arrange(desc(prob_top1)) %>%
        head(5) %>%
        dplyr::select(Skier, Nation, prob_top1) %>%
        rename(`Win%` = prob_top1)
      
      top_contenders[[paste0("Ladies Race ", race_num, " - Win")]] <- win_contenders
      
      # Top 5 for podium probability
      podium_contenders <- race_df %>%
        arrange(desc(prob_top3)) %>%
        head(5) %>%
        dplyr::select(Skier, Nation, prob_top3) %>%
        rename(`Podium%` = prob_top3)
      
      top_contenders[[paste0("Ladies Race ", race_num, " - Podium")]] <- podium_contenders
    }
  }
  
  if(length(top_contenders) > 0) {
    output_file <- file.path(dir_path, "top_contenders.xlsx")
    write.xlsx(top_contenders, output_file)
    
    log_info(paste("Top contenders summary saved to", output_file))
  }
  
  return(top_contenders)
}

# Run the enhanced race day predictions workflow
run_race_day_predictions <- function() {
  log_info("Running enhanced race day predictions workflow")
  
  results <- list()
  
  # Run for men if we have men's races
  if(nrow(men_races) > 0 && nrow(men_startlist) > 0) {
    log_info("Processing men's race day predictions")
    results$men <- predict_races("men")
  } else {
    log_info("No men's races or startlist for today")
    results$men <- NULL
  }
  
  # Run for ladies if we have ladies' races
  if(nrow(ladies_races) > 0 && nrow(ladies_startlist) > 0) {
    log_info("Processing ladies' race day predictions")
    results$ladies <- predict_races("ladies")
  } else {
    log_info("No ladies' races or startlist for today")
    results$ladies <- NULL
  }
  
  # Create top contenders summary
  if(!is.null(results$men) || !is.null(results$ladies)) {
    log_info("Creating top contenders summary")
    results$top_contenders <- create_top_contenders_summary(results$men, results$ladies)
  }
  
  # Display summary
  log_info("Enhanced race day prediction workflow complete")
  
  # Display points summary
  if(!is.null(results$men)) {
    cat("\nMen's Race Day Points Predictions Summary:\n")
    cat("Top 5 predicted performers:\n")
    print(results$men$post_predictions %>% head(5) %>% dplyr::select(Skier, Nation, `Total Points`))
    
    # Display position probabilities summary
    if(!is.null(results$men$position_predictions)) {
      cat("\nMen's Position Probabilities Summary (Race 1):\n")
      cat("Top 3 win contenders:\n")
      win_summary_data <- results$men$position_predictions %>%
        filter(Race == 1) %>%
        arrange(desc(prob_top1)) %>%
        head(3)
      
      # Select columns based on what's available
      if("prob_top5" %in% names(win_summary_data)) {
        win_summary <- win_summary_data %>% dplyr::select(Skier, Nation, Win = prob_top1, Podium = prob_top3, Top5 = prob_top5)
      } else {
        win_summary <- win_summary_data %>% dplyr::select(Skier, Nation, Win = prob_top1, Podium = prob_top3, Top6 = prob_top6)
      }
      print(win_summary)
    }
  }
  
  if(!is.null(results$ladies)) {
    cat("\nLadies' Race Day Points Predictions Summary:\n")
    cat("Top 5 predicted performers:\n")
    print(results$ladies$post_predictions %>% head(5) %>% dplyr::select(Skier, Nation, `Total Points`))
    
    # Display position probabilities summary
    if(!is.null(results$ladies$position_predictions)) {
      cat("\nLadies' Position Probabilities Summary (Race 1):\n")
      cat("Top 3 win contenders:\n")
      win_summary_data <- results$ladies$position_predictions %>%
        filter(Race == 1) %>%
        arrange(desc(prob_top1)) %>%
        head(3)
      
      # Select columns based on what's available
      if("prob_top5" %in% names(win_summary_data)) {
        win_summary <- win_summary_data %>% dplyr::select(Skier, Nation, Win = prob_top1, Podium = prob_top3, Top5 = prob_top5)
      } else {
        win_summary <- win_summary_data %>% dplyr::select(Skier, Nation, Win = prob_top1, Podium = prob_top3, Top6 = prob_top6)
      }
      print(win_summary)
    }
  }
  
  # Display file locations
  today_folder <- format(current_date, "%Y%m%d")
  output_dir <- paste0("~/blog/daehl-e/content/post/cross-country/drafts/race-picks/", today_folder)
  cat("\nFiles saved to:", output_dir, "\n")
  
  # List saved files
  if(dir.exists(output_dir)) {
    saved_files <- list.files(output_dir, full.names = FALSE)
    if(length(saved_files) > 0) {
      cat("Saved files:\n")
      for(file in saved_files) {
        cat("  -", file, "\n")
      }
    }
  }
  
  return(results)
}

# Function to display detailed position probability analysis
display_position_analysis <- function(results) {
  if(is.null(results)) {
    cat("No results to analyze.\n")
    return()
  }
  
  cat("\n=== DETAILED POSITION PROBABILITY ANALYSIS ===\n")
  
  # Analyze men's results
  if(!is.null(results$men) && !is.null(results$men$position_predictions)) {
    cat("\n--- MEN'S POSITION ANALYSIS ---\n")
    
    men_pos <- results$men$position_predictions
    races <- unique(men_pos$Race)
    
    for(race_num in races) {
      cat(paste("\nRace", race_num, "Analysis:\n"))
      race_data <- men_pos %>% filter(Race == race_num)
      
      # Win probability analysis
      cat("Win Probability Distribution:\n")
      win_stats <- race_data %>%
        summarise(
          total_prob = sum(prob_top1, na.rm = TRUE),
          mean_prob = mean(prob_top1, na.rm = TRUE),
          max_prob = max(prob_top1, na.rm = TRUE),
          top_skier = Skier[which.max(prob_top1)]
        )
      cat(sprintf("  Total probability: %.1f%% (should be 100%%)\n", win_stats$total_prob))
      cat(sprintf("  Average probability: %.1f%%\n", win_stats$mean_prob))
      cat(sprintf("  Highest probability: %.1f%% (%s)\n", win_stats$max_prob, win_stats$top_skier))
      
      # Podium probability analysis
      cat("Podium Probability Distribution:\n")
      podium_stats <- race_data %>%
        summarise(
          total_prob = sum(prob_top3, na.rm = TRUE),
          mean_prob = mean(prob_top3, na.rm = TRUE),
          over_50 = sum(prob_top3 > 50, na.rm = TRUE)
        )
      cat(sprintf("  Total probability: %.1f%% (should be 300%%)\n", podium_stats$total_prob))
      cat(sprintf("  Average probability: %.1f%%\n", podium_stats$mean_prob))
      cat(sprintf("  Skiers with >50%% podium chance: %d\n", podium_stats$over_50))
      
      # Top contenders
      cat("Top 5 Win Contenders:\n")
      top_contenders <- race_data %>%
        arrange(desc(prob_top1)) %>%
        head(5) %>%
        {if("prob_top5" %in% names(.)) dplyr::select(., Skier, Nation, prob_top1, prob_top3, prob_top5) else dplyr::select(., Skier, Nation, prob_top1, prob_top3, prob_top6)}
      print(top_contenders)
    }
  }
  
  # Analyze ladies' results
  if(!is.null(results$ladies) && !is.null(results$ladies$position_predictions)) {
    cat("\n--- LADIES' POSITION ANALYSIS ---\n")
    
    ladies_pos <- results$ladies$position_predictions
    races <- unique(ladies_pos$Race)
    
    for(race_num in races) {
      cat(paste("\nRace", race_num, "Analysis:\n"))
      race_data <- ladies_pos %>% filter(Race == race_num)
      
      # Win probability analysis
      cat("Win Probability Distribution:\n")
      win_stats <- race_data %>%
        summarise(
          total_prob = sum(prob_top1, na.rm = TRUE),
          mean_prob = mean(prob_top1, na.rm = TRUE),
          max_prob = max(prob_top1, na.rm = TRUE),
          top_skier = Skier[which.max(prob_top1)]
        )
      cat(sprintf("  Total probability: %.1f%% (should be 100%%)\n", win_stats$total_prob))
      cat(sprintf("  Average probability: %.1f%%\n", win_stats$mean_prob))
      cat(sprintf("  Highest probability: %.1f%% (%s)\n", win_stats$max_prob, win_stats$top_skier))
      
      # Podium probability analysis
      cat("Podium Probability Distribution:\n")
      podium_stats <- race_data %>%
        summarise(
          total_prob = sum(prob_top3, na.rm = TRUE),
          mean_prob = mean(prob_top3, na.rm = TRUE),
          over_50 = sum(prob_top3 > 50, na.rm = TRUE)
        )
      cat(sprintf("  Total probability: %.1f%% (should be 300%%)\n", podium_stats$total_prob))
      cat(sprintf("  Average probability: %.1f%%\n", podium_stats$mean_prob))
      cat(sprintf("  Skiers with >50%% podium chance: %d\n", podium_stats$over_50))
      
      # Top contenders
      cat("Top 5 Win Contenders:\n")
      top_contenders <- race_data %>%
        arrange(desc(prob_top1)) %>%
        head(5) %>%
        {if("prob_top5" %in% names(.)) dplyr::select(., Skier, Nation, prob_top1, prob_top3, prob_top5) else dplyr::select(., Skier, Nation, prob_top1, prob_top3, prob_top6)}
      print(top_contenders)
    }
  }
}

# Function to validate probability distributions
validate_probabilities <- function(results) {
  cat("\n=== PROBABILITY VALIDATION ===\n")
  
  validation_results <- list()
  
  # Validate men's probabilities
  if(!is.null(results$men) && !is.null(results$men$position_predictions)) {
    cat("\nMen's Probability Validation:\n")
    
    men_pos <- results$men$position_predictions
    races <- unique(men_pos$Race)
    
    for(race_num in races) {
      race_data <- men_pos %>% filter(Race == race_num)
      
      cat(paste("Race", race_num, ":\n"))
      
      # Check each threshold
      thresholds <- c(1, 3, 5, 10, 30)
      for(threshold in thresholds) {
        prob_col <- paste0("prob_top", threshold)
        if(prob_col %in% names(race_data)) {
          total_prob <- sum(race_data[[prob_col]], na.rm = TRUE)
          expected_prob <- 100 * threshold
          difference <- abs(total_prob - expected_prob)
          
          status <- if(difference <= 1) "✓ GOOD" else if(difference <= 5) "⚠ WARNING" else "✗ ERROR"
          
          cat(sprintf("  Top %d: %.1f%% (expected: %.0f%%) %s\n", 
                      threshold, total_prob, expected_prob, status))
          
          # Store validation result
          validation_results[[paste0("men_race", race_num, "_top", threshold)]] <- list(
            actual = total_prob,
            expected = expected_prob,
            difference = difference,
            status = status
          )
        }
      }
    }
  }
  
  # Validate ladies' probabilities
  if(!is.null(results$ladies) && !is.null(results$ladies$position_predictions)) {
    cat("\nLadies' Probability Validation:\n")
    
    ladies_pos <- results$ladies$position_predictions
    races <- unique(ladies_pos$Race)
    
    for(race_num in races) {
      race_data <- ladies_pos %>% filter(Race == race_num)
      
      cat(paste("Race", race_num, ":\n"))
      
      # Check each threshold
      thresholds <- c(1, 3, 5, 10, 30)
      for(threshold in thresholds) {
        prob_col <- paste0("prob_top", threshold)
        if(prob_col %in% names(race_data)) {
          total_prob <- sum(race_data[[prob_col]], na.rm = TRUE)
          expected_prob <- 100 * threshold
          difference <- abs(total_prob - expected_prob)
          
          status <- if(difference <= 1) "✓ GOOD" else if(difference <= 5) "⚠ WARNING" else "✗ ERROR"
          
          cat(sprintf("  Top %d: %.1f%% (expected: %.0f%%) %s\n", 
                      threshold, total_prob, expected_prob, status))
          
          # Store validation result
          validation_results[[paste0("ladies_race", race_num, "_top", threshold)]] <- list(
            actual = total_prob,
            expected = expected_prob,
            difference = difference,
            status = status
          )
        }
      }
    }
  }
  
  return(validation_results)
}

# Main execution
log_info("Starting enhanced race day predictions workflow")
race_day_results <- run_race_day_predictions()

# Display detailed analysis
display_position_analysis(race_day_results)

# Validate probabilities
validation_results <- validate_probabilities(race_day_results)

log_info("Enhanced race day predictions complete")

# Final summary
cat("\n=== FINAL SUMMARY ===\n")
cat("Enhanced race day predictions completed successfully.\n")
cat("Generated both points predictions and position probabilities.\n")

if(!is.null(race_day_results$men)) {
  cat("✓ Men's predictions generated\n")
}
if(!is.null(race_day_results$ladies)) {
  cat("✓ Ladies' predictions generated\n")
}
if(!is.null(race_day_results$top_contenders)) {
  cat("✓ Top contenders summary created\n")
}

today_folder <- format(current_date, "%Y%m%d")
output_dir <- paste0("~/blog/daehl-e/content/post/cross-country/drafts/race-picks/", today_folder)
cat("\nAll files saved to:", output_dir, "\n")
cat("Ready for blog publication!\n")