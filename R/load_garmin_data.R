#' Load all Garmin activity data from CSV files
#'
#' This function reads all Garmin activity CSV files from the specified data
#' directory. Note that any duplicate activities will be removed, and the data
#' will be filtered by the specified activity type. The function returns a data
#' frame of activity data. Any activities over 99 km will be assumed to be in
#' metres and converted to km. Any missing Avg.HR values will be replaced with
#' the average of the available Avg.HR values.
#'
#' @param activity character string of activity type to use as a filter. This
#'   string is used to grep the Activity.Type column in the CSV files. Default
#'   is "Running".
#' @param datadir character string of folder name where CSV files are stored
#' @param minimal logical indicating whether to load minimal columns (default is
#'   TRUE)
#' @param exact logical indicating whether to match activity type exactly
#'   (default is FALSE)
#'
#' @returns data frame of activity data
#' @export

load_garmin_data <- function(activity = "Running",
                             datadir = "Data",
                             exact = FALSE,
                             minimal = TRUE) {

  Activity.Type <- Title <- Distance <- Time <- NULL
  Cumulative.Distance <- Difference <- Week <- Total.Distance <- Avg.HR <- NULL

  # read all CSV files in datadir folder
  all_files <- list.files(datadir, pattern = "\\.csv$", full.names = TRUE)
  # check that we have a list of CSV files and exit if not
  if (length(all_files) == 0) {
    stop(paste0("No CSV files found in folder '", datadir,
                "'. Please download from Garmin Connect and place them there."))
  }
  # read all CSV files into a single data frame
  # and handle files with differing columns
  # this is the minimal set of data that we need (HR is only needed for TSS)
  if(minimal) {
    cols_needed <- c(
      "Activity.Type", "Date", "Title", "Distance", "Time", "Avg.HR")
    dfs <- lapply(all_files, function(f) {
      df <- read.csv(f, stringsAsFactors = FALSE)
      missing <- setdiff(cols_needed, names(df))
      if (length(missing) > 0) df[missing] <- NA
      df[cols_needed]
    })
    # combine all data frames
    df_all <- do.call(rbind, dfs)
  } else {
    dfs <- lapply(all_files, function(f) read.csv(f, stringsAsFactors = FALSE))
    all_cols <- unique(unlist(lapply(dfs, names)))
    dfs_fixed <- lapply(dfs, function(df) {
      missing <- setdiff(all_cols, names(df))
      if (length(missing)) df[missing] <- NA
      df[all_cols]
    })
    # combine all data frames
    df_all <- do.call(rbind, dfs_fixed)
  }

  ## remove duplicate activities
  df_all <- df_all[!duplicated(df_all), ]
  # we need to be more stringent in the case of duplicates with different
  # columns or name changes etc. This line will remove activities with identical
  # Date values, keeping the first one.
  df_all <- df_all[!duplicated(df_all$Date), ]

  ## format the minimal columns
  # format Date column to POSIXct
  df_all$Date <- as.POSIXct(strptime(df_all$Date, format = "%Y-%m-%d %H:%M:%S"))

  # print a message to say how many activities were loaded, from which date to which date
  cat(paste0("Loaded ", nrow(df_all), " activities from ",
             format(min(df_all$Date), "%Y-%m-%d"), " to ",
             format(max(df_all$Date), "%Y-%m-%d"), "\n"))
  # if any activities are missing Avg.HR values, state how many are missing
  if (any(is.na(df_all$Avg.HR))) {
    cat(paste0("Warning: ", sum(is.na(df_all$Avg.HR)),
               " activities are missing Avg.HR values.\n"))
  }

  # ensure Avg.HR and Distance are numeric - suppress warnings for non-numeric
  # values
  suppressWarnings({
    df_all$Avg.HR <- as.numeric(df_all$Avg.HR)
    # replace NA with average of Avg.HR
    avg_hr <- mean(df_all$Avg.HR, na.rm = TRUE)
    df_all$Avg.HR[is.na(df_all$Avg.HR)] <- avg_hr

    # ensure Distance is numeric
    # first remove commas from Distance column (e.g., "1,234.56" to "1234.56")
    df_all$Distance <- gsub(",", "", df_all$Distance)
    # convert Distance to numeric
    df_all$Distance <- as.numeric(df_all$Distance)
    # track running is in metres not km, so convert to km if Distance is > 99
    df_all$Distance <- ifelse(df_all$Distance > 99,
                              df_all$Distance / 1000, df_all$Distance)

    # set correct data type for other columns
    if(!minimal) {
      df_all <- correct_garmin_columns(df_all)
    }
  })

  # finally filter by activity type
  if (exact) {
    df <- df_all[df_all$Activity.Type == activity, ]
  } else {
    df <- df_all[grep(activity, df_all$Activity.Type, ignore.case = TRUE), ]
  }

  ## tidying the data frame
  # sort by Date
  df <- df[order(df$Date), ]
  # wipe the row numbers
  rownames(df) <- NULL

  return(df)
}

#' Correct Garmin data frame columns
#'
#' Ensure that all columns have the correct data type.
#' This function is called by load_garmin_data() if minimal = FALSE.
#'
#' @param df The data frame to correct
#'
#' @return The corrected data frame
#' @export

correct_garmin_columns <- function(df) {
  # Activity.Type, Date, Title, Distance, Avg.HR have already been dealt with
  # in load_garmin_data()

  # if favorite column is present, convert to logical
  if("Favorite" %in% names(df)) {
    df$Favorite <- as.logical(toupper(df$Favorite))
  }

  numeric_cols <- c("Calories",
                    "Time",
                    "Avg.HR",
                    "Max.HR",
                    "Aerobic.TE",
                    "Avg.Run.Cadence",
                    "Max.Run.Cadence",
                    "Avg.Pace",
                    "Best.Pace",
                    "Total.Ascent",
                    "Total.Descent",
                    "Avg.Stride.Length",
                    "Avg.Vertical.Ratio",
                    "Avg.Vertical.Oscillation",
                    "Avg.Ground.Contact.Time",
                    "Avg.Run.Cadence.1",
                    "Max.Run.Cadence.1",
                    "Training.Stress.Score.",
                    "Avg.Power",
                    "Max.Power",
                    "Grit",
                    "Flow",
                    "Avg..Swolf",
                    "Avg.Stroke.Rate",
                    "Total.Reps",
                    "Dive.Time",
                    "Min.Temp",
                    "Surface.Interval",
                    "Decompression",
                    "Best.Lap.Time",
                    "Number.of.Laps",
                    "Max.Temp",
                    "Moving.Time",
                    "Elapsed.Time",
                    "Min.Elevation",
                    "Max.Elevation",
                    "Avg.GCT.Balance",
                    "Avg.GAP",
                    "Normalized.Power...NP..",
                    "Steps",
                    "Avg.Resp",
                    "Min.Resp",
                    "Max.Resp",
                    "Body.Battery.Drain")
  time_cols <- c("Time",
                 "Avg.Pace",
                 "Best.Pace",
                 "Dive.Time",
                 "Best.Lap.Time",
                 "Moving.Time",
                 "Elapsed.Time",
                 "Avg.GAP")
  numeric_cols <- setdiff(numeric_cols, time_cols)
  comma_cols <- c("Calories", "Steps")

  # commas in numeric columns (e.g., "1,234.56") will cause problems, so remove commas
  for(col in comma_cols) {
    if(col %in% names(df)) {
      df[[col]] <- gsub(",", "", df[[col]])
    }
  }

  # set numeric columns to numeric type
  # suppress warnings for NAs introduced by coercion
  suppressWarnings({
    for(col in numeric_cols) {
      if(col %in% names(df)) {
        df[[col]] <- as.numeric(df[[col]])
      }
    }
  })

  # time columns are either in MM:SS or HH:MM:SS format
  for(col in time_cols) {
    if(col %in% names(df)) {
      df[[col]] <- sapply(df[[col]], function(x) {
        if(is.na(x)) return(NA)
        parts <- unlist(strsplit(as.character(x), ":"))
        if(length(parts) == 2) {
          # MM:SS format
          as.numeric(parts[1]) * 60 + as.numeric(parts[2])
        } else if(length(parts) == 3) {
          # HH:MM:SS format
          as.numeric(parts[1]) * 3600 + as.numeric(parts[2]) * 60 + as.numeric(parts[3])
        } else {
          NA
        }
      })
    }
  }

  return(df)
}
