#!/usr/bin/env Rscript
# iNaturalist Photo Duplicate Finder
# 
# This script finds observations that share photos using the iNaturalist API.
# It can detect:
# 1. Exact duplicates (photos with the same iNat photo ID reused across observations)
# 2. Re-uploaded duplicates (different photo IDs but identical image files via MD5)
# 3. Visual duplicates (different IDs, similar images via perceptual hashing)
#
# The script will populate a specified observation field with the IDs of 
# observations that share photos.

source("R/inat_api.R")

# Required packages
if (!require("RSQLite", quietly = TRUE)) install.packages("RSQLite")
if (!require("digest", quietly = TRUE)) install.packages("digest")
if (!require("data.table", quietly = TRUE)) install.packages("data.table")
library(RSQLite)
library(digest)
library(data.table)

# Optional for perceptual hashing
PERCEPTUAL_AVAILABLE <- FALSE
if (requireNamespace("magick", quietly = TRUE)) {
  library(magick)
  PERCEPTUAL_AVAILABLE <- TRUE
}

CACHE_DB <- "photo_cache.db"
RATE_LIMIT_DELAY <- 0.5  # seconds between API calls
HASH_THRESHOLD <- 5  # Hamming distance threshold for perceptual hashing


# Cache Management --------------------------------------------------------

init_cache_db <- function(db_path = CACHE_DB) {
  con <- dbConnect(SQLite(), db_path)
  
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS photo_hashes (
      photo_id INTEGER PRIMARY KEY,
      url TEXT NOT NULL,
      md5_hash TEXT,
      phash TEXT,
      downloaded_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")
  
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS observation_photos (
      observation_id INTEGER,
      photo_id INTEGER,
      PRIMARY KEY (observation_id, photo_id)
    )
  ")
  
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_md5 ON photo_hashes(md5_hash)")
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_phash ON photo_hashes(phash)")
  
  con
}

get_cached_hash <- function(con, photo_id) {
  result <- dbGetQuery(con, 
    "SELECT md5_hash, phash FROM photo_hashes WHERE photo_id = ?", 
    params = list(photo_id))
  if (nrow(result) > 0) result[1, ] else NULL
}

store_hash <- function(con, photo_id, url, md5_hash = NA, phash = NA) {
  dbExecute(con, "
    INSERT OR REPLACE INTO photo_hashes (photo_id, url, md5_hash, phash)
    VALUES (?, ?, ?, ?)
  ", params = list(photo_id, url, md5_hash, phash))
}

store_observation_photo <- function(con, observation_id, photo_id) {
  dbExecute(con, "
    INSERT OR IGNORE INTO observation_photos (observation_id, photo_id)
    VALUES (?, ?)
  ", params = list(observation_id, photo_id))
}


# Photo Hashing -----------------------------------------------------------

download_photo <- function(url) {
  # Use medium size for consistent hashing
  url <- gsub("/square\\.", "/medium.", url)
  url <- gsub("/small\\.", "/medium.", url)
  
  tryCatch({
    temp_file <- tempfile(fileext = ".jpg")
    download.file(url, temp_file, mode = "wb", quiet = TRUE)
    temp_file
  }, error = function(e) {
    warning(paste("Failed to download:", url, "-", e$message))
    NULL
  })
}

compute_md5_hash <- function(file_path) {
  digest(file_path, algo = "md5", file = TRUE)
}

compute_perceptual_hash <- function(file_path) {
  if (!PERCEPTUAL_AVAILABLE) return(NA)
  
  tryCatch({
    img <- image_read(file_path)
    img_small <- image_resize(img, "8x8!")
    img_gray <- image_convert(img_small, colorspace = "gray")
    pixels <- as.integer(image_data(img_gray, "rgb"))
    avg <- mean(pixels)
    hash_bits <- as.integer(pixels > avg)
    paste(hash_bits, collapse = "")
  }, error = function(e) {
    warning(paste("Perceptual hashing failed:", e$message))
    NA
  })
}

hamming_distance <- function(hash1, hash2) {
  if (is.na(hash1) || is.na(hash2)) return(Inf)
  if (nchar(hash1) != nchar(hash2)) return(Inf)
  bits1 <- strsplit(hash1, "")[[1]]
  bits2 <- strsplit(hash2, "")[[1]]
  sum(bits1 != bits2)
}


# Observation Fetching ----------------------------------------------------

fetch_all_observations <- function(user_id, taxon_id = NULL, place_id = NULL, per_page = 200) {
  cat("\nFetching observations for user", user_id, "...\n")
  
  all_obs_list <- list()
  page <- 1
  
  while (TRUE) {
    cat("  Page", page, "...\n")
    
    result <- get_observations(
      user_id = user_id,
      taxon_id = taxon_id,
      place_id = place_id,
      per_page = per_page,
      page = page
    )
    
    if (is.null(result) || length(result$results) == 0) break
    
    obs <- result$results
    if (nrow(obs) == 0) break
    
    # Keep only essential columns to avoid binding errors
    keep_cols <- c("id", "photos")
    
    # Ensure columns exist
    for (col in keep_cols) {
      if (!col %in% names(obs)) obs[[col]] <- vector("list", nrow(obs))
    }
    
    # Select only kept columns
    obs <- obs[, keep_cols, drop = FALSE]
    
    all_obs_list[[length(all_obs_list) + 1]] <- obs
    
    if (nrow(obs) < per_page) break
    page <- page + 1
    Sys.sleep(RATE_LIMIT_DELAY)
  }
  
  if (length(all_obs_list) > 0) {
    # Use data.table::rbindlist with fill=TRUE to handle different columns
    all_obs <- as.data.frame(rbindlist(all_obs_list, fill = TRUE))
    cat("Found", nrow(all_obs), "observations\n")
    return(all_obs)
  }
  
  cat("No observations found.\n")
  return(NULL)
}


# Duplicate Detection -----------------------------------------------------

# Step 1: Find observations sharing the same photo ID (no download needed)
find_shared_photo_ids <- function(observations) {
  cat("\n--- Step 1: Finding shared photo IDs ---\n")
  
  photo_to_obs <- list()
  total_photos <- 0
  
  for (i in seq_len(nrow(observations))) {
    obs_id <- observations$id[i]
    photos <- observations$photos[[i]]
    
    if (!is.null(photos) && is.data.frame(photos) && nrow(photos) > 0) {
      total_photos <- total_photos + nrow(photos)
      
      for (j in seq_len(nrow(photos))) {
        photo_id <- as.character(photos$id[j])
        if (is.null(photo_to_obs[[photo_id]])) {
          photo_to_obs[[photo_id]] <- c()
        }
        photo_to_obs[[photo_id]] <- c(photo_to_obs[[photo_id]], obs_id)
      }
    }
  }
  
  cat("  Total photos across all observations:", total_photos, "\n")
  cat("  Unique photo IDs:", length(photo_to_obs), "\n")
  
  # Filter to photos used by multiple observations
  shared <- Filter(function(obs_ids) length(unique(obs_ids)) > 1, photo_to_obs)
  
  if (length(shared) > 0) {
    cat("  Photos shared across multiple observations:", length(shared), "\n")
    for (photo_id in names(shared)) {
      cat("    Photo", photo_id, "-> Observations:", 
          paste(unique(shared[[photo_id]]), collapse = ", "), "\n")
    }
  } else {
    cat("  No photos shared across multiple observations.\n")
  }
  
  shared
}

# Step 2: Download photos and compute hashes (for finding re-uploads)
download_and_hash_photos <- function(con, observations, use_perceptual = FALSE) {
  cat("\n--- Step 2: Downloading and hashing photos ---\n")
  
  if (use_perceptual && !PERCEPTUAL_AVAILABLE) {
    cat("  Warning: magick package not available for perceptual hashing.\n")
    cat("  Install with: install.packages('magick')\n")
    cat("  Continuing with MD5 only.\n")
    use_perceptual <- FALSE
  }
  
  # Collect all photos to process
  photos_to_process <- list()
  
  for (i in seq_len(nrow(observations))) {
    obs_id <- observations$id[i]
    photos <- observations$photos[[i]]
    
    if (!is.null(photos) && is.data.frame(photos) && nrow(photos) > 0) {
      for (j in seq_len(nrow(photos))) {
        photo_id <- photos$id[j]
        photo_url <- photos$url[j]
        
        # Store observation-photo relationship
        store_observation_photo(con, obs_id, photo_id)
        
        # Check if already cached
        cached <- get_cached_hash(con, photo_id)
        if (is.null(cached) || (use_perceptual && is.na(cached$phash))) {
          photos_to_process[[as.character(photo_id)]] <- list(
            photo_id = photo_id,
            url = photo_url,
            obs_id = obs_id
          )
        }
      }
    }
  }
  
  total <- length(photos_to_process)
  cat("  Photos to download:", total, "\n")
  
  if (total == 0) {
    cat("  All photos already cached.\n")
    return(invisible(NULL))
  }
  
  # Download and hash
  progress <- 0
  for (photo_id in names(photos_to_process)) {
    progress <- progress + 1
    info <- photos_to_process[[photo_id]]
    
    if (progress %% 10 == 0 || progress == 1) {
      cat("  Progress:", progress, "/", total, "\n")
    }
    
    file_path <- download_photo(info$url)
    
    if (!is.null(file_path)) {
      md5 <- compute_md5_hash(file_path)
      phash <- if (use_perceptual) compute_perceptual_hash(file_path) else NA
      
      store_hash(con, info$photo_id, info$url, md5, phash)
      unlink(file_path)
    }
    
    Sys.sleep(0.1)  # Brief pause between downloads
  }
  
  cat("  Download complete.\n")
}

# Step 3: Find photos with matching hashes (re-uploads)
find_hash_duplicates <- function(con, observations, use_perceptual = FALSE) {
  cat("\n--- Step 3: Finding hash duplicates ---\n")
  
  # Build observation -> photo hashes mapping
  obs_photo_hashes <- list()
  
  for (i in seq_len(nrow(observations))) {
    obs_id <- as.character(observations$id[i])
    photos <- observations$photos[[i]]
    
    if (!is.null(photos) && is.data.frame(photos) && nrow(photos) > 0) {
      hashes <- list()
      
      for (j in seq_len(nrow(photos))) {
        photo_id <- photos$id[j]
        cached <- get_cached_hash(con, photo_id)
        
        if (!is.null(cached)) {
          hashes[[length(hashes) + 1]] <- list(
            photo_id = photo_id,
            md5 = cached$md5_hash,
            phash = cached$phash
          )
        }
      }
      
      if (length(hashes) > 0) {
        obs_photo_hashes[[obs_id]] <- hashes
      }
    }
  }
  
  cat("  Observations with cached hashes:", length(obs_photo_hashes), "\n")
  
  if (length(obs_photo_hashes) < 2) {
    cat("  Not enough observations with hashes to compare.\n")
    return(list())
  }
  
  # Compare all pairs
  obs_ids <- names(obs_photo_hashes)
  similar_obs <- list()
  comparisons <- 0
  md5_matches <- 0
  phash_matches <- 0
  
  cat("  Comparing hashes...\n")
  
  for (i in seq_along(obs_ids)) {
    obs_id1 <- obs_ids[i]
    
    for (j in seq_along(obs_ids)) {
      if (i >= j) next  # Skip self and already compared
      
      obs_id2 <- obs_ids[j]
      found_match <- FALSE
      
      for (hash1 in obs_photo_hashes[[obs_id1]]) {
        if (found_match) break
        
        for (hash2 in obs_photo_hashes[[obs_id2]]) {
          # Skip same photo ID (already caught by shared photo IDs)
          if (hash1$photo_id == hash2$photo_id) next
          
          comparisons <- comparisons + 1
          
          # Check MD5 (exact file match)
          if (!is.na(hash1$md5) && !is.na(hash2$md5) && hash1$md5 == hash2$md5) {
            md5_matches <- md5_matches + 1
            if (is.null(similar_obs[[obs_id1]])) similar_obs[[obs_id1]] <- c()
            if (is.null(similar_obs[[obs_id2]])) similar_obs[[obs_id2]] <- c()
            similar_obs[[obs_id1]] <- unique(c(similar_obs[[obs_id1]], as.integer(obs_id2)))
            similar_obs[[obs_id2]] <- unique(c(similar_obs[[obs_id2]], as.integer(obs_id1)))
            found_match <- TRUE
            break
          }
          
          # Check perceptual hash (visual similarity)
          if (use_perceptual && !is.na(hash1$phash) && !is.na(hash2$phash)) {
            distance <- hamming_distance(hash1$phash, hash2$phash)
            if (distance <= HASH_THRESHOLD) {
              phash_matches <- phash_matches + 1
              if (is.null(similar_obs[[obs_id1]])) similar_obs[[obs_id1]] <- c()
              if (is.null(similar_obs[[obs_id2]])) similar_obs[[obs_id2]] <- c()
              similar_obs[[obs_id1]] <- unique(c(similar_obs[[obs_id1]], as.integer(obs_id2)))
              similar_obs[[obs_id2]] <- unique(c(similar_obs[[obs_id2]], as.integer(obs_id1)))
              found_match <- TRUE
              break
            }
          }
        }
      }
    }
  }
  
  cat("  Hash comparisons made:", comparisons, "\n")
  cat("  MD5 matches (identical files):", md5_matches, "\n")
  if (use_perceptual) {
    cat("  Perceptual matches (similar images):", phash_matches, "\n")
  }
  cat("  Observations with hash duplicates:", length(similar_obs), "\n")
  
  if (length(similar_obs) > 0) {
    for (obs_id in names(similar_obs)) {
      cat("    Observation", obs_id, "-> similar to:", 
          paste(similar_obs[[obs_id]], collapse = ", "), "\n")
    }
  }
  
  similar_obs
}


# Field Updates -----------------------------------------------------------

build_duplicate_map <- function(shared_photos, hash_duplicates) {
  obs_duplicates <- list()
  
  # Add from shared photo IDs
  for (photo_id in names(shared_photos)) {
    obs_ids <- unique(shared_photos[[photo_id]])
    for (obs_id in obs_ids) {
      key <- as.character(obs_id)
      if (is.null(obs_duplicates[[key]])) obs_duplicates[[key]] <- c()
      obs_duplicates[[key]] <- c(obs_duplicates[[key]], obs_ids[obs_ids != obs_id])
    }
  }
  
  # Add from hash duplicates
  for (obs_id in names(hash_duplicates)) {
    if (is.null(obs_duplicates[[obs_id]])) obs_duplicates[[obs_id]] <- c()
    obs_duplicates[[obs_id]] <- c(obs_duplicates[[obs_id]], hash_duplicates[[obs_id]])
  }
  
  # Dedupe and sort each entry
  lapply(obs_duplicates, function(x) sort(unique(x)))
}

update_observation_fields <- function(field_id, obs_duplicates, dry_run = FALSE) {
  cat("\n--- Updating observation fields ---\n")
  
  if (length(obs_duplicates) == 0) {
    cat("  No duplicates to update.\n")
    return(invisible(NULL))
  }
  
  cat("  Observations to update:", length(obs_duplicates), "\n")
  
  if (dry_run) {
    cat("  [DRY RUN - no changes will be made]\n")
  }
  
  for (obs_id in names(obs_duplicates)) {
    duplicate_ids <- obs_duplicates[[obs_id]]
    if (length(duplicate_ids) == 0) next
    
    value <- paste(duplicate_ids, collapse = ",")
    cat("  Observation", obs_id, "->", value, "\n")
    
    if (!dry_run) {
      result <- set_observation_field_value(
        observation_id = as.integer(obs_id),
        observation_field_id = field_id,
        value = value
      )
      
      if (is.null(result)) {
        cat("    [FAILED]\n")
      }
      
      Sys.sleep(RATE_LIMIT_DELAY)
    }
  }
  
  if (!dry_run) {
    cat("\n✓ Field updates complete!\n")
  }
}


# Main Function -----------------------------------------------------------

find_duplicate_photos <- function(field_id, 
                                  user_id = NULL, 
                                  taxon_id = NULL,
                                  place_id = NULL,
                                  compare_images = FALSE,
                                  use_perceptual = FALSE,
                                  dry_run = FALSE,
                                  per_page = 200) {
  
  cat("============================================================\n")
  cat("iNaturalist Photo Duplicate Finder\n")
  cat("============================================================\n")
  
  config <- load_config()
  if (is.null(user_id)) user_id <- config$user_id
  
  if (is.null(user_id)) stop("user_id must be provided or set in config.json")
  if (is.null(field_id)) stop("field_id is required")
  
  cat("\nSettings:\n")
  cat("  User:", user_id, "\n")
  cat("  Field ID:", field_id, "\n")
  cat("  Compare images (download):", compare_images, "\n")
  cat("  Use perceptual hashing:", use_perceptual, "\n")
  cat("  Dry run:", dry_run, "\n")
  
  # Initialize cache
  con <- init_cache_db()
  on.exit(dbDisconnect(con))
  
  # Fetch observations
  observations <- fetch_all_observations(user_id, taxon_id, place_id, per_page)
  
  if (is.null(observations) || nrow(observations) == 0) {
    return(invisible(NULL))
  }
  
  # Step 1: Find shared photo IDs (always runs, no download needed)
  shared_photos <- find_shared_photo_ids(observations)
  
  # Step 2 & 3: Image comparison (optional, requires downloading)
  hash_duplicates <- list()
  
  if (compare_images) {
    download_and_hash_photos(con, observations, use_perceptual)
    hash_duplicates <- find_hash_duplicates(con, observations, use_perceptual)
  } else {
    cat("\n--- Skipping image comparison (use compare_images = TRUE to enable) ---\n")
  }
  
  # Build final duplicate map
  cat("\n--- Summary ---\n")
  obs_duplicates <- build_duplicate_map(shared_photos, hash_duplicates)
  
  total_duplicates <- length(obs_duplicates)
  cat("  Total observations with duplicates:", total_duplicates, "\n")
  
  if (total_duplicates == 0) {
    cat("\nNo duplicates found.\n")
    return(invisible(list(
      shared_photos = shared_photos,
      hash_duplicates = hash_duplicates,
      obs_duplicates = obs_duplicates
    )))
  }
  
  # Update fields
  update_observation_fields(field_id, obs_duplicates, dry_run)
  
  invisible(list(
    shared_photos = shared_photos,
    hash_duplicates = hash_duplicates,
    obs_duplicates = obs_duplicates
  ))
}


# Command-line execution --------------------------------------------------

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  
  if (length(args) == 0 || "--help" %in% args || "-h" %in% args) {
    cat("
Usage: Rscript find_duplicate_photos.R --field-id ID [options]

Required:
  --field-id ID          Observation field ID to populate with duplicate IDs

Optional:
  --user-id ID           iNaturalist user ID (default: from config.json)
  --compare-images       Download photos and compare by hash (finds re-uploads)
  --perceptual           Also use perceptual hashing (requires --compare-images)
  --taxon-id ID          Filter by taxon ID
  --place-id ID          Filter by place ID
  --dry-run              Show what would be updated without making changes
  --help, -h             Show this help message

Detection Modes:
  Default (no flags):    Only finds observations sharing the same photo ID
  --compare-images:      Also finds re-uploaded copies (same file, different ID)
  --compare-images --perceptual: Also finds visually similar images

Examples:
  # Find shared photo IDs only (fast, no downloads)
  Rscript find_duplicate_photos.R --field-id 7855

  # Also find re-uploaded identical images
  Rscript find_duplicate_photos.R --field-id 7855 --compare-images

  # Full analysis with perceptual hashing
  Rscript find_duplicate_photos.R --field-id 7855 --compare-images --perceptual

  # Preview changes without updating
  Rscript find_duplicate_photos.R --field-id 7855 --dry-run
")
    quit(save = "no")
  }
  
  # Parse arguments
  field_id <- NULL
  user_id <- NULL
  compare_images <- FALSE
  use_perceptual <- FALSE
  taxon_id <- NULL
  place_id <- NULL
  dry_run <- FALSE
  
  i <- 1
  while (i <= length(args)) {
    arg <- args[i]
    if (arg == "--field-id" && i < length(args)) {
      field_id <- as.integer(args[i + 1])
      i <- i + 2
    } else if (arg == "--user-id" && i < length(args)) {
      user_id <- args[i + 1]
      i <- i + 2
    } else if (arg == "--taxon-id" && i < length(args)) {
      taxon_id <- as.integer(args[i + 1])
      i <- i + 2
    } else if (arg == "--place-id" && i < length(args)) {
      place_id <- as.integer(args[i + 1])
      i <- i + 2
    } else if (arg == "--compare-images") {
      compare_images <- TRUE
      i <- i + 1
    } else if (arg == "--perceptual") {
      use_perceptual <- TRUE
      i <- i + 1
    } else if (arg == "--dry-run") {
      dry_run <- TRUE
      i <- i + 1
    } else {
      i <- i + 1
    }
  }
  
  if (is.null(field_id)) {
    stop("--field-id is required. Use --help for usage information.")
  }
  
  find_duplicate_photos(
    field_id = field_id,
    user_id = user_id,
    taxon_id = taxon_id,
    place_id = place_id,
    compare_images = compare_images,
    use_perceptual = use_perceptual,
    dry_run = dry_run
  )
}
