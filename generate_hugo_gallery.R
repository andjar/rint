#!/usr/bin/env Rscript
# generate_hugo_gallery.R
# Generate a Hugo photo gallery from iNaturalist observations
# Uses hugo-theme-gallery compatible structure

library(httr)
library(jsonlite)

source("R/inat_api.R")

# ============================================================================
# Configuration
# ============================================================================

load_gallery_config <- function() {
  config <- load_config()
  
  # Set defaults for gallery settings if not present
  if (is.null(config$gallery)) {
    config$gallery <- list(
      output_dir = "hugo-gallery",
      exclude_field_id = NULL,
      image_size = "large",  # original, large, medium, small
      albums = list(
        by_country = TRUE,
        by_iconic_taxon = TRUE,
        by_year = FALSE
      ),
      site_title = "Nature Photography",
      site_description = "A collection of wildlife photographs from iNaturalist"
    )
  }
  
  config
}

# ============================================================================
# iNaturalist API Extensions
# ============================================================================

# Get all observations with photos, handling pagination
get_all_observations_with_photos <- function(user_id, per_page = 200, 
                                              exclude_field_id = NULL,
                                              verbose = TRUE) {
  all_observations <- list()
  page <- 1
  total_results <- NULL
  
  repeat {
    if (verbose) {
      if (is.null(total_results)) {
        cat(sprintf("Fetching page %d...\n", page))
      } else {
        cat(sprintf("Fetching page %d (%.0f%% complete)...\n", 
                    page, min(100, (page - 1) * per_page / total_results * 100)))
      }
    }
    
    query <- list(
      user_id = user_id,
      photos = "true",
      per_page = per_page,
      page = page,
      order = "desc",
      order_by = "observed_on"
    )
    
    result <- inat_get("/observations", query)
    
    if (is.null(result) || length(result$results) == 0) {
      break
    }
    
    if (is.null(total_results)) {
      total_results <- result$total_results
      if (verbose) {
        cat(sprintf("Found %d total observations with photos\n", total_results))
      }
    }
    
    all_observations <- c(all_observations, list(result$results))
    
    if (page * per_page >= total_results) {
      break
    }
    
    page <- page + 1
    Sys.sleep(0.5)  # Rate limiting
  }
  
  # Combine all pages
  if (length(all_observations) == 0) {
    return(data.frame())
  }
  
  # Convert list of data frames to single data frame
  combined <- do.call(rbind, lapply(all_observations, function(x) {
    if (is.data.frame(x)) x else as.data.frame(x)
  }))
  
  # Filter out observations with exclude field if specified
  if (!is.null(exclude_field_id) && exclude_field_id != "") {
    if (verbose) {
      cat(sprintf("Filtering out observations with field ID %s...\n", exclude_field_id))
    }
    
    # Check each observation for the exclude field
    has_exclude_field <- sapply(seq_len(nrow(combined)), function(i) {
      ofvs <- combined$ofvs[[i]]
      if (is.null(ofvs) || length(ofvs) == 0) return(FALSE)
      if (is.data.frame(ofvs)) {
        any(ofvs$field_id == exclude_field_id | 
            ofvs$observation_field_id == exclude_field_id)
      } else {
        FALSE
      }
    })
    
    excluded_count <- sum(has_exclude_field)
    if (verbose && excluded_count > 0) {
      cat(sprintf("Excluded %d observations with the specified field\n", excluded_count))
    }
    
    combined <- combined[!has_exclude_field, ]
  }
  
  if (verbose) {
    cat(sprintf("Final count: %d observations to process\n", nrow(combined)))
  }
  
  combined
}

# ============================================================================
# Photo Processing
# ============================================================================

# Get photo URL at specified size
get_photo_url <- function(photo, size = "large") {
  # iNaturalist photo URL pattern: replace "square" with desired size
  # Sizes: square, small, medium, large, original
  url <- photo$url
  if (is.null(url)) return(NULL)
  
  # The URL typically contains "square" - replace with desired size
  gsub("square", size, url)
}

# Download a photo to local path
download_photo <- function(url, dest_path, verbose = FALSE) {
  if (file.exists(dest_path)) {
    if (verbose) cat(sprintf("  Skipping (exists): %s\n", basename(dest_path)))
    return(TRUE)
  }
  
  # Create directory if needed
  dir.create(dirname(dest_path), recursive = TRUE, showWarnings = FALSE)
  
  tryCatch({
    response <- GET(url, write_disk(dest_path, overwrite = TRUE))
    if (status_code(response) == 200) {
      if (verbose) cat(sprintf("  Downloaded: %s\n", basename(dest_path)))
      return(TRUE)
    } else {
      warning(sprintf("Failed to download %s: HTTP %d", url, status_code(response)))
      return(FALSE)
    }
  }, error = function(e) {
    warning(sprintf("Error downloading %s: %s", url, e$message))
    return(FALSE)
  })
}

# ============================================================================
# Hugo Content Generation
# ============================================================================

# Sanitize string for use as filename/slug
sanitize_slug <- function(text) {
  if (is.null(text) || is.na(text) || text == "") return("unknown")
  
  slug <- tolower(text)
  slug <- gsub("[^a-z0-9]+", "-", slug)
  slug <- gsub("^-+|-+$", "", slug)
  slug <- substr(slug, 1, 50)
  
  if (slug == "") slug <- "unknown"
  slug
}

# Get country from observation place guess or location
get_country <- function(obs) {
  # Try to extract country from place_guess
  place <- obs$place_guess
  if (!is.null(place) && !is.na(place) && place != "") {
    # Often the country is the last part after comma
    parts <- strsplit(place, ",")[[1]]
    country <- trimws(parts[length(parts)])
    return(country)
  }
  
  # Fallback to "Unknown"
  "Unknown Location"
}

# Get iconic taxon name (birds, mammals, etc.)
get_iconic_taxon <- function(obs) {
  iconic <- obs$taxon$iconic_taxon_name
  if (is.null(iconic) || is.na(iconic) || iconic == "") {
    return("Other")
  }
  iconic
}

# Create Hugo album _index.md content
create_album_index <- function(title, description = "", featured_image = NULL,
                               date = Sys.Date(), params = list()) {
  yaml_content <- list(
    title = title,
    date = format(date, "%Y-%m-%d")
  )
  
  if (description != "") {
    yaml_content$description <- description
  }
  
  if (!is.null(featured_image)) {
    yaml_content$resources <- list(
      list(
        src = featured_image,
        params = list(cover = TRUE)
      )
    )
  }
  
  if (length(params) > 0) {
    yaml_content$params <- params
  }
  
  yaml_str <- paste0("---\n", 
                     paste(capture.output(write_yaml_manual(yaml_content)), collapse = "\n"),
                     "\n---\n")
  
  yaml_str
}

# Manual YAML writer (avoiding dependency on yaml package)
write_yaml_manual <- function(x, indent = 0) {
  prefix <- paste(rep("  ", indent), collapse = "")
  lines <- c()
  
  for (name in names(x)) {
    value <- x[[name]]
    
    if (is.null(value) || (length(value) == 1 && is.na(value))) {
      next
    }
    
    if (is.list(value)) {
      if (length(value) == 0) next
      
      # Check if it's a list of lists (array of objects)
      if (is.list(value[[1]])) {
        lines <- c(lines, paste0(prefix, name, ":"))
        for (item in value) {
          lines <- c(lines, paste0(prefix, "  - ", names(item)[1], ": ", 
                                    format_yaml_value(item[[1]])))
          for (subname in names(item)[-1]) {
            subvalue <- item[[subname]]
            if (is.list(subvalue)) {
              lines <- c(lines, paste0(prefix, "    ", subname, ":"))
              for (ssname in names(subvalue)) {
                lines <- c(lines, paste0(prefix, "      ", ssname, ": ", 
                                          format_yaml_value(subvalue[[ssname]])))
              }
            } else {
              lines <- c(lines, paste0(prefix, "    ", subname, ": ", 
                                        format_yaml_value(subvalue)))
            }
          }
        }
      } else {
        lines <- c(lines, paste0(prefix, name, ":"))
        for (subname in names(value)) {
          lines <- c(lines, paste0(prefix, "  ", subname, ": ", 
                                    format_yaml_value(value[[subname]])))
        }
      }
    } else if (length(value) > 1) {
      # Array of scalars
      lines <- c(lines, paste0(prefix, name, ":"))
      for (v in value) {
        lines <- c(lines, paste0(prefix, "  - ", format_yaml_value(v)))
      }
    } else {
      lines <- c(lines, paste0(prefix, name, ": ", format_yaml_value(value)))
    }
  }
  
  cat(paste(lines, collapse = "\n"))
}

format_yaml_value <- function(value) {
  if (is.logical(value)) {
    return(tolower(as.character(value)))
  }
  if (is.numeric(value)) {
    return(as.character(value))
  }
  # Quote strings that might cause YAML issues
  value <- as.character(value)
  if (grepl("[:\\#\\[\\]{}'\",]|^[>|]", value) || grepl("^\\s|\\s$", value)) {
    return(paste0('"', gsub('"', '\\"', value), '"'))
  }
  value
}

# Create image caption/metadata file
create_image_metadata <- function(observation, photo_index = 1) {
  species_name <- observation$taxon$name
  common_name <- observation$taxon$preferred_common_name
  
  # Build title with both common and scientific name
  if (!is.null(common_name) && !is.na(common_name) && common_name != "") {
    title <- paste0(common_name, " (", species_name, ")")
  } else if (!is.null(species_name) && !is.na(species_name)) {
    title <- species_name
  } else {
    title <- "Unknown species"
  }
  
  # iNaturalist observation link
  inat_url <- paste0("https://www.inaturalist.org/observations/", observation$id)
  
  # Location
  location <- observation$place_guess
  if (is.null(location) || is.na(location)) location <- ""
  
  # Date
  obs_date <- observation$observed_on
  if (is.null(obs_date) || is.na(obs_date)) {
    obs_date <- format(Sys.Date(), "%Y-%m-%d")
  }
  
  list(
    title = title,
    species = species_name,
    common_name = common_name,
    observation_url = inat_url,
    observation_id = observation$id,
    location = location,
    date = obs_date,
    photo_index = photo_index
  )
}

# ============================================================================
# Album Organization
# ============================================================================

# Organize observations into albums
organize_into_albums <- function(observations, config) {
  albums <- list()
  
  if (config$gallery$albums$by_country) {
    # Group by country
    for (i in seq_len(nrow(observations))) {
      obs <- observations[i, ]
      country <- get_country(obs)
      album_key <- paste0("country/", sanitize_slug(country))
      
      if (is.null(albums[[album_key]])) {
        albums[[album_key]] <- list(
          title = country,
          type = "country",
          category = "Countries",
          observations = list()
        )
      }
      albums[[album_key]]$observations <- c(albums[[album_key]]$observations, list(obs))
    }
  }
  
  if (config$gallery$albums$by_iconic_taxon) {
    # Group by iconic taxon (Birds, Mammals, etc.)
    for (i in seq_len(nrow(observations))) {
      obs <- observations[i, ]
      taxon <- get_iconic_taxon(obs)
      album_key <- paste0("taxon/", sanitize_slug(taxon))
      
      if (is.null(albums[[album_key]])) {
        albums[[album_key]] <- list(
          title = taxon,
          type = "taxon",
          category = "Taxa",
          observations = list()
        )
      }
      albums[[album_key]]$observations <- c(albums[[album_key]]$observations, list(obs))
    }
  }
  
  if (config$gallery$albums$by_year) {
    # Group by year
    for (i in seq_len(nrow(observations))) {
      obs <- observations[i, ]
      year <- substr(obs$observed_on, 1, 4)
      if (is.null(year) || is.na(year) || year == "") year <- "Unknown"
      album_key <- paste0("year/", year)
      
      if (is.null(albums[[album_key]])) {
        albums[[album_key]] <- list(
          title = year,
          type = "year",
          category = "Years",
          observations = list()
        )
      }
      albums[[album_key]]$observations <- c(albums[[album_key]]$observations, list(obs))
    }
  }
  
  albums
}

# ============================================================================
# Hugo Site Generation
# ============================================================================

# Initialize Hugo site structure
init_hugo_site <- function(output_dir, config, verbose = TRUE) {
  if (verbose) cat("Initializing Hugo site structure...\n")
  
  # Create directory structure
  dirs <- c(
    file.path(output_dir, "content"),
    file.path(output_dir, "static"),
    file.path(output_dir, "themes"),
    file.path(output_dir, "assets", "css"),
    file.path(output_dir, "layouts", "partials")
  )
  
  for (d in dirs) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  
  # Create hugo.toml configuration
  hugo_config <- sprintf('baseURL = "/"
languageCode = "en-us"
title = "%s"

[params]
  description = "%s"
  author = "%s"
  
  [params.socialIcons]
    inaturalist = "https://www.inaturalist.org/people/%s"

[module]
  [[module.imports]]
    path = "github.com/nicokaiser/hugo-theme-gallery/v4"

[markup]
  [markup.goldmark]
    [markup.goldmark.renderer]
      unsafe = true

[imaging]
  quality = 85
  resampleFilter = "Lanczos"
', 
    config$gallery$site_title,
    config$gallery$site_description,
    config$user_id,
    config$user_id
  )
  
  writeLines(hugo_config, file.path(output_dir, "hugo.toml"))
  
  # Create go.mod for Hugo modules
  go_mod <- 'module gallery

go 1.21

require github.com/nicokaiser/hugo-theme-gallery/v4 v4.2.0
'
  writeLines(go_mod, file.path(output_dir, "go.mod"))
  
  # Copy custom templates if they exist
  template_dir <- "hugo-templates"
  if (dir.exists(template_dir)) {
    # Copy custom CSS
    custom_css_src <- file.path(template_dir, "assets", "css", "custom.css")
    if (file.exists(custom_css_src)) {
      file.copy(custom_css_src, 
                file.path(output_dir, "assets", "css", "custom.css"),
                overwrite = TRUE)
      if (verbose) cat("  Copied custom CSS\n")
    }
    
    # Copy custom partials
    partials_src <- file.path(template_dir, "layouts", "partials")
    if (dir.exists(partials_src)) {
      partials_files <- list.files(partials_src, full.names = TRUE)
      for (f in partials_files) {
        file.copy(f, file.path(output_dir, "layouts", "partials"), 
                  overwrite = TRUE)
      }
      if (verbose && length(partials_files) > 0) {
        cat(sprintf("  Copied %d custom partial(s)\n", length(partials_files)))
      }
    }
  }
  
  # Create homepage content
  homepage <- sprintf('---
title: "%s"
---

A curated collection of wildlife photography from [iNaturalist](https://www.inaturalist.org/people/%s).

Each photograph links back to its original observation with full species identification and location data.
',
    config$gallery$site_title,
    config$user_id
  )
  writeLines(homepage, file.path(output_dir, "content", "_index.md"))
  
  if (verbose) cat("Hugo site structure created\n")
}

# Generate album content
generate_album <- function(album_key, album_data, output_dir, config, verbose = TRUE) {
  album_path <- file.path(output_dir, "content", album_key)
  dir.create(album_path, recursive = TRUE, showWarnings = FALSE)
  
  if (verbose) {
    cat(sprintf("Generating album: %s (%d photos)\n", 
                album_data$title, length(album_data$observations)))
  }
  
  # Process each observation and its photos
  photo_files <- c()
  first_photo <- NULL
  
  for (i in seq_along(album_data$observations)) {
    obs <- album_data$observations[[i]]
    
    # Handle photos - might be a list or data frame
    photos <- obs$photos
    if (is.null(photos)) next
    
    if (is.data.frame(photos)) {
      photo_list <- split(photos, seq_len(nrow(photos)))
    } else if (is.list(photos)) {
      photo_list <- photos
    } else {
      next
    }
    
    for (j in seq_along(photo_list)) {
      photo <- photo_list[[j]]
      if (is.null(photo)) next
      
      # Get photo URL
      photo_url <- get_photo_url(photo, config$gallery$image_size)
      if (is.null(photo_url)) next
      
      # Generate filename
      photo_id <- if (is.data.frame(photo)) photo$id[1] else photo$id
      if (is.null(photo_id)) photo_id <- paste0(obs$id, "_", j)
      
      ext <- tools::file_ext(photo_url)
      if (ext == "" || nchar(ext) > 5) ext <- "jpg"
      filename <- sprintf("%s_%s.%s", obs$id, photo_id, ext)
      
      # Download photo
      dest_path <- file.path(album_path, filename)
      success <- download_photo(photo_url, dest_path, verbose = FALSE)
      
      if (success) {
        photo_files <- c(photo_files, filename)
        if (is.null(first_photo)) first_photo <- filename
        
        # Create sidecar metadata file for this image
        meta <- create_image_metadata(obs, j)
        meta_content <- sprintf('---
title: "%s"
params:
  species: "%s"
  common_name: "%s"
  observation_url: "%s"
  observation_id: %s
  location: "%s"
---',
          gsub('"', '\\"', meta$title),
          if (is.null(meta$species) || is.na(meta$species)) "" else meta$species,
          if (is.null(meta$common_name) || is.na(meta$common_name)) "" else meta$common_name,
          meta$observation_url,
          meta$observation_id,
          gsub('"', '\\"', if (is.null(meta$location) || is.na(meta$location)) "" else meta$location)
        )
        
        # Write metadata as .md file with same name as image
        meta_filename <- sub("\\.[^.]+$", ".md", filename)
        writeLines(meta_content, file.path(album_path, meta_filename))
      }
    }
    
    # Rate limiting
    Sys.sleep(0.1)
  }
  
  # Create album _index.md
  album_index <- sprintf('---
title: "%s"
date: %s
params:
  category: "%s"
---

Photos from %s, sourced from [iNaturalist](https://www.inaturalist.org/people/%s).
',
    album_data$title,
    format(Sys.Date(), "%Y-%m-%d"),
    album_data$category,
    album_data$title,
    config$user_id
  )
  
  writeLines(album_index, file.path(album_path, "_index.md"))
  
  if (verbose) {
    cat(sprintf("  Downloaded %d photos\n", length(photo_files)))
  }
  
  length(photo_files)
}

# ============================================================================
# Helper Functions
# ============================================================================

#' List observation fields used by a user
#' 
#' Useful for finding the field ID to exclude from gallery
#' 
#' @param user_id iNaturalist user ID
#' @param sample_size Number of observations to sample
#' @return Data frame of field IDs and names
list_user_observation_fields <- function(user_id = NULL, sample_size = 100) {
  config <- load_config()
  if (is.null(user_id)) user_id <- config$user_id
  
  cat(sprintf("Scanning %d observations for observation fields...\n", sample_size))
  
  # Fetch sample of observations
  result <- inat_get("/observations", list(
    user_id = user_id,
    per_page = min(sample_size, 200),
    page = 1
  ))
  
  if (is.null(result) || length(result$results) == 0) {
    cat("No observations found.\n")
    return(data.frame())
  }
  
  # Extract all observation field values
  all_fields <- list()
  
  for (i in seq_len(nrow(result$results))) {
    obs <- result$results[i, ]
    ofvs <- obs$ofvs[[1]]
    
    if (!is.null(ofvs) && is.data.frame(ofvs) && nrow(ofvs) > 0) {
      for (j in seq_len(nrow(ofvs))) {
        field_id <- ofvs$observation_field$id[j]
        field_name <- ofvs$observation_field$name[j]
        field_value <- ofvs$value[j]
        
        key <- as.character(field_id)
        if (is.null(all_fields[[key]])) {
          all_fields[[key]] <- list(
            id = field_id,
            name = field_name,
            count = 0,
            sample_values = c()
          )
        }
        all_fields[[key]]$count <- all_fields[[key]]$count + 1
        if (length(all_fields[[key]]$sample_values) < 3) {
          all_fields[[key]]$sample_values <- c(all_fields[[key]]$sample_values, field_value)
        }
      }
    }
  }
  
  if (length(all_fields) == 0) {
    cat("No observation fields found in sampled observations.\n")
    return(data.frame())
  }
  
  # Convert to data frame
  df <- do.call(rbind, lapply(all_fields, function(f) {
    data.frame(
      field_id = f$id,
      field_name = f$name,
      occurrences = f$count,
      sample_values = paste(f$sample_values, collapse = "; "),
      stringsAsFactors = FALSE
    )
  }))
  
  df <- df[order(-df$occurrences), ]
  rownames(df) <- NULL
  
  cat("\nObservation fields found:\n")
  print(df)
  cat("\nUse 'exclude_field_id = <field_id>' in generate_hugo_gallery() to exclude observations with that field.\n")
  
  invisible(df)
}

# ============================================================================
# Main Function
# ============================================================================

#' Generate Hugo Gallery from iNaturalist
#' 
#' @param output_dir Output directory for Hugo site (default: "hugo-gallery")
#' @param exclude_field_id Observation field ID to exclude photos (optional)
#' @param dry_run If TRUE, only show what would be done without downloading
#' @param verbose Print progress messages
#' @param max_observations Maximum observations to process (for testing)
#' 
#' @examples
#' # Generate gallery with default settings
#' generate_hugo_gallery()
#' 
#' # Exclude observations with specific field
#' generate_hugo_gallery(exclude_field_id = 12345)
#' 
#' # Preview without downloading
#' generate_hugo_gallery(dry_run = TRUE)
generate_hugo_gallery <- function(output_dir = NULL,
                                   exclude_field_id = NULL,
                                   dry_run = FALSE,
                                   verbose = TRUE,
                                   max_observations = NULL) {
  
  config <- load_gallery_config()
  
  # Use config values if not overridden
  if (is.null(output_dir)) {
    output_dir <- config$gallery$output_dir
  }
  if (is.null(exclude_field_id)) {
    exclude_field_id <- config$gallery$exclude_field_id
  }
  
  if (verbose) {
    cat("=== iNaturalist Hugo Gallery Generator ===\n")
    cat(sprintf("User: %s\n", config$user_id))
    cat(sprintf("Output: %s\n", output_dir))
    if (!is.null(exclude_field_id)) {
      cat(sprintf("Excluding field ID: %s\n", exclude_field_id))
    }
    if (dry_run) {
      cat("DRY RUN MODE - no files will be created\n")
    }
    cat("\n")
  }
  
  # Fetch observations
  if (verbose) cat("Fetching observations from iNaturalist...\n")
  
  observations <- get_all_observations_with_photos(
    user_id = config$user_id,
    exclude_field_id = exclude_field_id,
    verbose = verbose
  )
  
  if (nrow(observations) == 0) {
    cat("No observations found.\n")
    return(invisible(NULL))
  }
  
  # Limit for testing
  if (!is.null(max_observations) && nrow(observations) > max_observations) {
    observations <- observations[1:max_observations, ]
    if (verbose) cat(sprintf("Limited to %d observations for testing\n", max_observations))
  }
  
  # Organize into albums
  if (verbose) cat("\nOrganizing into albums...\n")
  albums <- organize_into_albums(observations, config)
  
  if (verbose) {
    cat(sprintf("Created %d albums:\n", length(albums)))
    for (key in names(albums)) {
      cat(sprintf("  - %s: %d observations\n", 
                  albums[[key]]$title, 
                  length(albums[[key]]$observations)))
    }
    cat("\n")
  }
  
  if (dry_run) {
    cat("Dry run complete. No files created.\n")
    return(invisible(list(
      observations = nrow(observations),
      albums = albums
    )))
  }
  
  # Initialize Hugo site
  init_hugo_site(output_dir, config, verbose)
  
  # Generate each album
  if (verbose) cat("\nGenerating albums and downloading photos...\n")
  
  total_photos <- 0
  for (key in names(albums)) {
    n <- generate_album(key, albums[[key]], output_dir, config, verbose)
    total_photos <- total_photos + n
  }
  
  # Create category index pages
  categories <- unique(sapply(albums, function(a) a$category))
  for (cat in categories) {
    cat_slug <- sanitize_slug(cat)
    cat_path <- file.path(output_dir, "content", cat_slug)
    dir.create(cat_path, recursive = TRUE, showWarnings = FALSE)
    
    cat_index <- sprintf('---
title: "%s"
---
', cat)
    writeLines(cat_index, file.path(cat_path, "_index.md"))
  }
  
  # Summary
  if (verbose) {
    cat("\n=== Generation Complete ===\n")
    cat(sprintf("Total observations: %d\n", nrow(observations)))
    cat(sprintf("Total albums: %d\n", length(albums)))
    cat(sprintf("Total photos: %d\n", total_photos))
    cat(sprintf("\nHugo site created at: %s\n", normalizePath(output_dir)))
    cat("\nTo build and preview:\n")
    cat(sprintf("  cd %s\n", output_dir))
    cat("  hugo mod get -u\n")
    cat("  hugo server\n")
  }
  
  invisible(list(
    output_dir = output_dir,
    observations = nrow(observations),
    albums = length(albums),
    photos = total_photos
  ))
}

# ============================================================================
# Command Line Interface
# ============================================================================

if (!interactive()) {
  args <- commandArgs(trailingOnly = TRUE)
  
  # Parse arguments
  output_dir <- NULL
  exclude_field_id <- NULL
  dry_run <- FALSE
  max_obs <- NULL
  
  i <- 1
  while (i <= length(args)) {
    if (args[i] == "--output" || args[i] == "-o") {
      output_dir <- args[i + 1]
      i <- i + 2
    } else if (args[i] == "--exclude-field") {
      exclude_field_id <- as.integer(args[i + 1])
      i <- i + 2
    } else if (args[i] == "--dry-run") {
      dry_run <- TRUE
      i <- i + 1
    } else if (args[i] == "--max") {
      max_obs <- as.integer(args[i + 1])
      i <- i + 2
    } else if (args[i] == "--help" || args[i] == "-h") {
      cat("Usage: Rscript generate_hugo_gallery.R [options]\n")
      cat("\nOptions:\n")
      cat("  -o, --output DIR      Output directory (default: hugo-gallery)\n")
      cat("  --exclude-field ID    Observation field ID to exclude\n")
      cat("  --dry-run             Preview without creating files\n")
      cat("  --max N               Limit to N observations (for testing)\n")
      cat("  -h, --help            Show this help\n")
      quit(status = 0)
    } else {
      i <- i + 1
    }
  }
  
  generate_hugo_gallery(
    output_dir = output_dir,
    exclude_field_id = exclude_field_id,
    dry_run = dry_run,
    max_observations = max_obs
  )
}

