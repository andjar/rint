source("R/inat_api.R")  # General functions in R/ folder

batch_update_annotations <- function() {
  config <- load_config()
  
  if (is.null(config$user_id)) {
    stop("User ID is not set in config.json")
  }
  
  cat("Fetching observations for user:", config$user_id, "\n")
  
  # Fetch all observations (looping through pages)
  all_obs <- list()
  page <- 1
  while (TRUE) {
    cat("Fetching page", page, "...\n")
    res <- get_observations(user_id = config$user_id, per_page = 200, page = page)
    
    # Handle potential data frame or list return
    num_results <- if (is.data.frame(res$results)) nrow(res$results) else length(res$results)
    
    if (num_results == 0) break
    
    # all_obs <- c(all_obs, res$results) # unused and potentially problematic
    
    # If results is a data frame (jsonlite default simplification)
    if (is.data.frame(res$results)) {
      # Convert rows to list for easier processing or keep as DF
      # Let's assume we process the dataframe directly if possible, 
      # but the 'annotations' column will be a list-column.
    } else {
      # If not a DF, it's a list
    }
    
    # For simplicity in this batch script, let's just work with the current page
    # to avoid storing massive data in memory if not needed, 
    # or just gather IDs to update.
    
    # Actually, let's process page by page to be safe.
    process_page_annotations(res$results, config)
    
    if (num_results < 200) break
    page <- page + 1
  }
  
  cat("Batch update completed.\n")
}

process_page_annotations <- function(obs_df, config) {
  if (nrow(obs_df) == 0) return()
  
  alive_attr_id <- config$annotation_ids$alive_attribute_id
  alive_val_id <- config$annotation_ids$alive_value_id
  organism_attr_id <- config$annotation_ids$organism_attribute_id
  organism_val_id <- config$annotation_ids$organism_value_id
  
  if (is.null(alive_attr_id) || is.null(alive_val_id) || 
      is.null(organism_attr_id) || is.null(organism_val_id)) {
    stop("Annotation IDs are not fully configured in config.json")
  }
  
  for (i in 1:nrow(obs_df)) {
    obs <- obs_df[i, ]
    obs_id <- obs$id
    anns <- obs$annotations[[1]] # List of annotations for this obs
    
    # Check "Alive"
    has_alive <- FALSE
    if (!is.null(anns) && nrow(anns) > 0) {
      if (alive_attr_id %in% anns$controlled_attribute_id) {
        has_alive <- TRUE
      }
    }
    
    if (!has_alive) {
      cat("Adding 'Alive' to Obs", obs_id, "\n")
      create_annotation(obs_id, alive_attr_id, alive_val_id)
      Sys.sleep(0.5) # Rate limiting
    }
    
    # Check "Organism"
    has_organism <- FALSE
    if (!is.null(anns) && nrow(anns) > 0) {
      if (organism_attr_id %in% anns$controlled_attribute_id) {
        has_organism <- TRUE
      }
    }
    
    if (!has_organism) {
      cat("Adding 'Organism' to Obs", obs_id, "\n")
      create_annotation(obs_id, organism_attr_id, organism_val_id)
      Sys.sleep(0.5) # Rate limiting
    }
  }
}

# Helper to sync Banded field to Banding Assessed
batch_sync_banded_fields <- function() {
  config <- load_config()
  
  source_field_id <- config$field_ids$banded_field_id
  target_field_id <- config$field_ids$banding_assessed_field_id
  
  if (is.null(source_field_id) || is.null(target_field_id)) {
    stop("Field IDs are not fully configured in config.json")
  }
  
  cat("Syncing 'Banded' -> 'Banding Assessed'...\n")
  
  # Fetch observations that have the "Banded" field
  # Use 'field_id' param if supported? No, usually use 'has[]=field_id' or just iterate.
  # But we can filter by project or just iterate recent obs.
  # Efficient way: get_observations(field_id = source_field_id)?
  # Undocumented but often works: &field:ID=...
  # Safer: Iterate user's obs.
  
  page <- 1
  while (TRUE) {
    cat("Fetching page", page, "...\n")
    res <- get_observations(user_id = config$user_id, per_page = 200, page = page)
    if (length(res$results) == 0) break
    
    obs_df <- res$results
    if (nrow(obs_df) == 0) break
    
    # Loop rows
    for (i in 1:nrow(obs_df)) {
      obs <- obs_df[i, ]
      ofvs <- obs$observation_field_values[[1]]
      
      # Check for Source Field
      source_val <- NULL
      target_exists <- FALSE
      
      if (!is.null(ofvs) && nrow(ofvs) > 0) {
        # Find source
        source_row <- ofvs[ofvs$observation_field_id == source_field_id, ]
        if (nrow(source_row) > 0) {
          source_val <- source_row$value[1]
        }
        
        # Check target
        if (target_field_id %in% ofvs$observation_field_id) {
          target_exists <- TRUE
        }
      }
      
      if (!is.null(source_val) && !target_exists) {
        # Map values
        new_val <- NULL
        val_lower <- tolower(source_val)
        
        if (grepl("yes", val_lower)) {
          new_val <- "Present"
        } else if (grepl("no", val_lower)) {
          new_val <- "Absent"
        } else if (grepl("unknown", val_lower) || grepl("unable", val_lower)) {
          new_val <- "Unable to Determine"
        }
        
        if (!is.null(new_val)) {
          cat("Syncing Obs", obs$id, ": Banded '", source_val, "' -> '", new_val, "'\n", sep="")
          set_observation_field_value(obs$id, target_field_id, new_val)
          Sys.sleep(0.5)
        }
      }
    }
    
    if (nrow(obs_df) < 200) break
    page <- page + 1
  }
}

if (sys.nframe() == 0) {
  # Run if sourced directly
  # batch_update_annotations()
}

