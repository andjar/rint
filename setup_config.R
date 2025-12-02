source("R/inat_api.R")

find_and_save_ids <- function() {
  config <- load_config()
  
  # 1. Find Annotation IDs
  cat("Fetching Controlled Terms...\n")
  terms <- get_controlled_terms()
  
  # Navigate the terms structure (usually a list/df)
  # terms$results is a DF
  
  # Find "Alive or Dead" attribute
  # We look for label "Alive or Dead"
  attr_alive <- terms$results[terms$results$label == "Alive or Dead", ]
  if (nrow(attr_alive) > 0) {
    alive_attr_id <- attr_alive$id
    # Find "Alive" value inside this attribute
    # 'values' column is a list of DFs
    vals <- attr_alive$values[[1]]
    val_alive <- vals[vals$label == "Alive", ]
    alive_val_id <- val_alive$id
    
    cat("Found 'Alive or Dead' ID:", alive_attr_id, "\n")
    cat("Found 'Alive' ID:", alive_val_id, "\n")
    
    config$annotation_ids$alive_attribute_id <- alive_attr_id
    config$annotation_ids$alive_value_id <- alive_val_id
  } else {
    warning("Could not find 'Alive or Dead' attribute.")
  }
  
  # Find "Evidence of Presence" attribute
  attr_evidence <- terms$results[terms$results$label == "Evidence of Presence", ]
  if (nrow(attr_evidence) > 0) {
    evidence_attr_id <- attr_evidence$id
    vals <- attr_evidence$values[[1]]
    val_organism <- vals[vals$label == "Organism", ]
    organism_val_id <- val_organism$id
    
    cat("Found 'Evidence of Presence' ID:", evidence_attr_id, "\n")
    cat("Found 'Organism' ID:", organism_val_id, "\n")
    
    config$annotation_ids$organism_attribute_id <- evidence_attr_id
    config$annotation_ids$organism_value_id <- organism_val_id
  } else {
    warning("Could not find 'Evidence of Presence' attribute.")
  }
  
  # 2. Find Observation Fields (Banded, Banding assessed)
  # We need to search for them.
  
  cat("Searching for Observation Fields...\n")
  
  # Helper to search field
  search_field <- function(query) {
    res <- inat_get("/observation_fields", list(q = query))
    if (length(res$results) > 0) {
      return(res$results)
    }
    NULL
  }
  
  # Search for "Banded"
  banded_res <- search_field("Banded")
  if (!is.null(banded_res)) {
    # There might be many. We'll take the first exact match or print options.
    # Assuming "Banded" is the exact name the user refers to.
    # User might need to manually verify ID if there are duplicates.
    match <- banded_res[banded_res$name == "Banded", ]
    if (nrow(match) > 0) {
      config$field_ids$banded_field_id <- match$id[1]
      cat("Found 'Banded' Field ID:", match$id[1], "\n")
    } else {
      cat("Multiple/No exact match for 'Banded'. Please check config.\n")
    }
  }
  
  # Search for "Banding assessed"
  assessed_res <- search_field("Banding assessed")
  if (!is.null(assessed_res)) {
    match <- assessed_res[assessed_res$name == "Banding assessed", ]
    if (nrow(match) > 0) {
      config$field_ids$banding_assessed_field_id <- match$id[1]
      cat("Found 'Banding assessed' Field ID:", match$id[1], "\n")
    } else {
      cat("No exact match for 'Banding assessed'. You may need to create it on the website.\n")
    }
  }
  
  # 3. Save updated config
  write(toJSON(config, auto_unbox = TRUE, pretty = TRUE), "config.json")
  cat("Updated config.json with found IDs.\n")
}

if (sys.nframe() == 0) {
  find_and_save_ids()
}

