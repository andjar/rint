library(httr)
library(jsonlite)

# Load configuration
load_config <- function(path = "config.json") {
  if (!file.exists(path)) {
    stop("config.json not found. Please create it.")
  }
  fromJSON(path)
}

# Generic authenticated GET
inat_get <- function(endpoint, query = list()) {
  config <- load_config()
  url <- paste0(config$api_url, endpoint)
  
  # Add authorization header if token is present
  headers <- list()
  if (!is.null(config$access_token) && config$access_token != "") {
    headers <- add_headers(Authorization = config$access_token)
  }
  
  response <- GET(url, query = query, do.call(add_headers, headers))
  
  if (status_code(response) != 200) {
    warning(paste("API request failed:", content(response, "text")))
    return(NULL)
  }
  
  fromJSON(content(response, "text", encoding = "UTF-8"))
}

# Generic authenticated POST
inat_post <- function(endpoint, body) {
  config <- load_config()
  url <- paste0(config$api_url, endpoint)
  
  response <- POST(
    url, 
    body = body, 
    encode = "json", 
    add_headers(Authorization = config$access_token)
  )
  
  if (status_code(response) >= 300) {
    warning(paste("API POST failed:", content(response, "text")))
    return(NULL)
  }
  
  fromJSON(content(response, "text", encoding = "UTF-8"))
}

# Generic authenticated PUT
inat_put <- function(endpoint, body) {
  config <- load_config()
  url <- paste0(config$api_url, endpoint)
  
  response <- PUT(
    url, 
    body = body, 
    encode = "json", 
    add_headers(Authorization = config$access_token)
  )
  
  if (status_code(response) >= 300) {
    warning(paste("API PUT failed:", content(response, "text")))
    return(NULL)
  }
  
  fromJSON(content(response, "text", encoding = "UTF-8"))
}

# Generic authenticated DELETE
inat_delete <- function(endpoint) {
  config <- load_config()
  url <- paste0(config$api_url, endpoint)
  
  response <- DELETE(
    url, 
    add_headers(Authorization = config$access_token)
  )
  
  if (status_code(response) >= 300) {
    warning(paste("API DELETE failed:", content(response, "text")))
    return(NULL)
  }
  
  TRUE
}

# Get Observations
get_observations <- function(user_id = NULL, taxon_id = NULL, place_id = NULL, per_page = 200, page = 1) {
  query <- list(
    user_id = user_id,
    taxon_id = taxon_id,
    place_id = place_id,
    per_page = per_page,
    page = page
  )
  # Remove nulls
  query <- query[!sapply(query, is.null)]
  
  inat_get("/observations", query)
}

# Create Annotation
create_annotation <- function(resource_id, attribute_id, value_id) {
  body <- list(
    annotation = list(
      resource_type = "Observation",
      resource_id = resource_id,
      controlled_attribute_id = attribute_id,
      controlled_value_id = value_id
    )
  )
  inat_post("/annotations", body)
}

# Set Observation Field Value
set_observation_field_value <- function(observation_id, observation_field_id, value) {
  # Check if it already exists to decide PUT vs POST?
  # The API usually handles POST for new field values.
  # Use /observation_field_values
  
  body <- list(
    observation_field_value = list(
      observation_id = observation_id,
      observation_field_id = observation_field_id,
      value = value
    )
  )
  inat_post("/observation_field_values", body)
}

# Update Observation Field Value (if we know the ID of the value itself)
update_observation_field_value <- function(id, value) {
  body <- list(
    observation_field_value = list(
      value = value
    )
  )
  inat_put(paste0("/observation_field_values/", id), body)
}


# Helper to find Controlled Terms (Annotations)
get_controlled_terms <- function() {
  inat_get("/controlled_terms")
}

