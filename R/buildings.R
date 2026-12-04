# Buildings Database Search --------------------------------------------------------

#' Search Buildings in Your Organization
#'
#' Search buildings in your organization by ID or name.
#'
#' @inheritParams orgs
#' @inheritParams buildings
#' @inheritParams verbose
#'
#' @return A dataframe containing the matched building(s).
#'
#' @examples
#' \dontrun{
#' # Search by building IDs
#' search_buildings(buildings = c(427, 428))
#'
#' # Search by name
#' search_buildings(buildings = "Laboratory")
#'
#' # Mixed search
#' search_buildings(buildings = c(427, "Laboratory"))
#' }
#'
#' @export
search_buildings <- function(orgs = NULL,
                             buildings = NULL,
                             verbose = TRUE) {

  if(is.null(c(buildings,orgs))){
 stop("Please provide 'orgs and/or 'buildings' paramters.")
    }

  if (any(trimws(as.character(c(buildings, orgs))) == "")) {
    stop("'orgs' or 'buildings' cannot contain empty strings.", call. = FALSE)
  }

  all_buildings <- api.request(endpoint = "buildings",
                               verbose = FALSE)

  all_buildings <- .filter_by_orgs(all_buildings, orgs, verbose)

  if (is.numeric(buildings)) {
    result <- all_buildings %>%
      dplyr::filter(id %in% buildings)

  } else {
    search_text <- paste(buildings, collapse = "|")

    result <- all_buildings %>%
      dplyr::filter(id %in% buildings | grepl(search_text, name, ignore.case = TRUE))

  }


  if (!is.null(buildings) && nrow(result) == 0) {
    stop("No matching buildings found. Please check your input.", call. = FALSE)
  }

  if (verbose && nrow(result) > 0) {
    cat(sprintf("Found %d building(s): %s\n", nrow(result), paste(result$name, collapse = ", ")))
  }

  return(result)
}

# Point Selector Search ----------------------------------------------------------

#' Point Selector Template
#'
#' Create a query template to select metadata points.
#'
#' @returns An empty named list of possible point selection criteria.
#'
#' @examples
#' \dontrun{
#' query <- PointSelector()
#'
#' query$buildings <- 101
#' query$equipment_types <- 'HVAC/AHU'
#' query$point_types <- c('supply_air_temperature_sensor','supply_air_static_pressure_sensor')
#' }
#'
#' @export
PointSelector <- function(){
  query <- list(
    orgs = '',
    buildings = '',
    point_ids = '',
    point_names = '',
    point_topics = '',
    updated_since = '',
    point_types = '',
    equipment = '',
    equipment_types = ''
  )

  return(query)
}


#' Select Points Based on Query
#'
#' Use a query generated from `PointSelector()` to fetch matching point metadata via a POST API request.
#'
#' @param query A named list, typically created using `PointSelector()`, defining filter criteria such as buildings, point types, or equipment.
#' @inheritParams verbose
#' @return A named list of all the selected buildings, equipment IDs, equipment_types, point_types & point IDs for that category.
#'
#' @examples
#' \dontrun{
#' query <- PointSelector()
#' query$buildings <- 427
#' query$equipment_types <- 'HVAC/AHU'
#' query$point_types <- c('supply_air_temperature_sensor','supply_air_static_pressure_sensor')
#'
#' points <- select_points(query)
#' }
#'
#' @export
select_points <- function(query, verbose = TRUE){

  # Convert `updated_since` if specified
  if (!is.null(query$updated_since) && query$updated_since != "") {
    query$updated_since <- as.numeric(as.POSIXct(query$updated_since, tz = "UTC"))
  }

  # Drop empty values
  query <- query[query != ""]

  # Wrap each non-empty field in a list
  query <- lapply(query, as.list)

  # POST the query to the endpoint
  endpoint <- "points/select"
  response <- api.request(
    endpoint = endpoint,
    method = "POST",
    request_body = query,
    verbose = verbose
  )

  return(response)
}


# Points by ID ---------------------------------------------------------

#' Get Points by ID
#'
#' Queries point metadata by a list of point IDs.
#'
#' @inheritParams point_ids
#' @inheritParams verbose
#'
#' @return A `data.frame` containing metadata of the requested points. Returns an empty `data.frame` if no points are found.
#'
#' @examples
#' \dontrun{
#' points <- get_points_by_ids(c(10000, 10001))
#'
#' query <- PointSelector()
#' query$buildings <- 101
#' query$equipment_types <- 'HVAC/AHU'
#' query$point_types <- c('supply_air_temperature_sensor', 'supply_air_static_pressure_sensor')
#'
#' selection <- select_points(query)
#' points <- get_points_by_ids(selection$points)
#' }
#'
#' @export
get_points_by_ids <- function(point_ids, verbose = TRUE){

  if (length(point_ids) == 0) {
    warning("No point IDs provided.")
    return(data.frame())
  }

  id_unlist <- unlist(point_ids)

  # Separate point ids into chunks of 500 to stay under URL length limits
  chunks <- split(id_unlist, ceiling(seq_along(id_unlist) / 500))

  points_by_chunk <- chunks %>%
    purrr::map(function(chunk) {
      encoded_ids <- URLencode(toJSON(chunk), reserved = TRUE)
      endpoint <- paste0("points?point_ids=", encoded_ids)

      points_chunk <- api.request(endpoint = endpoint, verbose = verbose)

      # Flatten nested data.frame columns (e.g. equipment_enums) into top-level
      # columns (equipment_enums.<name>); rbind.fill can't combine data.frame columns
      points_chunk <- jsonlite::flatten(points_chunk)

      # Combine all state_text columns (state_text, state_text.*) into one
      # state_text column, separated by ", "
      state_cols <- grep("^state_text", names(points_chunk), value = TRUE)
      if (length(state_cols) > 0) {
        points_chunk <- points_chunk %>%
          rowwise() %>%
          mutate(state_text = paste(na.omit(unlist(c_across(all_of(state_cols)))), collapse = ", ")) %>%
          ungroup() %>%
          select(-any_of(setdiff(state_cols, "state_text")))
      }

      points_chunk
    })

  # Combine all chunks in a single pass (rbind.fill accepts a list
  # directly), instead of growing the data.frame one rbind at a time
  all_points <- plyr::rbind.fill(points_by_chunk)

  all_points %>%
    # Normalize and separate rows by equip_id
    mutate(across(equip_id, ~ gsub("c\\(|\\)", "", .))) %>% # Remove "c()" if present
    separate_rows(equip_id, sep = ",\\s*") %>%      # Split by comma and optional space
    mutate(across(equip_id, ~ suppressWarnings(as.numeric(.)))) %>%
    mutate(across(id, ~ as.numeric(.))) %>%
    convert_to_datetime()

}


# Equipment by ID ---------------------------------------------------------

#' Get Equipment by ID
#'
#' Queries equipment metadata by equipment IDs.
#'
#' @inheritParams equipment_ids
#' @inheritParams verbose
#'
#' @return A `data.frame` containing metadata of the requested equipment. Returns an empty list if no matches are found.
#'
#' @examples
#' \dontrun{
#' equipment <- get_equipment_by_ids(c(1000, 1001))
#'
#' query <- PointSelector()
#' query$buildings <- 101
#' query$equipment_types <- 'HVAC/AHU'
#' selection <- select_points(query)
#'
#' equipment <- get_equipment_by_ids(selection$equipment)
#' }
#'
#' @export
get_equipment_by_ids <- function(equipment_ids, response_body = "string", verbose = TRUE){

  if (length(equipment_ids) == 0) {
    warning("No equipment IDs provided.")
    return(data.frame())
  }

  equipment_ids <- .as_list_if_scalar(equipment_ids)

  request_body <- list(equipment_ids = equipment_ids)

  # Always fetched as parsed JSON: the relationship fields are flattened from
  # the raw structure below (jsonlite's data.frame simplification can't
  # reliably tell an empty link_types entry from a missing one).
  equipment <- api.request(
    endpoint = "equipment/query",
    method = "POST",
    request_body = request_body,
    response_body = "json",
    verbose = verbose
  )

  if (response_body == "json" || length(equipment) == 0) {
    return(equipment)
  }

  # Relationship fields -> equipment_relationships_sources/_targets and
  # location_relationships_sources/_targets. Each cell is a data.frame with
  # one row per (related item, link type): link_types become entries of a
  # single `link_type` column.
  rel_fields <- c("equipment_relationships", "location_relationships")

  flatten_relationships <- function(rels) {
    if (length(rels) == 0) {
      return(data.frame(link_type = character()))
    }
    dplyr::bind_rows(lapply(rels, function(r) {
      link_types <- names(r$link_types)
      data.frame(r[setdiff(names(r), "link_types")],
                 link_type = if (is.null(link_types)) NA_character_ else link_types)
    }))
  }

  # Everything except the relationship fields becomes the regular data.frame
  equipment_df <- lapply(equipment, function(e) e[setdiff(names(e), rel_fields)]) %>%
    jsonlite::toJSON(auto_unbox = TRUE, null = "null") %>%
    jsonlite::fromJSON(flatten = TRUE)

  for (field in rel_fields) {
    for (side in c("sources", "targets")) {
      equipment_df[[paste0(field, "_", side)]] <-
        lapply(equipment, function(e) flatten_relationships(e[[field]][[side]]))
    }
  }

  return(equipment_df)
}


# Get Devices --------------------------------------------------

#' Get Published Devices
#'
#' Queries published devices by building IDs.
#'
#' @inheritParams building_ids
#' @inheritParams verbose
#'
#' @return A `data.frame` containing metadata of the published devices for the requested building IDs. Returns an empty list if no matches are found.
#'
#' @examples
#' \dontrun{
#' devices <- get_published_devices(building_ids = c(427, 428))
#' }
#'
#' @export
get_published_devices <- function(building_ids, verbose = TRUE){

  published_devices <- building_ids %>%
    lapply(function(id) {
      api.request(endpoint = paste0("buildings/", id, "/devices"),
                  verbose = verbose, response_body = "json") %>%
        jsonlite::toJSON() %>%
        jsonlite::fromJSON(flatten = TRUE)
    }) %>%
    bind_rows()

  if (nrow(published_devices) == 0) {
    cat(sprintf("No Published devices found."))
    published_devices <- data.frame(id = NULL)
  } else {
    published_devices <- published_devices %>%
      select_if(names(.) %in% c(
        "building_id", "id", "name", "device_id", "deployment_site", "subdeployment_type",
        "properties.modelName", "properties.vendorName",
        "properties.address", "properties.location", "properties.last_discovery")) %>%
      convert_to_datetime() %>%
      mutate(across(id, ~ as.numeric(.)))
  }

  published_devices
}


# Metadata ----------------------------------------------------------------

#' GET Metadata
#'
#' Retrieves live points and equipment for a given building or selection and outputs a clean metadata data.frame.
#'
#' @inheritParams buildings
#' @inheritParams orgs
#' @inheritParams point_ids
#' @inheritParams point_names
#' @inheritParams point_topics
#' @inheritParams updated_since
#' @inheritParams point_types
#' @inheritParams equipment_ids
#' @inheritParams equipment_types
#' @inheritParams verbose
#'
#' @return A data.frame of clean metadata from the parameters provided.
#'
#' @examples
#' \dontrun{
#' metadata <- get_metadata (orgs = "Onboard", point_types = "supply_air_temperature_sensor")
#'
#' metadata <- get_metadata(buildings = c(427, "Laboratory"),equipment_types = c("HVAC/AHU","HVAC/VAV"))
#' }
#' @export
get_metadata <- function(orgs = NULL,
                         buildings = NULL,
                         point_ids = NULL,
                         point_names = NULL,
                         point_topics = NULL,
                         updated_since = NULL,
                         point_types = NULL,
                         equipment_ids = NULL,
                         equipment_types = NULL,
                         verbose = TRUE) {

  if (!is.null(orgs) | !is.null(buildings)) {
    building_ids <- search_buildings(orgs = orgs, buildings = buildings)$id
  } else {
    building_ids = NULL
  }
  
  if (all(sapply(list(orgs,buildings,point_ids,point_names,point_topics,updated_since,
                      point_types,equipment_ids,equipment_types),is.null))) {
    stop("Please provide atleast one building parameter to run query.")
  }

  query <- PointSelector()
  query$orgs = orgs
  query$buildings <- building_ids
  query$point_ids = point_ids
  query$point_names = point_names
  query$point_topics = point_topics
  query$updated_since = updated_since
  query$point_types = point_types
  query$equipment = equipment_ids
  query$equipment_types = equipment_types

  # Run query to get selection
  selection <- select_points(query, verbose = FALSE)

  if (length(selection$points) == 0) stop("No metadata found.")

  if (verbose) cat(sprintf("Querying %s points...\n", length(selection$points)))
  points_data <- get_points_by_ids(point_ids = selection$points, verbose = FALSE)

  if (verbose) cat(sprintf("Querying %s equipment...\n", length(selection$equipment)))
  equip_data <- get_equipment_by_ids(equipment_ids = selection$equipment, verbose = FALSE)

  if (verbose) cat("Querying devices...\n")
  devices_data <- get_published_devices(building_ids = selection$buildings, verbose = FALSE)

  names(points_data) <- paste0("p.", names(points_data))
  names(equip_data) <- paste0("e.", names(equip_data))
  names(devices_data) <- paste0("d.", names(devices_data))

  # Join points, equipment & devices metadata
  metadata <- full_join(equip_data, points_data, by = c("e.id" = "p.equip_id")) %>%
    mutate(
      p.tagged_units = ifelse(is.na(p.tagged_units), p.units, as.character(p.tagged_units)))  %>%
    left_join(devices_data, by = c("p.published_device_id" = "d.id")) %>%
    # Rename some fields
    rename(
      e.equipment_id = e.id,
      p.point_id = p.id,
      p.point_type = p.type,
      e.equip_type = e.equip_type_tag,
      building_id = e.building_id) %>%
    select(where(~ !all(is.na(.))))

  # Drop irrelevant columns
  drop_cols <- paste(c(
    "p.building_id", "d.building_id", "_type_name", "_type_abbr", "_subtype",
    "flow", "\\.y", "measurement",
    "raw_unit_id", "hash", "e.points", "e.tags", "equipment_enums"
  ), collapse = "|")

  metadata <- metadata %>%
    select(-matches(drop_cols)) %>%
    select(sort(tidyselect::peek_vars()))

  if (verbose) cat("Metadata generated.\n")
  return(metadata)
}
