# helper to send a request to iNaturalist.
# copied from simpleTaxonomy
req_inat <- function(url) {
  resp <- httr2::request(url) %>%
      httr2::req_retry(max_tries = 2) %>% 
      httr2::req_throttle(capacity = 50) %>% 
      httr2::req_perform()

  httr2::resp_body_json(resp, simplifyVector = TRUE)
}


# directories 
.qmd_dir <- file.path("observations", "qmd")
.img_dir <- file.path("observations", "img")


get_base_file_name <- function(obs_data) {
  str_replace(obs_data$scientific_name, " ", "_") %>% 
    paste0("_")
}

get_new_qmd_file_name <- function(obs_data) {
  base_file_name <- get_base_file_name(obs_data)

  qmds <- list.files(.qmd_dir, base_file_name)
  nums <- str_extract(qmds, "_(\\d+)\\.qmd$", group = 1) %>% 
    as.integer()

  new_num <- max(nums, 0) + 1
  file.path(
    .qmd_dir, paste0(base_file_name, new_num, ".qmd")
  )
}


get_image_file_names <- function(qmd_file_name) {
  img_pattern <- basename(qmd_file_name) %>% 
    str_remove("\\.qmd$")
  images <- list.files(.img_dir, img_pattern, full.names = TRUE)

  taxon_name <- str_replace_all(img_pattern, "[_1-9]", " ") %>% 
    str_squish()
  if (length(images) == 0) {
    cli_abort("No images found for {taxon_name}.")
  }
  cli_alert_success(
    "Found {length(images)} image{?s} for {taxon_name}."
  )

  images
}


extract_observation_id <- function(file) {
  obs_url <- "https://www.inaturalist.org/observations/"
  readLines(file) %>% 
    str_subset(obs_url) %>% 
    str_extract(
      paste0(obs_url, "(\\d+)"), group = 1
    ) %>% 
    as.integer()
}


get_observation_data <- function(obs_id) {
  api_url <- str_glue(
    "https://api.inaturalist.org/v2/observations?id={obs_id}",
    "&order=desc&order_by=created_at&fields=user.id%2Cspecies_guess",
    "%2Ctaxon.name%2Cobserved_on%2Cgeojson"
  )

  resp <- req_inat(api_url)$results

  # check that it is one of my observations to avoid errors
  if (resp$user$id != 10552899) {
    cli_abort("Not one of my observations!")
  }

  # create a flat list with the relevant fields
  obs_data <- list(
    obs_id = as.character(obs_id),
    # replace German Eszett by Swiss ss
    common_name = str_replace(resp$species_guess, "ß", "ss"),
    # keep at most two words. This shortens subspecies to species
    scientific_name = resp$taxon$name %>% 
      str_split_1(" ") %>% 
      head(n = 2) %>% 
      paste(collapse = " "),
    date = resp$observed_on,
    lat = as.character(resp$geojson$coordinates[[1]][2]),
    lon = as.character(resp$geojson$coordinates[[1]][1])
  )

  cli_alert_info(
    "Observation: {obs_data$common_name} ({obs_data$scientific_name})"
  )

  # check whether the observation has already been used
  ex_obs_ids <- get_base_file_name(obs_data) %>% 
    list.files(path = .qmd_dir, full.names = TRUE) %>% 
    vapply(extract_observation_id, integer(1))
  if (obs_id %in% ex_obs_ids) {
    cli_abort("This observation has already been used.")
  }

  # print the name of the first image and copy it to the clipboard
  image_name <- get_new_qmd_file_name(obs_data) %>%
    basename() %>% 
    str_replace("\\.qmd", "a.jpg")
  cli_alert_info("Name the first image {image_name}.")
  write_clip(image_name)

  obs_data
}


write_new_qmd_file <- function(obs_data, categories) {
  if (identical(categories, "") || length(categories) == 0) {
    cli_abort("Please specify al least one category")
  }

  new_qmd_file <- get_new_qmd_file_name(obs_data)

  images <- get_image_file_names(new_qmd_file)
  img_paths <- paste0("../img/", basename(images))

  # determine orientation of images. Use a width of 60% for portrait.
  is_portrait <- function(file) {
    dim <- dim(readJPEG(file))
    dim[1] > dim[2]
  }
  img_is_portrait <- vapply(images, is_portrait, logical(1))
  img_opts <- dplyr::if_else(img_is_portrait, "{width=60%}", "")

  img_insert <- str_glue(
      "![{obs_data$scientific_name}]({img_paths}){img_opts}"
    ) %>% 
    paste(collapse = "\n\n")

  # prepare the categories
  cat_insert <- paste("  -", categories, collapse = "\n")

  # read the template qmd file
  template <- readLines(file.path("scripts", "_observation_template.qmd"))

  new_qmd <- template %>% 
    str_replace("COMMON_NAME", obs_data$common_name) %>% 
    str_replace("SCIENTIFIC_NAME", obs_data$scientific_name) %>% 
    str_replace("DATE", obs_data$date) %>% 
    str_replace("OBS_ID", obs_data$obs_id) %>% 
    str_replace("LAT", obs_data$lat) %>% 
    str_replace("LON", obs_data$lon) %>% 
    str_replace("CATEGORIES", cat_insert) %>% 
    str_replace("IMAGE1", img_paths[1]) %>% 
    str_replace("IMAGES", img_insert)

  writeLines(new_qmd, new_qmd_file)

  invisible(new_qmd)
}