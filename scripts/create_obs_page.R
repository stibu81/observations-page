library(httr2)
library(stringr)
library(cli)
library(jpeg)


# helper to send a request to iNaturalist.
# copied from simpleTaxonomy
req_inat <- function(url) {
  resp <- httr2::request(url) %>%
      httr2::req_retry(max_tries = 2) %>% 
      httr2::req_throttle(capacity = 50) %>% 
      httr2::req_perform()

  httr2::resp_body_json(resp, simplifyVector = TRUE)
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
  list(
    obs_id = as.character(obs_id),
    common_name = resp$species_guess,
    scientific_name = resp$taxon$name,
    date = resp$observed_on,
    lat = as.character(resp$geojson$coordinates[[1]][2]),
    lon = as.character(resp$geojson$coordinates[[1]][1])
  )
}


write_new_qmd_file <- function(obs_data, categories) {
  # get the name of the new qmd file
  base_file_name <- str_replace(obs_data$scientific_name, " ", "_") %>% 
    paste0("_")

  qmd_dir <- file.path("observations", "qmd")
  qmds <- list.files(qmd_dir, base_file_name)
  nums <- str_extract(qmds, "_(\\d+)\\.qmd$", group = 1) %>% 
    as.integer()

  new_num <- max(nums, 0) + 1
  new_qmd_file <- file.path(
    qmd_dir, paste0(base_file_name, new_num, ".qmd")
  )

  # find image files for this observations
  img_dir <- file.path("observations", "img")
  images <- list.files(img_dir, paste0(base_file_name, new_num))
  img_paths <- paste0("../img/", images)

  # determine orientation of images. Use a width of 60% for portrait.
  is_portrait <- function(file) {
    dim <- dim(readJPEG(file))
    dim[1] > dim[2]
  }
  img_is_portrait <- vapply(file.path(img_dir, images), is_portrait, logical(1))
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

  new_qmd_file <- file.path(
    qmd_dir, paste0(base_file_name, new_num, ".qmd")
  )
  writeLines(new_qmd, new_qmd_file)

  new_qmd
}


obs_data <- get_observation_data(407557763)
cli_alert(
  "Observation: {obs_data$common_name} ({obs_data$scientific_name})"
)

write_new_qmd_file(obs_data, c("Insect"))
