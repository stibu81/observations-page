library(httr2)
library(stringr)
library(cli)
library(jpeg)
library(clipr)

source("scripts/functions.R")


obs_data <- get_observation_data()

write_new_qmd_file(obs_data, c(""))
