## code to prepare `DATASET` dataset goes here
ff <- tempfile()
md_lines <- readLines('data-raw/md_station_year.md')
cat(file = ff, md_lines, sep = "\n")

usethis::use_data(DATASET, overwrite = TRUE)
