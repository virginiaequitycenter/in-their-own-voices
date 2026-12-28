# Pull data from VDOE on school and division-level chronic absenteeism
# Sam Toet
# Last Updated 12/7/2026

# Setup ----
library(here)
library(httr)
library(httr2)
library(janitor)
library(readxl)
library(tidyverse)

# Data pulled from https://www.doe.virginia.gov/data-policy-funding/data-reports/data-collection/special-education

# Create vector of urls:
urls <- c(
  "https://www.doe.virginia.gov/home/showpublisheddocument/85494/639269632460630000", # 2025-2026 - school
  "https://www.doe.virginia.gov/home/showpublisheddocument/85486/639269630354670000", # 2025-2026 - division
  "https://www.doe.virginia.gov/home/showpublisheddocument/85490/639269631391570000"  # 2025-2026 - state
  # "https://www.doe.virginia.gov/home/showpublisheddocument/65179/638918113454530000", # 2024-2025
  # "https://www.doe.virginia.gov/home/showpublisheddocument/57624/638629400729970000", # 2023-2024
  # "https://www.doe.virginia.gov/home/showpublisheddocument/49151/638302838303870000", # 2022-2023
  # "https://www.doe.virginia.gov/home/showpublisheddocument/20188/638043603951630000", # 2021-2022
  # "https://www.doe.virginia.gov/home/showpublisheddocument/20186/638043603940530000", # 2020-2021
  # "https://www.doe.virginia.gov/home/showpublisheddocument/20184/638043603927870000", # 2019-2020
  # "https://www.doe.virginia.gov/home/showpublisheddocument/20182/638043603917100000", # 2018-2019
  # "https://www.doe.virginia.gov/home/showpublisheddocument/20180/638043603903670000", # 2017-2018
  # "https://www.doe.virginia.gov/home/showpublisheddocument/20178/638043603892400000") # 2016-2017
   )

# Create vector of destination file names:
dest <- paste0("data/raw_", c("school", "div", "state"), ".xlsx")

if (!dir.exists(here("data/"))) {
  dir.create(here("data/"))
}

# Download ----
# Use headers to masquerade as a browser by manually supplying your user-agent,
# otherwise you'll get a Error 403: Forbidden. You'll need to do this every time you
# update one of your browsers. 

# To get your user agent: 
# 1. Open url above (in Chrome): https://www.doe.virginia.gov/data-policy-funding/data-reports/data-collection/special-education
# 2. Right click anywhere on the page and select INSPECT
# 3. Navigate to NETWORK tab 
# 4. Resubmit the api request by selecting one of the school download links as an example 
# 5. Click on the request (it will start with image.aspx?...)
# 6. Scroll down to REQUEST HEADERS
# 7. Copy the text after USER-AGENT and paste it into field below

headers = c(
  'user-agent' = 'Mozilla/5.0 (Linux; Android 16; Pixel 10) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Mobile Safari/537.36'
)

custom_dl_func = function(file, dest) {
  res <- GET(url = file, add_headers(.headers = headers))
  bin <- content(res, "raw")
  writeBin(bin, dest)
}

walk2(urls, dest, custom_dl_func)

# Read ----
files <- list.files("data", pattern = ".xlsx", full.names = TRUE)
raw <- map_dfr(files, ~read_excel(.x, col_types = "text")) 

all_students <- raw %>%
  clean_names() %>%
  mutate(across(number_of_chronically_absent_students:percent_chronically_absent, ~ as.numeric(.x)))

write_csv(all_students, "all_students.csv")

# SC Localities
sc_localities <- c("Danville",
                   "Hampton",
                   "Hopewell",
                   "Newport News",
                   "Norfolk", 
                   "Petersburg", 
                   "Portsmouth",
                   "Richmond",
                   "Roanoke")

sc_data <- raw %>%
  clean_names() %>%
  filter(grepl(paste(sc_localities, collapse = "|"), div_name),
         !grepl("County", div_name)) %>%
  mutate(across(number_of_chronically_absent_students:percent_chronically_absent, ~ as.numeric(.x)))

write_csv(sc_data, "sc_data.csv")

state <- raw %>%
  clean_names() %>%
  filter(is.na(div_name)) %>%
  mutate(across(number_of_chronically_absent_students:percent_chronically_absent, ~ as.numeric(.x)))

write_csv(state, "state.csv")

## Over Time ----

# Create vector of urls:
urls_time <- c(
  "https://www.doe.virginia.gov/home/showpublisheddocument/85486/639269630354670000",  # 25-26 - div
  "https://www.doe.virginia.gov/home/showpublisheddocument/85490/639269631391570000",  # 25-26 - state
  "https://www.doe.virginia.gov/home/showpublisheddocument/75918/639069119178700000",  # 24-25 - div
  "https://www.doe.virginia.gov/home/showpublisheddocument/75922/639069120061970000",  # 24-25 - state
  "https://www.doe.virginia.gov/home/showpublisheddocument/57626/638629401010830000",  # 23-24 - div
  "https://www.doe.virginia.gov/home/showpublisheddocument/57620/638629400079900000",  # 23-24 - state
  "https://www.doe.virginia.gov/home/showpublisheddocument/49153/638313157065100000",  # 22-23 - div
  "https://www.doe.virginia.gov/home/showpublisheddocument/49143/638302836677900000",  # 22-23 - state
  "https://www.doe.virginia.gov/home/showpublisheddocument/20174/638043603867670000",  # 21-22 - div
  "https://www.doe.virginia.gov/home/showpublisheddocument/20202/638043603992270000",  # 21-22 - state
  "https://www.doe.virginia.gov/home/showpublisheddocument/43132/638145694580670000",  # 20-21 - div
  "https://www.doe.virginia.gov/home/showpublisheddocument/20200/638043603986470000",  # 20-21 - state
  "https://www.doe.virginia.gov/home/showpublisheddocument/20170/638043603853630000",  # 19-20 - div
  "https://www.doe.virginia.gov/home/showpublisheddocument/20198/638043603981770000",  # 19-20 - state
  "https://www.doe.virginia.gov/home/showpublisheddocument/20168/638043603847370000",  # 18-19 - div
  "https://www.doe.virginia.gov/home/showpublisheddocument/20196/638043603977270000"   # 18-19 - state
)

# Create vector of destination file names:
yrs <- paste(25:18, 26:19, sep = "-")
labels <- paste0(rep(yrs, each = 2), "-", c("div", "state"))
dest <- paste0("data/time/raw_", labels, ".xlsx")

walk2(urls, dest, custom_dl_func)

files_time <- list.files("data/time", pattern = ".xlsx", full.names = TRUE)
raw_time <- map_dfr(files_time, ~read_excel(.x, col_types = "text")) 

time <- raw_time %>%
  clean_names() %>%
  mutate(across(number_of_chronically_absent_students:percent_chronically_absent, ~ as.numeric(.x)))

write_csv(time, "time.csv")

# Enrollment ----

# Fall Membership by Division 

enroll_div <- read_csv("data/fall_membership_statistics_div.csv") %>%
  clean_names() %>%
  filter(grepl(paste(sc_localities, collapse = "|"), division_name),
         !grepl("County", division_name)) %>%
  rename(div_name = division_name)

write_csv(enroll_div, "enroll_div.csv")

# Fall Membership by School

enroll_sch <- read_csv("data/fall_membership_statistics_sch.csv") %>%
  clean_names()

write_csv(enroll_sch, "enroll_sch.csv")

# School Quality Profiles ----
# download data from https://schoolquality.virginia.gov/download-data

library(httr2) # requires base pipe?

get_quality <- function(level = c("divisions", "schools", "state")) {
  level <- match.arg(level)
  
  body <- list(
    level          = level,
    `divisions[]`  = "any",
    type           = "learningClimate",   # School Environment
    `indicators[]` = "absenteeism",       # Chronic Absenteeism
    year           = "current"            # "current" or "all"
  )
  if (level == "schools") body[["schools[]"]] <- "any"
  
  resp <- request("https://schoolquality.virginia.gov/download-data") |>
    req_body_form(!!!body) |>
    req_perform()
  
  # File has 3 preamble lines (title, date, blank) before the header
  read_csv(resp_body_string(resp), skip = 3, na = "<", show_col_types = FALSE) |>
    janitor::clean_names()
}

q_div <- get_quality("divisions") 
q_sch <- get_quality("schools")
write_csv(q_sch, "q_sch.csv")

q_state <- get_quality("state") 

quality <- bind_rows(q_state, q_div, q_sch) %>%
  filter(subgroup %in% c("All Students", "Female", "Male")) %>%
  mutate(school_year = "2025-2026", 
         level = tolower(level),
         division = str_remove(division, " Public Schools$")) %>%
  select(school_year, level, subgroup, division, school, 
         n_ca = count_above_10, pct_ca = percent_above_10)

write_csv(quality, "quality.csv")
