# Load libraries
library(dplyr)
library(here)
library(stringr)
library(lubridate)
library(tidyr)

# Establish date of the system for file labelling
date <- Sys.Date()
file_list<-list.files(here("reports", "Eligiblity_table_2526", "dropbox_data"))
dates <- as.Date(gsub(".*_(\\d{8})\\.csv", "\\1", file_list), format = "%Y%m%d")

#identify most recent file
latest_file <- file_list[which.max(dates)]
if (length(latest_file) == 0) stop("No enrollment CSV found in dropbox_data/")

# Output folders are gitignored and rebuilt on every run, so make sure they exist
for (d in c("data", "nonmatch_data", "heatmapdataweekly")) {
  dir.create(here("reports", "Eligiblity_table_2526", d), showWarnings = FALSE, recursive = TRUE)
}

# Pick the newest reference file for a prefix, using the MMDDYYYY date in its name
# (e.g. nwri_all_table_07082026.rds), so new base files are picked up without code edits
latest_base_file <- function(dir, prefix) {
  f <- list.files(dir, pattern = paste0("^", prefix, "_?\\d{8}\\.rds$"), full.names = TRUE)
  if (length(f) == 0) stop("No ", prefix, " file found in ", dir)
  d <- as.Date(sub(".*?(\\d{8})\\.rds$", "\\1", basename(f)), format = "%m%d%Y")
  chosen <- f[which.max(d)]
  cat("Using base file:", basename(chosen), "\n")
  chosen
}

#read in files

cat("Reading data from:", latest_file, "\n")
nwri_enrolled <- read.csv(here("reports", "Eligiblity_table_2526", "dropbox_data",latest_file),, na.strings = c("NA", ""))
dataapp <- nwri_enrolled  # same file; keep an untouched copy for the weekly heatmap below

base_dir <- here("reports", "Eligiblity_table_2526", "base_data")
nwri_all<-readRDS(latest_base_file(base_dir, "nwri_all_table"))
nwri_eligible<-readRDS(latest_base_file(base_dir, "nwri_eligible_table"))
MSID<-readRDS(latest_base_file(base_dir, "MSID"))

#run the code below if you want to remove the unmatched people

#get rid of double spaces
nwri_enrolled <- nwri_enrolled %>%
  mutate(across(where(is.character), str_squish)) 

#save the kids that are not fully matched (ie. the "lost" kids)
# and now clean up lost kids so that district names match up 
#UCP and KIPP and MATER schools will be considered NA because they don't seem to be stuck to one specific district
#the above has about 31 students so minimal data loss

# (Removed a bare expression here that printed student rows to the CI log, which is public.
#  To inspect UCP/KIPP/MATER rows, run it interactively on your own machine.)

lost_kids<-nwri_enrolled %>%
  filter(is.na(MappedDOESchool)) %>%
  mutate(DistrictName = str_to_upper(DistrictName)) %>%
  mutate(DistrictName = case_when(
    DistrictName == "MIAMI DADE" ~ "MIAMI-DADE",
    DistrictName == "FLORIDA SCHOOL FOR THE DEAF & BLIND" ~ "DEAF/BLIND",
    DistrictName == "VIRTUAL SCHOOL" ~ "FL VIRTUAL",
    DistrictName == "UF LAB SCHOOL" ~ "UF LAB SCH",
    DistrictName%in% c("IDEA","IDEA PUBLIC SCHOOLS" ) ~"IDEA PUB SCH",
    DistrictName == "FSU LAB SCHOOL" ~"FSU LAB SCH",
    DistrictName %in% c("UCP","KIPP","MATER") ~ NA, 
    DistrictName == "FAU LAB SCHOOL" ~"FAU LAB SCH",
    DistrictName == "SAN JOSE CHARTER" ~"DUVAL",
    DistrictName == "FAMU LAB SCHOOL" ~"FAMU LAB SCH",
    TRUE ~ DistrictName  )) 


nwri_eligible <-nwri_eligible %>%
  mutate(across(where(is.character), str_squish)) %>%
  mutate(grade = str_remove(grade, "^0+")) 
  
nwri_all <-nwri_all %>%
  mutate(across(where(is.character), str_squish)) %>%
  mutate(grade = str_remove(grade, "^0+")) 

enrolled_students <- nwri_enrolled %>%
  group_by(DistrictID, SchoolID, Grade) %>%
  summarise(n_enrolled =  n()) %>%
  ungroup() 

#here we remove Pre-K numbers
eligible_students<-nwri_eligible %>%
  filter(!grade == "P") %>%
  group_by(district,school, grade) %>%
  summarise(n_eligible =  n()) %>%
  ungroup() 

all_students<-nwri_all %>%
  filter(!grade == "P") %>%
  group_by(district,school,grade) %>%
  summarise(n_total =  n()) %>%
  ungroup() 


lost_kids_data<-left_join(lost_kids %>%
            group_by(DistrictName) %>%
            count(), MSID %>%
            distinct(DISTRICT,DISTRICT_NAME), by = c("DistrictName" = "DISTRICT_NAME")) %>%
  ungroup()

df<-all_students %>%
  left_join(eligible_students, by = c("district" = "district", "school" = "school", "grade" = "grade")) %>%
  left_join(enrolled_students, by = c("district" = "DistrictID", "school" = "SchoolID", "grade" = "Grade")) %>%
  left_join(
    MSID %>% select(DISTRICT, SCHOOL, DISTRICT_NAME, SCHOOL_NAME_LONG),
    by = c("district" = "DISTRICT", "school" = "SCHOOL")
  )



saveRDS(df, file =here("reports","Eligiblity_table_2526", "data",paste0("final_table",date,".rds")))
saveRDS(lost_kids_data, file =here("reports","Eligiblity_table_2526", "nonmatch_data",paste0("non_match_district",date,".rds")))


###setting up heat map for eligibility table

# generate full sequence of weekly labels from min week to current week
full_weeks <- seq(
  from = floor_date(as.Date("2025-06-22"), unit = "week"),
  to   = floor_date(Sys.Date(), unit = "week"),
  by = "week"
) %>%
  format("%Y-%m-%d")

enroll_heat_week<-dataapp %>%
  drop_na(AdmissionDate) %>%
  drop_na(DistrictID) %>%
  filter(AdmissionDate > "2025-06-22") %>%
  mutate(
    EnrollmentDate = as.Date(EnrollmentDate),
    AdmissionDate = as.Date(AdmissionDate),
    appdate_week = floor_date(EnrollmentDate, unit = "week"),
    enrolldate_week = floor_date(AdmissionDate, unit = "week")
  ) %>%
  # weekly labels instead of monthly
  mutate(
    app_week_label = format(appdate_week, "%Y-%m-%d"),
    enroll_week_label = format(enrolldate_week, "%Y-%m-%d")
  ) %>%
  left_join(
    MSID %>% select(DISTRICT, SCHOOL, DISTRICT_NAME, SCHOOL_NAME_LONG),
    by = c("DistrictID" = "DISTRICT", "SchoolID" = "SCHOOL")
  ) %>%
  group_by(DISTRICT_NAME, enroll_week_label) %>%
  count() %>%
  ungroup() %>%
  complete(DISTRICT_NAME, enroll_week_label = full_weeks, fill = list(n = 0)) %>%
  pivot_wider(names_from = "enroll_week_label", values_from = "n") %>%
  ungroup() %>%
  mutate(total = rowSums(across(where(is.numeric)))) %>%
  drop_na(DISTRICT_NAME)


enroll_heat_week1 <- enroll_heat_week %>%
  rename_with(
    ~ ifelse(.x %in% c("DISTRICT_NAME", "total"), .x, format(as.Date(.x), "%m-%d")),
    .cols = -DISTRICT_NAME
  ) 

saveRDS(enroll_heat_week1, file =here("reports","Eligiblity_table_2526", "heatmapdataweekly",paste0("heat_mapweekly",date,".rds")))
