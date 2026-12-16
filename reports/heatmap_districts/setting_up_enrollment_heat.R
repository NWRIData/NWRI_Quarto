library(lubridate)
library(dplyr)
library(tidyr)
library(here)
require(reactable)

date <- Sys.Date()
file_list<-list.files(here("reports", "heatmap_districts", "dropbox_data"))
dates <- as.Date(gsub(".*_(\\d{8})\\.csv", "\\1", file_list), format = "%Y%m%d")

latest_file <- file_list[which.max(dates)]
if (length(latest_file) == 0) stop("No enrollment CSV found in dropbox_data/")

for (d in c("heatmapdata", "heatmapdataweekly", "reactable_element", "weekly_legend")) {
  dir.create(here("reports", "heatmap_districts", d), showWarnings = FALSE, recursive = TRUE)
}

cat("Reading data from:", latest_file, "\n")
dataapp <- read.csv(here("reports", "heatmap_districts", "dropbox_data",latest_file))
MSID<-readRDS("reports/heatmap_districts/data/MSID_08112025.rds")
cat("Reading file from:", "reports/heatmap_districts/data/MSID_08112025.rds", "\n")

Enrollment_heat<-dataapp %>%
  drop_na(AdmissionDate) %>%
  drop_na(DistrictID) %>%
  filter(AdmissionDate > "2025-06-23") %>%
  mutate(EnrollmentDate = as.Date(EnrollmentDate),
         AdmissionDate = as.Date(AdmissionDate)) %>%
  mutate(appdate_month = floor_date(EnrollmentDate, unit = "month")) %>%
  mutate(appdate_week = floor_date(EnrollmentDate, unit = "week")) %>%
  mutate(enrolldate_month = floor_date(AdmissionDate, unit = "month")) %>%
  mutate(enrolldate_week = floor_date(AdmissionDate, unit = "week")) %>%
  mutate(appdate_month = month(appdate_month, label = TRUE, abbr = TRUE)) %>%
  mutate(enrolldate_month = month(enrolldate_month, label = TRUE, abbr = TRUE)) %>%
  mutate(
    app_month_label = format(appdate_week, "%b %Y")
  ) %>%
  mutate(
    enroll_month_label = format(enrolldate_week, "%b %Y")
  ) %>%
  left_join(.,MSID %>% select(DISTRICT, SCHOOL, DISTRICT_NAME, SCHOOL_NAME_LONG),
            by = c("DistrictID" = "DISTRICT", "SchoolID" = "SCHOOL")) %>%
  group_by(DISTRICT_NAME, enroll_month_label) %>%
  count() %>%
  ungroup() %>%
  complete(DISTRICT_NAME, enroll_month_label, fill = list(n = 0)) %>%
  pivot_wider(names_from = 'enroll_month_label', values_from = 'n')  %>%
  ungroup() %>%
  mutate(total = rowSums(across(where(is.numeric)))) %>%
  drop_na(DISTRICT_NAME)

enroll_month_cols <- Enrollment_heat %>%
  select(-DISTRICT_NAME) %>%
  select(-total) %>%
  colnames() 

month_order_enroll <- enroll_month_cols[order(as.Date(paste0("01 ", enroll_month_cols), format = "%d %b %Y"))]

Enrollment_heat <- Enrollment_heat %>%
  select(DISTRICT_NAME, all_of(month_order_enroll)) %>%
  mutate(total = rowSums(across(all_of(month_order_enroll))))

saveRDS(Enrollment_heat, file =here("reports","heatmap_districts", "heatmapdata",paste0("heat_map",date,".rds")))

full_weeks <- seq(
  from = floor_date(as.Date("2025-06-22"), unit = "week"),
  to   = floor_date(Sys.Date(), unit = "week"),
  by = "week"
) %>%
  format("%Y-%m-%d")

enroll_heat_week <- dataapp %>%
  drop_na(AdmissionDate) %>%
  drop_na(DistrictID) %>%
  filter(AdmissionDate > "2025-06-22") %>%
  mutate(
    EnrollmentDate = as.Date(EnrollmentDate),
    AdmissionDate = as.Date(AdmissionDate),
    appdate_week = floor_date(EnrollmentDate, unit = "week"),
    enrolldate_week = floor_date(AdmissionDate, unit = "week")
  ) %>%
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
  mutate(total = rowSums(across(where(is.numeric)), na.rm = TRUE)) %>%
  drop_na(DISTRICT_NAME)

namedates<-colnames(enroll_heat_week)[-c(1,ncol(enroll_heat_week))]
names<-format(as.Date(namedates), "%b %Y")
columns_headers<-data.frame(value =format(as.Date(namedates), "%m-%d") , name = names) %>%
  mutate(name =  as.character(name)) %>%
  group_by(name) |>
  nest()

enroll_heat_week1 <- enroll_heat_week %>%
  rename_with(
    ~ ifelse(.x %in% c("DISTRICT_NAME", "total"), .x, format(as.Date(.x), "%m-%d")),
    .cols = -DISTRICT_NAME
  ) 

objectlist<-list()
for (i in 1:length(columns_headers$name)) {
  
  objectlist[[i]]<-reactable::colGroup(name = columns_headers$name[[i]], 
                            columns = as.character(columns_headers$data[[i]][[1]]),
                            headerStyle = list(
                              borderRight = "1px solid white",
                              background = "grey",
                              color = "white",
                              fontWeight = "bold"
                            ))
  
}

legendweekly<-dataapp %>%
  drop_na(AdmissionDate) %>%
  drop_na(DistrictID) %>%
  filter(AdmissionDate > "2025-06-22") %>%
  mutate(
    EnrollmentDate = as.Date(EnrollmentDate),
    AdmissionDate = as.Date(AdmissionDate),
    appdate_week = floor_date(EnrollmentDate, unit = "week"),
    enrolldate_week = floor_date(AdmissionDate, unit = "week")
  ) %>%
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
  complete(DISTRICT_NAME, enroll_week_label, fill = list(n = 0)) %>%
  group_by(n) %>%
  filter(!duplicated(n))

saveRDS(enroll_heat_week1, file =here("reports","heatmap_districts", "heatmapdataweekly",paste0("heat_mapweekly",date,".rds")))

saveRDS(objectlist, file =here("reports","heatmap_districts", "reactable_element",paste0("coldefweekly",date,".rds")))
saveRDS(legendweekly, file =here("reports","heatmap_districts", "weekly_legend",paste0("legendweekly",date,".rds")))
