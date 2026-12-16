#' ---
#' title: "Sarah's time"
#' date: "`r Sys.Date()`"
#' output: pdf_document
#' ---

#+ echo=FALSE, results='hide'
knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE)

# Process clockify report
library(tidyverse)
library(clockify)


# Parameters to set -------------------------------------------------------

# change mth and proj_date, save, then run the line below

# rmarkdown::render("scripts/balance_time.R", output_file = here::here(paste0("reports/Sarah_time_report_", Sys.Date())))

mth <- "11"

# Date to project from. End of Clockify import (exclusive), start of outlook import
proj_date <- paste0("2026-", mth, "-25 23:00:00")


# Script body -------------------------------------------------------------

mth_end_date <- ceiling_date(ymd_hms(proj_date, tz = "EST"), unit = "month") - hours(1)

set_api_key(keyring::key_get("Clockify_API"))

dat_in <- reports_detailed(paste0("2026-", mth, "-01"), as.character(mth_end_date))

time_allot <- tribble(
  ~project_name, ~prop_time_ideal,
  "Ilona",    0.3,
  "Josie",    0.4,
  "EMDS",     0.1,
  "Scott",    0.2
)

dat_mth <- dat_in %>%
  select(project_name, task_id, start, end, duration) %>%
  mutate(duration = duration/60/60) %>%
  mutate(across(c(start, end), lubridate::as_datetime))

# get previous years hours
dat_old <- list.files(here::here("data"), pattern = "^hours", full.names = TRUE) %>%
  map(\(x) read_csv(x, show_col_types = FALSE)) %>% list_rbind()

dat <- dat_mth %>%
  bind_rows(dat_old) %>%
  distinct()

# Save hours
write_csv(dat_mth, here::here(paste0("data/hours_", mth,".csv")))

# On April first store old hours in csv
# write_csv(dat, "hours2024-2025.csv")

current_status <- dat %>%
  mutate(project_name = ifelse(project_name == "LERS", "EMDS", project_name)) %>%
  # Convert to only track LERS and ccviR as Josie and Ilona resp
  mutate(project_name = case_when(project_name == "ccviR" ~ "Ilona",
                                  TRUE ~ project_name)) %>%
  group_by(project_name) %>%
  filter(!project_name %in% c("Administrative", "Vacation")) %>%
  summarise(project_time = sum(duration)) %>%
  full_join(time_allot, by = join_by(project_name)) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(prop_time = project_time/sum(project_time),
         time_ideal = sum(project_time)*prop_time_ideal,
         dif_time = round(time_ideal - project_time, 2),
         dif_time_days = dif_time/8 %>% round(2))


admin_time <- dat %>% filter(project_name == "Administrative") %>%
  group_by(project_name) %>%
  summarise(project_time = sum(duration))

# import outlook calendar

out_file <- here::here("data/outlook_cal.csv")

system2(
  "powershell.exe",
  c(
    "-ExecutionPolicy", "Bypass",
    "-File", shQuote(here::here("scripts/get_outlook_cal.ps1")),
    shQuote(normalizePath(out_file,
                          winslash = "\\",
                          mustWork = FALSE))
  )
)

message("Calendar exported to: ", out_file)

# In Outlook go to calendar>File>Export>csv
o_cal_in <- read_csv(here::here("data/outlook_cal.csv"), show_col_types = FALSE)

o_cal1 <- o_cal_in %>%
  filter(str_detect(Subject, "Sarah w")) %>%
  mutate(project_name = str_remove(Subject, "Sarah w "),
         start = lubridate::mdy_hms(Start),
         end = lubridate::mdy_hms(End),
         n_days_add = interval(start, end)/days(1) - 1,
         .keep = "none") %>%
  # need to separate longer appointments into individual days or else there is overlap
  rowwise() %>%
  mutate(day = list(start + lubridate::days(0:n_days_add))) %>%
  unnest(day) %>%
  mutate(duration = 8) %>%
  filter(day >= proj_date)

o_cal <- o_cal1 %>%
  group_by(project_name) %>%
  summarise(project_time = sum(duration))

# Compare to expected time
projected_status <- dat %>%
  filter(!project_name %in% c("Administrative", "Vacation")) %>%
  mutate(project_name = ifelse(project_name == "LERS", "EMDS", project_name)) %>%
  # add_row(project_name = "to add", duration = 8*30) %>%
  group_by(project_name) %>%
  summarise(project_time = sum(duration)) %>%
  bind_rows(o_cal) %>%
  mutate(project_name = case_when(project_name == "ccviR" ~ "Ilona",
                                  TRUE ~ project_name)) %>%
  group_by(project_name) %>%
  summarise(project_time = sum(project_time)) %>%
  full_join(time_allot, by = join_by(project_name)) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(prop_time = project_time/sum(project_time),
         time_ideal = sum(project_time)*prop_time_ideal,
         dif_time = round(time_ideal - project_time, 2),
         dif_time_days = dif_time/8 %>% round(2))


#' Negative values indicate that the project is over its allocated time and
#' positive values show the amount of time owing to the project. Administrative
#' time includes LERS team meetings, mandatory training, vacation and sick leave.
#' It is not included in the time allocation calculation so it is shared
#' equally among all projects.
#'

#' ## `r paste0("Current status as of ", max(as.character(lubridate::as_date(dat$end))), ":\n")`
current_status %>%
  bind_rows(admin_time) %>% knitr::kable(digits = 4)

#' ## `r paste0("Projected status as of ", max(as.character(o_cal1$day)), ":\n")`
projected_status %>% knitr::kable(digits = 4)

# #' ## Time required to re-balance
# projected_status |> mutate(under = dif_time > 0) %>%
#   mutate(
#     s = sum(ifelse(under, dif_time, 0)) /
#       (1 - sum(ifelse(under, prop_time_ideal, 0))),
#     time_to_add = if_else(
#       under,
#       prop_time_ideal * s + dif_time,
#       0
#     ),
#     days_to_add = time_to_add / 8
#   ) %>%
#   select(project_name, time_to_add, days_to_add) %>%
#   knitr::kable(digits = 2)
