library(tidyverse)
library(lubridate)
library(here)

select <- dplyr::select

multinight_y4_final <- read_csv(here("data", "actigraphy", "multinight_y4_final.csv")) 

multinight_y8_final <- read_csv(here("data", "actigraphy", "multinight_y8_final.csv"))

singlenight_y4_final <- read_csv(here("data", "actigraphy", "singlenight_y4_final.csv"))

singlenight_y8_final <- read_csv(here("data", "actigraphy", "singlenight_y8_final.csv"))


multinight_y4_final_simple <- multinight_y4_final %>%
  #select(Patient.Studyid:End.Date, Total.Time..mins.:Wake.Time..mins., Sleep.Ratio, Number.of.Awakenings) %>%
  mutate(study = "multinight_y4") %>%
  rename(mstudyid = Patient.Studyid)

multinight_y8_final_simple <- multinight_y8_final %>%
  #select(record_id, vname, Start.Date, End.Date, Total.Time..mins.:Wake.Time..mins., Sleep.Ratio, Number.of.Awakenings) %>%
  mutate(study = "multinight_y8") %>%
  rename(mstudyid = record_id)

singlenight_y4_final_simple <- singlenight_y4_final %>%
  #select(Patient.Studyid, vname, Start.Date, End.Date, Total.Time..mins.:Wake.Time..mins., Sleep.Ratio, Number.of.Awakenings) %>%
  mutate(study = "singlenight_y4") %>%
  rename(mstudyid = Patient.Studyid)

singlenight_y8_final_simple <- singlenight_y8_final %>%
 # select(record_id, vname, Start.Date, End.Date, Total.Time..mins.:Wake.Time..mins., Sleep.Ratio, Number.of.Awakenings) %>%
  mutate(study = "singlenight_y8") %>%
  rename(mstudyid = record_id)


actigraphy_simple_full_with_dups <- bind_rows(multinight_y4_final_simple, 
                                multinight_y8_final_simple, 
                                singlenight_y4_final_simple,
                                singlenight_y8_final_simple) %>%
  mutate(
    Start.Date = mdy(Start.Date), 
    End.Date = mdy(End.Date)
  ) %>%
  # apply any known manual corrections 
  mutate(
    mstudyid = if_else(
      File.Name == "WATCH_05846_BM1115M_25_NOV_2021_11-30-2021_064036.ami",
      "BM1116M",
      mstudyid
    )
  ) %>%
  mutate(row_id = row_number())


overlap_rows <- actigraphy_simple_full_with_dups %>%
  inner_join(
    actigraphy_simple_full_with_dups,
    by = "mstudyid",
    suffix = c(".x", ".y"),
    relationship = "many-to-many"
  ) %>%
  filter(row_id.x < row_id.y) %>%
  filter(
    Start.Date.x <= End.Date.y &
      End.Date.x >= Start.Date.y
  )

bad_row_ids <- overlap_rows %>%
  transmute(row_id = row_id.x) %>%
  bind_rows(overlap_rows %>% transmute(row_id = row_id.y)) %>%
  distinct()

removed_overlap_cases <- actigraphy_simple_full_with_dups %>%
  semi_join(bad_row_ids, by = "row_id") %>%
  arrange(mstudyid, Start.Date, End.Date)

actigraphy_simple_full_clean <- actigraphy_simple_full_with_dups %>%
  anti_join(bad_row_ids, by = "row_id") %>%
  dplyr::select(-row_id)

id_vars <- c("mstudyid", "Start.Date", "End.Date")

exclude_numeric <- c("Interval")# vars excluding from numeric summaries 
numeric_vars <- actigraphy_simple_full_clean %>% dplyr::select(where(is.numeric)) %>% names()
sleep_numeric <- setdiff(numeric_vars, exclude_numeric)

carry_vars <- setdiff(names(actigraphy_simple_full_clean), c(id_vars, sleep_numeric))

actigraphy_simple_full <- actigraphy_simple_full_clean %>%
  group_by(mstudyid, Start.Date, End.Date) %>%
  summarise(
    across(all_of(sleep_numeric), ~ mean(.x, na.rm = TRUE)),
    study = paste(sort(unique(study)), collapse = "; "),
    vname = paste(sort(unique(vname)), collapse = "; "),
    across(all_of(setdiff(carry_vars, c("study","vname"))), ~ dplyr::first(.x)),
    n_nights = dplyr::n(),
    .groups = "drop"
  ) %>% 
  filter(vname != "") ## remove unknown communities
