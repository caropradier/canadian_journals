library(tidyverse)
library(readr)
library(arrow)
library(readxl)

####reformat and preprocess#####

folder_path <- "data/country_normalization/all_articles_countries_n/"

file_list <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)


country_norm <- file_list %>%
  lapply(read_csv, na = c("NULL", "")) %>%
  bind_rows()

country_norm <- country_norm %>% 
  filter(!is.na(country_code))

country_norm_frac <- country_norm %>% 
  filter(n_authors > 0) %>% 
  group_by(doi) %>% 
  mutate(p = n_authors/sum(n_authors)) %>% 
  ungroup()  %>% 
  select(-n_authors)

write_parquet(country_norm_frac, "data/country_normalization/all_articles_countries_n/countries_n.parquet")

folder_path <- "data/country_normalization/all_articles_countries_n/"

#discipline

folder_path <- "data/country_normalization/doi_disciplines/"

file_list <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)


doi_disciplines <- file_list %>%
  lapply(read_csv, na = c("NULL", "")) %>%
  bind_rows()

doi_disciplines <- doi_disciplines %>% 
  filter(!is.na(discipline))

set.seed(123)

doi_disciplines <- doi_disciplines %>% 
  group_by(doi) %>%
  slice_sample(n = 1) %>%
  ungroup()

main_fields <- read_excel("data/main_fields.xlsx") %>% 
  left_join(read_excel("data/main_fields.xlsx", 
                       sheet = "Sheet2"),
            by = "main_field_id") %>% 
  select(-main_field_id)

doi_disciplines <- doi_disciplines %>% 
  left_join(main_fields, by = c("discipline" ="for_division_id" )) %>% 
  select(-discipline)

write_parquet(doi_disciplines, "data/country_normalization/doi_disciplines/doi_disciplines.parquet")


#####merge and process#####

country_norm <- read_parquet("data/country_normalization/all_articles_countries_n/countries_n.parquet")
doi_disciplines <- read_parquet("data/country_normalization/doi_disciplines/doi_disciplines.parquet")

normalization_table <- country_norm %>% 
  left_join(doi_disciplines, by = "doi") %>% 
  group_by(country_code,main_field) %>% 
  summarise(n = sum(p)) %>% 
  ungroup()

normalization_table <- normalization_table %>% 
  filter(!is.na(main_field)) %>% 
  group_by(main_field) %>% 
  mutate(p = n/sum(n)) %>% 
  ungroup()

write_parquet(normalization_table,"data/country_normalization/country_norm_table.parquet")
