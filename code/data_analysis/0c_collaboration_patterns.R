library(tidyverse)
library(viridis)
library(readxl)
library(arrow)
library(plotly)
library(htmlwidgets)
library(patchwork)
library(rvest)
library(stringi)

options(scipen = 999)

#categorization
## All canadian authors
## Mixed:
### First Canadian author & other countries
### Last Canadian author & other countries
### First & Last Canadian author & other countries
### Not first or last canadian author

#####1. build categorization for articles written by canadians######

join_dimensions_openalex <- bind_rows(
  read_parquet("data/authors_join_dimensions_openalex_ids.parquet"),
  read_parquet("data/join_dimensions_openalex_ids.parquet")) %>% unique()

fractional_country <- read_parquet("data/combined_fractional_country.parquet") 


canadian_coauthors <- read_parquet("data/dim_oa_authors_dataset/coauteur_openalex/canadian_coauthors.parquet") %>% 
  filter(doi %in% join_dimensions_openalex$doi)

get_international <- fractional_country %>% 
  filter(!is.na(country_code)) %>% 
  group_by(doi) %>% 
  summarise(international_collab = ifelse(any(country_code != "CA"), TRUE,FALSE)) %>% 
  ungroup()

classif <- get_international %>% 
  filter(!international_collab) %>% 
  distinct(doi) %>% 
  mutate(collaboration_type = "Only Canadians")

get_order <- canadian_coauthors %>% 
  filter(doi %in% 
  (get_international %>% 
  filter(international_collab) %>% 
    pull(doi))
  ) %>% 
  group_by(doi) %>% 
  mutate(order = case_when(author_order == min(author_order) ~ "first",
                           author_order == max(author_order) ~ "last",
                           TRUE ~ "middle")) %>% 
  ungroup()

classify_canadian <- get_order %>% 
  mutate(first_canadian = ifelse(order == "first" & country_code == "CA" & !is.na(country_code),TRUE,FALSE),
         last_canadian = ifelse(order == "last" & country_code == "CA" & !is.na(country_code),TRUE,FALSE),
         middle_canadian = ifelse(order == "middle" & country_code == "CA" & !is.na(country_code),TRUE,FALSE)) 


classif2 <- classify_canadian %>% 
  group_by(doi) %>% 
  summarise(collaboration_type = case_when(any(first_canadian) & any(last_canadian) ~ "First and Last Canadian",
                                        any(first_canadian) & !any(last_canadian) ~ "First Canadian",
                                        !any(first_canadian) & any(last_canadian) ~ "Last Canadian",
                                        any(middle_canadian) ~ "Middle Canadian")) %>% 
  ungroup()

classification <- bind_rows(classif,classif2) 

table(classification$collaboration_type)

classification %>% 
  write_parquet("data/authors_collaboration_classification.parquet")


#####2. build categorization for articles in canadian journals######

join_dimensions_openalex <- read_parquet("data/join_dimensions_openalex_ids.parquet")
rev_can_openalex <- read_parquet("data/dim_oa_revues_dataset/rev_can_openalex/rev_can_openalex.parquet") %>% 
  select(doi,author_id,author_order,country_code)

get_international <- rev_can_openalex %>% 
  filter(!is.na(country_code)) %>% 
  group_by(doi) %>% 
  mutate(international_collab = ifelse(any(country_code != "CA"), TRUE,FALSE)) %>% 
  ungroup()

classif <- get_international %>% 
  filter(!international_collab) %>% 
  distinct(doi) %>% 
  mutate(collaboration_type = "Only Canadians")

get_order <- get_international %>% 
  filter(international_collab) %>% 
  group_by(doi) %>% 
  mutate(order = case_when(author_order == min(author_order) ~ "first",
                           author_order == max(author_order) ~ "last",
                           TRUE ~ "middle")) %>% 
  ungroup()

classify_canadian <- get_order %>% 
  mutate(first_canadian = ifelse(order == "first" & country_code == "CA" & !is.na(country_code),TRUE,FALSE),
         last_canadian = ifelse(order == "last" & country_code == "CA" & !is.na(country_code),TRUE,FALSE),
         middle_canadian = ifelse(order == "middle" & country_code == "CA" & !is.na(country_code),TRUE,FALSE)) 


classif2 <- classify_canadian %>% 
  group_by(doi) %>% 
  summarise(collaboration_type = case_when(any(first_canadian) & any(last_canadian) ~ "First and Last Canadian",
                                           any(first_canadian) & !any(last_canadian) ~ "First Canadian",
                                           !any(first_canadian) & any(last_canadian) ~ "Last Canadian",
                                           any(middle_canadian) ~ "Middle Canadian",
                                           #for the journal corpus, this may happen:
                                           TRUE ~ "No Canadians")) %>% 
  ungroup()

classification <- bind_rows(classif,classif2) 

table(classification$collaboration_type)

classification %>% 
  write_parquet("data/jornals_collaboration_classification.parquet")







