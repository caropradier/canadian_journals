library(tidyverse)
library(readr)
library(arrow)
library(readxl)
library(jsonlite)
library(viridis)
library(plotly)
library(htmlwidgets)

#Preprocessing script to merge results of Dimensions and OpenAlex data retrieval

######1. journals-------------------------------------------######

######load and reformat######

folder_path <- "data/dim_oa_revues_dataset/rev_can_dimensions/"

file_list <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)


rev_can_dimensions <- file_list %>%
  lapply(read_csv, na = c("NULL", "")) %>%
  bind_rows()

write_parquet(rev_can_dimensions, "data/dim_oa_revues_dataset/rev_can_dimensions/rev_can_dimensions.parquet")

folder_path <- "data/dim_oa_revues_dataset/rev_can_openalex/"

file_list <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)

# Read and bind all files
rev_can_openalex <- file_list %>%
  lapply(read_csv, na = c("NULL", "")) %>%
  bind_rows()

write_parquet(rev_can_openalex, "data/dim_oa_revues_dataset/rev_can_openalex/rev_can_openalex.parquet")


rev_can_openalex_abstr<- bind_rows(
  
  read_csv("data/dim_oa_revues_dataset/rev_can_openalex_abstr/rev_can_openalex_rev_can_alex_abstr-000000000000.csv", na = c("NULL", "")) %>% 
    filter(!is.na(abstract_inverted_index))
  ,
  read_csv("data/dim_oa_revues_dataset/rev_can_openalex_abstr/rev_can_openalex_rev_can_alex_abstr-000000000001.csv", na = c("NULL", "")) %>% 
    filter(!is.na(abstract_inverted_index)))

rev_can_openalex_rev_can_alex_abstr_000000000000$abstract_inverted_index[1]

transform_to_text <- function(json_text) {
  # Parse the JSON string
  parsed <- fromJSON(json_text)
  
  # Create a vector of words based on their positions
  words <- unlist(lapply(names(parsed), function(word) {
    positions <- parsed[[word]]
    setNames(rep(word, length(positions)), positions)
  }))
  
  # Order the words by their positions and collapse into a single string
  readable_text <- paste(words[order(as.numeric(names(words)))], collapse = " ")
  
  return(readable_text)
}

#test
#transform_to_text(rev_can_openalex_abstr$abstract_inverted_index[2])

# Apply the function to the dataframe column
rev_can_openalex_abstr$readable_text <- sapply(rev_can_openalex_abstr$abstract_inverted_index, transform_to_text)

rev_can_openalex_abstr <- rev_can_openalex_abstr%>% 
  select(-abstract_inverted_index) %>% 
  mutate(readable_text = str_replace(readable_text, "Abstract", ""))

rev_can_openalex_abstr <- rev_can_openalex_abstr%>% 
  mutate(readable_text = str_squish(readable_text))

rev_can_openalex_abstr %>% 
  write_parquet("data/dim_oa_revues_dataset/rev_can_openalex_abstr/rev_can_openalex_abstr.parquet")

######merge######

rev_can_dimensions <- read_parquet("data/dim_oa_revues_dataset/rev_can_dimensions/rev_can_dimensions.parquet")

names(rev_can_dimensions)

rev_can_openalex <- read_parquet("data/dim_oa_revues_dataset/rev_can_openalex/rev_can_openalex.parquet")

rev_can_openalex_abstr <- read_parquet("data/dim_oa_revues_dataset/rev_can_openalex_abstr/rev_can_openalex_abstr.parquet")

dimensions_ids <- rev_can_dimensions %>% 
  select(doi,
         "id_dimensions" = id) %>% 
  unique()

openalex_ids <- rev_can_openalex %>% 
  select(doi,
         "id_openalex" = article_id)%>% 
  unique()


join_dimensions_openalex <- dimensions_ids %>% 
  inner_join(openalex_ids, by = "doi")

write_parquet(join_dimensions_openalex, "data/join_dimensions_openalex_ids.parquet")

n_distinct(join_dimensions_openalex$doi)
#360742
n_distinct(dimensions_ids$doi[!dimensions_ids$doi%in%join_dimensions_openalex$doi])
#37553
n_distinct(openalex_ids$doi[!openalex_ids$doi%in%join_dimensions_openalex$doi])
#255207


join_text <- join_dimensions_openalex %>% 
  left_join(rev_can_dimensions %>% select(id,article_title,abstract) %>% unique(), 
            by = c("id_dimensions" = "id"))

miss_abstract <- join_text %>% 
  filter(is.na(abstract)) %>% 
  select(-abstract) %>% 
  left_join(rev_can_openalex_abstr, by = c("id_openalex"="article_id")) %>% 
  rename("abstract" = "readable_text")


join_text <- join_text %>% 
  filter(!is.na(abstract)) %>% 
  bind_rows(miss_abstract)

write_parquet(join_text, "data/join_dimensions_openalex_text.parquet")

####year####

join_dimensions_openalex <- read_parquet("data/join_dimensions_openalex_ids.parquet")

pubyear <- join_dimensions_openalex %>% 
  left_join(rev_can_dimensions %>% 
              select(id,year) %>% unique(),
            by = c("id_dimensions" = "id"))

#pubyear %>% filter(is.na(year))

write_parquet(pubyear, "data/join_dimensions_openalex_year.parquet")

####discipline#####

join_dimensions_openalex <- read_parquet("data/join_dimensions_openalex_ids.parquet")

discipline <- join_dimensions_openalex %>% 
  left_join(rev_can_dimensions %>% 
              select(id,field),
            by = c("id_dimensions" = "id"))

set.seed(123)

discipline <- discipline %>% 
  group_by(id_dimensions) %>%
  slice_sample(n = 1) %>%
  ungroup()

discipline$field[is.na(discipline$field)] <- 0

##

main_fields <- read_excel("data/main_fields.xlsx") %>% 
  left_join(read_excel("data/main_fields.xlsx", 
                       sheet = "Sheet2"),
            by = "main_field_id") %>% 
  select(-main_field_id)

discipline <- discipline %>% 
  left_join(main_fields, by = c("field" ="for_division_id" ))

write_parquet(discipline, "data/join_dimensions_openalex_discipline.parquet")

#####language#####

language <- join_dimensions_openalex %>% 
  left_join(rev_can_openalex %>% 
              select(article_id,language),
            by = c("id_openalex" = "article_id"))


set.seed(123)

language <- language %>% 
  group_by(id_openalex) %>%
  slice_sample(n = 1) %>%
  ungroup()

write_parquet(language, "data/join_dimensions_openalex_language.parquet")


#####country#####


n_country_dimensions <- rev_can_dimensions %>%
  distinct(doi,first_name, last_name,country_code) %>%
  filter(doi %in% join_dimensions_openalex$doi)%>%
  filter(!is.na(country_code)) %>%
  group_by(doi,country_code) %>%
  summarise(n_dimensions = n()) %>%
  ungroup()

n_country_openalex <- rev_can_openalex %>%
  distinct(doi,author_id,country_code) %>%
  filter(doi %in% join_dimensions_openalex$doi)%>%
  filter(!is.na(country_code)) %>%
  group_by(doi,country_code) %>%
  summarise(n_openalex = n()) %>%
  ungroup()

all_available_country <- n_country_dimensions %>%
  full_join(n_country_openalex, by = c("doi","country_code"))

agg_available_country <-  all_available_country%>%
  mutate(n_agg = case_when(n_dimensions == n_openalex ~ n_dimensions,
                           is.na(n_dimensions) ~ n_openalex,
                           is.na(n_openalex) ~ n_dimensions,
                           n_dimensions > n_openalex ~ n_dimensions,
                           n_openalex > n_dimensions ~ n_openalex))



agg_available_country %>%
  select(-n_dimensions,-n_openalex) %>%
  group_by(doi) %>%
  mutate(p = n_agg/sum(n_agg)) %>%
  select(-n_agg) %>%
  ungroup() %>%
  write_parquet("data/join_dimensions_openalex_fractional_country.parquet")

###n authors#####

n_author_openalex <- rev_can_openalex %>%
  distinct(doi,author_id) %>%
  unique() %>%
  filter(doi %in% join_dimensions_openalex$doi)

n_author_openalex <- n_author_openalex %>% 
  group_by(doi) %>% 
  summarise(n_openalex = n_distinct(author_id)) %>% 
  ungroup()

n_author_dimensions <- rev_can_dimensions %>%
  distinct(doi,first_name, last_name) %>%
  filter(doi %in% join_dimensions_openalex$doi)

n_author_dimensions <- n_author_dimensions %>% 
  group_by(doi) %>% 
  summarise(n_dimensions = n()) %>% 
  ungroup()

agg_available_authors <-  n_author_dimensions%>%
  left_join(n_author_openalex, by = "doi") %>% 
  mutate(n_agg = case_when(n_dimensions == n_openalex ~ n_dimensions,
                           is.na(n_dimensions) ~ n_openalex,
                           is.na(n_openalex) ~ n_dimensions,
                           n_dimensions > n_openalex ~ n_dimensions,
                           n_openalex > n_dimensions ~ n_openalex))

agg_available_authors %>% 
  select(doi, "n_authors" = "n_agg") %>% 
  write_parquet("data/aux_journals_n_authors.parquet")

###rors#####

ror_table <- rev_can_openalex %>%
  filter(country_code == "CA") %>%
  group_by(institution_id,ror) %>%
  summarise(n = n_distinct(author_id)) %>%
  ungroup()


library(httr)
library(jsonlite)

ror_ids <- ror_table %>%
  mutate(rorid = str_replace(ror, "https://ror.org/","")) %>%
  pull(rorid) %>% unique()


results <- list()

for (id in ror_ids) {
  url <- paste0("https://api.ror.org/organizations/", id)
  res <- GET(url)
  
  if (status_code(res) == 200) {
    content <- fromJSON(content(res, "text", encoding = "UTF-8"))
    
    results[[id]] <- list(
      ror_id = paste0("https://ror.org/", id),
      name = content$name,
      types = paste(content$types, collapse = ", ")
    )
  } else {
    results[[id]] <- list(
      ror_id = paste0("https://ror.org/", id),
      name = NA,
      types = NA
    )
  }
}

# Convert the list to a data.frame
ror_df <- bind_rows(results) %>%
  select(ror_id,types) %>%
  unique()


ror_df <- ror_df %>%
  separate_rows(types, sep = ",\\s*") %>%
  mutate(value = TRUE) %>%
  pivot_wider(names_from = types, values_from = value, values_fill = FALSE)


saveRDS(ror_df,"data/journals_ror_classification.RDS")

dois_rors <- rev_can_openalex %>%
  filter(country_code == "CA") %>%
  select(doi,ror) %>%
  unique() %>%
  left_join(ror_df, by = c("ror" = "ror_id"))

dois_rors %>% filter(is.na(ror))

write_parquet(dois_rors, "data/journals_dois_rors.parquet")


ror_table <- bind_rows(results) %>%
  select(-types)

ror_names <- ror_table %>%
  unnest(name) %>%
  unnest(types) %>%
  filter(types == "ror_display") %>%
  select(-lang,-types)

saveRDS(ror_names,"data/journals_ror_names.RDS")

######2. authors-------------------------------------------######

######load and reformat######

#dimensions
folder_path <- "data/dim_oa_authors_dataset/author_can_dimensions/"

file_list <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)


author_can_dimensions <- file_list %>%
  lapply(read_csv, na = c("NULL", "")) %>%
  bind_rows()

write_parquet(author_can_dimensions, "data/dim_oa_authors_dataset/author_can_dimensions/author_can_dimensions.parquet")

#openalex authors
folder_path <- "data/dim_oa_authors_dataset/aut_can_fichier/"

file_list <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)


author_can_openalex <- file_list %>%
  lapply(read_csv, na = c("NULL", "")) %>%
  bind_rows()

write_parquet(author_can_openalex, "data/dim_oa_authors_dataset/aut_can_fichier/author_can_openalex.parquet")

#openalex abstracts
folder_path <- "data/dim_oa_authors_dataset/bucket_author_can_resume/"

file_list <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)


author_can_openalex_abstracts <- file_list %>%
  lapply(read_csv, na = c("NULL", "")) %>%
  bind_rows()

author_can_openalex_abstracts <- author_can_openalex_abstracts %>% 
  filter(!is.na(abstract_inverted_index))

transform_to_text <- function(json_text) {
  # Parse the JSON string
  parsed <- fromJSON(json_text)
  
  # Create a vector of words based on their positions
  words <- unlist(lapply(names(parsed), function(word) {
    positions <- parsed[[word]]
    setNames(rep(word, length(positions)), positions)
  }))
  
  # Order the words by their positions and collapse into a single string
  readable_text <- paste(words[order(as.numeric(names(words)))], collapse = " ")
  
  return(readable_text)
}

#test
#transform_to_text(author_can_openalex_abstracts$abstract_inverted_index[1])

author_can_openalex_abstracts$readable_text <- sapply(author_can_openalex_abstracts$abstract_inverted_index, transform_to_text)

author_can_openalex_abstracts <- author_can_openalex_abstracts %>% 
  select(-abstract_inverted_index) %>% 
  mutate(readable_text = str_replace(readable_text, "Abstract", "")) %>% 
  mutate(readable_text = str_squish(readable_text))

write_parquet(author_can_openalex_abstracts, "data/dim_oa_authors_dataset/bucket_author_can_resume/author_can_openalex_abstracts.parquet")

###coauthors

folder_path <- "data/dim_oa_authors_dataset/coauteur_openalex/"

file_list <- list.files(folder_path, full.names = TRUE)


canadian_coauthors <- file_list %>%
  lapply(read_csv, na = c("NULL", ""), 
         col_select = c("article_id",
                        "doi",
                        "author_id",
                        "author_order",
                        "institution_id",
                        "ror",
                        "country_code")) %>%
  bind_rows()

write_parquet(canadian_coauthors, "data/dim_oa_authors_dataset/coauteur_openalex/canadian_coauthors.parquet")

folder_path <- "data/dim_oa_authors_dataset/coauthor_dimensions/"

file_list <- list.files(folder_path, full.names = TRUE)
#file_list <- file_list[2:248]

canadian_coauthors <- file_list %>%
  lapply(read_csv, na = c("NULL", "")
  ) %>%
  bind_rows()

canadian_coauthors <- canadian_coauthors %>% 
  select(-article_title,-abstract)

write_parquet(canadian_coauthors, "data/dim_oa_authors_dataset/coauthor_dimensions/canadian_coauthors.parquet")


######merge######

author_can_dimensions <- read_parquet("data/dim_oa_authors_dataset/author_can_dimensions/author_can_dimensions.parquet")
author_can_openalex <- read_parquet("data/dim_oa_authors_dataset/aut_can_fichier/author_can_openalex.parquet")
author_can_openalex_abstracts <- read_parquet("data/dim_oa_authors_dataset/bucket_author_can_resume/author_can_openalex_abstracts.parquet")


dimensions_ids <- author_can_dimensions %>% 
  select(doi,
         "id_dimensions" = id) %>% 
  unique()

openalex_ids <- author_can_openalex %>% 
  select(doi,
         "id_openalex" = article_id)%>% 
  unique()

join_dimensions_openalex <- dimensions_ids %>% 
  inner_join(openalex_ids, by = "doi")

write_parquet(join_dimensions_openalex, "data/authors_join_dimensions_openalex_ids.parquet")

n_distinct(join_dimensions_openalex$doi)
#1666337
n_distinct(dimensions_ids$doi[!dimensions_ids$doi%in%join_dimensions_openalex$doi])
#275247
n_distinct(openalex_ids$doi[!openalex_ids$doi%in%join_dimensions_openalex$doi])
#701938

join_text <- join_dimensions_openalex %>% 
  left_join(author_can_dimensions %>% select(id,article_title,abstract) %>% unique(), 
            by = c("id_dimensions" = "id"))

miss_abstract <- join_text %>% 
  filter(is.na(abstract)) %>% 
  select(-abstract) %>% 
  left_join(author_can_openalex_abstracts %>% select(-doi), by = c("id_openalex"="id")) %>% 
  rename("abstract" = "readable_text")

join_text <- join_text %>% 
  filter(!is.na(abstract)) %>% 
  bind_rows(miss_abstract)

write_parquet(join_text, "data/authors_join_dimensions_openalex_text.parquet")


####year####

join_dimensions_openalex <- read_parquet("data/authors_join_dimensions_openalex_ids.parquet")

pubyear <- join_dimensions_openalex %>% 
  left_join(author_can_dimensions %>% 
              select(id,year) %>% unique(),
            by = c("id_dimensions" = "id"))

#pubyear %>% filter(is.na(year))

write_parquet(pubyear, "data/authors_join_dimensions_openalex_year.parquet")

####discipline#####

join_dimensions_openalex <- read_parquet("data/authors_join_dimensions_openalex_ids.parquet")

discipline <- join_dimensions_openalex %>% 
  left_join(author_can_dimensions %>% 
              select(id,field),
            by = c("id_dimensions" = "id"))

set.seed(123)

discipline <- discipline %>% 
  group_by(id_dimensions) %>%
  slice_sample(n = 1) %>%
  ungroup()

discipline$field[is.na(discipline$field)] <- 0

##

main_fields <- read_excel("data/main_fields.xlsx") %>% 
  left_join(read_excel("data/main_fields.xlsx", 
                       sheet = "Sheet2"),
            by = "main_field_id") %>% 
  select(-main_field_id)

discipline <- discipline %>% 
  left_join(main_fields, by = c("field" ="for_division_id" ))

write_parquet(discipline, "data/authors_join_dimensions_openalex_discipline.parquet")

#####language#####

language <- join_dimensions_openalex %>% 
  left_join(author_can_openalex %>% 
              select(article_id,language),
            by = c("id_openalex" = "article_id"))


set.seed(123)

language <- language %>% 
  group_by(id_openalex) %>%
  slice_sample(n = 1) %>%
  ungroup()

write_parquet(language, "data/authors_join_dimensions_openalex_language.parquet")


#####country#####

#non unique
canadian_coauthors_oa <- read_parquet("data/dim_oa_authors_dataset/coauteur_openalex/canadian_coauthors.parquet")

canadian_coauthors_dimensions <- read_parquet("data/dim_oa_authors_dataset/coauthor_dimensions/canadian_coauthors.parquet")

n_country_openalex <- canadian_coauthors_oa %>%
  distinct(doi,author_id,country_code) %>%
  unique() %>%
  filter(doi %in% join_dimensions_openalex$doi)%>%
  filter(!is.na(country_code)) %>%
  group_by(doi,country_code) %>%
  summarise(n_openalex = n()) %>%
  ungroup()

n_country_dimensions <- canadian_coauthors_dimensions %>%
  distinct(doi,first_name, last_name,country_code) %>%
  filter(doi %in% join_dimensions_openalex$doi)%>%
  filter(!is.na(country_code)) %>%
  group_by(doi,country_code) %>%
  summarise(n_dimensions = n()) %>%
  ungroup()

rm(canadian_coauthors_dimensions,canadian_coauthors_oa)

all_available_country <- n_country_dimensions %>%
  full_join(n_country_openalex, by = c("doi","country_code"))


agg_available_country <-  all_available_country%>%
  mutate(n_agg = case_when(n_dimensions == n_openalex ~ n_dimensions,
                           is.na(n_dimensions) ~ n_openalex,
                           is.na(n_openalex) ~ n_dimensions,
                           n_dimensions > n_openalex ~ n_dimensions,
                           n_openalex > n_dimensions ~ n_openalex))


agg_available_country %>%
  select(-n_dimensions,-n_openalex) %>%
  group_by(doi) %>%
  mutate(p = n_agg/sum(n_agg)) %>%
  select(-n_agg) %>%
  write_parquet("data/authors_join_dimensions_openalex_fractional_country.parquet")


###n authors#####

n_author_openalex <- canadian_coauthors_oa %>%
  distinct(doi,author_id) %>%
  unique() %>%
  filter(doi %in% join_dimensions_openalex$doi)

n_author_openalex <- n_author_openalex %>% 
  group_by(doi) %>% 
  summarise(n_openalex = n_distinct(author_id)) %>% 
  ungroup()

n_author_dimensions <- canadian_coauthors_dimensions %>%
  distinct(doi,first_name, last_name) %>%
  filter(doi %in% join_dimensions_openalex$doi)


n_author_dimensions <- n_author_dimensions %>% 
  group_by(doi) %>% 
  summarise(n_dimensions = n()) %>% 
  ungroup()

agg_available_authors <-  n_author_dimensions%>%
  left_join(n_author_openalex, by = "doi") %>% 
  mutate(n_agg = case_when(n_dimensions == n_openalex ~ n_dimensions,
                           is.na(n_dimensions) ~ n_openalex,
                           is.na(n_openalex) ~ n_dimensions,
                           n_dimensions > n_openalex ~ n_dimensions,
                           n_openalex > n_dimensions ~ n_openalex))

agg_available_authors %>% 
  select(doi, "n_authors" = "n_agg") %>% 
  write_parquet("data/aux_n_authors.parquet")

###rors#####

ror_table <- author_can_openalex %>% 
  group_by(institution_id,ror) %>% 
  summarise(n = n_distinct(author_id)) %>% 
  ungroup()

author_can_openalex %>% 
  filter(is.na(ror))
#all records have a doi

check <- ror_table %>% 
  mutate(nc = nchar(ror))

check %>% 
  group_by(nc) %>% 
  summarise(n = n())
#all dois are 25 characters long

breaks <- c(seq(1, 500+10, by = 10), Inf)
labels <- c(paste(seq(1, 491, by = 10), seq(10, 500, by = 10), sep = "-"), ">500")

 
####get them using the api

library(httr)
library(jsonlite)

ror_ids <- ror_table %>% 
  mutate(rorid = str_replace(ror, "https://ror.org/","")) %>% 
  pull(rorid) %>% unique()


results <- list()

for (id in ror_ids) {
  url <- paste0("https://api.ror.org/organizations/", id)
  res <- GET(url)
  
  if (status_code(res) == 200) {
    content <- fromJSON(content(res, "text", encoding = "UTF-8"))
    
    results[[id]] <- list(
      ror_id = paste0("https://ror.org/", id),
      name = content$name,
      types = paste(content$types, collapse = ", ")
    )
  } else {
    results[[id]] <- list(
      ror_id = paste0("https://ror.org/", id),
      name = NA,
      types = NA
    )
  }
}

# Convert the list to a data.frame
ror_df <- bind_rows(results) %>% 
  select(ror_id,types) %>% 
  unique()

# View the result
print(ror_df)

ror_df <- ror_df %>% 
  separate_rows(types, sep = ",\\s*") %>% 
  mutate(value = TRUE) %>% 
  pivot_wider(names_from = types, values_from = value, values_fill = FALSE)


saveRDS(ror_df,"data/ror_classification.RDS")

names(author_can_openalex)

dois_rors <- author_can_openalex %>% 
  select(doi,ror) %>% 
  unique() %>% 
  left_join(ror_df, by = c("ror" = "ror_id"))

write_parquet(dois_rors, "data/dois_rors.parquet")


ror_table <- bind_rows(results) %>% 
  select(-types)

ror_names <- ror_table %>% 
  unnest(name) %>% 
  unnest(types) %>% 
  filter(types == "ror_display") %>% 
  select(-lang,-types)

saveRDS(ror_names,"data/ror_names.RDS")

###fractional rors

fractional_ror <- author_can_openalex %>% 
  group_by(doi, ror) %>% 
  summarise(n = n_distinct(author_id)) %>% 
  group_by(doi) %>% 
  mutate(p = n/sum(n)) %>% 
  select(-n)

write_parquet(fractional_ror, "data/fractional_ror.parquet")

