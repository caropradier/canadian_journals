library(tidyverse)
library(readr)
library(arrow)

####canadian journals######


text_table <- read_parquet("data/join_dimensions_openalex_text.parquet") %>% 
  left_join(read_parquet("data/join_dimensions_openalex_discipline.parquet") %>% 
              select(id_dimensions,field), by = "id_dimensions")

text_table <- text_table %>% 
  rename("title" = "article_title") %>% 
  filter(!(is.na(title) & is.na(abstract)))

text_table <- text_table %>%
  mutate(field = ifelse(is.na(field), 0, field))

text_table <- text_table %>% 
  mutate(title_abstract = ifelse(is.na(title), "", title),
         title_abstract = ifelse(is.na(abstract), title_abstract, paste(title_abstract, abstract, sep = " "))) %>%
  select(-title, -abstract) %>% 
  rename("text" = "title_abstract")

check <- text_table %>% 
  mutate(n = stringi::stri_count_words(text))

check %>% 
  group_by(n) %>% 
  summarise(f = n_distinct(doi))

check %>% 
  filter(n ==3)

ids_rm <- check %>% 
  filter(n <3)
#pure trash

text_table <- text_table %>% 
  filter(!doi%in%ids_rm$doi)

any(is.na(text_table$field))
any(is.na(text_table$text))

write_parquet(text_table,"data/text_table.parquet")

#######canadian authors#######


text_table <- read_parquet("data/authors_join_dimensions_openalex_text.parquet") %>% 
  left_join(read_parquet("data/authors_join_dimensions_openalex_discipline.parquet") %>% 
              select(id_dimensions,field), by = c("id_dimensions"))

text_table <- text_table %>% 
  rename("title" = "article_title") %>% 
  filter(!(is.na(title) & is.na(abstract)))

text_table <- text_table %>%
  mutate(field = ifelse(is.na(field), 0, field))

text_table <- text_table %>% 
  mutate(title_abstract = ifelse(is.na(title), "", title),
         title_abstract = ifelse(is.na(abstract), title_abstract, paste(title_abstract, abstract, sep = " "))) %>%
  select(-title, -abstract) %>% 
  rename("text" = "title_abstract")

check <- text_table %>% 
  mutate(n = stringi::stri_count_words(text))

check %>% 
  group_by(n) %>% 
  summarise(f = n_distinct(doi))

check %>% 
  filter(n ==1)

ids_rm <- check %>% 
  filter(n <3)
#pure trash

text_table <- text_table %>% 
  filter(!doi%in%ids_rm$doi)

any(is.na(text_table$field))
any(is.na(text_table$text))

write_parquet(text_table,"data/authors_text_table.parquet")

