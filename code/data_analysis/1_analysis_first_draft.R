library(tidyverse)
library(viridis)
library(readxl)
library(arrow)
library(plotly)
library(htmlwidgets)
library(patchwork)
library(rvest)
library(stringi)
library(wesanderson)
library(countrycode)
library(ggrepel)
library(ggtext)
library(scales) 

options(scipen = 999)

doc_topic_ind <- read_parquet("data/unique_doc_topic.parquet") %>% 
  ungroup()

discipline_authors <- read_parquet("data/authors_join_dimensions_openalex_discipline.parquet") %>% 
  filter(!is.na(main_field)) %>% 
  select(doi,main_field)

discipline_journals <- read_parquet("data/join_dimensions_openalex_discipline.parquet") %>% 
  filter(!is.na(main_field))%>% 
  select(doi,main_field)

discipline <- bind_rows(discipline_authors,discipline_journals) %>% unique()
rm(discipline_authors,discipline_journals)

classification <- bind_rows(read_parquet("data/jornals_collaboration_classification.parquet"),
                            read_parquet("data/authors_collaboration_classification.parquet")
) %>% distinct(doi, .keep_all = T) %>% 
  mutate(collaboration_type = factor(collaboration_type,
                                     levels = rev(c("Only Canadians",
                                                    "First and Last Canadian",
                                                    "First Canadian",
                                                    "Last Canadian",
                                                    "Middle Canadian",
                                                    "No Canadians" ))
  ))


join_journals <- read_parquet("data/join_dimensions_openalex_ids.parquet")


doi_rors <- bind_rows(read_parquet("data/dois_rors.parquet"),
                      read_parquet("data/journals_dois_rors.parquet")) %>% 
  unique()

doi_rors_reclass <- doi_rors %>% 
  mutate(funder = ifelse(funder & !education & !other & !company & !facility & !healthcare & !nonprofit & !government & !archive, TRUE, FALSE))%>%
  pivot_longer(-c("doi","ror"), names_to = "institution", values_to ="log") %>%
  filter(log) %>% 
  select(-log)%>% 
  mutate(institution = case_when(institution %in% c("nonprofit",  "facility",   "archive","other") ~ "other",
                                 TRUE ~ institution))

rm(doi_rors)

ror_names <- readRDS("data/ror_names.RDS")

records_with_affiliation_data <- read_parquet("data/records_with_affiliation_data.parquet")

language <- bind_rows(read_parquet("data/join_dimensions_openalex_language.parquet"),
                      read_parquet("data/authors_join_dimensions_openalex_language.parquet")
)%>% select(doi,language)%>%  distinct(doi,.keep_all = T)  %>% 
  filter(doi %in% records_with_affiliation_data$doi)


fractional_country <- read_parquet("data/combined_fractional_country.parquet")

mention_territory <- read_parquet("data/mention_territory.parquet") %>% 
  filter(doi %in% records_with_affiliation_data$doi) 

#####corpus composition#####

origin <- doc_topic_ind %>% 
  filter(doi %in% records_with_affiliation_data$doi) %>% 
  select(-topic) %>% 
  mutate(authors = ifelse(doi %in% classification$doi[classification$collaboration_type != "No Canadians"],
                          TRUE,FALSE))%>% 
  mutate(journals = ifelse(doi %in% join_journals$doi,
                           TRUE,FALSE)) %>% 
  mutate(origin = case_when(authors & !journals ~ "canadian author",
                            !authors & journals ~ "canadian journal",
                            authors & journals ~ "canadian author and journal")) %>% 
  select(-authors,-journals)


######discipline

dis_origin <- origin %>% 
  left_join(discipline, by = "doi") %>% 
  filter(!is.na(main_field)) %>% 
  distinct(doi, .keep_all = T)

order <- dis_origin %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% select(-n) %>% 
  mutate(order = row_number())

dis_fractional <- dis_origin %>% 
  filter(origin != "canadian author") %>% select(-origin) %>% 
  left_join(fractional_country, by = "doi")


canadian_fractional <- dis_fractional %>% 
  mutate(country_code = ifelse(country_code == "CA", "Canada", "Other affiliation")) %>% 
  group_by(country_code,main_field) %>% 
  summarise(n = sum(p)) %>% 
  group_by(main_field) %>% 
  mutate(p = n/sum(n))

corpus_dis_plot_frac <- canadian_fractional %>% 
  group_by(main_field) %>% 
  mutate(tot = sum(n)) %>% 
  left_join(order, by = "main_field") %>% 
  mutate(main_field = paste0(main_field, " (n=",format(tot,big.mark =","), ")")) %>% 
  ggplot(aes(x = reorder(main_field,order),y=p, fill= country_code))+
  geom_col()+
  geom_text(aes(label = paste0(round(p*100,1), "%")
                ,hjust = ifelse(country_code == "Canada", 1.5,1.5)
  ),position = position_stack(),
  size =3)+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_fill_manual(values = RColorBrewer::brewer.pal("Spectral", n = 11)[c(1,9)])+
  theme_minimal()+
  theme(legend.position = "top")+
  labs(y = "% Publications", fill = "Publications in\nCanadian journals", x = "", title = "A")+
  coord_flip()+
  guides(fill = guide_legend(reverse=T,ncol =1))+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())


dis_plot <- dis_origin %>% 
  filter(origin != "canadian journal") %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>% 
  group_by(main_field,origin) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(main_field) %>% 
  mutate(tot = sum(n)) %>%
  ungroup() %>% 
  mutate(p = n/tot) %>% 
  left_join(order, by = "main_field") %>% 
  mutate(main_field = paste0(main_field, " (n=",format(tot,big.mark =","), ")")) %>% 
  ggplot(aes(x = reorder(main_field,order),y=p,fill = origin))+
  geom_col(position = "stack")+
  geom_text(aes(label = paste0(round(p*100,1), "%")
                ,hjust = ifelse(origin == "Not in a Canadian journal", 5,.8)
  ),position = position_stack(),
  size =3)+
  theme_minimal()+
  scale_fill_manual(values = RColorBrewer::brewer.pal("Spectral", n = 11)[c(4,8)])+
  theme(legend.position = "top")+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  labs(y = "% Publications", fill = "Publications by\nCanadian scientists",
       x = "", title = "B")+
  coord_flip()+
  guides(fill=guide_legend(ncol=1,reverse=T))+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())


corpus_dis_plot_frac +dis_plot   +plot_layout(widths = c(.5,.5))

ggsave("results/first_draft/full_corpus_composition_frac.png",bg="white",height = 5,width = 9)


###collaboration patterns####

order <- dis_origin %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% select(-n) %>% 
  mutate(order = row_number())

origin_colab_dis <- origin %>% 
  filter(origin != "canadian journal") %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>% 
  left_join(discipline, by = "doi") %>% 
  filter(!is.na(main_field)) %>% 
  distinct(doi,.keep_all = T) %>% 
  left_join(classification, by = "doi") %>% 
  #note: no affiliation data appears a lot in articles in canadian journals 
  filter(!is.na(collaboration_type)) %>% 
  group_by(origin,collaboration_type,main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(origin,main_field) %>% 
  mutate(p = n/sum(n))



collaboration_plot <- origin_colab_dis %>% 
  group_by(main_field,origin) %>% 
  mutate(tot = sum(n)) %>% 
  ungroup() %>% 
  left_join(order, by = "main_field") %>% 
  mutate(main_field = paste0(str_wrap(main_field,20), 
                             "\n(n=",format(tot,big.mark =","), ")")
         ) %>%
  ggplot(aes(fill = collaboration_type, y = p ,x = reorder(main_field,order)))+
  geom_col(position = "stack") +
  facet_wrap(~origin, scales = "free_y")+
  scale_fill_manual(values = RColorBrewer::brewer.pal("PRGn", n = 8)[c(5,4,3,2,1)],
                    labels = function(x) str_wrap(x,15))+
  theme_minimal()+
  theme(legend.position = "bottom")+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  labs(y = "% Publications", title = "B", x = "",fill = "Collaboration\npatterns")+
  coord_flip()+
  guides(fill = guide_legend(nrow = 1,reverse = T))+
  theme(
    panel.spacing = unit(0.1, "lines"),
    strip.placement = "outside",
    plot.margin = margin(5, 5, 5, 5)
  )+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())

collaboration_plot



####international collaborators#####

country_norm_table <- read_parquet("data/country_normalization/country_norm_table.parquet")

country_pub <- dis_fractional %>% 
  group_by(country_code,main_field) %>% 
  summarise(n = sum(p)) %>% 
  group_by(main_field) %>% 
  mutate(p = n/sum(n)) %>% 
  ungroup() %>% 
  complete(country_code,main_field, fill = list(n = 0, p = 0)) %>% 
  left_join(country_norm_table %>% select(country_code,main_field,"p_norm" = "p")
            , by = c("country_code","main_field")) %>% 
  mutate(norm = p/p_norm) %>% 
  mutate(norm = ifelse(n < 30, NA,norm))

bins <- c(0, 1, 1.5, 2, 5, 10, max(country_pub$norm,na.rm = T))
labels <- c("0-1", "1-1.5","1.5-2", "2-5", "5-10", "10+")

colors <- c( "#78B7C5",
             "#8FBBA5",
             "#EBCC2A" ,
             "#E49100",
             "#EB5500"  ,
             "#F21A00")

factor_order <- country_pub %>% 
  mutate(country_name = countrycode(country_code, origin = "iso2c", destination = "country.name")) %>% 
  group_by(country_name) %>% 
  summarise(n = sum(n)) %>% arrange(n) %>% 
  pull(country_name)

top_n <- 20

country_pub_table <- country_pub %>% 
  mutate(country_name = countrycode(country_code, origin = "iso2c", destination = "country.name")) %>% 
  mutate(country_name = factor(country_name,levels = factor_order)) %>% 
  filter(!is.na(norm)) %>% 
  group_by(main_field) %>% 
  slice_max(n = top_n, order_by = p) %>% 
  ungroup() %>% 
  mutate(p_bin = cut(norm, breaks = bins, labels = labels, include.lowest = TRUE)) 

totals <- country_pub %>% 
  group_by(main_field) %>% summarise(tot = sum(n))

country_pub_table%>%
  left_join(totals, by = "main_field") %>% 
  mutate(main_field = paste0(str_wrap(main_field,20), 
                             "\n(n=",
                             format(tot,big.mark =","), ")")
         ) %>%
  ggplot(aes(y = p,x = country_name, fill = p_bin))+
  scale_fill_manual(values = colors,
                    na.value = "snow2",na.translate = FALSE) +
  scale_y_continuous(labels = function(x) paste0(x*100,"%"),breaks =c(0,.2,.4))+
  scale_x_discrete(labels = function(x) str_wrap(x,10))+
  geom_col()+
  geom_text(aes(label = paste0(round(p*100,1),"%"),
                hjust =ifelse(country_name!="Canada", -.1, 1.1)
                ),
            size = 3
            )+
  theme_minimal()+
  theme(legend.position = "top",
        legend.box = "horizontal",
        legend.margin=margin(c(-1,0,0,0)))+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))+
  coord_flip()+
  labs(title = "",
       fill = "Overrepresentation \n in Canadian journals",
       size = "n Publications",
       y = "% Publications", x = "") +
  facet_wrap(~main_field, scales="free_y", ncol = 5
             )+
  guides(fill = guide_legend(nrow = 1))

ggsave("results/first_draft/bars_overrep_collaborators.png",bg="white",height = 6,width = 10)

#####language#####

order <- dis_origin %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% select(-n) %>% 
  pull(main_field)


language_origin_discipline <- dis_origin %>% 
  filter(origin != "canadian author") %>% 
  mutate(origin = case_when(origin == "canadian journal" ~ "No canadian authors",
                            origin == "canadian author and journal" ~ "At least one canadian author")) %>% 
  left_join(language, by = "doi") %>% 
  group_by(origin,main_field,language) %>% 
  summarise(n = n_distinct(doi)) 

language_fractional_discipline <- dis_fractional %>% 
  left_join(language, by = "doi") %>% 
  group_by(country_code,main_field,language) %>% 
  summarise(n = sum(p)) 


lang_comp_table <- language_origin_discipline %>% 
  mutate(main_field = factor(main_field, levels = order)) %>% 
  mutate(language = ifelse(language %in% c("en","fr"), language, "Other")) %>% 
  group_by(main_field,language) %>% 
  summarise(n = sum(n)) %>% 
  group_by(main_field) %>% 
  mutate(p = n/sum(n)) %>% 
  mutate(language = case_when(language == "en" ~ "English",
                              language == "fr" ~ "French",
                              TRUE ~ language)) 

order_table <- dis_origin %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% select(-n) %>% 
  mutate(order = row_number())

totals <- lang_comp_table %>% 
  left_join(order_table, by = "main_field") %>% 
  group_by(main_field,order) %>% summarise(tot = sum(n))

lang_comp <- lang_comp_table%>% 
  filter(language != "Other") %>% 
  left_join(totals, by = "main_field") %>% 
  mutate(main_field = paste0(main_field, " (n=",format(tot,big.mark =","), ")")) %>%
  ggplot(aes(x = reorder(main_field,order),y=p, fill= language))+
  geom_col(position = "stack")+
  geom_text(aes(label = paste0(round(p*100,1), "%")
                ,hjust = ifelse(language == "English", 1.1,-.1)
  ),position = position_stack(),
  size =3)+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_fill_manual(values = c(
    RColorBrewer::brewer.pal("Spectral", n = 11)[c(2)],
    "#003399"
  )
  )+
  theme_minimal()+
  theme(legend.position = c(.5,1.05))+
  labs(y = "% Publications", 
       title = "A", 
       x = "", fill = "")+
  coord_flip()+
  guides(fill = guide_legend(reverse=T,ncol = 2))+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())

lang_comp

lang_inst <- 
  language_fractional_discipline %>% 
  mutate(main_field = factor(main_field, levels = order)) %>%
  mutate(country_code = ifelse(country_code == "CA", "Canada", "Other affiliation")) %>%
  filter(language %in% c("en","fr")) %>%
  mutate(language = case_when(language == "en" ~ "English",
                              language == "fr" ~ "French")) %>%
  group_by(main_field,language,country_code) %>%
  summarise(n = sum(n)) %>%
  group_by(main_field,language) %>%
  mutate(p = n/sum(n)) %>% 
  ungroup() %>% 
  filter(country_code == "Canada") %>% 
  mutate("canada_part" = "Canada (fractional counting)") %>% 
  select(-country_code) 

comp_eng <- lang_inst %>% 
  filter(language == "English") %>% 
  ggplot(aes(x = main_field, y = p))+
  geom_col(position = "dodge", fill =RColorBrewer::brewer.pal("Spectral", n = 11)[c(2)])+
  geom_text(aes(label = paste0(round(p*100,1), "%")),position = position_dodge(width = .9), hjust = -0.1,size =3)+
  coord_flip()+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"), limits = c(0,.8))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  theme_minimal()+
  theme(legend.position = c(.5,1),
        legend.text = element_text(margin = margin(t = 5,b=5,l=2)))+
  labs(y = "% Publications by Canadian authors for publications in English", title = "B"
       , x = "", fill = "")+
  guides(fill=guide_legend(ncol=2,reverse=T))+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))

comp_eng 

comp_fr <- lang_inst %>% 
  filter(language == "French") %>% 
  ggplot(aes(x = main_field, y = p))+
  geom_col(position = "dodge", fill ="#003399")+
  geom_text(aes(label = paste0(round(p*100,1), "%")),position = position_dodge(width = .9), hjust = -0.1,size =3)+
  coord_flip()+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"), limits = c(0,.8))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  theme_minimal()+
  theme(legend.position = c(.5,1),
        legend.text = element_text(margin = margin(t = 5,b=5,l=2)))+
  labs(y = "% Publications by Canadian authors for publications in French", title = "C"
       , x = "", fill = "")+
  guides(fill=guide_legend(ncol=2,reverse=T))+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))

comp_fr 

zoom_comp <-  comp_eng/comp_fr 

lang_comp + zoom_comp + plot_layout(widths = c(.4,.6))

ggsave("results/first_draft/language_and_affiliation.png",bg="white",height =6,width = 12)


#####journal guidelines#####

join_dimensions_openalex <- read_parquet("data/join_dimensions_openalex_ids.parquet")
rev_can_dimensions <- read_parquet("data/dim_oa_revues_dataset/rev_can_dimensions/rev_can_dimensions.parquet")

journal_info <- join_dimensions_openalex %>% 
  left_join(rev_can_dimensions %>% select(-doi), by = c("id_dimensions" = "id")) %>% 
  select(doi,id_dimensions,id_openalex,journal_title,issn,eissn,year)
rm(join_dimensions_openalex,rev_can_dimensions)

key_policy <- journal_info %>% 
  select(journal_title,issn,eissn) %>% unique()

journal_policy <- read_xlsx("data/issn_languages-accepted.xlsx") %>% 
  rename("language_policy" = "languages") %>% 
  unique() %>% 
  mutate(id = row_number())

first_join <- key_policy %>% 
  left_join(journal_policy %>% filter(!is.na(issn_l)) %>% 
              select(-issn_alternative), by = c("issn" = "issn_l")) %>% 
  filter(!is.na(language_policy))

second_join <- key_policy %>% 
  filter(!journal_title %in% first_join$journal_title) %>% 
  left_join(journal_policy %>% filter(!is.na(issn_l))%>% 
              select(-issn_alternative), by = c("eissn" = "issn_l")) %>% 
  filter(!is.na(language_policy)) %>% 
  bind_rows(first_join)

third_join <- key_policy %>% 
  filter(!journal_title %in% second_join$journal_title) %>% 
  left_join(journal_policy %>% filter(!is.na(issn_alternative))%>% 
              select(-issn_l), by = c("issn" = "issn_alternative")) %>% 
  filter(!is.na(language_policy))%>% 
  bind_rows(second_join)

fourth_join <- key_policy %>% 
  filter(!journal_title %in% third_join$journal_title) %>% 
  left_join(journal_policy %>% filter(!is.na(issn_alternative))%>%
              select(-issn_l), by = c("eissn" = "issn_alternative")) %>% 
  filter(!is.na(language_policy))%>% 
  bind_rows(third_join) %>% 
  unique()


manual_check <- key_policy %>% 
  filter(!journal_title %in% fourth_join$journal_title) %>% 
  mutate(language_policy = "EN") %>% 
  bind_rows(fourth_join %>% select(-id)) %>% 
  unique()


unique(fourth_join$language_policy)

complete_journal_policy <- manual_check %>% 
  select(-issn,-eissn) %>% 
  mutate(english = ifelse(str_detect(language_policy, "EN"), TRUE, FALSE)) %>% 
  mutate(french = ifelse(str_detect(language_policy, "FR"), TRUE, FALSE)) %>% 
  mutate(journal_type = case_when((english & french)|language_policy == "ALL"  ~ "bilingual",
                                  english & !french ~ "english",
                                  !english & french ~ "french",
                                  TRUE ~ "other")) %>% 
  select(-english,-french)

journal_composition <- complete_journal_policy %>% 
  group_by(journal_type) %>% 
  summarise(n = n_distinct(journal_title)) %>% 
  mutate(journal_type = str_to_title(journal_type)) %>% 
  filter(journal_type != "Other") %>% 
  mutate(p = n/sum(n)) %>% 
  mutate(journal_type = factor(journal_type,
                               levels = c("English","Bilingual","French"))) %>% 
  ggplot(aes(x = reorder(journal_type,p), y = p, fill = journal_type))+
  geom_col()+
  geom_text(aes(label = paste0(round(p*100,2),"%")),
            position = position_dodge(width = .9), hjust = 1.4,
            size =3, color = "white")+
  coord_flip()+
  theme_minimal()+
  theme(legend.position = "bottom")+
  scale_fill_manual(values = c(
    RColorBrewer::brewer.pal("Spectral", n = 11)[c(2)],
    "#4A8C8A",  "#003399",  "gray") )+
  scale_y_continuous(labels = function(x) paste0(x*100,"%")
  )+
  labs(x = "",#x = "Language policy", 
       y = "% Journals",fill = "Language\npolicy",
       title = "A")+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  guides(size = "none",fill = guide_legend(reverse = T))+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))

journal_composition

aggregate_plot_data <- journal_info %>% 
  select(doi,journal_title) %>% 
  left_join(language, by = "doi") %>% 
  left_join(complete_journal_policy %>% 
              select(journal_title,journal_type), by = "journal_title") %>% 
  filter(!is.na(language)) %>% 
  group_by(journal_type,language) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(journal_type) %>% 
  mutate(p = n/sum(n)) %>% 
  filter(language %in% c("en","fr")) %>% 
  filter(!is.na(journal_type)) %>% 
  mutate(language = case_when(language == "en" ~ "English",
                              language == "fr" ~ "French",
                              TRUE ~ language)) 



composition_plot <- aggregate_plot_data %>% 
  filter(journal_type == "bilingual") %>% 
  mutate(journal_type = paste0(str_to_title(journal_type), "\nJournals")) %>% 
  ggplot(aes(x = journal_type, y = p, fill = language))+
  geom_col(position = "stack")+
  geom_text(aes(label = paste0(round(p*100,2), "%"),
                hjust =  1.2
  ),position = position_stack(),
  size =3, color = "white")+
  scale_fill_manual(values = c(  RColorBrewer::brewer.pal("Spectral", n = 11)[c(2)],  "#003399"))+
  coord_flip()+
  theme_minimal()+
  theme( axis.title.x = element_markdown())+
  labs(title = "B",x="",#x = "Language policy", 
       y = "% Publications in <b><span style='color:#4A8C8A;'>bilingual</span></b> journals",fill ="")+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  theme(legend.position = "bottom")+
  theme(legend.direction = "horizontal")+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  guides(size = "none",fill = guide_legend(reverse = T))+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))

composition_plot

journal_info_discipline <- journal_info %>% 
  select(doi,journal_title) %>% 
  unique() %>% 
  left_join(discipline %>% select(doi,main_field), by = "doi")

main_dis <- journal_info_discipline %>% 
  filter(!is.na(main_field)) %>% 
  group_by(journal_title,main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(journal_title) %>% 
  mutate(p = n/sum(n)) %>% 
  group_by(journal_title) %>% 
  slice_max(n = 1, order_by = p) %>% 
  mutate(main_field = ifelse(p < .51, "Multidisciplinary", main_field)) %>% 
  select(-n,-p) %>% unique()

order <- discipline %>% 
  filter(!is.na(main_field)) %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% 
  mutate(order = row_number()) %>% 
  select(-n)

journal_composition_discipline <- complete_journal_policy %>% 
  inner_join(main_dis, by = "journal_title") %>% 
  group_by(journal_type,main_field) %>% 
  summarise(n = n_distinct(journal_title)) %>% 
  group_by(main_field) %>% 
  mutate(p = n/sum(n)) %>% 
  mutate(journal_type = str_to_title(journal_type)) %>% 
  filter(journal_type != "Other") %>% 
  mutate(journal_type = factor(journal_type,
                               levels = c("English","Bilingual","French"))) %>% 
  left_join(order, by = "main_field") %>% 
  mutate(order = ifelse(is.na(order), 0,order)) %>% 
  ggplot(aes(x = reorder(main_field,order), y = p, fill = journal_type))+
  geom_col()+
  geom_text(aes(label = paste0(round(p*100,1), "%")
                ,hjust = ifelse(journal_type == "English"|journal_type =="Bilingual", 1.1,-.1)
  ),position = position_stack(),
  size =3)+
  coord_flip()+
  theme_minimal()+
  theme(legend.position = "none")+
  scale_fill_manual(values = c( RColorBrewer::brewer.pal("Spectral", n = 11)[c(2)],
    "#4A8C8A", "#003399", "gray"))+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  labs(x = "", y = "% Journals", fill = "Language\npolicy",
       title = "C")+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))

journal_composition_discipline


bilingual_composition_discipline <- journal_info %>% 
  select(doi,journal_title) %>% 
  left_join(language, by = "doi") %>% 
  left_join(complete_journal_policy %>% 
              select(journal_title,journal_type), by = "journal_title") %>% 
  filter(!is.na(language)) %>% 
  inner_join(main_dis, by = "journal_title") %>% 
  group_by(journal_type,language,main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(journal_type,main_field) %>% 
  mutate(p = n/sum(n)) %>% 
  filter(language %in% c("en","fr")) %>% 
  filter(!is.na(journal_type)) %>% 
  mutate(language = case_when(language == "en" ~ "English",
                              language == "fr" ~ "French",
                              TRUE ~ language)) %>% 
  left_join(order, by = "main_field") %>% 
  mutate(order = ifelse(is.na(order), 0,order)) %>% 
  filter(journal_type == "bilingual") 

bilingual_dis <- bilingual_composition_discipline %>% 
  ggplot(aes(x = reorder(main_field,order), y = p, fill = language))+
  geom_col(position = "stack")+
  geom_text(aes(label = paste0(round(p*100,1), "%")
                ,hjust = ifelse(language == "English", 1.1,-.1)
  ),position = position_stack(),
  size =3)+
  scale_fill_manual(values = c(
    RColorBrewer::brewer.pal("Spectral", n = 11)[c(2)],   "#003399" ))+
  coord_flip()+
  theme_minimal()+
  theme( axis.title.x = element_markdown())+
  labs(title = "D",x="",#x = "Language policy", 
       y = "% Publications in <b><span style='color:#4A8C8A;'>bilingual</span></b> journals",fill ="")+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  theme(legend.position = "none")+
  theme(legend.direction = "horizontal")+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))

((journal_composition | composition_plot) / (journal_composition_discipline | bilingual_dis)) + plot_layout(heights  = c(.3,.7))

ggsave("results/first_draft/journal_language_policy.png",bg="white",height =6,width = 10)


#####mentions canada#####

order <- dis_origin %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% select(-n) %>% 
  mutate(order = row_number())

dis_mention <- mention_territory %>% 
  left_join(discipline, by = "doi") %>% 
  filter(!is.na(main_field)) %>% 
  distinct(doi, .keep_all = T) %>% 
  left_join(language, by = "doi") %>% 
  left_join(origin, by = "doi") 


mention_author_table <- dis_mention %>% 
  filter(origin != "canadian journal") %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>% 
  group_by(main_field, has_territory,language, origin) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(main_field,language,origin) %>% 
  mutate(p = n/sum(n)) %>% 
  filter(language %in% c("en","fr")) %>% 
  mutate(language = case_when(language == "en" ~ "English",
                              language == "fr" ~ "French")) %>% 
  filter(has_territory) %>% 
  mutate(gr = paste0(origin, " - ", language)) 

mention_journal_table <- dis_mention %>% 
  filter(origin != "canadian author") %>% 
  mutate(origin = case_when(origin == "canadian journal" ~ "No canadian authors",
                            origin == "canadian author and journal" ~ "At least one canadian author")) %>% 
  group_by(main_field, has_territory,language,origin) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(main_field,language,origin) %>% 
  mutate(p = n/sum(n)) %>% 
  filter(language %in% c("en","fr")) %>% 
  mutate(language = case_when(language == "en" ~ "English",
                              language == "fr" ~ "French")) %>% 
  filter(has_territory) %>% 
  mutate(gr = paste0(origin, " - ", language)) 


heat_mention <- bind_rows(
  mention_journal_table %>% ungroup() %>%  
    select(main_field,p,gr,origin,language) %>% 
    mutate(gr = str_replace(gr,"At least one canadian author", "Publication in a Canadian journal with at least one canadian author")) %>% 
    mutate(origin = str_replace(origin,"At least one canadian author", "Publication in a Canadian journal with at least one canadian author")) %>% 
    mutate(gr = str_replace(gr,"No canadian authors", "Publication in a Canadian journal with no canadian authors"))
  ,
  mention_author_table %>% ungroup() %>%  
    filter(origin != "In a Canadian journal") %>% 
    select(main_field,p,gr,origin,language) 
) %>% 
  mutate(origin = factor(origin,
                         levels = rev(c("No canadian authors",
                                        "Not in a Canadian journal",
                                        "Publication in a Canadian journal with at least one canadian author"))
  )) %>% 
  left_join(order,by = "main_field") %>% 
  ggplot(aes(y = reorder(main_field,order),fill=p,x = language))+
  geom_tile()+
  geom_text(aes(label =  paste0(round(p*100,1),"%")),
            size = 3)+
  theme_minimal()+
  scale_x_discrete(labels = function(x) str_wrap(x,15),position = "top")+
  scale_y_discrete(labels = function(x) str_wrap(x,15))+
  scale_fill_viridis(option = "G",begin = .4,direction = -1, labels = function(x) paste0(x*100,"%"))+
  labs(fill = "% Publications that mention Canada", 
       title = "A",
       x = "",y = "")+
  facet_grid(~origin,labeller = label_wrap_gen(width = 35))+
  theme(legend.position = c(.5,1.3),
        legend.direction = "horizontal",
        panel.spacing = unit(0, "lines"), 
        strip.background = element_blank(),
        strip.placement = "outside"
  )+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major = element_blank())

(heat_mention/collaboration_plot) + plot_layout( heights = c(1,1))

ggsave("results/first_draft/collab_desc_and_mention_lang_dis_heat.png",bg="white",height = 8,width = 10)

####topic figures####

outlier_topics <- c(207,175,77)

doc_topic_ind <- read_parquet("data/unique_doc_topic.parquet") %>% 
  ungroup() %>% 
  filter(doi %in% records_with_affiliation_data$doi) %>% 
  filter(!topic %in% outlier_topics)

n_distinct(doc_topic_ind$doi)

topic_info_ind <- read_csv("job_outputs/merged_model/merged_topic_info.csv") %>% 
  filter(!Topic %in% outlier_topics) %>% 
  mutate(Name = str_replace(Name,"_", ". ")) %>% 
  mutate(Name = str_replace_all(Name,"_", ", ")) %>% 
  select(Topic,Name) %>% janitor::clean_names()

topic_tot <- doc_topic_ind%>% 
  group_by(topic) %>% 
  summarise(total_n = n_distinct(doi))

topic_dis <- doc_topic_ind%>% 
  left_join(discipline %>% 
              filter(!is.na(main_field)) %>%
              distinct(doi, .keep_all = T) , by = "doi") %>% 
  filter(!is.na(main_field)) %>% 
  group_by(topic,main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(topic) %>% 
  mutate(p = n/sum(n)) %>% 
  group_by(topic) %>% 
  slice_max(order_by = p,n=1) %>% 
  ungroup() %>% 
  mutate(main_field = ifelse(p < .5,"Multidisciplinary", main_field)) %>% 
  select(topic,main_field) %>% 
  unique()

order <- discipline %>% 
  filter(!is.na(main_field)) %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% 
  mutate(order = row_number()) %>% 
  select(-n)

last <- max(order$order)

topic_dis <- topic_dis %>% 
  left_join(order, by = "main_field") %>% 
  mutate(order = ifelse(is.na(order), (last + 1), order))
  

topic_venue <-doc_topic_ind %>% 
  left_join(origin, by = "doi") %>% 
  filter(origin != "canadian journal") %>% 
  group_by(topic,origin) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(topic) %>% 
  mutate(p = n/sum(n)) %>% 
  ungroup() %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>% 
  select(-n)


topic_mention <-doc_topic_ind %>% 
  left_join(mention_territory %>% select(doi,has_territory), by = "doi") %>% 
  group_by(topic,has_territory) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(topic) %>% 
  mutate(p_territory = n/sum(n)) %>% 
  ungroup() %>% 
  filter(has_territory) %>% 
  select(topic,p_territory)

topic_tot %>% 
  left_join(topic_mention, by = "topic") %>% 
  left_join(topic_venue, by = "topic") %>% 
  left_join(topic_info_ind, by = "topic") %>% 
  left_join(topic_dis, by = "topic") %>% 
  filter(origin == "In a Canadian journal") %>% 
  ggplot(aes(x = log(p), y = log(p_territory), size = total_n,color = reorder(main_field,-order)))+
  geom_point(alpha = 1)+
  geom_text_repel(aes(label = str_wrap(name,30)),
                  size = 3,alpha=.8,#color = "black",
                  max.overlaps = 10,
                  seed = 1234)+
  theme_minimal()+
  theme(legend.position = c(.1,.89))+
  theme(legend.text = element_text(size =12),
        legend.title = element_text(size =12),
        axis.text = element_text(size =12),
        axis.title = element_text(size =12))+
  scale_y_continuous(labels = function(x) paste0(round(exp(x)*100,1),"%"))+
  scale_x_continuous(labels = function(x) paste0(round(exp(x)*100,1),"%"))+
  #scale_color_brewer(palette = "Paired")+
  scale_color_manual(values = RColorBrewer::brewer.pal(name ="Spectral", 11)[rev(c(1,3,2,11,10,9))])+
  scale_size(range=c(2,10))+
  labs(y = "% Publications that mention Canada (log scale)", 
       x = "% Publications in Canadian journals (log scale)",
       color = "Discipline")+
  guides(size = "none",color = guide_legend(reverse = T))

ggsave("results/first_draft/topic_mention_venue.png",bg="white",height = 12,width = 12)

##use chatgpt labels

topic_info_ind <- read_csv("job_outputs/merged_model/labeled_topic_info.csv") %>% 
  filter(!Topic %in% outlier_topics) %>% 
  janitor::clean_names()


#manually improve automatic labels
topic_info_ind <- topic_info_ind %>% 
  mutate(label = case_when(topic == 61 ~ "Feminism",
                           topic == 83 ~ "Diabetes Self-Management",
                           topic == 135 ~ "Diabetes Clinical Management",
                           topic == 181 ~ "Digital Diabetes Monitoring",
                           topic == 222 ~ "Mathematics Students",
                           topic == 50 ~ "Suicide",
                           topic == 254 ~ "Fitness Tracking Apps",
                           topic == 273 ~ "Smoking Health Risks",
                           topic == 124 ~ "Cannabis and Alcohol",
                           topic == 231 ~ "Alcohol Use",
                           topic == 110 ~ "Sociology",
                           topic == 121 ~ "Local Environments",
                           TRUE ~ label)) %>% 
  select(topic, "name" = "label")

topic_tot %>% 
  left_join(topic_mention, by = "topic") %>% 
  left_join(topic_venue, by = "topic") %>% 
  left_join(topic_info_ind, by = "topic") %>% 
  left_join(topic_dis, by = "topic") %>% 
  filter(origin == "In a Canadian journal") %>% 
  ggplot(aes(x = log(p), y = log(p_territory), size = total_n,color = reorder(main_field,-order)))+
  geom_point(alpha = .8)+
  geom_text_repel(aes(label = str_wrap(name,30)),
                  fontface = 'bold',
                  size = 3,alpha=1,#color = "black",
                  max.overlaps = 6,
                  seed = 1234)+
  theme_minimal()+
  theme(legend.position = c(.16,.89))+
  theme(legend.text = element_text(size =12),
        legend.title = element_text(size =12),
        axis.text = element_text(size =12),
        axis.title = element_text(size =12))+
  scale_y_continuous(labels = function(x) paste0(round(exp(x)*100,1),"%"),breaks = pretty_breaks(n = 6))+
  scale_x_continuous(labels = function(x) paste0(round(exp(x)*100,1),"%"),breaks = pretty_breaks(n = 6))+
  #scale_color_brewer(palette = "Paired")+
  scale_color_manual(values = RColorBrewer::brewer.pal(name ="Spectral", 11)[rev(c(1,3,2,11,10,9))])+
  scale_size(range=c(2,10))+
  labs(y = "% Publications that mention Canada (log scale)", 
       x = "% Publications in Canadian journals (log scale)",
       color = "Discipline")+
  guides(size = "none",color = guide_legend(reverse = T))+
  theme(legend.box.background = element_rect(color = "gray", size = .2, linetype = "solid"),
        legend.box.margin = margin(t = 1, r = 3, b = 1, l = 3))+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))+
  theme(panel.grid.minor = element_blank())


ggsave("results/first_draft/topic_mention_venue_labels.png",bg="white",height = 12,width = 12)

#####institutions description#####


order_insts <- c("Government",
                 "Education",
                 "Healthcare",
                 "Company"  ,
                 "Other" )

institution_colors <-c("Government" = wes_palette("Darjeeling1")[c(1)],
                       "Education"= wes_palette("Darjeeling1")[c(2)],
                       "Healthcare"= wes_palette("Darjeeling1")[c(3)],
                       "Company" = wes_palette("Darjeeling1")[c(4)] ,
                       "Other" = wes_palette("Darjeeling1")[c(5)])



dis_origin_inst <- origin %>%   
  filter(origin != "canadian journal") %>% 
  left_join(discipline, by = "doi") %>% 
  filter(!is.na(main_field)) %>% 
  distinct(doi, .keep_all = T) %>% 
  left_join(doi_rors_reclass, by = "doi") %>% 
  filter(!is.na(ror)) %>% 
  select(-ror) %>% 
  unique()

order <- dis_origin_inst %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% select(-n) %>% 
  mutate(order = row_number())


dis_plot_inst <- dis_origin_inst %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>% 
  group_by(main_field,origin,institution) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(main_field,institution) %>% 
  mutate(tot = sum(n)) %>%
  ungroup() %>% 
  mutate(p = n/tot) %>% 
  left_join(order, by = "main_field") %>% 
  filter(origin != "Not in a Canadian journal") %>% 
  mutate(institution = str_to_title(institution)) %>% 
  mutate(institution = factor(institution,
                              levels = rev(order_insts)
  )) %>% 
  ggplot(aes(x = reorder(main_field,order),y=p,fill = institution))+
  geom_col(position = "dodge")+
  geom_text(aes(label =  paste0(round(p*100,1),"%")),position = position_dodge(width =.9),size = 3,hjust = -0.1)+
  theme_minimal()+
  scale_fill_manual(values = institution_colors)+
  theme(legend.position = "none")+
  #theme(legend.position = c(1.1,1.05))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"),limits = c(0,.18))+
  labs(y = "% Publications in Canadian journals\nfor each affiliation type", fill = "Institutional\naffiliation",
       x = "", title = "C"#,subtitle = "\n"
       )+
  coord_flip()+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  guides(fill=guide_legend(nrow=1,reverse=T,title.position = "left"))+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))


dis_plot_inst


dis_origin_inst_mention <- origin %>%   
  filter(origin != "canadian journal") %>% 
  left_join(discipline, by = "doi") %>% 
  filter(!is.na(main_field)) %>% 
  distinct(doi, .keep_all = T) %>% 
  left_join(mention_territory %>% select(doi, has_territory),by = "doi") %>% 
  left_join(doi_rors_reclass, by = "doi") %>% 
  filter(!is.na(ror)) %>% 
  select(-ror) %>% 
  unique()

dis_plot_inst_mention <- dis_origin_inst_mention %>% 
  group_by(main_field,has_territory,institution) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(main_field,institution) %>% 
  mutate(tot = sum(n)) %>%
  ungroup() %>% 
  mutate(p = n/tot) %>% 
  left_join(order, by = "main_field") %>% 
  filter(has_territory)

plot_inst_mention  <- dis_plot_inst_mention %>% 
  mutate(institution = str_to_title(institution)) %>% 
  mutate(institution = factor(institution,
                              levels = rev(order_insts)
  )) %>% 
  ggplot(aes(x = reorder(main_field,order),y=p,fill = institution))+
  geom_col(position = "dodge")+
  geom_text(aes(label =  paste0(round(p*100,1),"%")),position = position_dodge(width =.9),size = 3,hjust = -0.1)+
  theme_minimal()+
  scale_fill_manual(values = institution_colors)+
  theme(legend.position = "none")+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"), limits = c(0,.55))+
  labs(y = "% Publications that mention Canada\nfor each affiliation type", fill = "Institutional\naffiliation",
       x = "", title = "D"
       )+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))+
  coord_flip()

plot_inst_mention


within_groups <- dis_plot_inst + plot_inst_mention



###
fractional_ror <- read_parquet("data/fractional_ror.parquet")

aux_ror_type <- doi_rors_reclass %>% select(ror,institution) %>% unique()

fractional_rors <- fractional_ror %>% 
  left_join(aux_ror_type, by = "ror") %>% 
  group_by(doi,institution) %>% 
  summarise(p = sum(p)) %>% 
  ungroup()

dis_origin_inst_fr <- origin %>%   
  filter(origin != "canadian journal") %>% 
  left_join(discipline, by = "doi") %>% 
  filter(!is.na(main_field)) %>% 
  distinct(doi, .keep_all = T) %>% 
  left_join(fractional_rors, by = "doi") %>% 
  filter(!is.na(institution))

table_composition_institutions <- dis_origin_inst_fr %>% 
  filter(origin != "canadian journal") %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>%
  group_by(main_field,origin,institution) %>% 
  summarise(n =sum(p)) %>% 
  group_by(main_field,origin) %>% 
  mutate(p =n/sum(n)) %>% 
  mutate(institution = str_to_title(institution)) %>% 
  mutate(institution = factor(institution,
                              levels = rev(order_insts)
  )) 

plot_dis <- table_composition_institutions %>% 
  left_join(order, by = "main_field") %>% 
  ggplot(aes(x = reorder(main_field,order), y = p, fill = institution))+
  geom_col(position = "stack")+
  facet_wrap(~origin)+
  theme_minimal()+
  scale_fill_manual(values = institution_colors)+
  theme(legend.position = "bottom",
        legend.justification = c(-.5, 0))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  labs(y = "% Publications", fill = "Institutional\naffiliation",
       x = "", title = "B")+
  coord_flip()+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major = element_blank())+
  guides(fill = guide_legend(title.position ="left",reverse = T, nrow = 1))

plot_dis

table_composition_institutions_agg <- dis_origin_inst_fr %>% 
  filter(origin != "canadian journal") %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>%
  group_by(institution) %>% 
  summarise(n =sum(p)) %>% 
  mutate(p =n/sum(n)) %>% 
  mutate(institution = str_to_title(institution)) %>% 
  mutate(institution = factor(institution,
                              levels = rev(order_insts)
  )) 

plot_agg <- table_composition_institutions_agg %>% 
  ggplot(aes(x = p, y = reorder(institution,p), fill = institution))+
  geom_col()+
  geom_text(aes(label = paste0(round(p*100,1), "%")
                ,hjust = ifelse(institution == "Education", 1.5,-.3)
  ), size =3)+
  theme_minimal()+
  scale_fill_manual(values = institution_colors)+
  theme(legend.position = "none")+
  theme(panel.grid.minor = element_blank())+
  theme(panel.grid.major.y = element_blank())+
  scale_x_continuous(labels = function(x) paste0(x*100,"%"))+
  labs(x = "% Authorship", y = "",
       #y = "Institutional affiliation",
       title = "A" )+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))
  

plot_agg

global_comp <- plot_agg + plot_dis + plot_layout(widths = c(.2,.8))


global_comp/within_groups  + plot_layout(heights = c(.45,.55))


ggsave("results/first_draft/institutions_description.png",bg="white",height = 10,width = 11)


#####institutions scatter#####

doi_rors <- read_parquet("data/dois_rors.parquet") %>% 
  filter(doi %in% records_with_affiliation_data$doi) %>% 
  pivot_longer(-c("doi","ror"), names_to = "institution", values_to ="log") %>% 
  filter(log) %>% select(-log) 

ror_language_origin <- doi_rors %>% 
  left_join(language, by = "doi") %>% 
  left_join(origin, by = "doi")

freq_insts <- doi_rors_reclass %>%
  left_join(language, by = "doi") %>% 
  left_join(origin, by = "doi") %>% 
  select(-institution) %>% 
  group_by(ror) %>% 
  summarise(n = n_distinct(doi)) %>% 
  ungroup() %>% 
  slice_max(order_by = n, n =50) %>% 
  left_join(ror_names, by = c("ror" = "ror_id")) %>% 
  left_join(doi_rors_reclass %>% select(ror,institution) %>% unique(), by = "ror") %>% 
  select(-n)


main_institutions_data_table <- ror_language_origin %>% 
  select(-institution) %>% 
  unique() %>% 
  inner_join(freq_insts,by = "ror" ) 


inst_tot <- main_institutions_data_table%>% 
  group_by(value) %>% 
  summarise(total_n = n_distinct(doi))

inst_lang <-main_institutions_data_table %>% 
  group_by(value,language) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(value) %>% 
  mutate(p_lang = n/sum(n)) %>% 
  ungroup() %>% 
  filter(language == "fr"|language == "en") %>% 
  select(value,p_lang,language)

inst_venue <-main_institutions_data_table %>% 
  group_by(value,origin) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(value) %>% 
  mutate(p = n/sum(n)) %>% 
  ungroup() %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>% 
  select(-n)

scatter_table <- inst_lang %>% 
  left_join(inst_venue, by = "value") %>% 
  left_join(inst_tot, by = "value") %>% 
  left_join(freq_insts, by = "value") %>% 
  mutate(institution = str_to_title(institution)) %>% 
  mutate(institution = factor(institution,
                              levels = rev(order_insts)
  )) %>% 
  filter(origin == "In a Canadian journal" & language == "fr") 

scatter_table%>% 
  ggplot(aes(x = log(p), y = log(p_lang), size = total_n,color = institution))+
  geom_point(alpha = .8)+
  geom_text_repel(aes(label = str_wrap(value,15),colour = institution),
                  size = 3,alpha=1,fontface = 'bold',
                  max.overlaps = 20,
                  min.segment.length = 0.01,
                  segment.alpha = .7,
                  seed = 1234)+
  theme_minimal()+
  theme(legend.position = c(.1,.82))+
  scale_y_continuous(labels = function(x) paste0(round(exp(x)*100,0),"%"),breaks = pretty_breaks(n = 6))+
  scale_x_continuous(labels = function(x) paste0(round(exp(x)*100,0),"%"),breaks = pretty_breaks(n = 6))+
  scale_color_manual(values = institution_colors)+
  scale_size(range=c(2,8))+
  labs(y = "% Publications in French (log scale)", 
       x = "% Publications in Canadian journals (log scale)",
       color = "Institutional\naffiliation")+
  guides(size = "none",color = guide_legend(reverse = T))+
  theme(legend.box.background = element_rect(color = "gray", size = .2, linetype = "solid"),
        legend.box.margin = margin(t = 1, r = 3, b = 1, l = 3))+
  theme(panel.border = element_rect(colour = "gray", fill = NA, size = .2))+
  theme(panel.grid.minor = element_blank())

ggsave("results/first_draft/top_institutions.png",bg="white",height = 8,width = 10)

###annex affiliation#####
doc_topic_ind <- read_parquet("data/unique_doc_topic.parquet") %>% 
  ungroup()

missing_affiliation <- doc_topic_ind %>% 
  select(-topic) %>% 
  left_join(fractional_country, by = "doi") %>% 
  group_by(doi) %>%
  summarise(aff = any(!is.na(p))) %>%
  ungroup()

affiliation_discipline <- missing_affiliation %>% 
  left_join(discipline, by = "doi") %>% 
  filter(!is.na(main_field)) %>% 
  group_by(main_field, aff) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(main_field) %>% 
  mutate(p = n/sum(n)) 

plot_aff <-  missing_affiliation %>% 
  group_by(aff) %>% 
  summarise(n = n_distinct(doi)) %>% 
  mutate(p = n/sum(n)) %>% 
  mutate(aff = ifelse(aff,"Records with affiliation information", "Records with no affiliation information")) %>% 
  mutate(c="All publications") %>% 
  ggplot(aes(x = c, y = p, fill = aff))+
  geom_col(position = "stack")+
  coord_flip()+
  geom_text(aes(label = ifelse(aff == "Records with no affiliation information",paste0(round(p*100,1), "%"), paste0(""))
                ,hjust = ifelse(aff == "Records with no affiliation information", -.1,.8)
  ),
  size =3)+
  theme_minimal()+
  scale_fill_brewer(palette = "Paired"
  )+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  theme(legend.position = "top")+
  labs(y = "% Publications",fill = ""
       ,x = "")+
  guides(fill = guide_legend(reverse=T))

plot_aff

plot_aff_dis <- affiliation_discipline %>% 
  mutate(aff = ifelse(aff,"Records with affiliation information", "Records with no affiliation information")) %>% 
  ggplot(aes(x = main_field,y=p,fill = aff))+
  geom_col()+
  geom_text(aes(label = ifelse(aff == "Records with no affiliation information",paste0(round(p*100,1), "%"),paste0("")),
                ,hjust = ifelse(aff == "Records with no affiliation information", -.1,.6)
  ),
  size =3)+
  theme_minimal()+
  scale_fill_brewer(palette = "Paired",labels = function(x) str_wrap(x,15))+
  theme(legend.position = "none")+
  coord_flip()+
  scale_x_discrete(labels = function(x) str_wrap(x,20))+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  labs(y = "% Publications", title = "", x = "",fill = "")


plot_aff /plot_aff_dis + plot_layout(heights = c(.3,.7))

ggsave("results/first_draft/annex_missing_aff_discipline.png",bg="white",height = 6,width = 8)

##### annex -compare fractional and at least one######

order <- dis_origin %>% 
  group_by(main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  arrange(n) %>% select(-n) %>% 
  mutate(order = row_number())


dis_plot <- dis_origin %>% 
  filter(origin != "canadian journal") %>% 
  mutate(origin = case_when(origin == "canadian author" ~ "Not in a Canadian journal",
                            origin == "canadian author and journal" ~ "In a Canadian journal")) %>% 
  group_by(main_field,origin) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(main_field) %>% 
  mutate(tot = sum(n)) %>%
  ungroup() %>% 
  mutate(p = n/tot) %>% 
  left_join(order, by = "main_field") %>% 
  mutate(main_field = paste0(main_field, " (n=",format(tot,big.mark =","), ")")) %>% 
  ggplot(aes(x = reorder(main_field,order),y=p,fill = origin))+
  geom_col(position = "stack")+
  geom_text(aes(label = paste0(round(p*100,1), "%")
                ,hjust = ifelse(origin == "Not in a Canadian journal", 5,.8)
  ),position = position_stack(),
  size =3)+
  theme_minimal()+
  scale_fill_manual(values = RColorBrewer::brewer.pal("Spectral", n = 11)[c(4,8)])+
  theme(legend.position = "top")+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  labs(y = "% Publications", fill = "Publications by\nCanadian scientists",
       x = "", title = "B")+
  coord_flip()+
  guides(fill=guide_legend(ncol=1,reverse=T))

dis_plot

corpus_dis_plot <- dis_origin %>% 
  filter(origin != "canadian author") %>% 
  mutate(origin = case_when(origin == "canadian journal" ~ "No Canadian authors",
                            origin == "canadian author and journal" ~ "At least one Canadian author")) %>% 
  group_by(origin,main_field) %>% 
  summarise(n = n_distinct(doi)) %>% 
  group_by(main_field) %>% 
  mutate(tot = sum(n)) %>% 
  mutate(p = n/tot) %>% 
  left_join(order, by = "main_field") %>% 
  mutate(main_field = paste0(main_field, " (n=",format(tot,big.mark =","), ")")) %>% 
  ggplot(aes(x = reorder(main_field,order),y=p, fill= origin))+
  geom_col()+
  geom_text(aes(label = paste0(round(p*100,1), "%")
                ,hjust = ifelse(origin == "No Canadian authors", 1.5,1.5)
  ),position = position_stack(),
  size =3)+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_fill_manual(values = RColorBrewer::brewer.pal("Spectral", n = 11)[c(1,9)])+
  theme_minimal()+
  theme(legend.position = "top")+
  labs(y = "% Publications", fill = "Publications in\nCanadian journals", x = "", title = "A")+
  coord_flip()+
  guides(fill=guide_legend(ncol=1,reverse=T))

corpus_dis_plot

corpus_dis_plot +dis_plot   +plot_layout(widths = c(.5,.5))

ggsave("results/first_draft/annex_full_corpus_composition.png",bg="white",height = 5,width = 9)


bind_rows(
  canadian_fractional %>% 
    filter(country_code == "Canada") %>% 
    mutate(origin = ifelse(country_code == "Canada", "Canada (fractional counting)",country_code)) %>% 
    select(-country_code)
  ,
  dis_origin %>% 
    filter(origin != "canadian author") %>% 
    mutate(origin = case_when(origin == "canadian journal" ~ "No Canadian authors",
                              origin == "canadian author and journal" ~ "At least one Canadian author")) %>% 
    group_by(origin,main_field) %>% 
    summarise(n = n_distinct(doi)) %>% 
    group_by(main_field) %>% 
    mutate(p = n/sum(n)) %>% 
    filter(origin == "At least one Canadian author")) %>% 
  ggplot(aes(x = main_field, y = p, fill = origin)) +
  geom_col(position = "dodge")+
  scale_y_continuous(labels = function(x) paste0(x*100,"%"))+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_fill_manual(values = RColorBrewer::brewer.pal("Spectral", n = 11)[c(2,1)])+
  theme_minimal()+
  theme(legend.position = "top")+
  labs(y = "% Publications", fill = "Criteria", x = "", title = "")+
  coord_flip()

ggsave("results/first_draft/annex_compare_criteria.png",bg="white",height = 4,width = 7)

###annex n_authors#####

join_dimensions_openalex <- read_parquet("data/authors_join_dimensions_openalex_ids.parquet")

n_authors <- bind_rows(read_parquet("data/aux_journals_n_authors.parquet")%>% filter(!doi %in% join_dimensions_openalex$doi) ,
                       read_parquet("data/aux_n_authors.parquet")
)
rm(join_dimensions_openalex)

n_authors_dis <- n_authors %>% 
  filter(doi %in% records_with_affiliation_data$doi) %>% 
  left_join(discipline %>% 
              filter(!is.na(main_field)) %>%
              distinct(doi, .keep_all = T) , by = "doi") %>% 
  filter(!is.na(main_field))

n_authors_dis %>% 
  group_by(main_field) %>% 
  summarise(Mean = mean(n_authors),
            Median = median(n_authors)) %>% 
  pivot_longer(-main_field, names_to = "ind", values_to = "value") %>% 
  ggplot(aes(x = main_field,y =value, fill = ind))+
  geom_col(position = "dodge")+
  geom_text(aes(label =  paste0(round(value,1))),position = position_dodge(width =.9),size = 3,hjust = 1,color = "white")+
  coord_flip()+
  scale_x_discrete(labels = function(x) str_wrap(x,15))+
  scale_fill_manual(values = c("mediumpurple1","mediumpurple4"))+
  theme_minimal()+
  theme(legend.position = "top")+
  labs(y = "Median/Mean number of authors", x = "",
       fill = "")+
  guides(fill=guide_legend(nrow=1,reverse=T))

ggsave("results/first_draft/annex_n_authors.png",bg="white",height = 4,width = 6)


#####data & methods checks########

n_distinct(origin$doi)

table(origin$origin)

join_dimensions_openalex <- read_parquet("data/join_dimensions_openalex_ids.parquet")
rev_can_dimensions <- read_parquet("data/dim_oa_revues_dataset/rev_can_dimensions/rev_can_dimensions.parquet")

journal_info <- join_dimensions_openalex %>% 
  left_join(rev_can_dimensions %>% select(-doi), by = c("id_dimensions" = "id")) %>% 
  select(doi,id_dimensions,id_openalex,journal_title,issn,eissn,year)

n_distinct(journal_info$journal_title)
n_distinct(journal_info$issn)
n_distinct(journal_info$eissn)

check <- journal_info %>% 
  select(journal_title,issn,eissn) %>% unique() %>% 
  group_by(issn) %>% 
  mutate(n_issn = ifelse(is.na(issn),0, n())) %>% 
  group_by(eissn) %>% 
  mutate(n_eissn = ifelse(is.na(eissn),0, n()))


###what did we lose because of the matching?

final_dois <- origin %>% pull(doi) %>% unique()

rev_can_openalex <- read_parquet("data/dim_oa_revues_dataset/rev_can_openalex/rev_can_openalex.parquet") %>%
  select(doi,article_id) %>% unique()
author_can_openalex <- read_parquet("data/dim_oa_authors_dataset/aut_can_fichier/author_can_openalex.parquet")%>% select(doi,article_id) %>% unique()

total_openalex_ids <- bind_rows(rev_can_openalex,author_can_openalex) %>% unique()
rm(rev_can_openalex,author_can_openalex)


total_openalex_ids <- total_openalex_ids %>% 
  distinct(doi) %>% 
  mutate(in_final_corpus = ifelse(doi %in%final_dois, TRUE, FALSE))

table(total_openalex_ids$in_final_corpus)
# FALSE    TRUE 
# 937623 1845063  

n_distinct(total_openalex_ids$doi[total_openalex_ids$in_final_corpus])/n_distinct(total_openalex_ids$doi)
# prop kept = 0.6630511

rev_can_dimensions <- read_parquet("data/dim_oa_revues_dataset/rev_can_dimensions/rev_can_dimensions.parquet") %>% 
  select(doi,id) %>% unique()
author_can_dimensions <- read_parquet("data/dim_oa_authors_dataset/author_can_dimensions/author_can_dimensions.parquet") %>% 
  select(doi,id) %>% unique()

total_dimensions_ids <- bind_rows(rev_can_dimensions,author_can_dimensions) %>% unique()
rm(rev_can_dimensions,author_can_dimensions)

total_dimensions_ids <- total_dimensions_ids %>% 
  distinct(doi) %>% 
  mutate(in_final_corpus = ifelse(doi %in%final_dois, TRUE, FALSE))

table(total_dimensions_ids$in_final_corpus)
# FALSE    TRUE 
# 375418 1845063 

n_distinct(total_dimensions_ids$doi[total_dimensions_ids$in_final_corpus])/n_distinct(total_dimensions_ids$doi)
# prop kept = 0.8309294
