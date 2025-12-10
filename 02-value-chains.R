# load value chains table
rm(list=ls())
library(here)
source(here("00-load-libraries.R"))

# 115 studies with value chains that include export markets
vc_raw <- read_csv(here("data","SSF Trade Review-VALUE CHAINS 20251209.csv")) %>% 
  clean_names() %>% 
  select(article_id, market_destination, value_chain_detailed:vc4_flags) %>% 
  select(-market_destination)

vc_long <- vc_raw %>% 
  select(article_id, 
         value_chain = value_chain_ssf_to_export_market_1, 
         export_link = vc1_export_link, 
         vc_flags = vc1_flags) %>% 
  mutate(vc_num = 1) %>% 
  rbind(vc_raw %>% 
          select(article_id, 
                 value_chain = value_chain_ssf_to_export_market_2, 
                 export_link = vc2_export_link, 
                 vc_flags = vc2_flags) %>% 
          mutate(vc_num = 2)) %>% 
  rbind(vc_raw %>% 
          select(article_id, 
                 value_chain = value_chain_ssf_to_export_market_3, 
                 export_link = vc3_export_link, 
                 vc_flags = vc3_flags) %>% 
          mutate(vc_num = 3)) %>% 
  filter(!is.na(value_chain)) %>% 
  mutate(value_chain_id = str_c(article_id, vc_num, sep = " -vc")) %>% 
  # filter out a weird case
  filter(!value_chain_id == "Máñez 2014 MAR POLICY Fi Papua -vc1")

vc_long

# Patron-client ----
# 18/130 VCs
vc_long %>% 
  mutate(patron_client = if_else(str_detect(str_to_lower(vc_flags), "patron"), 1, 0)) %>% 
  distinct(article_id, patron_client, .keep_all = T) %>%
  filter(patron_client == 1)

# ----
vc_split <- vc_long %>% 
  select(value_chain_id, value_chain) %>% 
  # replace any numbers inside "(NUM) with just "NUM
  # remove all values WITHIN parentheses or brackets; make lowercase; remove parentheses for numbers.
  mutate(
    value_new = str_replace_all(value_chain, "\\((\\d+)\\)", "\\1"), # replace 
    value_new = str_replace_all(value_new, "\\[", "\\("),
    value_new = str_replace_all(value_new, "\\]", "\\)"),
    value_new = str_remove_all(value_new, " \\s*\\([^\\)]+\\)"), 
    value_new = str_to_lower(value_new), 
    value_new = str_replace_all(value_new, "\\|\\/|\\(|\\)|\\,|\\.", ""),  # remove parentheses; leave dash
    #value_new = str_replace_all(value_new, "[:punct:]", ""),  # remove parentheses
    value_new = str_replace_all(value_new, "\\s+", " ")) %>% # remove extra whitespace %>% 
  filter(str_detect(value_new, "1")) %>% 
  separate(value_new, into = c(NA,"s1","s2","s3","s4","s5","s6","s7"), 
           sep = "[[:digit:]]", 
           remove = F) %>% 
  mutate(across(s1:s7, ~str_squish(.)))
  
#vc_split %>% view()

vc_split %>%
  pivot_longer(starts_with("s"), names_to = "step") %>%
  tabyl(value) %>% 
  arrange(-n)

# Need to get to common names / categories
vc_split_long <- vc_split %>%
  pivot_longer(starts_with("s"), names_to = "step") %>%
  rename(vc_new = value_new) %>% 
  filter(!is.na(value)) %>% 
  mutate(vc_step = case_when(
    str_detect(value, "fishe*|gleaner*") ~ "fisher", 
    str_detect(value, "local") ~ "local", 
    str_detect(value, "regional") ~ "regional",
    str_detect(value, "export market|foreign market") ~ "foreign",
    str_detect(value, "foreign|international|re-export") ~ "foreign",
    str_detect(value, "compan|corporate") ~ "regional",
    str_detect(value, "exporter") ~ "regional",
    TRUE ~ 'regional')) %>% 
  mutate(value_new = case_when(
    str_detect(value, "fishe*|gleaner*") ~ "fisher", 
    str_detect(value, "companies|corporate intermediaries|external intermediary|seafood corporation|export company") ~ "corporate entities",
    str_detect(value, "process*|plant") ~ "processor",
    str_detect(value, "buyer-exporter|exporter") ~ "exporter",
    str_detect(value, "broker|forwarders|buyer|middlemen|middleman|intermediar|dealer|trader|aggregator|collect") ~ "middlemen",
    str_detect(value, 'distribut*|wholesale*') ~ "distributor",
    str_detect(value, "storage|transport|vessel|air") ~ "storage-transport",
    str_detect(value, "export market|export|foreign market") ~ "export market",
    str_detect(value, "foreign consumer") ~ "export market",
    str_detect(value, 'market|merchant|store|vendor|retail|trade center') ~ 'markets',
    TRUE ~ value)) %>% 
  # get rid of duplicates in the value chain (now that its simplified)
  distinct(value_chain_id, vc_step, value_new, .keep_all = T) %>% 
  # recode to include local/regional/foreign
  mutate(value_new = case_when(vc_step == "local" ~ str_c(vc_step, value_new, sep = " "),
                               vc_step == "regional" ~ str_c(vc_step, value_new, sep = " "),
                               vc_step == "foreign" ~ str_c(vc_step, value_new, sep = " "),
                               TRUE ~ value_new)) %>% 
  # Fix some specific cases
  mutate(
    vc_step = if_else(value_new == "foreign markets", "foreign", vc_step),
    value_new = case_when(str_detect(value, "re-export") ~ "foreign distributor",
                          value_new == "regional export market" ~ "foreign markets",
                          value_new == "foreign export market" ~ "foreign markets",
                          value_new == "foreign middlemen" ~ "foreign buyer",
                          value_new == "international processor" ~ "foreign processor",
                          value_new == "foreign exporter" ~ "foreign distributor",
                          value_new == "corporate intermediary" ~ "egional corporate entities",
                               TRUE ~ value_new), 
         value_new = factor(value_new, 
                            levels = c("fisher",
                                       "local middlemen",
                                       "local processor",
                                       "local storage-transport",
                                       "regional corporate entities",
                                       "regional distributor",
                                       "regional middlemen",
                                       "regional markets",
                                       "regional processor",
                                       "regional storage-transport",
                                       "regional exporter",
                                       "foreign buyer",
                                       "foreign processor",
                                       "foreign distributor",
                                       "foreign markets"))) %>% 
  group_by(value_chain_id, value_chain, vc_new, vc_step) %>% 
  reframe(
    step = step,
    value = value, 
          value_new = value_new,
          vc_step_num = 1:n()) %>%
  mutate(vc_step_num = str_c(vc_step, vc_step_num, sep = "_"), 
         step_num = str_extract(step, "[:digit:]")) %>%
  select(value_chain_id, value_chain, vc_new, step, step_num, vc_step, vc_step_num, value, value_new) 

#vc_split_long %>% view()  

# SM Table of ACTORS/ENTITIES (inc. new and old value names)
vc_split_long %>% 
  group_by(value_new) %>% 
  reframe(original_value = str_c(sort(unique(value)), collapse = "; "),
          n_cases = n()) %>% 
  arrange(value_new) %>%
  clipr::write_clip()

# Export links ----
export_link <- vc_split_long %>% 
  filter(!value_new %in% c("export market", "foreign markets")) %>% 
  group_by(value_chain_id) %>% 
  slice_max(order_by = step_num)

export_link %>% 
  tabyl(value_new) %>% 
  rename(export_link = "value_new") %>% 
  arrange(-n)

# Summary of export links:
export_link %>% 
  group_by(value_new) %>% 
  reframe(original_value = str_c(unique(value), collapse = "; "),
          n_cases = n()) %>% 
  arrange(-n_cases)

# PLOTS ----
# Make alluvial
vc_split_wide <- vc_split_long %>% 
  select(-c(step, step_num, value, vc_step)) %>% 
  mutate(value_new = if_else(value_new == "foreign markets", NA_character_, value_new)) %>%
  drop_na(value_new) %>% 
  pivot_wider(names_from = "vc_step_num", values_from = "value_new") %>% 
  select(value_chain_id, value_chain, fisher_1, starts_with("local_"), starts_with("regional_")) %>% 
  mutate(destination = "foreign markets") %>% 
  left_join(export_link %>% select(value_chain_id, export_link = value_new), by = "value_chain_id")

vc_split_wide['chain_length'] <- rowSums(!is.na(vc_split_wide[, 3:9]))-1
#vc_split_wide %>% clipr::write_clip()

# ALLUVIAL
df <- vc_split_wide
actor_cols <- c(
  "fisher_1", "local_1", "local_2",
  "regional_1", "regional_2", "regional_3", "regional_4",
  "destination"
)

library(tidyverse)
library(ggsankey) # remotes::install_github("davidsjoberg/ggsankey")

df_long <- df %>%
  select(value_chain_id, all_of(actor_cols)) %>%
  pivot_longer(
    cols = all_of(actor_cols),
    names_to = "stage",
    values_to = "actor"
  ) %>%
  filter(!is.na(actor), actor != "") %>%
  mutate(stage = factor(stage, levels = actor_cols))

ggplot(df_long,
       aes(x = stage, 
           next_x = lead(stage),
           node = actor, 
           next_node = lead(actor),
           fill = actor)) +
  geom_sankey(flow.alpha = 0.6, node.color = "grey40") +
  geom_sankey_label(size = 3, color = "black") +
  theme_minimal() +
  labs(title = "Sankey Diagram of Fisheries Value Chains",
       x = "Stage")




# SUMMARY
cols_to_concat <- names(vc_split_wide)[3:10]
vc_simple <- vc_split_wide %>% 
  select(value_chain_id, fisher_1:destination) %>% 
  mutate(vc_simple = pmap_chr(
    select(., all_of(cols_to_concat)),
    ~ str_c(na.omit(c(...)), collapse = " -> ")
  )) %>% 
  select(value_chain_id, vc_simple)
vc_simple

# SM Table: Value chain summary
vc_simple %>% 
  tabyl(vc_simple) %>% 
  arrange(-n) %>% 
  clipr::write_clip()


vc_from_to <- vc_split_wide %>%
  select(value_chain_id, chain_length, export_link, fisher_1:destination) %>% 
  pivot_longer(fisher_1:destination) %>% 
  filter(!is.na(value)) %>% 
  group_by(value_chain_id) %>% 
  reframe(step_num = 1:n(), step = name, value = value) %>% 
  arrange(value_chain_id, step_num) %>%  # sort steps within each chain
  group_by(value_chain_id) %>%
  mutate(
    to = lead(value),                # get next value
    step = step_num                      # preserve step number
  ) %>%
  filter(!is.na(to)) %>%                 # drop last row of each group (no next step)
  select(value_chain_id, step, from = value, to) %>%
  ungroup()

# SM Table: From-To
vc_from_to_summary <- vc_from_to %>% 
  mutate(from_to = str_c(from, to, sep = " -> ")) %>% 
  group_by(from_to) %>% 
  reframe(from = from, to = to, n = n()) %>% 
  distinct() %>%
  mutate(from = factor(from, levels = levels(vc_split_long$value_new)), 
         to = factor(to, levels = levels(vc_split_long$value_new)),
         width = round(rescale(n, to = c(1, 10)),0)) %>% 
  arrange(from, to)

# Export for figure-making in Gephi:
vc_from_to_summary %>% 
  select(Source = from, Target = to, n, weight = width) %>% 
  write_csv(here("tables","value_chain_edges.csv"))

vc_split_long %>% 
  distinct(value_new, vc_step) %>% 
  select(Id = value_new, Label = value_new, Group = vc_step) %>% 
  write_csv(here("tables","value_chain_nodes.csv"))

vc_from_to_summary %>% 
  select(from, to, n, width) %>% 
  filter(n > 1)
