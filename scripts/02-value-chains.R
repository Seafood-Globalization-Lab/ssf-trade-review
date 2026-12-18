# load value chains table
#rm(list=ls())
library(here)
source(here("scripts","00-load-libraries.R"))

vc_cols <- artis_palette(12)
scales::show_col(vc_cols)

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

# manually code regions and common names:
# vc_split_long <- vc_split %>%
#   pivot_longer(starts_with("s"), names_to = "step") %>%
#   rename(vc_new = value_new) %>% 
#   filter(!is.na(value)) %>%
#   write_csv(here("tables", "value_chain_long.csv"))
# 
# # REVIEWING THIS:
# # Need to get to common names / categories
# vc_split_long <- vc_split %>%
#   pivot_longer(starts_with("s"), names_to = "step") %>%
#   rename(vc_new = value_new) %>% 
#   filter(!is.na(value)) %>% view()
#   mutate(vc_step = case_when(
#     str_detect(value, "fishe*|gleaner*") ~ "fisher", 
#     str_detect(value, "local") ~ "local", 
#     str_detect(value, "regional") ~ "regional",
#     str_detect(value, "export market|foreign market") ~ "foreign",
#     value == "international exporter" ~ "regional", # specific case
#     str_detect(value, "foreign|international|re-export") ~ "foreign",
#     str_detect(value, "compan|corporate") ~ "regional",
#     str_detect(value, "exporter") ~ "regional",
#     TRUE ~ 'regional')) %>% 
#   mutate(value_new = case_when(
#     str_detect(value, "fishe*|gleaner*") ~ "fisher", 
#     str_detect(value, "process*|plant") ~ "processor",
#     str_detect(value, "buyer-exporter|exporter") ~ "exporter",
#     str_detect(value, "companies|corporat*|export company") ~ "corporate entities",
#     str_detect(value, "broker|forwarders|buyer|middlemen|middleman|intermediar|dealer|trader|aggregator|collect") ~ "traders",
#     str_detect(value, 'distribut*|wholesale*') ~ "distributor",
#     str_detect(value, "storage|transport|vessel|air") ~ "storage-transport",
#     str_detect(value, "export market|export|foreign market") ~ "export market",
#     str_detect(value, "foreign consumer") ~ "export market",
#     str_detect(value, 'market|merchant|store|vendor|retail|trade center') ~ 'markets',
#     TRUE ~ value)) %>% 
#   # get rid of duplicates in the value chain (now that its simplified)
#   distinct(value_chain_id, vc_step, value_new, .keep_all = T) %>% 
#   # recode to include local/regional/foreign
#   mutate(value_new = case_when(vc_step == "local" ~ str_c(vc_step, value_new, sep = " "),
#                                vc_step == "regional" ~ str_c(vc_step, value_new, sep = " "),
#                                vc_step == "foreign" ~ str_c(vc_step, value_new, sep = " "),
#                                TRUE ~ value_new)) %>% 
#   # Fix some specific cases
#   mutate(
#     value_new = case_when(str_detect(value, "re-export") ~ "foreign distributor",
#                           value_new == "regional export market" ~ "foreign markets",
#                           value_new == "foreign traders" ~ "foreign distributor",
#                           value_new == "foreign export market" ~ "foreign markets",
#                                TRUE ~ value_new), 
#          value_new = factor(value_new, 
#                             levels = c("fisher",
#                                        "local traders",
#                                        "local processor",
#                                        "local storage-transport",
#                                        "regional distributor",
#                                        "regional traders",
#                                        "regional markets",
#                                        "regional processor",
#                                        "regional storage-transport",
#                                        "regional exporter",
#                                        "regional corporate entities",
#                                        "foreign trader",
#                                        "foreign corporate entities",
#                                        "foreign processor",
#                                        "foreign distributor",
#                                        "foreign markets"))) %>% 
#   group_by(value_chain_id, value_chain, vc_new, vc_step) %>% 
#   reframe(
#     step = step,
#     value = value, 
#           value_new = value_new,
#           vc_step_num = 1:n()) %>%
#   mutate(vc_step_num = str_c(vc_step, vc_step_num, sep = "_"), 
#          step_num = str_extract(step, "[:digit:]")) %>%
#   select(value_chain_id, value_chain, vc_new, step, step_num, vc_step, vc_step_num, value, value_new) 

# Review:
# vc_split_long %>% distinct(vc_step, value_new, value) %>% arrange(value_new, value) %>% view
# vc_split_long %>% view()  

vc_split_long <- readxl::read_xlsx(here("tables","value_chain_long_coded.xlsx")) %>% 
    mutate(value_new = case_when(
      str_detect(value, "fishe*|gleaner*") ~ "fisher",
      str_detect(value, "process*|plant") ~ "processor",
      str_detect(value, "buyer-exporter|exporter") ~ "exporter",
      str_detect(value, "companies|corporat*|export company") ~ "corporate entities",
      str_detect(value, "broker|forwarders|buyer|middlemen|middleman|intermediar|dealer|trader|aggregator|collect|marketer") ~ "traders",
      str_detect(value, 'distribut*|wholesale*') ~ "distributor",
      str_detect(value, "storage|transport|vessel|air") ~ "storage-transport",
      str_detect(value, "re-export") ~ "re-export",
      str_detect(value, "export market|export|foreign market") ~ "export market",
      str_detect(value, "foreign consumer") ~ "export market",
      str_detect(value, 'market|merchant|store|vendor|retail|trade center') ~ 'markets',
      TRUE ~ value)) %>%
  mutate(value_new = if_else(vc_step != "fisher", str_c(vc_step, value_new, sep = " "), value_new), 
         value_new = str_squish(value_new),
         value_new = case_when(value_new == "regional traders" ~ "regional aggregators",
                               value_new == "regional exporter" ~ 'regional export specialist',
                               value_new == "foreign markets" ~ "foreign export market",
                               value == "foreign wholesalers" & vc_step == "regional" ~ 'regional distributor',
                               TRUE ~ value_new)) %>% 
  mutate(vc_step = factor(vc_step, levels = c("fisher","local","regional","foreign"))) %>% 
  mutate(step_num = as.numeric(str_extract(step, "[:digit:]")))

vc_split_long %>% tabyl(value_new)
vc_split_long %>% tabyl(vc_step)
#vc_split_long %>% view()

# SM Table of ACTORS/ENTITIES (inc. new and old value names)
vc_split_long %>% 
  group_by(value_new) %>% 
  reframe(
    vc_step = unique(vc_step),
    original_value = str_c(sort(unique(value)), collapse = "; "),
          n_cases = n()) %>% 
  select(vc_step, value_new, original_value, n_cases) %>% 
  arrange(vc_step, -n_cases) %>%
  select(value_new, original_value, n_cases) %>% 
  clipr::write_clip()

# Export links ----
export_link <- vc_split_long %>% 
  filter(!str_detect(value_new, "foreign")) %>% 
  group_by(value_chain_id) %>% 
  slice_max(order_by = step_num)

# SM Table: Export links
export_link %>% 
  tabyl(value_new) %>% 
  rename(export_link = "value_new") %>% 
  arrange(-n) %>% 
  mutate(percent = n/143) %>% 
  clipr::write_clip()

# Summary of *export* links:
export_link %>% 
  group_by(value_new) %>% 
  reframe(original_value = str_c(unique(value), collapse = "; "),
          n_cases = n()) %>% 
  arrange(-n_cases)

# Create network diagram ----
# Export table to create final network in gephi

vc_nodes <- vc_split_long %>% 
  distinct(ID = value_new, Region = vc_step)

#vc_edges <- vc_split_long %>% 
#  select(value_chain_id, step_num, value_new) %>% 
#  pivot_wider(names_from = everything())

# edges  
# Add "foreign export market" to chains that do not already contain "foreign"
df2 <- vc_split_long %>%
  group_by(value_chain_id) %>%
  group_modify(~{
    
    has_foreign <- any(
      str_detect(.x$vc_step, regex("foreign", ignore_case = TRUE))
    )
    
    if (!has_foreign) {
      add_row(
        .x,
        step_num = max(.x$step_num) + 1,
        value_new = "foreign export market",
        vc_step = "foreign export market"
      )
    } else {
      .x
    }
  }) %>%
  ungroup()

# Convert to from-to edge table
from_to <- df2 %>%
  arrange(value_chain_id, step_num) %>%
  group_by(value_chain_id) %>%
  mutate(
    edge_num = row_number(),
    Source = value_new,
    Target = lead(value_new)
  ) %>%
  filter(!is.na(Target)) %>%
  select(value_chain_id, edge_num, Source, Target) %>%
  ungroup()

# check all end in foreign export markets (both should = 134)
from_to %>% filter(Target == "foreign export market") %>% nrow()
from_to$value_chain_id %>% unique() %>% length()

# export to Gephi ----
from_to %>% write_csv(here("tables","value_chain_edges_20260724.csv"))
vc_nodes %>% write_csv(here("tables","value_chain_nodes_20260724.csv"))


# Summarise most frequent linkages ----
from_to %>% 
  group_by(Source, Target) %>% 
  reframe(n = n()) %>% 
  arrange(-n)
  
# Summarise most frequent pathways ----
vc_split_wide <- df2 %>% 
  mutate(step_num = str_c("s", step_num, sep = "")) %>% 
  select(value_chain_id, step_num, value_new) %>% 
  pivot_wider(names_from = "step_num", values_from = "value_new") %>%
  unite("chain_desc", s1:s7, sep = " -> ", na.rm = TRUE, remove = FALSE) %>%
  rowwise() %>% 
  mutate(chain_length = sum(!is.na(c_across(s1:s7)))) %>% 
  ungroup()

vc_split_wide %>% tabyl(chain_length)

# SM Table: VC Pathways
vc_split_wide %>% 
  tabyl(chain_desc) %>% 
  arrange(-n) %>% 
  clipr::write_clip()

vc_split_wide %>% view()

