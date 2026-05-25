# load value chains table
# rm(list=ls())
# library(here)
# source(here("00-load-libraries.R"))


vc_cols <- artis_palette(12)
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
vc_split_long <- vc_split %>%
  pivot_longer(starts_with("s"), names_to = "step") %>%
  rename(vc_new = value_new) %>% 
  filter(!is.na(value)) %>%
  write_csv(here("tables", "value_chain_long.csv"))

# REVIEWING THIS:
# Need to get to common names / categories
vc_split_long <- vc_split %>%
  pivot_longer(starts_with("s"), names_to = "step") %>%
  rename(vc_new = value_new) %>% 
  filter(!is.na(value)) %>% view()
  mutate(vc_step = case_when(
    str_detect(value, "fishe*|gleaner*") ~ "fisher", 
    str_detect(value, "local") ~ "local", 
    str_detect(value, "regional") ~ "regional",
    str_detect(value, "export market|foreign market") ~ "foreign",
    value == "international exporter" ~ "regional", # specific case
    str_detect(value, "foreign|international|re-export") ~ "foreign",
    str_detect(value, "compan|corporate") ~ "regional",
    str_detect(value, "exporter") ~ "regional",
    TRUE ~ 'regional')) %>% 
  mutate(value_new = case_when(
    str_detect(value, "fishe*|gleaner*") ~ "fisher", 
    str_detect(value, "process*|plant") ~ "processor",
    str_detect(value, "buyer-exporter|exporter") ~ "exporter",
    str_detect(value, "companies|corporat*|export company") ~ "corporate entities",
    str_detect(value, "broker|forwarders|buyer|middlemen|middleman|intermediar|dealer|trader|aggregator|collect") ~ "traders",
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
    value_new = case_when(str_detect(value, "re-export") ~ "foreign distributor",
                          value_new == "regional export market" ~ "foreign markets",
                          value_new == "foreign traders" ~ "foreign distributor",
                          value_new == "foreign export market" ~ "foreign markets",
                               TRUE ~ value_new), 
         value_new = factor(value_new, 
                            levels = c("fisher",
                                       "local traders",
                                       "local processor",
                                       "local storage-transport",
                                       "regional distributor",
                                       "regional traders",
                                       "regional markets",
                                       "regional processor",
                                       "regional storage-transport",
                                       "regional exporter",
                                       "regional corporate entities",
                                       "foreign trader",
                                       "foreign corporate entities",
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

# Review:
# vc_split_long %>% distinct(vc_step, value_new, value) %>% arrange(value_new, value) %>% view
# vc_split_long %>% view()  

# SM Table of ACTORS/ENTITIES (inc. new and old value names)
vc_split_long %>% 
  group_by(value_new) %>% 
  reframe(
    vc_step = unique(vc_step),
    original_value = str_c(sort(unique(value)), collapse = "; "),
          n_cases = n()) %>% 
  select(vc_step, value_new, original_value, n_cases) %>% 
  arrange(value_new) %>% view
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

# SUMMARY: SIMPLE VC DESC.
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


# TEST ----

library(tidyverse)
library(ggforce)

# ============================================================
# 0. Collapse stages
# ============================================================
collapse_stage <- function(stage_name) {
  case_when(
    stage_name %in% c("local_1", "local_2") ~ "local",
    stage_name %in% paste0("regional_",1:4) ~ "regional",
    stage_name == "fisher_1" ~ "fisher",
    stage_name == "destination" ~ "destination",
    TRUE ~ stage_name
  )
}

collapsed_order <- c("fisher", "local", "regional", "destination")

# ============================================================
# 1. Long format
# ============================================================
vc_long <- vc_split_wide |>
  pivot_longer(
    fisher_1:destination,
    names_to = "raw_stage",
    values_to = "actor",
    values_drop_na = TRUE
  ) |>
  mutate(stage = collapse_stage(raw_stage))

# ============================================================
# 2. Chain signatures + counts
# ============================================================
test_chains <- vc_long |>
  arrange(value_chain_id, factor(stage, levels = collapsed_order)) |>
  group_by(value_chain_id) |>
  summarize(chain_signature = paste(actor, collapse = " → "), .groups = "drop")

test_chain_counts <- test_chains |>
  count(chain_signature, name = "n_chains")

# ============================================================
# 3. Compute last domestic actor BEFORE destination
# ============================================================
last_domestic <- vc_long |>
  arrange(value_chain_id, factor(stage, levels = collapsed_order)) |>
  group_by(value_chain_id) |>
  summarize(
    last_domestic_actor = {
      st <- stage
      ac <- actor
      # last stage before 'destination'
      non_dest_idx <- which(st != "destination")
      ac[max(non_dest_idx)]
    }, 
    .groups = "drop"
  )

# ============================================================
# 4. Node positions with per-node jitter
# ============================================================
set.seed(1923)

NODE_JITTER_Y <- 0.45
NODE_JITTER_X <- 0.15

test_stage_positions <- vc_long |>
  distinct(stage, actor) |>
  group_by(stage) |>
  mutate(
    actor_rank   = dense_rank(actor),
    actor_center = actor_rank - mean(actor_rank),
    y_base       = actor_center * 1.5
  ) |>
  ungroup() |>
  mutate(
    y_jitter = rnorm(n(), 0, NODE_JITTER_Y),
    x_jitter = rnorm(n(), 0, NODE_JITTER_X),
    y_pos    = y_base + y_jitter
  ) |>
  select(stage, actor, y_pos, x_jitter)

# ============================================================
# 5. Node frequency
# ============================================================
node_sizes <- vc_long |>
  count(stage, actor, name = "node_n")

# ============================================================
# 6. Merge metadata into per-node table
# ============================================================
test_nodes <- vc_long |>
  mutate(stage_num = as.integer(factor(stage, levels = collapsed_order))) |>
  left_join(test_chains, by = "value_chain_id") |>
  left_join(test_chain_counts, by = "chain_signature") |>
  left_join(test_stage_positions, by = c("actor","stage")) |>
  left_join(node_sizes, by = c("actor","stage")) |>
  arrange(value_chain_id, stage_num) |>
  mutate(
    x_pos = stage_num + x_jitter
  )

# ============================================================
# 7. Build spline links (ONLY here we join last domestic actor)
# ============================================================
set.seed(123)

BASE_CURVE_STRENGTH <- 0.6
MID_JITTER_X <- 0.03

test_links <- test_nodes |>
  left_join(last_domestic, by = "value_chain_id") |>   # ← CORRECT LOCATION
  group_by(value_chain_id) |>
  arrange(stage_num) |>
  mutate(
    next_x  = lead(x_pos),
    next_y  = lead(y_pos)
  ) |>
  filter(!is.na(next_x)) |>
  rowwise() |>
  mutate(
    # endpoints
    x1 = x_pos,
    y1 = y_pos,
    x3 = next_x,
    y3 = next_y,
    
    # curvature
    curvature_dir = sign(y1),
    bump = curvature_dir * BASE_CURVE_STRENGTH *
      (abs(y1) + abs(y3) + 0.3),
    
    # midpoint control
    x2 = (x1 + x3)/2 + rnorm(1, 0, MID_JITTER_X),
    y2 = (y1 + y3)/2 + bump,
    
    width_scale = 1,
    
    pts = list(tibble(
      curve_id     = paste0(value_chain_id, "_", stage_num),
      last_domestic_actor = last_domestic_actor,
      n_chains     = n_chains,
      width_scale  = width_scale,
      x = c(x1, x2, x3),
      y = c(y1, y2, y3)
    ))
  ) |>
  ungroup() |>
  select(pts) |>
  unnest(pts)

# ============================================================
# 8. Node plotting table
# ============================================================
node_plot <- test_nodes |>
  distinct(stage_num, x_pos, y_pos, actor, node_n) |>
  mutate(circle_size = sqrt(node_n) * 3)

# ============================================================
# 9. Final plot — color by last domestic actor
# ============================================================
ggplot() +
  geom_bspline2(
    data = test_links,
    aes(
      x = x,
      y = y,
      group = curve_id,
      color = last_domestic_actor,
      linewidth = n_chains * width_scale
    ),
    alpha = 0.4
  ) +
  geom_point(
    data = node_plot,
    aes(x = x_pos, y = y_pos, size = circle_size, fill = actor),
    shape = 21,
    color = "black",
    stroke = 0.7
  ) +
  geom_text(
    data = node_plot,
    aes(x = x_pos, y = y_pos - 0.35, label = actor),
    vjust = 1,
    size = 4
  ) +
  scale_colour_manual(values = vc_cols[2:12])+
  scale_fill_manual(values = c(vc_cols[1], "grey", vc_cols[2:12]))+
  scale_size_identity() +
  scale_linewidth(range = c(0.3, 3.7)) +
  scale_x_continuous(
    breaks = seq_along(collapsed_order),
    labels = collapsed_order,
    expand = expansion(mult = 0.12)
  ) +
  labs(
    x = "Stage", y = NULL
  ) +
  theme_void(base_size = 12) +
  theme(
    legend.position = "none",
    axis.text = element_blank()
    #axis.text.x = element_text(angle = 0, hjust = -1)
  )
