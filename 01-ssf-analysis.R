# 01-ssf-analysis.R ----------------------#
# Read and format review data from airtable
# W.Friedman
# ---------------------------------------#
rm(list=ls())
# Load libraries ----
library(here)
source(here("00-load-libraries.R")) # libraries and functions
library(ggalluvial)
library(rnaturalearth)
library(sf)
library(kableExtra)
library(skimr)

# Load data ----
raw_data <- read_csv(here("data","SSF Trade Review-KEEP Papers-20251209.csv")) %>% 
  clean_names()

raw_data %>% tabyl(keep_ssf_trade_modern) %>% 
  adorn_totals()

country_metadata <- read_csv(here("data","artis_country_metadata.csv")) %>% 
  select(-record_id) %>% 
  mutate(country_name = if_else(iso3c == "CIV", "Côte d’Ivoire", country_name)) %>% 
  arrange(owid_region, country_name) %>% 
  mutate(country_order = seq(1,236,1))

sciname_meta <- read_csv(here("data","artis_sciname_metadata_updated.csv")) %>% 
  select(-cites_effective_date)

isscaap_codes <- read_csv(here("tables","isscaap-group-division.csv")) %>% 
  clean_names()

# Region order: Africa, Asia, North America, South America, Oceania, Europe
region_cols <- c("#5F1026","#BD7941","#CBA559","#599294","#254E57","#A9B17C")

# Read in raw data; keep only the final set of papers (n = 228)
df <- raw_data %>% 
  # keep only UTE papers, 
  # remove any papers where market destination is NA or unknown
  filter(keep_ssf_trade_modern %in% c("yes", "probably", "yes - was probably"), 
         market_destination != "Unknown",
         full_paper_reviewed == "yes") %>%
  # remove dups from team reviews
  mutate(team_review = if_else(is.na(team_review), "no", team_review), 
         duplicate_keep_or_delete = if_else(is.na(duplicate_keep_or_delete), "keep", duplicate_keep_or_delete)) %>% 
  filter(team_review != "yes-remove",
         duplicate_keep_or_delete != "delete") %>%  
  arrange(article_id, full_paper_reviewed)

# check for duplicates (should be removed above)
df %>% get_dupes(article_id)

# check for any team review papers that should be deleted (should be all NA or 'keep')
df %>% tabyl(duplicate_keep_or_delete) 

# Check the length of this table == 228
nrow(df) == 228

# Number of study-units (study-fishery combinations) (228)
n_units <- df$article_id %>% unique %>% length()
n_units

# Basic summaries ----
## Number of studies ----
# n = 193
df %>% distinct(title) %>% nrow()

## Primary research ----
# Keep the 'no's (for now?)
df %>% tabyl(primary_research)

## Market destination ----
df %>% tabyl(market_destination)

market_destination <- df %>% 
  select(article_id, market_destination) %>% 
  mutate(market_destination = str_to_lower(market_destination)) %>% 
  #mutate(export_market = if_else(str_detect(market_destination,'export'),1,0))
  separate_wider_delim(market_destination, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8"),
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "response") %>% 
  select(-name) %>% 
  filter(!is.na(response)) %>% 
  mutate(response = case_when(str_detect(response, "maybe") ~ "unknown", 
                              response == "aquaculture market/farms" ~ "aquaculture",
                              TRUE ~ response)) %>%
  mutate(response_val = if_else(!is.na(response), 1, 0)) %>% 
  distinct() %>% 
  pivot_wider(names_from = "response", values_from = "response_val") %>% 
  clean_names() %>% 
  mutate(across(urban:foreign_nationals, ~replace_na(., 0))) %>% 
  mutate(urban_or_tourist = if_else(urban == 1 | tourist == 1 | foreign_nationals == 1, 1, 0), 
         ute = urban + export + tourist + foreign_nationals, 
         ute = if_else(ute > 0, 1, 0))

# 156/228 (68.4%) of studies contained an export market
market_destination %>% 
  filter(export == 1) %>% 
  nrow()

# 57/228 studies reported on BOTH urban/tourist and export markets
market_destination %>% 
  filter(export == 1, 
         urban_or_tourist == 1)

# 72/228 contained ONLY urban or tourist markets
market_destination %>% 
  filter(urban_or_tourist == 1, 
         export == 0) %>% 
  nrow()

# 34 contain tourist markets
market_destination %>% 
  filter(tourist == 1) %>% 
  nrow()

# 113 contain tourist markets
market_destination %>% 
  filter(urban == 1) %>% 
  nrow()

# 100% of studies contain a UTE.
market_destination %>% 
  tabyl(ute)


# 57/156 studies that contained an EXPORT market ALSO described an URBAN or TOURIST market
market_destination %>% filter(export == 1) %>% 
  tabyl(urban_or_tourist) %>% 
  adorn_totals()

# 65/156 studies that contained an EXPORT market ALSO described a LOCAL market
market_destination %>% filter(export == 1) %>% 
  tabyl(local) %>% 
  adorn_totals()

# Fishery countries ----
fishery_country <- df %>% select(article_id, fishery_country_countries) %>% 
  separate_wider_delim(fishery_country_countries, delim = ",", names = c("country1", "country2", 
                                                                         "country3", "country4"), 
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "country_name") %>% 
  select(-name) %>% 
  filter(!is.na(country_name)) %>% 
  mutate(country_name = case_when(country_name == "England" ~ "United Kingdom",
                                  country_name == "Cabo Verde" ~ "Cape Verde",
                                  country_name == "FSM" ~ "Micronesia (Federated States of)",
                                  country_name == "Galapagos" ~ "Ecuador",
                                  country_name == "Timor Leste" ~ "Timor-Leste", 
                                  country_name == "Hong Kong" ~ "Hong Kong SAR China",
                                  country_name == "Zanzibar" ~ "Tanzania", 
                                TRUE ~ country_name)) %>% 
  left_join(country_metadata) %>% 
  rename(fishery_country = country_name, 
         fishery_country_iso3c = iso3c,
         fishery_country_order = country_order,
         fishery_owid_region = owid_region, 
         fishery_continent = continent)

# RESULTS: 68 countries, 6 regions
fishery_country %>% tabyl(fishery_country) %>% arrange(-n) 
fishery_country$fishery_country %>% unique() %>% length()

# TABLE S3 - Regions
fishery_country %>% 
  tabyl(fishery_owid_region) %>% 
  arrange(-n) %>%
  write_clip()

# TABLE S4 - Countries
fishery_country %>% 
  tabyl(fishery_country) %>% arrange(-n) %>% 
  select(country = fishery_country, n, percent) %>% 
  write_clip()


### Map of countries ----
fishery_country_count <- fishery_country %>% 
  tabyl(fishery_country_iso3c) %>% 
  rename(n_studies = n) %>% 
  select(-percent)

world <- ne_countries(returnclass = "sf") %>% 
  left_join(fishery_country_count, by = c("iso_a3" = "fishery_country_iso3c"))

pal <- viridis::mako(25)[5:25]

world %>% 
  ggplot(aes(fill = n_studies))+
  geom_sf(aes(fill = n_studies), lwd = 0.1, color = "gray30")+
  scale_fill_gradient(name = "Number of studies",
    low = "#DAE1E3", high = "#114F59", na.value = "grey50")+
  ylim(-65,80)+
  theme_bw()+
  theme(panel.grid.major = element_line(color = gray(.5), 
                                        linetype = "dashed", size = 0.05), 
        panel.background = element_rect(fill = "white"),
        axis.text = element_text(size = 8, color = "gray10"), 
        legend.position = "bottom")

ggsave(here("figures","study_map.png"), height = 4.5, width = 9, bg = "white")

# Species ----
# CHECK: count isscaap more than once within a study? (e.g. if misc. coastal corresponds to 2 species)
species <- df %>% select(article_id, target_sp_sciname) %>% 
  mutate(top_5 = if_else(str_detect(target_sp_sciname, "Top 5"), 1, 0)) %>% 
  separate_wider_delim(target_sp_sciname, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8","c9",
                                 "c10","c11","c12","c13","c14","c15", "c16","c17",
                                 "c18","c19","c20","c21","c22","c23","c24","c25",
                                 "c26","c27","c28","c29","c30"), 
                       too_few = "align_start") %>% 
  pivot_longer(-c(article_id, top_5), values_to = "sciname") %>% 
  filter(!is.na(sciname)) %>%
  #new
  mutate(sciname_orig = sciname,
         sciname = str_to_lower(sciname),
         sciname = case_when(sciname == "top 5" ~ "additional species",
                             sciname %in% c("not reported", "unclear", "unknown", "n/a") ~ "unknown", 
                             TRUE ~ sciname),
         sciname = if_else(name == "c1" & is.na(sciname), "unknown", sciname)) %>%
  select(-name) %>% 
  mutate(sciname = str_remove_all(sciname, "family "),
         sciname = str_remove_all(sciname, "genus "), 
         sciname = str_remove_all(sciname, " spp.| spp|spp"), 
         sciname = str_squish(sciname)) %>% 
  drop_na(sciname) %>% 
  filter(sciname != "unknown") %>% 
  left_join(sciname_meta, by = "sciname") %>% 
  select(-record_id) %>% 
  mutate(species_id = seq(1:650))

# species %>% view()

# check all studies are represented (yes)
species %>% distinct(article_id) %>% nrow()

species_matched_sciname <- species %>% filter(!is.na(kingdom)) %>% 
  mutate(species_matched_by = "sciname")

species_other <- species %>% filter(is.na(kingdom), 
                                    sciname %in% c("unknown","additional species"))

# n = 224 remaining
species_unmatched <- species %>% 
  filter(is.na(kingdom), 
         !sciname %in% c("unknown","additional species"))

# n = 95
species_matched_genus <- species_unmatched %>% 
  select(article_id:sciname, sciname_orig, species_id) %>% 
  separate_wider_delim(sciname, delim = " ", names = c("genus","species", "subspecies"), 
                       too_few = "align_start",
                       cols_remove = F) %>% 
  left_join(sciname_meta %>% distinct(genus, .keep_all = T) %>% select(genus:isscaap), 
            by = "genus") %>% 
  mutate(species_matched_by = genus, common_name = NA_character_) %>% 
  select(names(species_matched_sciname)) %>% 
  filter(!is.na(kingdom))

# 128 remain: 
species_unmatched <- species_unmatched %>% 
  filter(!species_id %in% species_matched_genus$species_id) 

# exported for rachel/whitney to review:
# species_unmatched %>% write_csv(here("tables","unmatched_species.csv"))

# import matched
species_unmatched_reviewed <- read_csv(here("tables","unmatched_species_reviewed.csv"))

## Species matched ----
species_matched <- species_matched_sciname %>% 
  rbind(species_other %>% mutate(species_matched_by = "none")) %>% 
  rbind(species_matched_genus) %>% 
  rbind(species_unmatched_reviewed %>% 
          mutate(species_matched_by = "RZ")) %>% 
  mutate(isscaap = case_when(sciname == "anthozoa" ~ "Corals", 
                             TRUE ~ isscaap)) %>% 
  left_join(isscaap_codes, by = "isscaap")

# Check: 
# note this shows 3 but these have all been checked and are either included or specifically discluded due to repeat
# species %>% filter(!species_id %in% species_matched$species_id) %>% view()

# Check: 
# NOTE: NA's (n=13) are correct

species_matched %>% tabyl(isscaap) %>% 
  arrange(-n)

# species_matched %>% write_csv(here("tables","species_matched.csv"))

species_matched %>%
  filter(!is.na(isscaap)) %>% 
  tabyl(isscaap_division) %>% 
  arrange(-n)

species_matched %>% 
  tabyl(isscaap)

# how many studies reported on at least 1 organism type? 212
species_matched %>% distinct(article_id)

# how many distinct organisms - including those identified at higher levels: 410
species_matched %>% 
  distinct(sciname)

# 283 unique scinames matched to genus or lower
species_matched %>% 
  filter(!is.na(genus)) %>% 
  distinct(sciname, genus)

# entries matched to isscaap group (636)
species_matched %>% 
  filter(!is.na(isscaap)) %>% 
  tabyl(isscaap) %>% 
  arrange(-n) %>% 
  adorn_totals()

# what species have studies focused on?
# count isscaap division/groups represented by the studies
# count only 1 isscaap division/group per study
species_matched %>% 
  drop_na(isscaap) %>% 
  distinct(article_id, isscaap_division, isscaap) %>% 
  mutate(count = 1) %>% 
  group_by(isscaap, isscaap_division) %>% 
  reframe(n_studies = sum(count)) %>% 
  ggplot(aes(x = n_studies, y = reorder(isscaap, n_studies)))+
  geom_bar(stat = "identity")+
  ylab("")+
  facet_wrap(~isscaap_division, ncol = 1, scales = "free_y")

## Region-fishery units ----

isscaap_totals <- species_matched %>% 
  drop_na(isscaap) %>% 
  distinct(article_id, isscaap) %>% 
  tabyl(isscaap) %>% 
  rename(isscaap_tot = n)

# matching species back to country, based on study-id
# assuming we have split apart any studies that focused on a single species across multiple countries
fishery_units_long <- species_matched %>% 
  mutate(article_id = str_squish(article_id)) %>% 
  full_join(fishery_country %>% mutate(article_id = str_squish(article_id)), by = "article_id", relationship = "many-to-many") %>% 
  drop_na(isscaap) %>% 
  mutate(isscaap_name = case_when(str_detect(isscaap, "seaweeds") ~ "Marine algae",
                                  TRUE ~ isscaap), 
         isscaap_name = str_c(isscaap_division, isscaap_name, sep = ": "), 
         isscaap_name = if_else(isscaap_name == "Whales, seals and other aquatic mammals: Whales, seals and other aquatic mammals", 
                                "Whales, seals and other aquatic mammals", isscaap_name), 
         isscaap_name = str_replace_all(isscaap_name, "Miscellaneous", "Misc")) %>% 
  mutate(species = if_else(!is.na(genus) & str_detect(sciname, " "), str_split_i(sciname, " ", 2), NA_character_)) %>% 
  select(article_id, fishery_region = fishery_owid_region, fishery_country, sciname, common_name, genus, species, isscaap, isscaap_division, isscaap_name)

fishery_units_long %>% write_csv(here("tables","fishery_units_long.csv"))
  
fishery_units <- fishery_units_long %>% 
  distinct(article_id, isscaap, isscaap_division, isscaap_name, fishery_country, fishery_region)

fishery_units %>% tabyl(isscaap_name)
fishery_units %>% nrow() # 350 after full join

# SM: Number of studies per isscaap division, per region.
fishery_units_long %>% 
  distinct(article_id, fishery_region, isscaap_division) %>% 
  tabyl(isscaap_division, fishery_region) %>% 
  adorn_totals() %>% 
  write_clip()
  

## Figure 2. Isscaap x region ----
fishery_units %>% 
  group_by(fishery_region, isscaap_name, isscaap) %>% 
  reframe(n_studies = n()) %>% 
  left_join(isscaap_totals %>% select(isscaap, isscaap_tot), by = "isscaap") %>% 
  drop_na(isscaap) %>% 
  ggplot(aes(x = n_studies, y = isscaap_name, fill = fishery_region))+
  geom_bar(stat = "identity")+
  scale_fill_manual(values = region_cols, name = "Region")+
  xlab("N studies") + ylab("")+
  theme_light()+
  scale_y_discrete(limits=rev)

ggsave(here("figures","species_regions.png"), height = 6, width = 10, bg = "white")

# alt:
fishery_units %>% 
  group_by(fishery_region, isscaap_name, isscaap) %>% 
  reframe(n_studies = n()) %>% 
  left_join(isscaap_totals %>% select(isscaap, isscaap_tot), by = "isscaap") %>% 
  mutate(isscaap = factor(isscaap, levels = rev(sort(unique(sciname_meta$isscaap))))) %>% 
  drop_na(isscaap) %>% 
  ggplot(aes(x = n_studies, y = isscaap_name, fill = fishery_region))+
  geom_bar(stat = "identity")+
  scale_fill_manual(values = region_cols, name = "Region")+
  scale_x_continuous(breaks = c(0,6,12,24))+
  xlab("N studies") + ylab("")+
  facet_wrap(~fishery_region, nrow = 1)+
  theme_light()+
  theme(
    legend.position = "none",
    axis.text.y = element_text(size = 12),
    axis.text.x = element_text(angle = 30, vjust = 1, hjust =1))


ggsave(here("figures","species_regions_sm.png"), height = 7, width = 12, bg = "white")

# Alt Figure: 
# Heatmap of species-regions
# x-axis: region, y-axis: isscaap, fill = n_studies
artis_palette(12)
fishery_units %>% 
  tabyl(fishery_region, isscaap) %>% 
  pivot_longer(-fishery_region, names_to = "isscaap", values_to = "n_studies") %>% 
  mutate(isscaap = factor(isscaap, levels = sort(unique(sciname_meta$isscaap)))) %>% 
  drop_na(isscaap) %>% 
  ggplot(aes(x = fishery_region, y = fct_rev(isscaap), fill = n_studies, label = n_studies))+
  geom_tile()+
  scale_fill_gradientn(colors = brewer.pal(9,"PuBu"), name = "N studies")+
  geom_text(color = "grey30")+
  ylab("")+xlab("")+
  theme_light()

ggsave(here("figures","species_regions_sm2.png"), height = 6, width = 8, bg = "white")


# TEST: Species plot ----


species_plot <- fishery_units_long %>% 
  filter(fishery_region == "Asia") %>%
  mutate(
    common_name = if_else(is.na(common_name), "", common_name),
    common_name = str_to_lower(
      str_replace_all(common_name, ", nei| nei|\\. nei|, etc", ""))) %>% 
  group_by(isscaap_division, isscaap, sciname, common_name) %>% 
  summarise(n_studies = n(), .groups = "drop") %>% 
  mutate(sciname = if_else(n_studies == 1, "other", sciname),
         common_name = if_else(n_studies == 1, "other", common_name),
         sp_name = if_else(sciname == "other", str_c(isscaap," (other)"),
                           paste0(str_to_sentence(sciname), " (", common_name, ")")),
         sp_name = str_replace_all(sp_name, "unknown","other"))  %>% 
  ggplot(aes(axis1 = isscaap_division, 
             axis2 = isscaap, 
             axis3 = sp_name, 
             y = n_studies))+
  scale_x_discrete(limits = c("Isscaap Div.", "Isscaap", "Sp. name"), expand = c(.2, .05)) +
  geom_alluvium(aes(fill = isscaap)) +
  geom_stratum()+
  geom_text(stat = "stratum", aes(label = after_stat(stratum))) +
  theme_minimal()+
  theme(legend.position = "none")

species_plot %>%


# TEST: Species plot 2----

library(dplyr)
library(stringr)
library(ggplot2)
library(ggrepel)

# ---- start from your filtered & grouped data
df_plot <- fishery_units_long %>% 
  filter(fishery_region == "Asia") %>%
  mutate(
    common_name = if_else(is.na(common_name), "", common_name),
    common_name = str_to_lower(
      str_replace_all(common_name, ", nei| nei|\\. nei|, etc", "")
    )
  ) %>% 
  group_by(isscaap_division, isscaap, common_name, sciname) %>% 
  summarise(n_studies = n(), .groups = "drop") %>% 
  
  # ---- collapse singletons for clarity
  mutate(
    sciname = if_else(n_studies == 1, "other", sciname),
    common_name = if_else(n_studies == 1, "other", common_name)
  ) %>% 
  
  # ---- re-aggregate after collapsing
  group_by(isscaap_division, isscaap, common_name, sciname) %>% 
  summarise(n_studies = sum(n_studies), .groups = "drop") %>% 
  
  # ---- create labels
  mutate(
    sp_name = if_else(
      sciname == "other",
      "other",
      paste0(str_to_sentence(sciname), " (", common_name, ")")
    ),
    gr_name = paste(isscaap_division, isscaap, sep = "|")
  ) %>% 
  
  # ---- compute bar midpoints for labels
  group_by(gr_name) %>% 
  arrange(gr_name, desc(n_studies)) %>% 
  mutate(
    x_cumsum = cumsum(n_studies),
    x_mid = x_cumsum - n_studies / 2
  ) %>% 
  ungroup()

# ---- plot
ggplot(df_plot, aes(y = gr_name, x = n_studies, fill = isscaap_division)) +
  geom_col(color = "black", width = 0.8) +
  
  # ---- labels outside the bars
  geom_label_repel(
    aes(
      y = gr_name,
      x = x_mid, 
      label = sp_name
    ),
    direction = "y",           # match coord_flip
    hjust = 0,                 # push labels to the right
    nudge_y = 0.2,
    segment.color = "grey20",
    force = 2,
    force_pull = 0,
    size = 3,
    label.size = 0.2,
    fill = "white",
    alpha = 0.8,
    box.padding = 0.6,
    point.padding = 0.4,
    max.overlaps = Inf
  ) +
  
  coord_flip(clip = "off") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.title.y = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.margin = margin(5.5, 40, 5.5, 5.5) # space for labels
  )






# # RACHELS QUERY -----
# # number of studies that report on species that are one of:
# # c("Critically Endangered","Endangered","Vulnerable","Near Threatened","Data Deficient")
# species_matched %>% view()
# species_matched %>% tabyl(iucn_redlist_category)
# 
# species_etp <- species_matched %>% 
#   mutate(iucn_etp = if_else(iucn_redlist_category %in%  c("Critically Endangered","Endangered","Vulnerable","Near Threatened"), 1,0)) %>% 
#   mutate(iucn_data_deficient = if_else(iucn_redlist_category == "Data Deficient" | is.na(iucn_redlist_category), 1,0))
# 
# # 32 that include at least 1 ETP:
# species_etp %>% filter(iucn_etp == 1) %>% distinct(article_id, .keep_all = T)
# 
# # 74 studies that don't include an ETP but DO include at least 1 data deficient species.
# # REVIEW unmatched species: conch, mobulidae, sawfishes, hippocampus, mobula, synodontis, rhinobatos, sphyrna, 
# species_etp %>% filter(iucn_etp != 1 & iucn_data_deficient == 1) %>% distinct(article_id, .keep_all = T) # the individual studies
# species_etp %>% filter(iucn_etp != 1 & iucn_data_deficient == 1) %>% view()

# Exports ----
## 1. Import countries ----
## Summary of the countries identified as export destinations
destination_country <- df %>% select(article_id, export_countries) %>% 
  separate_wider_delim(export_countries, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8","c9","c10","c11","c12","c13","c14","c15"), 
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "country_name") %>% 
  select(-name) %>% 
  filter(!is.na(country_name), 
         !country_name %in% c("Not Reported", "unclear", "Unknown")) %>% 
  mutate(country_name = case_when(country_name == "England" ~ "United Kingdom",
                                  country_name == "Cabo Verde" ~ "Cape Verde",
                                  country_name == "China (mainland)" ~ "China",
                                  country_name == "China (Hong Kong)" ~ "Hong Kong SAR China",
                                  country_name == "Hong Kong" ~ "Hong Kong SAR China",
                                  country_name == "Democratic Republic of Congo" ~ "Congo - Kinshasa",
                                  country_name == "Dubai" ~ "United Arab Emirates",
                                  country_name == "Equitorial Guinea" ~ "Equatorial Guinea",
                                  country_name == "FSM" ~ "Micronesia (Federated States of)",
                                  country_name == "Galapagos" ~ "Ecuador",
                                  country_name == "Korea" ~ "South Korea",
                                  country_name == "Myanmar" ~ "Myanmar (Burma)",
                                  country_name == "Timor Leste" ~ "Timor-Leste", 
                                  country_name == "togo" ~ "Togo",
                                  country_name == "UK" ~ "United Kingdom",
                                  country_name == "USA" ~ "United States",
                                  country_name == "Zanzibar" ~ "Tanzania", 
                                  TRUE ~ country_name)) %>% 
  left_join(country_metadata) %>% 
  rename(export_country = country_name, 
         export_country_iso3c = iso3c,
         export_country_order = country_order,
         export_owid_region = owid_region, 
         export_continent = continent) %>% 
  # Fix remaining - these are regions
  mutate(export_owid_region = case_when(str_detect(export_country, "Asia") ~ "Asia", 
                                        str_detect(export_country, "Africa") ~ "Africa", 
                                        str_detect(export_country, "Europe") ~ "Europe",
                                        export_country %in% c("Far East", "Middle East") ~ "Asia", 
                                        export_country == "North America" ~ "North America", 
                                        export_country == "Other countries not mentioned specific names" ~ "Unknown",
                                        export_country == "Global" ~ "Unknown",
                                        TRUE ~ export_owid_region)) %>% 
  # At this point any countries left are regions and have "NA in iso3c". Set these to "Unknown"
  mutate(export_country = if_else(is.na(export_country_iso3c), paste0("Unknown-",export_owid_region),export_country)) %>% 
  distinct(article_id, export_country, export_owid_region, .keep_all = T) %>% 
  # make column names more clear
  rename_with(~ str_replace_all(.x, pattern = "export", replacement = "destination"), 
              .cols = everything())

destination_country
destination_country %>% filter(is.na(destination_country_iso3c))

# Summarize regions and countries reported in studies
# RESULTS (SM Tables)
# number of studies reporting 1 or more export regions/countries: 118
n_export_studies <- destination_country %>% 
  filter(!is.na(destination_owid_region), 
         destination_owid_region != "Unknown") %>% 
  distinct(article_id) %>% nrow()

n_export_studies

# TABLE S8: number of studies per destination-region
destination_country %>%
  filter(!is.na(destination_owid_region), 
         destination_owid_region != "Unknown") %>% 
  distinct(article_id, destination_owid_region) %>% 
  tabyl(destination_owid_region) %>% 
  mutate(pct_studies = n/n_export_studies) %>% 
  select(destination_owid_region, n_studies = n, pct_studies) %>% 
  arrange(destination_owid_region) %>% 
  write_clip()

# TABLE S9: number of studies per destination country/region
destination_country %>% 
  filter(!is.na(destination_owid_region), 
         destination_owid_region != "Unknown") %>% 
  distinct(article_id, destination_country) %>% 
  tabyl(destination_country) %>% 
  mutate(pct_studies = n/n_export_studies) %>% 
  select(destination_country, n_studies = n, pct_studies) %>% 
  #arrange(destination_country) %>% 
  arrange(-n_studies) %>% 
  write_clip()

## 2. Trade flows ----
# Do this for studies that go from: 1 region to 1 or more. 
# Eliminate studies with > 1 producer and > 1 consumer

fc_count <- fishery_country %>% 
  group_by(article_id) %>% 
  reframe(fishery_country_count = n())

ec_count <- destination_country %>% 
  filter(!is.na(destination_country_iso3c)) %>% 
  group_by(article_id) %>% 
  reframe(destination_country_count = n())

# get a list of studies with export relationships we can describe
# remove any that are many producers -> many importers (n = 5)
ec_pairs <- df %>% select(article_id) %>% 
  left_join(fc_count, by = "article_id") %>% 
  left_join(ec_count, by = "article_id") %>% 
  mutate(across(ends_with("_count"), ~replace_na(.,0))) %>% 
  filter(destination_country_count > 0) %>% 
  mutate(keep = case_when(fishery_country_count == 1 & destination_country_count >=1 ~ 1, 
                          destination_country_count == 1 & fishery_country_count >=1 ~ 1, 
                          TRUE ~ 0)) %>% 
  filter(keep == 1)

ec_pairs

# Trade flow table: each row is a unique study-pair
trade_df <- fishery_country %>% 
  select(article_id, fishery_owid_region, fishery_country, fishery_country_iso3c, fishery_country_order) %>% 
  filter(article_id %in% ec_pairs$article_id) %>% 
  left_join(destination_country %>% 
              select(article_id, destination_owid_region, destination_country, destination_country_iso3c, destination_country_order) %>% 
              filter(article_id %in% ec_pairs$article_id), 
            relationship = "many-to-many") %>% 
  # remove examples where destination country and region are unknown
  filter(destination_country != "Unknown-Unknown")

trade_df

### Summary of trade flows ----
nrow(trade_df)
# destination
trade_df %>% tabyl(destination_owid_region) %>% adorn_totals()
trade_df %>% tabyl(destination_country) %>% arrange(-n) %>% adorn_totals()

# origin
trade_df %>% tabyl(fishery_owid_region) %>% adorn_totals()
trade_df %>% tabyl(fishery_country) %>% arrange(-n) %>% adorn_totals()


## 3. Sankey diagram ----
# (Not in use)
trade_df %>% 
  ggplot(aes(y = 1,
             axis1 = reorder(fishery_country, fishery_country_order),
             axis2 = reorder(destination_country, fishery_country_order),
             group = fishery_owid_region,
             fill = fishery_owid_region))+
  scale_x_discrete(limits = c("fishery country","destination country"))+
  scale_y_continuous(labels = function(x) format(x, scientific = FALSE))+
  geom_stratum(fill = "white", width = 1/3, size = 1/3, color = "gray20") +
  geom_alluvium()+
  ggfittext::geom_fit_text(stat = "stratum", min.size = 4, width = 1/3, grow = F,
                           aes(label = after_stat(stratum)))+
  scale_fill_manual(values = region_cols)+
  theme_minimal()+
  theme(legend.position = "none")

ggsave(here("figures","trade_flows_sankey.png"), height = 12, width = 8, bg = "white")

## 4. Chord diagram ----
# Create chord diagram with names and colors based on the group
# https://jokergoo.github.io/circlize_book/book/the-chorddiagram-function.html
# TODO: Make the 'box' in front of each country the color of the region.
library(circlize)

# Define color mapping for groups
group_colors <- c("Africa" = "#5F1026",
                  "Asia" = "#BD7941",
                  "North America" = "#CBA559",
                  "South America" = "#599294",
                  "Oceania" = "#254E57",
                  "Europe" = "#A9B17C")

grid_col <- trade_df %>% 
  group_by(fishery_country, destination_country) %>% 
  reframe(value = n()) %>% 
  distinct(fishery_country, destination_country) %>% 
  left_join(country_metadata %>% select(fishery_country = country_name, 
                                        fishery_owid_region = owid_region)) %>% 
  mutate(color = group_colors[fishery_owid_region]) %>%
  select(fishery_country, color) %>%
  deframe() 

trade_df_chord <- trade_df %>% 
  group_by(fishery_country, destination_country) %>% 
  reframe(value = n()) %>% 
  left_join(country_metadata %>% select(fishery_country = country_name, 
                                        fishery_owid_region = owid_region)) %>% 
  mutate(fishery_country = case_when(fishery_country == "Unknown-Africa" ~ "Africa UNK", 
                                     fishery_country == "Unknown-Asia" ~ "Asia UNK", 
                                     fishery_country == "Unknown-Europe" ~ "Europe UNK", 
                                     fishery_country == "Unknown-North America" ~ "North America UNK", 
                                     fishery_country == "Unknown-NA" ~ "Unknown", 
                                     fishery_country == "Hong Kong SAR China" ~ "Hong Kong",
                           TRUE ~ fishery_country),
         destination_country = case_when(destination_country == "Unknown-Africa" ~ "Africa UNK", 
                                         destination_country == "Unknown-Asia" ~ "Asia UNK", 
                                         destination_country == "Unknown-Europe" ~ "Europe UNK", 
                                         destination_country == "Unknown-North America" ~ "North America UNK", 
                                         destination_country == "Unknown-NA" ~ "Unknown", 
                                         destination_country == "Hong Kong SAR China" ~ "Hong Kong",
                                         destination_country == "Myanmar (Burma)" ~ "Myanmar",
                                         destination_country == "Congo - Kinshasa" ~ "DR Congo",
                                         TRUE ~ destination_country)) %>% 
  rename(from = fishery_country, to = destination_country, group = fishery_owid_region) %>% 
  mutate(col_val = group_colors[group], 
         group = factor(group)) %>% 
  filter(value > 0, 
         to != "Unknown-Unknown") %>% 
  group_by(group) %>% 
  arrange(group, from)

# colors for countries
country_col <- data.frame(
  country_name = unique(c(trade_df_chord$from, trade_df_chord$to))) %>% 
  left_join(country_metadata %>% select(country_name, region = owid_region)) %>% 
  mutate(region = case_when(country_name == "Unknown-Africa" ~ "Africa", 
                            country_name == "Unknown-Asia" ~ "Asia", 
                            country_name == "Unknown-Europe" ~ "Europe", 
                            country_name == "Unknown-North America" ~ "North America", 
                            TRUE ~ region)) %>% 
  mutate(col = group_colors[.$region])


# Rotate names around the diagram
chordDiagram(trade_df_chord, 
             annotationTrack = "grid", # leave labels off for now
             big.gap = 10,
             small.gap = 1,
             transparency = 0.3,
             col = group_colors[trade_df_chord$group],
             grid.col = "grey",
             directional = 1, 
             direction.type = c("diffHeight", "arrows"),
             link.arr.type = "big.arrow", diffHeight = -mm_h(.4), 
             preAllocateTracks = 1)

# Add rotated labels
circos.track(track.index = 1, panel.fun = function(x, y) {
  circos.text(CELL_META$xcenter, CELL_META$ylim[1], CELL_META$sector.index, 
              facing = "clockwise", niceFacing = TRUE, adj = c(0, .5))}, 
  bg.border = NA) # here set bg.border to NA is important


# Value chains TO EXPORT MARKETS ----
# 115/228 studies reported information on value chains AND export markets
value_chains <- df %>%
  left_join(market_destination %>% select(article_id, export), by = "article_id") %>% 
  mutate(value_chain_detailed = str_to_lower(value_chain_detailed)) %>% 
  filter(export == 1,
         value_chain_detailed %in% c("limited", "yes")) %>% 
  distinct(article_id,.keep_all = T)

value_chains %>% 
  write_csv(here("data","SSF Trade Review-VALUE CHAINS 20251209.csv"))

# !!! see 02-value-chains.R !!!

## Women in value chains ----
# of the studies reporting any information on value chains, how many 
# reported women in the value chain?

# Of these, 65/115 studies reported a role of women in the value chain
df %>%
  filter(value_chain_detailed %in% c("Limited", "yes")) %>%
  filter(!is.na(value_chain_women), 
         !value_chain_women %in% c("Not reported", "unclear")) %>% 
  tabyl(value_chain_women) %>% 
  adorn_totals()

# Roles:
vc_women <- df %>%
  filter(value_chain_detailed %in% c("Limited", "yes")) %>%
  filter(!is.na(value_chain_women), 
         !value_chain_women %in% c("Not reported", "unclear")) %>% 
  select(article_id, value_chain_women) %>% 
  mutate(value_chain_women = str_to_lower(value_chain_women)) %>% 
  separate_wider_delim(value_chain_women, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8"),
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "response") %>% 
  select(-name) %>% 
  filter(!is.na(response))

vc_women %>% 
  tabyl(response)

# 1/64 studies reported "prohibited from fishing" -- absence of role is infrequently reported
# RESULTS: SM Table
vc_women %>% 
  rename(value = response) %>% 
  mutate(value_new = case_when(
    str_detect(value, "fisher") ~ "fisher",
    str_detect(value, "glean") ~ "gleaner", 
    str_detect(value, "carrying") ~ "transport",
    str_detect(value, "buying|trader|trading|selling|marketing|retail") ~ "buyer-trader",
    str_detect(value, "finances*") ~ "finances",
    str_detect(value, "exporter") ~ "exporter", 
    str_detect(value, "process*|plant") ~ "processor",
    TRUE ~ value)) %>% 
  tabyl(value_new) %>% 
  mutate(n_studies = n, 
         pct_studies = n/64) %>% # 64 studies reporting on women in vc
  select(vc_role = value_new, n_studies, pct_studies) %>% 
  arrange(-n_studies) %>% 
  view()


# CBX ----
# Benefits, enablers, barriers, costs
class_cols <- c("#337D81","#A7B175", "#D3943A", "#741A32")
# "#741A32" "#A13632" "#C06233" "#D3943A" "#D3B358" "#88AB85" "#3D8A8D" "#114F59"

# How many cases reported at least one CBX result? *213*
any_cbx <- df %>% 
  select(article_id, costs_reviewed, benefits_reviewed, barriers_reviewed, enablers_reviewed) %>% 
  pivot_longer(-article_id) %>% 
  mutate(value = str_to_lower(value),
         value = if_else(value %in% c("not reported", "unknown", "unclear"), NA, value),
         any = if_else(is.na(value), 0, 1)) %>% 
  filter(any == 1) %>% 
  distinct(article_id) %>% nrow()

any_cbx == 213

## CBX Categories ----

# economic
econ_access_to_capital <- c("access to capital","financing", "lack of access to credit",
                            "lack of capital","economic- access to capital", 
                            # enablers
                            "formal social capital")

econ_infrastructure_and_technology <- c("infrastructure","technological", "keeping fish alive",
                                        "lack of ice facilities", "lack of processing infrastructure",
                                        "lack of transport", "spearing gear", "spearing (gear)",
                                        "access to storage","access to technology",
                                        "infrastructure and technology",
                                        # benefits
                                        "local economic development")

econ_livelihoods <- c("limited livelihood diversity","livelihood_diversity",
                      "local livelihoods", "adaptability",
                      # enablers
                      "flexibility")

econ_market_based_interventions <- c("high cost of msc certification",
                                     "lack of interest in sustainability by international markets",
                                     #enablers
                                     "marketing and branding")

econ_profitability <- c("cost price squeeze","price volitility", "profitability",
                        "cost-price squeeze","business costs", 
                        "low consumer purchasing power","limited buyers", 
                        # benefits
                        "income",
                        # adding business costs
                        "fuel price increases", "increased cost of production",
                         "input costs","production costs",
                         "high transportation cost", "post-harvest losses",
                        # adding economic risk:
                        "economic risk")




econ_international_market_dynamics <- c("international demand shifts",
                                       "competition in the global market",
                                       "geopolitics",
                                       "global trade dynamics",
                                       "international market dynamics",
                                       "international market dynamics ",
                                       # enablers
                                       "black market", "foreign investment", "novel markets")

econ_local_market_dynamics <- c("competitive markets","market swamping", 
                                "market pressure","market competition", "market demand",
                                "industrial and aquaculture competition",
                                "local market dynamics",
                                "limited buyers",
                                #enablers
                                "local or unspecified demand")

econ_physical_access_to_markets <- c("remoteness","market access",
                                     "physical access to markets",
                                     "physical access to market")

# ecological 
env_ecosystem <- c("ecological degredation", "ecological degradation", 
                   "habitat destruction", "habitat degradation",
                   "bycatch", "pollution","mining effluent",
                   "ecological-habitat degradation",
                   "ecological","marine mammal interactions",
                   # benefits
                   "less destructive fishing methods")

env_fishery <- c("fishery degredation", "overfishing", "over-exploitation", 
                 "declining stocks", "fish shortages", "declining catches",
                 "declining shark populations", "fishery degradation", 
                 #benefits
                 "management/conservation", 
                 #eablers
                 "catch diversity")

env_climate <- c("climate change","climate","ecological-climate change")


# social
soc_access_to_fishery <- c("lack of access rights", 
                           "lack of secure tenure rights",
                           "competition for access to fishing grounds",
                           "competition with industrial fleets",
                           "competition with other fishers",
                           "access to fishery",
                           #benefits
                           "ssf access rights")

soc_conflict <- c("social conflict", "ethnic tensions", "fisher conflicts")

soc_cultural <- c("cultural")

soc_personalrisk <- c("arrest/imprisonment","unsafe conditions",
                      "personal risk", "safety at sea" ,"vulnerability of workers", 
                      "worker safety","disease risk","hiv", "gender-based violence")

soc_nutritional <- c("nutritional","lower-quality fish for home consumption", 
                     "food and nutrition security", 
                     "food and nutrition insecurity", 
                     "health and nutrition",
                     "food security issues for coastal communities")

soc_ej_social_and_economic_equity <- c("unequal distribution of economic benefits",
                            "economic exploitation",
                            "economic inequity",
                            "local livelihoods - women",
                            "ej/economic inequity",
                            "ej/social inequity",
                            "childcare burden - gender",
                            "equity and justice",
                            "gender discrimination",
                            "social inequity",
                            "unequal distribution of power",
                            "unequal representation",
                            "lack of negotiation power",
                            "low bargaining power with intermediaries",
                            "socioequity and justice", 
                            # benefits
                            "women's empowerment")

soc_knowledge <- c("limited knowledge","lack of knowledge of markets",
                   "fisher knowledge", "developing skills",
                   #enablers
                   "learning and knowledge")

soc_relationships <- c("patron client relationships", "patron/client relationships", 
                      "patron-client system",
                      "debt relationships","debt bondage",
                      # other
                      "limited access to trade networks", 
                      "lack of contacts for export",
                      "lack of social relationships", 
                      "social relationships",
                      "formal social capital",
                      "informal social capital",
                      "social networks", "value chain relationships")

soc_wellbeing <- c("wellbeing","social vulnerability","improved living standards")

# governance and management

gm_trade_regulations <- c("trade governance",
                          "import standards",
                          "new standards",
                          "handling quality of seafood",
                          "handling; quality of seafood",
                          "quality control",
                          "quality standards",
                          "hygiene standards",
                          "state wide shark fin retail ban", 
                          "state-wide shark fin retail ban")

gm_fishery_regulations <- c("governance regulatory",
                           "governance",
                           "governance / regulatory",
                           "access to quota",
                           "regulatory inefficiency", 
                           "rules and regulations",
                           "rules",
                           "lack of regulations")

gm_monitoring_and_enforcement <- c("lack of fishery data",
                                   "data collection challenges",
                                   "no stock assessment",
                                   "conservation compliance",
                                   "poaching increased in protected areas",
                                   "lack of enforcement",
                                   "lack of monitoring",
                                   # enablers
                                   "lax fisheries governance")

gm_investments <- c("government investment","creation of market")


# other
oth_shocks_instability <- c("covid 19","covid-19",
                            "earthquake disaster",
                            "limited market access following cyclone",
                            "HIV/AIDS",
                            "shifting governance decentralization",
                            "shifting governance; decentralization",
                            "social instability and unrest",
                            "shocks and instability")


## Costs ----

costs <- df %>% 
  select(article_id, costs_of_ssf_trade = costs_reviewed) %>% 
  mutate(costs_of_ssf_trade = str_to_lower(costs_of_ssf_trade)) %>% 
  separate_wider_delim(costs_of_ssf_trade, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8"),
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "response") %>% 
  select(-name) %>% 
  filter(!is.na(response)) %>% 
  mutate(response_clean = case_when(
    # ECON
    response %in% econ_access_to_capital ~ "econ_access_to_capital", 
    response %in% econ_market_based_interventions ~ "econ_market_based_interventions",
    response %in% econ_livelihoods ~ "econ_livelihoods",
    response %in% econ_infrastructure_and_technology ~ "econ_infrastructure_and_technology",
    response %in% econ_international_market_dynamics ~ "econ_international_market_dynamics",
    response %in% econ_local_market_dynamics ~ "econ_local_market_dynamics",
    response %in% econ_physical_access_to_markets ~ "econ_physical_access_to_markets", 
    response %in% econ_profitability ~ "econ_profitability",
    #response %in% econ_risk_uncertainty ~ "econ_risk_or_uncertainty",
    # ENV
    response %in% env_ecosystem ~ "env_ecosystem", 
    response %in% env_fishery ~ "env_fishery", 
    response %in% env_climate ~ "env_climate", 
    # SOCIAL
    response %in% soc_access_to_fishery ~ "soc_access_to_fishery",
    response %in% soc_conflict ~ "soc_conflict", 
    response %in% soc_cultural ~ "soc_cultural", 
    response %in% soc_relationships ~ "soc_relationships",
    response %in% soc_ej_social_and_economic_equity ~ "soc_ej_social_and_economic_equity",
    response %in% soc_personalrisk ~ "soc_personal_risk", 
    response %in% soc_nutritional ~ "soc_nutritional",
    response %in% soc_knowledge ~ "soc_knowledge",
    response %in% soc_wellbeing ~ "soc_wellbeing",
    # GOVERNANCE AND MANAGEMENT
    response %in% gm_trade_regulations ~ "gm_trade_regulations", 
    response %in% gm_fishery_regulations ~ "gm_fishery_regulations",
    response %in% gm_investments ~ "gm_investments",
    response %in% gm_monitoring_and_enforcement ~ "gm_monitoring_and_enforcement", 
    # OTHER SHOCKS ETC
    response %in% oth_shocks_instability ~ "oth_shocks_and_instability",
    response %in% c("not reported", "unknown", "unclear") ~ "not reported",
    TRUE ~ "other"))

costs %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  tabyl(response_clean)

costs %>% filter(response_clean == "other") %>% 
  tabyl(response)

# social costs
costs %>% 
  mutate(class = str_split_i(response_clean, "_", 1)) %>% 
  filter(class == "soc") %>% 
  distinct(article_id)


# number of study-units per category
costs_summary <- costs %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  filter(!response_clean %in% c("not reported","other")) %>% 
  group_by(response_clean) %>% 
  reframe(n_studies = length(unique(article_id)),
          pct_studies = n_studies / any_cbx,
          pct_studies = round(pct_studies*100,1),
          examples = str_c(unique(response), collapse = ",")) %>% 
  mutate(category = "Costs",
         class = str_split_i(response_clean, "_", 1), 
         class = recode(class, 
                        econ = "Economic", 
                        env = "Environmental", 
                        soc = "Social"),
         subclass = str_extract(response_clean, "(?<=_).*"), 
         subclass = str_replace_all(subclass, "_", " "), 
         subclass = str_to_sentence(subclass))

costs_summary %>% 
  select(category, class, subclass, n_studies, pct_studies, examples) %>% 
  kbl() %>% 
  kable_classic()

costs_resp <- sort(unique(costs_summary$response_clean))
costs_summary %>% 
  mutate(response_clean = factor(response_clean, levels = rev(costs_resp))) %>% 
  filter(subclass != "Other") %>% 
  ggplot(aes(y = response_clean, x = n_studies, fill = class))+
  geom_bar(stat = "identity", width = 0.8)+
  scale_fill_manual(values = class_cols)+
  ylab("") + xlab("N studies")+
  scale_x_sqrt(breaks = seq(0,70,5))
  
## Benefits ----

benefits <- df %>% 
  select(article_id, benefits_of_ssf_trade = benefits_reviewed) %>% 
  mutate(benefits_of_ssf_trade = str_to_lower(benefits_of_ssf_trade), 
         benefits_of_ssf_trade = str_remove_all(benefits_of_ssf_trade, 
                      "ecological-|economic-|social-|")) %>% 
  separate_wider_delim(benefits_of_ssf_trade, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8"),
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "response") %>% 
  select(-name) %>% 
  filter(!is.na(response)) %>% 
  mutate(response_clean = case_when(
    # ECON
    response %in% econ_access_to_capital ~ "econ_access_to_capital", 
    response %in% econ_market_based_interventions ~ "econ_market_based_interventions",
    response %in% econ_livelihoods ~ "econ_livelihoods",
    response %in% econ_infrastructure_and_technology ~ "econ_infrastructure_and_technology",
    response %in% econ_international_market_dynamics ~ "econ_international_market_dynamics",
    response %in% econ_local_market_dynamics ~ "econ_local_market_dynamics",
    response %in% econ_physical_access_to_markets ~ "econ_physical_access_to_markets", 
    response %in% econ_profitability ~ "econ_profitability",
    #response %in% econ_risk_uncertainty ~ "econ_risk_or_uncertainty",
    # ENV
    response %in% env_ecosystem ~ "env_ecosystem", 
    response %in% env_fishery ~ "env_fishery", 
    response %in% env_climate ~ "env_climate", 
    # SOCIAL
    response %in% soc_access_to_fishery ~ "soc_access_to_fishery",
    response %in% soc_conflict ~ "soc_conflict", 
    response %in% soc_cultural ~ "soc_cultural", 
    response %in% soc_relationships ~ "soc_relationships",
    response %in% soc_ej_social_and_economic_equity ~ "soc_ej_social_and_economic_equity",
    response %in% soc_personalrisk ~ "soc_personal_risk", 
    response %in% soc_nutritional ~ "soc_nutritional",
    response %in% soc_knowledge ~ "soc_knowledge",
    response %in% soc_wellbeing ~ "soc_wellbeing",
    # GOVERNANCE AND MANAGEMENT
    response %in% gm_trade_regulations ~ "gm_trade_regulations", 
    response %in% gm_fishery_regulations ~ "gm_fishery_regulations",
    response %in% gm_investments ~ "gm_investments",
    response %in% gm_monitoring_and_enforcement ~ "gm_monitoring_and_enforcement", 
    # OTHER SHOCKS ETC
    response %in% oth_shocks_instability ~ "oth_shocks_and_instability",
    response %in% c("not reported", "unknown") ~ "not reported",
    TRUE ~ "other"))

benefits %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  filter(response_clean == "other") %>% 
  tabyl(response)

# social benefits
benefits %>% 
  mutate(class = str_split_i(response_clean, "_", 1)) %>% 
  filter(class == "soc") %>% 
  distinct(article_id)

# environmetnal benefits
benefits %>% 
  mutate(class = str_split_i(response_clean, "_", 1)) %>% 
  filter(class == "env") %>% 
  distinct(article_id)

# number of study-units per category
benefits_summary <- benefits %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  filter(!response_clean %in% c("not reported","other")) %>% 
  group_by(response_clean) %>% 
  reframe(n_studies = length(unique(article_id)),
          pct_studies = round((n_studies / n_units)*100,2), 
          examples = str_c(unique(response), collapse = ",")) %>% 
  mutate(category = "Benefits",
         class = str_split_i(response_clean, "_", 1), 
         class = recode(class, 
                        econ = "Economic", 
                        env = "Environmental", 
                        soc = "Social",
                        gm = "Governance and management",
                        oth = "Other shocks and instability"),
         subclass = str_extract(response_clean, "(?<=_).*"), 
         subclass = str_replace_all(subclass, "_", " "), 
         subclass = str_to_sentence(subclass)) %>% 
  arrange(subclass, class)

benefits_summary %>%
  select(category, class, subclass, n_studies, pct_studies, examples) %>% 
  kbl() %>% 
  kable_classic()

benefits_summary %>%
  ggplot(aes(x = n_studies, y = response_clean, fill = class))+
  geom_bar(stat = "identity")+
  ylab("")+xlab("N studies")+
  ggtitle("Benefits")

## Enablers ----

enablers <- df %>% 
  select(article_id, enablers_of_ssf_trade = enablers_reviewed) %>% 
  mutate(enablers_of_ssf_trade = str_to_lower(enablers_of_ssf_trade)) %>% 
  separate_wider_delim(enablers_of_ssf_trade, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8","c9","c10",
                                 "c11","c12","c13"),
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "response") %>% 
  select(-name) %>% 
  filter(!is.na(response)) %>% 
  mutate(response_clean = case_when(
    # ECON
    response %in% econ_access_to_capital ~ "econ_access_to_capital", 
    response %in% econ_market_based_interventions ~ "econ_market_based_interventions",
    response %in% econ_livelihoods ~ "econ_livelihoods",
    response %in% econ_infrastructure_and_technology ~ "econ_infrastructure_and_technology",
    response %in% econ_international_market_dynamics ~ "econ_international_market_dynamics",
    response %in% econ_local_market_dynamics ~ "econ_local_market_dynamics",
    response %in% econ_physical_access_to_markets ~ "econ_physical_access_to_markets", 
    response %in% econ_profitability ~ "econ_profitability",
    #response %in% econ_risk_uncertainty ~ "econ_risk_or_uncertainty",
    # ENV
    response %in% env_ecosystem ~ "env_ecosystem", 
    response %in% env_fishery ~ "env_fishery", 
    response %in% env_climate ~ "env_climate", 
    # SOCIAL
    response %in% soc_access_to_fishery ~ "soc_access_to_fishery",
    response %in% soc_conflict ~ "soc_conflict", 
    response %in% soc_cultural ~ "soc_cultural", 
    response %in% soc_relationships ~ "soc_relationships",
    response %in% soc_ej_social_and_economic_equity ~ "soc_ej_social_and_economic_equity",
    response %in% soc_personalrisk ~ "soc_personal_risk", 
    response %in% soc_nutritional ~ "soc_nutritional",
    response %in% soc_knowledge ~ "soc_knowledge",
    response %in% soc_wellbeing ~ "soc_wellbeing",
    # GOVERNANCE AND MANAGEMENT
    response %in% gm_trade_regulations ~ "gm_trade_regulations", 
    response %in% gm_fishery_regulations ~ "gm_fishery_regulations",
    response %in% gm_investments ~ "gm_investments",
    response %in% gm_monitoring_and_enforcement ~ "gm_monitoring_and_enforcement", 
    # OTHER SHOCKS ETC
    response %in% oth_shocks_instability ~ "oth_shocks_and_instability",
    response %in% c("not reported", "unknown") ~ "not reported",
    TRUE ~ "other"))

enablers %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  tabyl(response_clean)

enablers %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  filter(response_clean == "other") %>% 
  tabyl(response)


enablers_summary <- enablers %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  filter(!response_clean %in% c("not reported","other")) %>% 
  group_by(response_clean) %>% 
  reframe(n_studies = length(unique(article_id)),
          pct_studies = n_studies / any_cbx,
          pct_studies = round(pct_studies*100,2),
          examples = str_c(unique(response), collapse = ",")) %>% 
  mutate(category = "Enablers",
         class = str_split_i(response_clean, "_", 1), 
         class = recode(class, 
                        econ = "Economic", 
                        env = "Environmental", 
                        soc = "Social",
                        gm = "Governance and management",
                        oth = "Other shocks and instability"),
         subclass = str_extract(response_clean, "(?<=_).*"), 
         subclass = str_replace_all(subclass, "_", " "), 
         subclass = str_to_sentence(subclass)) %>% 
  arrange(subclass, class)

enablers_summary

## Barriers ----
barriers <- df %>% 
  select(article_id, barriers_to_ssf_trade = barriers_reviewed) %>% 
  mutate(barriers_to_ssf_trade = str_to_lower(barriers_to_ssf_trade)) %>% 
  separate_wider_delim(barriers_to_ssf_trade, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8"),
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "response") %>% 
  select(-name) %>% 
  filter(!is.na(response)) %>% 
  mutate(response_clean = case_when(
    # ECON
    response %in% econ_access_to_capital ~ "econ_access_to_capital", 
    response %in% econ_market_based_interventions ~ "econ_market_based_interventions",
    response %in% econ_livelihoods ~ "econ_livelihoods",
    response %in% econ_infrastructure_and_technology ~ "econ_infrastructure_and_technology",
    response %in% econ_international_market_dynamics ~ "econ_international_market_dynamics",
    response %in% econ_local_market_dynamics ~ "econ_local_market_dynamics",
    response %in% econ_physical_access_to_markets ~ "econ_physical_access_to_markets", 
    response %in% econ_profitability ~ "econ_profitability",
    #response %in% econ_risk_uncertainty ~ "econ_risk_or_uncertainty",
    # ENV
    response %in% env_ecosystem ~ "env_ecosystem", 
    response %in% env_fishery ~ "env_fishery", 
    response %in% env_climate ~ "env_climate", 
    # SOCIAL
    response %in% soc_access_to_fishery ~ "soc_access_to_fishery",
    response %in% soc_conflict ~ "soc_conflict", 
    response %in% soc_cultural ~ "soc_cultural", 
    response %in% soc_relationships ~ "soc_relationships",
    response %in% soc_ej_social_and_economic_equity ~ "soc_ej_social_and_economic_equity",
    response %in% soc_personalrisk ~ "soc_personal_risk", 
    response %in% soc_nutritional ~ "soc_nutritional",
    response %in% soc_knowledge ~ "soc_knowledge",
    response %in% soc_wellbeing ~ "soc_wellbeing",
    # GOVERNANCE AND MANAGEMENT
    response %in% gm_trade_regulations ~ "gm_trade_regulations", 
    response %in% gm_fishery_regulations ~ "gm_fishery_regulations",
    response %in% gm_investments ~ "gm_investments",
    response %in% gm_monitoring_and_enforcement ~ "gm_monitoring_and_enforcement", 
    # OTHER SHOCKS ETC
    response %in% oth_shocks_instability ~ "oth_shocks_and_instability",
    response %in% c("not reported", "unknown", "unsure","unclear") ~ "not reported",
    TRUE ~ "other"))

barriers %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  tabyl(response_clean)

# social barriers
barriers %>% 
  mutate(class = str_split_i(response_clean, "_", 1)) %>% 
  filter(class == "econ") %>% 
  distinct(article_id)

# barriers - summary
# number of study-units per category
barriers_summary <- barriers %>% 
  distinct(article_id, response_clean, .keep_all = T) %>%
  filter(!response_clean %in% c("not reported","other")) %>% 
  group_by(response_clean) %>% 
  reframe(n_studies = length(unique(article_id)),
          pct_studies = n_studies / any_cbx,
          pct_studies = round(pct_studies*100,2),
          examples = str_c(unique(response), collapse = ",")) %>% 
  mutate(category = "Barriers",
         class = str_split_i(response_clean, "_", 1), 
         class = recode(class, 
                        econ = "Economic", 
                        env = "Environmental", 
                        soc = "Social",
                        gm = "Governance and management",
                        oth = "Other shocks and instability"),
         subclass = str_extract(response_clean, "(?<=_).*"), 
         subclass = str_replace_all(subclass, "_", " "), 
         subclass = str_to_sentence(subclass)) %>% 
  arrange(subclass, class)

barriers_summary


## CBX Summary ----
# Make one table with all categories and responses
# Not including risks.
costs_summary
benefits_summary
barriers_summary
enablers_summary

cba_summary <- rbind(costs_summary, 
                     benefits_summary, 
                     barriers_summary,
                     enablers_summary) %>% 
  mutate(category = factor(category, levels = c("Benefits","Enablers","Barriers","Costs"))) %>% 
  select(category, class, subclass, response_clean, n_studies, pct_studies, examples) %>% 
  arrange(class, subclass, category) %>% 
  mutate(row_id = 1:61)

cba_summary

# Table S13
cba_summary %>% 
  select(category, class, subclass, n_studies, pct_studies, examples) %>% 
  mutate(category = as.character(category)) %>% 
  arrange(category, class, subclass) %>% 
  write_clip()


## CBX: FIGURE 5 ----
# outcomes faceted by class for easier reading
fig5_cbx <- cba_summary %>% 
  ggplot(aes(x = n_studies, y = reorder(subclass,-row_id), fill = category))+
  geom_bar(stat = "identity",width = 0.9, color = "grey20", lwd = 0.1)+ 
  scale_fill_manual(values = class_cols, name = "Category")+
  ylab("")+xlab("N studies")+
  facet_grid(rows = vars(class), scales = "free_y", space = "free_y", as.table = T)+
  theme_bw()+
  theme(
    legend.position = "bottom",
    panel.spacing = unit(.8, "lines"),          # Adjust spacing between panels
    strip.text = element_text(size = 8),      # Make facet labels smaller
    strip.text.y = element_text(angle = 0),
    strip.background = element_rect(fill = "white", color = "black"),
    strip.placement = "outside")   

ggsave(here("figures","fig5_cbx_outcomes.png"), fig5_cbx, height = 6, width = 9, bg = "white")

# CBX presentation figures
cbx <- unique(cba_summary$category)

for(i in 1:length(cbx)){
  c = cbx[i]
  fig5_cbx_sm <- cba_summary %>% 
    mutate(class = factor(class), 
           subclass = factor(subclass)) %>% 
    filter(category == c) %>% 
    ggplot(aes(x = n_studies, y = reorder(subclass,-row_id), fill = category))+
    geom_bar(stat = "identity",width = 0.9, color = "grey20", lwd = 0.1)+ 
    scale_fill_manual(values = class_cols[i], name = "Category")+
    ylab("")+xlab("N studies")+
    facet_grid(rows = vars(class), scales = "free_y", space = "free_y", as.table = T)+
    theme_bw()+
    theme(
      legend.position = "none",
      panel.spacing = unit(.8, "lines"),          # Adjust spacing between panels
      strip.text = element_text(size = 8),      # Make facet labels smaller
      strip.text.y = element_text(angle = 0),
      strip.background = element_rect(fill = "white", color = "black"),
      strip.placement = "outside")   
  
  plot(fig5_cbx_sm)
}

fig5_cbx + 
  theme(axis.text.y = element_text(size = 12),
        strip.text = element_text(size = 12))

# alt
cba_summary %>% 
  mutate(class = factor(class), 
         subclass = factor(subclass)) %>% 
  ggplot(aes(x = n_studies, y = reorder(subclass,-row_id), fill = category))+
  geom_bar(stat = "identity",width = 0.9, color = "grey20", lwd = 0.1)+ 
  scale_fill_manual(values = class_cols, name = "Category")+
  ylab("")+xlab("N studies")+
  facet_grid(rows = vars(class), cols = vars(category), scales = "free_y", space = "free_y", as.table = T)+
  theme_bw()+
  theme(
    legend.position = "none",
    panel.spacing = unit(.8, "lines"),          # Adjust spacing between panels
    strip.text = element_text(size = 8),      # Make facet labels smaller
    strip.text.y = element_text(angle = 0),
    strip.background = element_rect(fill = "grey95", color = "black"),
    strip.placement = "outside")
# other plots

## RESULTS: SUPPLEMENTAL FIGURE
cba_summary %>% 
  ggplot(aes(x = n_studies, y = response_clean, fill = category))+
  geom_col(position = "stack", width = 0.9)+ 
  scale_fill_manual(values = class_cols)+
  ylab("")+xlab("N studies")+
  facet_wrap(~category,nrow = 1)+
  theme_bw()+
  theme(legend.position = "bottom")

ggsave(here("figures","sm_fig_cbx_outcomes.png"), height = 6, width = 11, bg = "white")


# TABLE S13: Total number of studies reporting ANY 'CBX' outcome
cba_full <-
  rbind(costs %>% mutate(category = "costs"), 
        benefits %>% mutate(category = "benefits"),
        barriers %>% mutate(category = "barriers"),
        enablers %>% mutate(category = "enablers"))

cba_full %>% 
  filter(!response %in% c("not reported", "unknown")) %>% 
  mutate(category = factor(category, levels = c("benefits","costs","barriers","enablers"))) %>% 
  group_by(category) %>% 
  reframe(n_studies = length(unique(article_id))) %>% 
  mutate(pct_studies = round((n_studies/n_units)*100,2)) %>% 
  write_clip()
  

# Illegal trade ----

# 75 (of 228) studies were based on systems where at least some capture or trade was illegal.
df %>% filter(!is.na(caught_traded_illegally), 
              !caught_traded_illegally %in% c("No", "Not reported")) %>% 
  tabyl(caught_traded_illegally) %>% 
  adorn_totals()

# Fishery pre-dates UTE? ----
# Of those studies reporting whether or not the fishery pre-dated the UTE market (n = 96), 
# 68 studies suggested "yes", and 26 said the fishery didn't exist. 
# Evidence suggesting that fisheries are developing to meet the demands of the international market; 
# rather than simply converting an existing fishery.
# 2 studies scored "DIFFERENT": WF reviewed AirTable, these should be counted as "NO"

df %>% 
  filter(!is.na(fishery_pre_dates_ute_market),
         !fishery_pre_dates_ute_market %in% c("Unsure","Not reported")) %>% 
  tabyl(fishery_pre_dates_ute_market) %>% 
  adorn_totals()

# Local end-use ----
# 143 studies reported on local-end use (9 reported "none")
df %>% 
  filter(!is.na(end_use_local),
         !end_use_local %in% c("Unsure","Not reported")) %>% 
  tabyl(end_use_local) %>% 
  adorn_totals()

# Types of end-use 
# TABLE S6
df %>% 
  filter(!is.na(end_use_local),
         !end_use_local %in% c("Unsure","Not reported")) %>% 
  mutate(end_use_local = str_to_lower(end_use_local)) %>% 
  select(article_id, end_use_local) %>% 
  separate_wider_delim(end_use_local, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8"),
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "response") %>% 
  select(-name) %>% 
  filter(!is.na(response)) %>% 
  mutate(response_clean = case_when(str_detect(response, "fishmeal|aquaculture feed|poultry feed|fertilizer") ~ "fishmeal", 
                              str_detect(response, "preserved|canned|dried|smoked") ~ "consumption",
                              str_detect(response, "consumption|fresh|fried") ~ "consumption",
                              str_detect(response, "jewelry|souvenir") ~ "handicrafts",
                              TRUE ~ response)) %>%
  distinct(article_id, response_clean) %>%  
  tabyl(response_clean) %>%
  mutate(pct_studies = n/143) %>% 
  select(respose = response_clean, n_studies = n, pct_studies) %>% 
  arrange(-n_studies) %>% 
  write_clip()

# Non-local end use ----

# 182 studies provided information on non-local end use. among these ... 
df %>% 
  filter(!is.na(end_use_ute),
         !end_use_ute %in% c("Unsure","Not reported")) %>% 
  tabyl(end_use_ute) %>% 
  adorn_totals()

# documented uses
df %>% 
  filter(!is.na(end_use_ute),
         !end_use_ute %in% c("Unsure","Not reported")) %>% 
  mutate(end_use_ute = str_to_lower(end_use_ute)) %>% 
  select(article_id, end_use_ute) %>% 
  separate_wider_delim(end_use_ute, delim = ",", 
                       names = c("c1","c2","c3","c4","c5","c6","c7","c8"),
                       too_few = "align_start") %>% 
  pivot_longer(-article_id, values_to = "response") %>% 
  select(-name) %>% 
  filter(!is.na(response)) %>% 
  mutate(response_clean = case_when(str_detect(response, "fishmeal|aquaculture feed|poultry feed|fertilizer") ~ "fishmeal", 
                                    str_detect(response, "preserved|canned|dried|smoked|frozen") ~ "consumption",
                                    str_detect(response, "consumption|fresh|fried|live|fins") ~ "consumption",
                                    str_detect(response, "aquarium|pets") ~ "aquarium",
                                    str_detect(response, "jewelry|souvenir|leather|gifts|ornamental") ~ "handicrafts",
                                    TRUE ~ response)) %>%
  distinct(article_id, response_clean) %>%  # NEED TO DO THIS THROUGHOUT!
  tabyl(response_clean) %>%
  mutate(pct_studies = n/182) %>% 
  select(respose = response_clean, n_studies = n, pct_studies) %>% 
  arrange(-n_studies) %>% 
  write_clip()

# Certifications ----
# number of studies where any certifications were reported
# check studies reporting 'no' - are these "NO certifcations" (definite), or mis-coded unknowns?

# 21 studies provided information on certifications related to SSFs.
# REMOVE NO's here. 
df %>% 
  filter(!is.na(certifications),
         !certifications %in% c("Unsure","Not reported")) %>% 
  tabyl(certifications) %>% 
  adorn_totals()

# Types of interaction: 
df %>% tabyl(import_competition) # probably exists but not well studied; many of these countries are importing a lot of frozen, cheap fish; beyond the scope of these studies to consider.. 

df %>% filter(!is.na(industrial_fleet_ixn),
                !industrial_fleet_ixn %in% c("Unsure","Not reported")) %>% 
  tabyl(industrial_fleet_ixn) %>% 
  adorn_totals()
  
df %>% 
  filter(!is.na(aquaculture_ixn),
         !aquaculture_ixn %in% c("Unsure","Not reported")) %>% 
  tabyl(aquaculture_ixn) %>% 
  adorn_totals()

# Other summaries ----


df %>% tabyl(certifications)
df %>% tabyl(target_sp_sciname)
df %>% tabyl(target_spp_common)
