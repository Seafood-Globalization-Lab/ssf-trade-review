## 4. Chord diagram ----
# Create chord diagram with names and colors based on the group
# https://jokergoo.github.io/circlize_book/book/the-chorddiagram-function.html
library(circlize)

# Define color mapping for groups (also sets the order of regions around the circle)
group_colors <- c("N America" = "#599294",
                  "S America" = "#A9B17C",
                  "Europe" = "#CBA559",
                  "Asia" = "#BD7941",
                  "Africa" = "#5F1026",
                  "Oceania" = "#254E57")

# Shorten country names for plot labels
rename_chord_country <- function(x) {
  case_when(x == "Unknown-Africa" ~ "Africa (Unk)", 
            x == "Unknown-Asia" ~ "Asia (Unk)", 
            x == "Unknown-Europe" ~ "Europe (Unk)", 
            x == "Unknown-North America" ~ "N America (Unk)", 
            x == "Hong Kong SAR China" ~ "Hong Kong",
            x == "Myanmar (Burma)" ~ "Myanmar",
            x == "Congo - Kinshasa" ~ "DR Congo",
            TRUE ~ x)
}

# Shorten region names for plot labels
rename_chord_region <- function(x) {
  case_when(x == "North America" ~ "N America", 
            x == "South America" ~ "S America", 
            TRUE ~ x)
}

# Links: one row per fishery country -> destination country pair
trade_df_chord <- trade_df %>% 
  filter(destination_country != "Unknown-Unknown") %>% 
  group_by(fishery_country, fishery_owid_region, destination_country, destination_owid_region) %>% 
  reframe(value = n()) %>% 
  mutate(across(c(fishery_country, destination_country), rename_chord_country), 
         across(c(fishery_owid_region, destination_owid_region), rename_chord_region)) %>% 
  rename(from = fishery_country, to = destination_country, 
         from_region = fishery_owid_region, to_region = destination_owid_region) %>% 
  mutate(col_val = group_colors[from_region]) %>% 
  arrange(factor(from_region, levels = names(group_colors)), from)

# Unspecified countries ----
# Destinations reported only as a region ("(Unk)") get one "<region> Oth" slice per region.

# total links per country = size of its slice of the circle
sector_totals <- function(df) {
  df %>%
    select(country = from, region = from_region, value) %>%
    rbind(df %>% select(country = to, region = to_region, value)) %>%
    group_by(country, region) %>%
    reframe(total = sum(value))
}

unk_countries <- sector_totals(trade_df_chord) %>%
  filter(str_detect(country, "\\(Unk\\)")) %>%
  arrange(factor(region, levels = names(group_colors)), country)

other_groups <- unk_countries %>%
  group_by(region = factor(region, levels = names(group_colors))) %>%
  reframe(n_countries = n(), countries = paste(country, collapse = ", ")) %>%
  mutate(other_label = paste0(region, " Oth"))

other_groups

# label for each region's "other" slice, e.g. "Africa Oth"
other_label <- other_groups %>%
  mutate(region = as.character(region)) %>%
  select(region, other_label) %>%
  deframe()

trade_df_chord <- trade_df_chord %>%
  mutate(from = if_else(from %in% unk_countries$country, other_label[from_region], from),
         to = if_else(to %in% unk_countries$country, other_label[to_region], to)) %>%
  group_by(from, to, from_region, to_region, col_val) %>%
  reframe(value = sum(value)) %>%
  arrange(factor(from_region, levels = names(group_colors)), from)

# Sectors: one row per country, sorted by region then name ("Oth" last within each region)
country_col <- sector_totals(trade_df_chord) %>%
  mutate(region = factor(region, levels = names(group_colors)),
         col = group_colors[as.character(region)]) %>%
  arrange(region, country %in% other_label, country)

# check: every country should have a region (should be 0 rows)
country_col %>% filter(is.na(region))
# check: no country assigned to > 1 region (should be 0 rows)
country_col %>% get_dupes(country)
# check: total should still be 269
sum(trade_df_chord$value)

# named vectors for chordDiagram()
grid_col <- country_col %>% select(country, col) %>% deframe()
country_group <- country_col %>% select(country, region) %>% deframe()

# Plot settings ----
big_gap <- 3      # gap between regions (degrees)
small_gap <- 0.5  # gap between countries (degrees)

# Rotation: where the first region (N America) begins, in degrees counterclockwise
# from 3 o'clock (0 = 3 o'clock, 90 = 12 o'clock, 180 = 9 o'clock).
# Larger values turn the whole circle counterclockwise.
start_deg <- 120

# Chord diagram ----
draw_chord <- function() {
  par(mar = rep(0.2, 4))  # minimal margins
  circos.clear()
  circos.par(start.degree = start_deg,
             canvas.xlim = c(-2.1, 2.5),  # extra room on the right for the legend
             canvas.ylim = c(-1.6, 2.05))  # extra room so pushed-out labels aren't cut off
  chordDiagram(trade_df_chord %>% select(from, to, value),
               group = country_group,         # cluster countries by region; order within region follows country_col
               grid.col = grid_col,           # outer blocks colored by region
               col = trade_df_chord$col_val,  # links colored by fishery region
               annotationTrack = "grid",
               annotationTrackHeight = mm_h(1.5), # thinner outer blocks (default is 3mm)
               big.gap = big_gap,
               small.gap = small_gap,
               transparency = 0.3,
               directional = 1,
               direction.type = c("diffHeight", "arrows"),
               link.arr.type = "big.arrow", diffHeight = -mm_h(.4))

  # Add country labels ----
  # Each label points outward at the angle of its slice. When a label would overlap
  # a neighbor, it moves outward to the nearest free spot, joined to its block by a
  # straight line (same idea as the labels in 01c-sankey-within-outside.R).
  label_cex <- 0.55         # text size for most countries
  label_cex_small <- 0.45   # smaller text for countries with few links
  small_links <- 2         # countries with this many links or fewer get the smaller text
  label_pad <- 0.04        # space between labels along the same angle (where the line shows)
  label_spacing <- 1.0     # min. distance between neighboring labels, in text heights (lower = tighter)

  sectors <- get.all.sector.index()
  r_block <- get.cell.meta.data("cell.top.radius", sectors[1], track.index = 1)     # outer edge of the blocks
  r_label <- r_block + 0.015                                                         # where labels start (just outside the blocks)

  labels <- tibble(country = sectors) %>%
    mutate(start = map_dbl(country, ~ get.cell.meta.data("xplot", .x)[1]),
           end = map_dbl(country, ~ get.cell.meta.data("xplot", .x)[2]),
           theta = (start - ((start - end) %% 360) / 2) %% 360,  # middle of the slice (degrees)
           total = country_col$total[match(country, country_col$country)],  # links per country
           cex = if_else(total <= small_links, label_cex_small, label_cex),
           # label color: black = exports (with or without imports); gray = imports only
           exports = country %in% trade_df_chord$from,
           col = if_else(exports, "black", "grey55"),
           width = map2_dbl(country, cex, ~ strwidth(.x, cex = .y)),
           sep = map_dbl(cex, ~ strheight("Mg", cex = .x)) * label_spacing)

  # Place labels for countries with the most links first, so they stay closest to the
  # circle; countries with few links are the ones that get pushed out.
  labels$d <- 0  # how far each label is pushed out past r_label
  placed <- c()
  for(i in order(-labels$total)) {
    prev <- placed
    # labels already placed that are close enough in angle to overlap
    angle_diff <- abs(labels$theta[prev] - labels$theta[i])
    angle_diff <- pmin(angle_diff, 360 - angle_diff)
    clash <- prev[angle_diff * pi / 180 * r_label < (labels$sep[prev] + labels$sep[i]) / 2]
    # where those labels start and end (distance out from r_label)
    clash_start <- labels$d[clash]
    clash_end <- clash_start + labels$width[clash] + label_pad
    # try at the block first, then just past each overlapping label
    for(d in sort(c(0, clash_end))) {
      if(all(d + labels$width[i] + label_pad <= clash_start | d >= clash_end)) break
    }
    labels$d[i] <- d
    placed <- c(placed, i)
  }

  labels <- labels %>%
    mutate(r = r_label + d,
           rad = theta * pi / 180,
           flip = theta > 90 & theta < 270,          # keep text upright on the left side
           srt = if_else(flip, theta - 180, theta),
           hadj = if_else(flip, 1, 0))

  # lines from the block to labels that were pushed out
  moved <- labels %>% filter(d > 0)
  segments(r_block * cos(moved$rad), r_block * sin(moved$rad),
           (moved$r - 0.01) * cos(moved$rad), (moved$r - 0.01) * sin(moved$rad),
           col = "grey60", lwd = 0.5)

  # white box behind each label so lines pass behind neighboring labels
  for(i in seq_len(nrow(labels))) {
    u <- c(cos(labels$rad[i]), sin(labels$rad[i]))    # along the label
    v <- c(-u[2], u[1]) * labels$sep[i] / 2             # across the label
    p0 <- labels$r[i] * u
    p1 <- (labels$r[i] + labels$width[i]) * u
    polygon(c(p0[1] - v[1], p1[1] - v[1], p1[1] + v[1], p0[1] + v[1]),
            c(p0[2] - v[2], p1[2] - v[2], p1[2] + v[2], p0[2] + v[2]),
            col = "white", border = NA)
    text(labels$r[i] * u[1], labels$r[i] * u[2], labels$country[i],
         srt = labels$srt[i], adj = c(labels$hadj[i], 0.5), cex = labels$cex[i],
         col = labels$col[i])
  }

  # Region legend on the right
  legend(x = 1.85, y = 0, yjust = 0.5,
         legend = names(group_colors), fill = group_colors, border = NA,
         bty = "n", cex = 0.8)
  circos.clear()
  par(mar = c(5.1, 4.1, 4.1, 2.1))  # reset to default margins
}

draw_chord()

# Save ----
png(here("figures","trade_flows_chord.png"), 
    width = 8, height = 5, units = "in", res = 300)
draw_chord()
dev.off()

# Save: vector PDF at full journal width (180 mm); cairo_pdf keeps special characters (Côte d'Ivoire)
cairo_pdf(here("figures","trade_flows_chord.pdf"), width = 180 / 25.4, height = 140 / 25.4)
draw_chord()
dev.off()
