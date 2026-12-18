# 01b-sankey-within-outside.R ----------------------#
# Country-level trade flows with the fishery country in the middle:
# within-region flows go to the left, outside-region flows go to the right
# Run after 01-ssf-analysis.R (needs trade_df)
# Styling follows 01a-chord-diagram.R ("Oth" for unspecified countries,
# smaller text for countries with few links)
# ---------------------------------------#

# Define color mapping for regions (also sets the order of regions top to bottom)
# (same colors and order as 01a-chord-diagram.R)
region_colors <- c("N America" = "#599294",
                   "S America" = "#A9B17C",
                   "Europe" = "#CBA559",
                   "Asia" = "#BD7941",
                   "Africa" = "#5F1026",
                   "Oceania" = "#254E57")

# Figure settings ----
# The whole layout is in inches at the final figure size, so labels can be measured
# and placed exactly. Change the size here (not in ggsave) to re-lay out the figure.
fig_w <- 180 / 25.4     # full journal width (180 mm)
fig_h <- 130 / 25.4     # height (130 mm)
fig_margin <- 0.05      # outer margin (in)
header_h <- 0.25        # space at the bottom for the column titles (in)

gap <- 6                # vertical gap between regions (in study-country links)
box_w <- 0.06           # width of destination boxes (in)
mid_w <- 0.75           # width of fishery country boxes (in)

label_pt <- 6           # label text size (pt)
label_col <- "grey25"   # color of labels outside the boxes (dark gray)
label_pt_small <- 5     # smaller text for countries with few links (pt)
small_links <- 3        # countries with this many links or fewer get the smaller text
label_pad <- 0.04       # gap between labels side by side (in); this is where the leader line shows
label_spacing <- 1.3    # min. vertical distance between neighboring labels, in text heights
                        # (> 1 because each label's white background is a full line tall)
header_pt <- 7          # column title size (pt)
region_pt <- 7          # region label size (pt)
region_w <- 0.3         # width of the region column on the far left (in)

# Shorten country names for plot labels (same as 01a-chord-diagram.R)
# Unspecified countries become "<region> Oth"
rename_country <- function(x) {
  case_when(x == "Unknown-Africa" ~ "Africa Oth",
            x == "Unknown-Asia" ~ "Asia Oth",
            x == "Unknown-Europe" ~ "Europe Oth",
            x == "Unknown-North America" ~ "N America Oth",
            x == "Hong Kong SAR China" ~ "Hong Kong",
            x == "Myanmar (Burma)" ~ "Myanmar",
            x == "Congo - Kinshasa" ~ "DR Congo",
            TRUE ~ x)
}

# Shorten region names for plot labels
rename_region <- function(x) {
  case_when(x == "North America" ~ "N America",
            x == "South America" ~ "S America",
            TRUE ~ x)
}

# Flows: one row per fishery country -> destination country pair
# value = number of study-country links (same units as the chord diagram)
trade_flows <- trade_df %>%
  filter(destination_country != "Unknown-Unknown") %>%
  mutate(across(c(fishery_country, destination_country), rename_country),
         across(c(fishery_owid_region, destination_owid_region), rename_region)) %>%
  group_by(fishery_country, fishery_owid_region, destination_country, destination_owid_region) %>%
  reframe(value = n()) %>%
  mutate(side = if_else(fishery_owid_region == destination_owid_region, "within", "outside"))

# Countries: one row per country, sorted by region then name ("Oth" last within each region)
country_col <- trade_flows %>%
  select(country = fishery_country, region = fishery_owid_region) %>%
  rbind(trade_flows %>%
          select(country = destination_country, region = destination_owid_region)) %>%
  distinct() %>%
  mutate(region = factor(region, levels = names(region_colors))) %>%
  arrange(region, str_detect(country, " Oth$"), country)

# total links per country (as fishery + as destination), same as the chord diagram
country_totals <- trade_flows %>%
  select(country = fishery_country, value) %>%
  rbind(trade_flows %>% select(country = destination_country, value)) %>%
  group_by(country) %>%
  reframe(total = sum(value))


# check: every country should have a region (should be 0 rows)
country_col %>% filter(is.na(region))
# check: total should match the chord diagram (269)
sum(trade_flows$value)
# within vs. outside region totals
trade_flows %>% group_by(side) %>% reframe(value = sum(value))

# set country and region order; flows colored by fishery region
trade_flows <- trade_flows %>%
  mutate(across(c(fishery_country, destination_country),
                ~factor(.x, levels = country_col$country)),
         across(c(fishery_owid_region, destination_owid_region),
                ~factor(.x, levels = names(region_colors))),
         col = region_colors[as.character(fishery_owid_region)])

# Text size helpers ----
# Measure label width and height in inches (uses an off-screen device, so nothing is drawn)
text_width_in <- function(text, pt) {
  cur <- dev.cur()
  pdf(NULL)
  on.exit({ dev.off(); if(cur > 1) dev.set(cur) })
  mapply(function(s, p) { par(ps = p); strwidth(s, units = "inches") }, text, pt, USE.NAMES = FALSE)
}
text_height_in <- function(pt) {
  cur <- dev.cur()
  pdf(NULL)
  on.exit({ dev.off(); if(cur > 1) dev.set(cur) })
  sapply(pt, function(p) { par(ps = p); strheight("Mg", units = "inches") })
}

# Boxes ----
# Stack boxes top to bottom in region/country order, with a gap between regions
# (in study-country links; converted to inches below)
stack_boxes <- function(df) {
  df %>%
    arrange(region, country) %>%
    mutate(n_gaps = cumsum(region != dplyr::lag(region, default = dplyr::first(region))),
           ymax = -(dplyr::lag(cumsum(value), default = 0) + n_gaps * gap),
           ymin = ymax - value,
           col = region_colors[as.character(region)])
}

# Middle: fishery countries
mid_boxes <- trade_flows %>%
  group_by(country = fishery_country, region = fishery_owid_region) %>%
  reframe(within = sum(value[side == "within"]),
          outside = sum(value[side == "outside"]),
          value = sum(value)) %>%
  stack_boxes()

# Shift a side column so it is centered on the middle column
center_on_mid <- function(df) {
  shift <- (min(mid_boxes$ymin) + max(mid_boxes$ymax)) / 2 - (min(df$ymin) + max(df$ymax)) / 2
  df %>% mutate(ymin = ymin + shift, ymax = ymax + shift)
}

# Left: within-region destinations
left_boxes <- trade_flows %>%
  filter(side == "within") %>%
  group_by(country = destination_country, region = destination_owid_region) %>%
  reframe(value = sum(value)) %>%
  stack_boxes() %>%
  center_on_mid() %>%
  mutate(side = "within")

# Right: outside-region destinations
right_boxes <- trade_flows %>%
  filter(side == "outside") %>%
  group_by(country = destination_country, region = destination_owid_region) %>%
  reframe(value = sum(value)) %>%
  stack_boxes() %>%
  center_on_mid() %>%
  mutate(side = "outside")

# Convert from links to inches: the middle column fills the height above the titles
in_per_link <- (fig_h - 2 * fig_margin - header_h) / (max(mid_boxes$ymax) - min(mid_boxes$ymin))
top_y <- fig_h - fig_margin
to_inches <- function(df) {
  df %>% mutate(ymin = top_y + ymin * in_per_link,
                ymax = top_y + ymax * in_per_link)
}
mid_boxes <- to_inches(mid_boxes)
left_boxes <- to_inches(left_boxes)
right_boxes <- to_inches(right_boxes)

# Labels ----
# Each label sits level with the middle of its box. When a label would overlap a neighbor,
# it moves out from the box to the nearest free spot, joined to its box by a flat line
# (same idea as the chord diagram labels). Countries with the most links are placed first,
# so they stay next to their box; countries with few links are the ones pushed out.
# Returns `d`: how far out each label sits (in), measured from the box edge.
place_labels <- function(df) {
  df <- df %>%
    mutate(y = (ymin + ymax) / 2,
           total = country_totals$total[match(country, country_totals$country)],
           pt = if_else(total <= small_links, label_pt_small, label_pt),
           width = text_width_in(as.character(country), pt),
           height = text_height_in(pt),
           d = 0)
  placed <- c()
  for(i in order(-df$total)) {
    # labels already placed that are close enough in height to overlap
    clash <- placed[abs(df$y[placed] - df$y[i]) < (df$height[placed] + df$height[i]) / 2 * label_spacing]
    # where those labels start and end (distance out from the box)
    clash_start <- df$d[clash]
    clash_end <- clash_start + df$width[clash] + label_pad
    # try next to the box first, then just past each overlapping label
    for(d in sort(c(0, clash_end))) {
      if(all(d + df$width[i] + label_pad <= clash_start | d >= clash_end)) break
    }
    df$d[i] <- d
    placed <- c(placed, i)
  }
  df
}

# Fishery country labels: stay inside the box if they fit, otherwise pulled out
# to the left of the middle column (same flat-line style)
mid_boxes <- mid_boxes %>%
  mutate(pt = label_pt,
         fits = (ymax - ymin) >= text_height_in(pt) * 1.1 &
           text_width_in(as.character(country), pt) <= mid_w - 0.04)

left_labels <- place_labels(left_boxes)
right_labels <- place_labels(right_boxes)
mid_labels_out <- place_labels(mid_boxes %>% filter(!fits))

# Columns ----
# Place the columns so the label stacks on each side just fit inside the figure
left_extent <- max(left_labels$d + left_labels$width) + label_pad
right_extent <- max(right_labels$d + right_labels$width) + label_pad
x_left <- fig_margin + region_w + left_extent + box_w / 2
x_right <- fig_w - fig_margin - right_extent - box_w / 2
x_mid <- (x_left + x_right) / 2

# Region column on the far left: one bar per region, spanning that region's
# fishery countries in the middle column, with the region name beside it
region_bars <- mid_boxes %>%
  group_by(region) %>%
  reframe(ymin = min(ymin), ymax = max(ymax)) %>%
  mutate(y = (ymin + ymax) / 2,
         col = region_colors[as.character(region)],
         x_bar = fig_margin + region_w - 0.05,
         x_text = fig_margin + region_w - 0.13,
         half_len = text_width_in(as.character(region), region_pt) * 1.1 / 2)  # bold is a bit wider

# Names longer than their bar (e.g. Europe) slide along the column so they don't
# run into a neighbor's name or off the page: top to bottom, then bottom to top.
for(i in seq_len(nrow(region_bars))) {
  upper <- if(i == 1) fig_h - fig_margin else region_bars$y[i - 1] - region_bars$half_len[i - 1] - 0.08
  region_bars$y[i] <- min(region_bars$y[i], upper - region_bars$half_len[i])
}
for(i in rev(seq_len(nrow(region_bars)))) {
  lower <- if(i == nrow(region_bars)) fig_margin else region_bars$y[i + 1] + region_bars$half_len[i + 1] + 0.08
  region_bars$y[i] <- max(region_bars$y[i], lower + region_bars$half_len[i])
}

all_boxes <- rbind(left_boxes %>% mutate(x = x_left, w = box_w) %>% select(x, w, ymin, ymax, col),
                   mid_boxes %>% mutate(x = x_mid, w = mid_w) %>% select(x, w, ymin, ymax, col),
                   right_boxes %>% mutate(x = x_right, w = box_w) %>% select(x, w, ymin, ymax, col))

# Final label positions: direction = -1 (to the left) or 1 (to the right)
finish_labels <- function(df, box_edge, direction) {
  df %>%
    mutate(x_box = box_edge,
           x_label = box_edge + direction * (label_pad / 2 + d),
           x_line_end = x_label - direction * 0.01,
           hjust = if_else(direction == 1, 0, 1),
           moved = d > 0,
           col = label_col) %>%
    select(country, y, x_box, x_label, x_line_end, hjust, moved, pt, col)
}

out_labels <- rbind(finish_labels(left_labels, x_left - box_w / 2, -1),
                    finish_labels(right_labels, x_right + box_w / 2, 1),
                    finish_labels(mid_labels_out, x_mid - mid_w / 2, -1))

# labels inside the middle boxes: dark text on light colors, white text on dark colors
mid_labels_in <- mid_boxes %>%
  filter(fits) %>%
  mutate(y = (ymin + ymax) / 2,
         text_col = if_else(colSums(col2rgb(col) * c(0.299, 0.587, 0.114)) / 255 > 0.6,
                            "grey10", "white"))

# Flows ----
# Fishery end: each side's flows are centered on the fishery box, ordered by destination
flow_pos <- trade_flows %>%
  left_join(mid_boxes %>% select(fishery_country = country, mid_ymin = ymin, mid_ymax = ymax,
                                 within, outside),
            by = "fishery_country") %>%
  arrange(fishery_country, side, destination_country) %>%
  group_by(fishery_country, side) %>%
  mutate(side_total = if_else(side == "within", within, outside) * in_per_link,
         o_top = (mid_ymin + mid_ymax) / 2 + side_total / 2 -
           dplyr::lag(cumsum(value), default = 0) * in_per_link,
         o_bot = o_top - value * in_per_link) %>%
  ungroup()

# Destination end: flows stack within each destination box, ordered by fishery country
flow_pos <- flow_pos %>%
  left_join(rbind(left_boxes, right_boxes) %>%
              select(destination_country = country, side, d_ymax = ymax),
            by = c("destination_country", "side")) %>%
  arrange(side, destination_country, fishery_country) %>%
  group_by(side, destination_country) %>%
  mutate(d_top = d_ymax - dplyr::lag(cumsum(value), default = 0) * in_per_link,
         d_bot = d_top - value * in_per_link) %>%
  ungroup() %>%
  mutate(flow_id = row_number(),
         x0 = if_else(side == "within", x_mid - mid_w / 2, x_mid + mid_w / 2),
         x1 = if_else(side == "within", x_left + box_w / 2, x_right - box_w / 2))

# check: no flows missing a position (should be 0 rows)
flow_pos %>% filter(is.na(o_top) | is.na(d_top))

# Curved ribbons: smooth S-curve from the fishery box to the destination box
ribbons <- flow_pos %>%
  crossing(t = seq(0, 1, length.out = 50)) %>%
  mutate(s = (1 - cos(pi * t)) / 2,
         x = x0 + (x1 - x0) * t,
         ymax = o_top + (d_top - o_top) * s,
         ymin = o_bot + (d_bot - o_bot) * s)

# Plot ----
sankey_plt <- ggplot() +
  geom_ribbon(data = ribbons,
              aes(x = x, ymin = ymin, ymax = ymax, group = flow_id, fill = col),
              alpha = 0.6) +
  geom_rect(data = all_boxes,
            aes(xmin = x - w / 2, xmax = x + w / 2, ymin = ymin, ymax = ymax, fill = col),
            color = "white", linewidth = 0.2) +
  # fishery country labels that fit inside the middle boxes
  geom_text(data = mid_labels_in,
            aes(x = x_mid, y = y, label = country, color = text_col),
            size = label_pt / .pt) +
  # leader lines for labels that were pushed out
  geom_segment(data = out_labels %>% filter(moved),
               aes(x = x_box, xend = x_line_end, y = y, yend = y),
               color = "grey60", linewidth = 0.2) +
  # labels, with a white background so leader lines pass behind neighboring labels
  geom_label(data = out_labels,
             aes(x = x_label, y = y, label = country, hjust = hjust,
                 size = pt / .pt, color = col),
             fill = "white", linewidth = 0,
             label.padding = unit(0, "lines"), label.r = unit(0, "lines")) +
  # region column on the far left
  geom_segment(data = region_bars,
               aes(x = x_bar, xend = x_bar, y = ymin, yend = ymax, color = col),
               linewidth = 1.2) +
  geom_text(data = region_bars,
            aes(x = x_text, y = y, label = region, color = col),
            angle = 90, fontface = "bold", size = region_pt / .pt) +
  # column titles (along the bottom)
  annotate("text", x = c(x_left, x_mid, x_right), y = fig_margin + header_h / 2,
           label = c("Regional export", "Origin", "Other export"),
           fontface = "bold", size = header_pt / .pt) +
  scale_fill_identity() +
  scale_color_identity() +
  scale_size_identity() +
  coord_cartesian(xlim = c(0, fig_w), ylim = c(0, fig_h), expand = FALSE) +
  theme_void() +
  theme(plot.margin = margin(0, 0, 0, 0))

sankey_plt  # note: the RStudio preview is not to scale; check the saved files

# Save ----
# (sizes must match fig_w / fig_h, since the layout is computed for that size)
ggsave(here("figures","trade_flows_sankey_within_outside.png"), sankey_plt,
       width = fig_w, height = fig_h, units = "in", dpi = 300, bg = "white")

# vector PDF; cairo_pdf keeps special characters (Côte d'Ivoire)
ggsave(here("figures","trade_flows_sankey_within_outside.pdf"), sankey_plt,
       width = fig_w, height = fig_h, units = "in", device = cairo_pdf)
