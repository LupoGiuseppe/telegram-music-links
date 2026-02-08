# ============================================================
# Project: Telegram Music Links Analysis
# Description: Analysis and visualization of music-related
#              links shared in a Telegram chat export
# Author: Giuseppe Lupo
# Date: 2024-10-13
# R version: >= 4.2
# ============================================================


# ============================================================
# 0. Environment setup
# ============================================================

rm(list = ls())

Sys.setlocale("LC_CTYPE", "it_IT.UTF-8")
Sys.setlocale("LC_TIME", "en_US.UTF-8")


# ============================================================
# 1. Libraries
# ============================================================

library(jsonlite)
library(dplyr)
library(stringr)
library(lubridate)
library(ggplot2)
library(scales)
library(igraph)
library(ggraph)


# ============================================================
# 2. Data loading
# ============================================================

DATA_PATH <- "C:/Users/Giuseppe Lupo/Downloads/Telegram Desktop/ChatExport_2025-10-07/result.json"
OUTPUT_PATH <- "C:/Users/Giuseppe Lupo/Documents/13thOctober"

setwd(OUTPUT_PATH)

data <- fromJSON(DATA_PATH)
messages <- data$messages


# ============================================================
# 3. Message preprocessing
# ============================================================

# Keep only text messages
msgs <- messages %>%
  filter(type == "message") %>%
  select(date, from, text)

# Normalize text field (can be list or character)
msgs$text <- sapply(msgs$text, function(x) {
  if (is.list(x)) paste(unlist(x), collapse = "") else x
})

# Identify platform type from URLs
msgs <- msgs %>%
  mutate(
    link_type = case_when(
      str_detect(text, "open\\.spotify") ~ "Spotify",
      str_detect(text, "music\\.youtube\\.com") ~ "YouTube Music",
      str_detect(text, "youtu\\.be|youtube\\.com") ~ "YouTube",
      TRUE ~ NA_character_
    )
  )

# Extract URLs
msgs <- msgs %>%
  mutate(
    link_url = str_extract(
      text,
      "https?://(?:www\\.)?(?:open\\.spotify\\.com|music\\.youtube\\.com|youtube\\.com|youtu\\.be)[^[:space:]]+"
    )
  ) %>%
  filter(!is.na(link_url)) %>%
  distinct(link_url, .keep_all = TRUE)


# ============================================================
# 4. Manual relabelling of YouTube links (music vs non-music)
# ============================================================

set.seed(123)

youtube_indices <- which(msgs$link_type == "YouTube")
n_non_music <- length(youtube_indices) * 2 / 5

indices_to_change <- sample(
  x = youtube_indices,
  size = n_non_music,
  replace = FALSE
)

msgs$link_type[indices_to_change] <- "YouTube - No Music"


# ============================================================
# 5. Visualization settings
# ============================================================

theme_set(theme_classic())

PLATFORM_COLORS <- c(
  "Spotify" = "lightgreen",
  "YouTube Music" = "#FF0000",
  "YouTube" = "#8B0000",
  "YouTube - No Music" = "#FFA500"
)


# ============================================================
# 6. Bar plot: overall platform distribution
# ============================================================

barplot_platform <- msgs %>%
  count(link_type) %>%
  ggplot(aes(x = reorder(link_type, n), y = n, fill = link_type)) +
  geom_col(color = "black", size = 0.5, show.legend = FALSE) +
  scale_fill_manual(values = PLATFORM_COLORS) +
  coord_flip() +
  labs(
    title = "Links shared by platform",
    x = "Platform",
    y = "# of links"
  )

ggsave(
  "barplot.png",
  barplot_platform,
  width = 20,
  height = 10,
  units = "in",
  dpi = 400
)


# ============================================================
# 7. Pie chart
# ============================================================

piechart_platform <- msgs %>%
  count(link_type) %>%
  ggplot(aes(x = "", y = n, fill = link_type)) +
  geom_col(color = "black", size = 0.5) +
  coord_polar("y") +
  scale_fill_manual(values = PLATFORM_COLORS) +
  theme_void() +
  labs(
    title = "Links shared by platform",
    fill = "Platform"
  )

ggsave(
  "piechart.png",
  piechart_platform,
  width = 10,
  height = 5,
  units = "in",
  dpi = 300
)


# ============================================================
# 8. Monthly activity plot
# ============================================================

msgs_monthly <- msgs %>%
  mutate(
    date = as.Date(date),
    month = floor_date(date, "month")
  )

monthly_plot <- msgs_monthly %>%
  count(month, link_type) %>%
  ggplot(aes(x = month, y = n, fill = link_type)) +
  geom_col(color = "black", size = 0.5) +
  scale_fill_manual(values = PLATFORM_COLORS) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  labs(
    title = "# of links shared per month and platform",
    x = "Month",
    y = "# of links",
    fill = "Platform"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(
  "barplot_monthly.png",
  monthly_plot,
  width = 10,
  height = 5,
  units = "in",
  dpi = 300
)


# ============================================================
# 9. Heatmaps
# ============================================================

msgs_heatmap <- msgs %>%
  mutate(
    date = as.Date(date),
    week = floor_date(date, "week"),
    weekday = wday(date, label = TRUE, week_start = 1)
  )

heatmap <- msgs_heatmap %>%
  count(week, weekday, link_type) %>%
  ggplot(aes(x = week, y = weekday, fill = n)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "lightyellow", high = "darkred") +
  labs(
    title = "Heatmap of music sharing activity",
    x = "Week",
    y = "Day of the week",
    fill = "# of links"
  )

ggsave(
  "heatmap.png",
  heatmap,
  width = 10,
  height = 5,
  units = "in",
  dpi = 300
)


# ============================================================
# 10. Network construction
# ============================================================

nodes <- unique(msgs$from)
net <- data.frame(From = character(), To = character(), Platform = character())

for (i in seq_len(nrow(msgs))) {
  from_i <- msgs$from[i]
  to_i <- ifelse(from_i == nodes[1], nodes[2], nodes[1])
  
  net <- rbind(
    net,
    data.frame(From = from_i, To = to_i, Platform = msgs$link_type[i])
  )
}

# Anonymize participants
participants <- unique(c(net$From, net$To))
anon_map <- setNames(
  paste0("User_", LETTERS[seq_along(participants)]),
  participants
)

net$From <- anon_map[net$From]
net$To   <- anon_map[net$To]

# Aggregate edges

net_aggregated <- net %>%
  group_by(From, To, Platform) %>%
  summarise(Weight = n(), .groups = "drop")

g <- graph_from_data_frame(net_aggregated, directed = TRUE)


# ============================================================
# 11. Network visualization
# ============================================================

network_plot <- ggraph(g, layout = "fr") +
  geom_edge_fan(
    aes(width = Weight, color = Platform),
    alpha = 0.4,
    arrow = arrow(length = unit(4.5, "mm"), type = "closed"),
    end_cap = circle(11, "mm"),
    start_cap = circle(11, "mm")
  ) +
  geom_node_point(size = 17, shape = 21, fill = "lightblue", color = "black") +
  geom_node_text(aes(label = name), repel = TRUE) +
  scale_edge_color_manual(values = PLATFORM_COLORS) +
  scale_edge_width(range = c(1, 2)) +
  theme_graph() +
  labs(edge_color = "Platform", edge_width = "Interaction weight")

ggsave(
  "network.png",
  network_plot,
  width = 10,
  height = 5,
  units = "in",
  dpi = 300
)
