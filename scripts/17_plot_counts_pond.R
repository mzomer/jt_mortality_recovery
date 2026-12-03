# ─────────────────────────────────────────────────────────────────────
# 17_plot_counts_pond.R — "Counts by fire" figure from the agreement app
# (shiny/jt_agreement_app/app_final.R), for the Pond fire only
#
# Input:  Collect Earth exports on the shared Google Drive folder (as in
#         the app), or a local folder (set DATA_FOLDER, DRIVE_FOLDER <- "")
#         output/recent/recent_sites_coordinates.csv (plot type)
# Output: output/figures/pond_counts.png
#
# Pre-fire above post-fire. Plots are grouped as outside control (paired
# outside plots), fire edge (paired inside plots) and middle of fire
# (interior plots), in that order; plot numbers are not shown.
# Every plot x observer gets a point: filled = that observer's count,
# unfilled at 0 = not counted yet (or marked unsuitable). Observers are
# shown anonymised as Student 1, 2, 3 (alphabetical by Collect Earth name).
# ─────────────────────────────────────────────────────────────────────

library(tidyverse)
library(here)

DRIVE_FOLDER <- "1xC1P6iVUxQd2cq3tSNHYuaojeWyqxvGL"
DATA_FOLDER <- here("data", "from_drive")
FIRE <- "POND"

export_pattern <- "collectedData.*\\.csv$"
options(gargle_oauth_email = TRUE, googledrive_quiet = TRUE)


# Exports ----
# As in the app: observer exports only (not "resolved..." files), each
# observer's newest file, and per plot their latest actively-saved entry.

if (nzchar(DRIVE_FOLDER)) {
  found <- googledrive::drive_ls(googledrive::as_id(DRIVE_FOLDER), recursive = TRUE)
  found <- found[grepl(export_pattern, found$name, ignore.case = TRUE), ]
  cache <- file.path(tempdir(), "jt_pond_counts")
  dir.create(cache, showWarnings = FALSE)
  files <- tibble(name = found$name,
                  path = file.path(cache, paste0(found$id, ".csv")),
                  mtime = map_chr(found$drive_resource, "modifiedTime"))
  walk2(found$id, files$path, ~ googledrive::drive_download(
    googledrive::as_id(.x), path = .y, overwrite = TRUE))
} else {
  paths <- list.files(DATA_FOLDER, pattern = export_pattern, ignore.case = TRUE,
                      full.names = TRUE, recursive = TRUE)
  files <- tibble(name = basename(paths), path = paths,
                  mtime = format(file.info(paths)$mtime))
}
files <- filter(files, !grepl("^resolved", name, ignore.case = TRUE))

raw <- pmap_dfr(files, function(name, path, mtime) {
  d <- read.csv(path, na.strings = c("", "NA"), colClasses = "character")
  ops <- sort(table(d$operator), decreasing = TRUE)
  d %>% mutate(observer = if (length(ops) > 0) names(ops)[1] else str_extract(name, "^[^_]+"),
               source_file = name, file_time = mtime, row_in_file = row_number())
}) %>%
  mutate(saved_date = as.Date(ISOdate(as.integer(actively_saved_on_year),
                                      as.integer(actively_saved_on_month),
                                      as.integer(actively_saved_on_day))),
         actively_saved = coalesce(as.logical(actively_saved), FALSE))

newest_files <- raw %>%
  group_by(observer, source_file, file_time) %>%
  summarise(newest_save = suppressWarnings(max(saved_date, na.rm = TRUE)), .groups = "drop") %>%
  group_by(observer) %>%
  arrange(desc(newest_save), desc(file_time), desc(source_file), .by_group = TRUE) %>%
  slice(1) %>%
  ungroup()

reads <- raw %>%
  semi_join(newest_files, by = c("observer", "source_file", "file_time")) %>%
  group_by(observer, id) %>%
  arrange(desc(actively_saved), desc(saved_date), desc(file_time), desc(row_in_file),
          .by_group = TRUE) %>%
  slice(1) %>%
  ungroup() %>%
  mutate(unsuitable = coalesce(str_detect(str_to_lower(plot_unsuitable), "unsuit"), FALSE),
         jt_pre_fire = suppressWarnings(as.numeric(jt_pre_fire)),
         jt_post_fire = suppressWarnings(as.numeric(jt_post_fire)))


# Plots and their type ----

plot_types <- c("Outside control", "Fire edge", "Middle of fire")

plots <- read_csv(here("output", "recent", "recent_sites_coordinates.csv"),
                  show_col_types = FALSE) %>%
  filter(fire_name == FIRE) %>%
  transmute(id = site_id,
            plot_type = case_when(region == "outside" ~ "Outside control",
                                  type == "border_pair" ~ "Fire edge",
                                  type == "interior" ~ "Middle of fire"),
            plot_type = factor(plot_type, levels = plot_types)) %>%
  arrange(plot_type, id) %>%
  mutate(x = factor(id, levels = id))


# Counts ----

observers <- sort(unique(reads$observer))
reads <- reads %>%
  mutate(observer = paste("Student", match(observer, observers)))
observers <- paste("Student", seq_along(observers))

d <- plots %>%
  expand_grid(observer = observers, period = c("Pre-fire", "Post-fire")) %>%
  left_join(bind_rows(
    reads %>% transmute(id, observer, period = "Pre-fire", count = jt_pre_fire),
    reads %>% transmute(id, observer, period = "Post-fire", count = jt_post_fire)),
    by = c("id", "observer", "period")) %>%
  mutate(counted = !is.na(count),
         value = coalesce(count, 0),
         period = factor(period, levels = c("Pre-fire", "Post-fire")))
counted <- filter(d, counted)

# Figure ----

shapes <- setNames(rep(c(21, 22, 23, 24, 25), length.out = length(observers)), observers)

p <- ggplot(d, aes(x = x, y = value)) +
  facet_grid(rows = vars(period), cols = vars(plot_type), scales = "free_x",
             space = "free_x", switch = "x") +
  geom_line(data = counted, aes(group = id), color = "#8f8d86", linewidth = 0.6) +
  geom_point(data = filter(d, !counted), aes(shape = observer),
             fill = NA, color = "#8f8d86", size = 3.6) +
  geom_point(data = counted, aes(shape = observer, fill = observer),
             color = "black", size = 4, alpha = 0.8) +
  scale_shape_manual(values = shapes) +
  scico::scale_fill_scico_d(palette = "batlow", begin = 0.2, end = 0.8) +
  expand_limits(y = c(0, 1)) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(x = NULL, y = "Number of Joshua trees", shape = NULL, fill = NULL) +
  guides(shape = guide_legend(override.aes = list(size = 5))) +
  theme_bw(base_size = 18) +
  theme(legend.position = "top",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        strip.placement = "outside",
        strip.background = element_rect(fill = "#F1F0EC", color = NA),
        strip.text = element_text(size = 16))

dir.create(here("output", "figures"), showWarnings = FALSE)
ggsave(here("output", "figures", "pond_counts.png"), p, width = 8, height = 6, dpi = 300)
