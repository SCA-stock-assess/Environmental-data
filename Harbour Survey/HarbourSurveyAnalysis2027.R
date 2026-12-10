# =============================================================================
# Harbour Survey 2026: time series, temp-oxy index and inlet cross-sections
# =============================================================================
#
# Restructured version of HS_analysis_2026.R (7 Dec 2026).
# What changed compared with the original, and why:
#   * All dates, folders and on/off switches are in ONE settings block below.
#   * Dates are real dates (e.g. "2026-04-01"), not day-of-year numbers.
#   * pH (never recorded) is dropped. In the original, drop_na(salinity:do_sat)
#     spanned the all-NA pH column, so no sample markers were ever drawn.
#   * Temp-oxy index: interpolated values are now CLAMPED to 0-5 instead of
#     STRETCHED to 0-5 (see clamp_index() in section 4 for the full reasoning).
#   * DO and salinity colour scales are pinned to their palette range, so a
#     colour always means the same value. Before, the palette was spread over
#     whatever range a plot happened to show, so the lowest DO in a plot was
#     always drawn in the colour meant for 0 mg/L (e.g. 3.5 mg/L on the 2 Dec
#     2026 cross-section was drawn almost black).
#   * Both cross-sections (DO and index) are saved; before, the DO plot was
#     saved twice and the index plot never.
#   * The continuous holding index (hold_idx) was removed. The original never
#     saved its plot, and it could be confused with the categorical temp-oxy
#     index, which is the one used in the bulletin.
#   * fuzzyjoin, reshape2 and magrittr are no longer needed.
#   * The interpolation itself (MBA settings) is unchanged.
#
# Sections:
#   0. Settings            <- the only part you normally edit
#   1. Packages
#   2. Load and clean data
#   3. Temp-oxy index
#   4. Interpolation functions
#   5. Plot helpers
#   6. Time-series plots
#   7. Weekly summary (in-season bulletin)
#   8. Inlet cross-sections
#   9. Animation (optional, slow)
# =============================================================================


# 0. Settings -----------------------------------------------------------------

curr_yr <- 2026

# Folders. here() = the folder that holds your .Rproj / .here file.
data_dir <- here::here("Harbour Survey", "raw data", curr_yr)   # same folder as the original script
plot_dir <- here::here("Harbour Survey", "plots")

# Time-series window (applies to every time-series plot).
ts_start <- as.Date("2026-04-01")  # first date shown
ts_end   <- NA                     # last date shown; NA = date of the latest survey
ts_date_breaks <- "1 month"        # x-axis tick spacing, e.g. "2 weeks", "1 month"
ts_date_labels <- "%b"             # tick label format, e.g. "%d %b" for "14 Sep"

# Cross-section date. NA = latest survey; or a survey date such as "2026-08-12".
xs_date <- NA

# Weekly summary (in-season bulletin)
summary_days <- 7   # summary covers the N days up to and including the latest survey
# (halocline_m is set in section 6, right after the salinity plot)

# Animation window (only used if make_animation = TRUE)
anim_start <- as.Date("2026-03-31")
anim_end   <- as.Date("2026-10-31")

# On/off switches
save_plots       <- TRUE   # write PNGs to plot_dir
make_extra_plots <- TRUE# also draw the temperature time series
make_animation   <- FALSE  # animated index cross-section (slow: ~1 frame per survey)


# 1. Packages -----------------------------------------------------------------

library(here)
library(readxl)
library(tidyverse); theme_set(theme_bw(base_size = 15))
library(RColorBrewer)
library(MBA)
# gganimate and gifski are loaded in section 9, only if the animation is made


# 2. Load and clean data ------------------------------------------------------

# Site order (top to bottom in the time-series plots, mouth of inlet first)
site_order <- c("5km Center", "Polly's Pt.", "Hohm Isle", "Estuary")

# Station metadata: code, name, distance from river mouth (km), and the
# x position used to draw sample markers on the cross-section (pulled in
# slightly at 0 and 5 km so they are not hidden by the plot edge)
stations <- tribble(
   ~StationCd, ~site,         ~dist_km, ~plotting_shift,
   "PAOUT",    "Estuary",     0,        0.05,
   "PAHI2",    "Hohm Isle",   2.24,     2.24,
   "PAPP2",    "Polly's Pt.", 3.45,     3.45,
   "PA05",     "5km Center",  5,        4.95
)  # PASR (River) is left out on purpose: surface only, not plotted

# Only the survey workbooks (hs-MMDD-26.xlsx). Ignores CHANGELOG.md and
# Excel lock files (~$...) that may sit in the same folder.
filenames <- list.files(data_dir, pattern = "^hs-.*\\.xlsx$", full.names = TRUE)
stopifnot("No survey files found: check data_dir" = length(filenames) > 0)

# hs0 = one row per station x depth x survey, as measured
hs0 <- filenames |>
   map_dfr(\(f) read_xlsx(f, sheet = "DataAssembly") |>       # long table that R reads
              mutate(Time = as.character(Time))) |>              # Time is read inconsistently; not used
   inner_join(stations, by = "StationCd") |>                  # keeps only the 4 plotted stations
   transmute(
      date     = as.Date(SampleTime),
      julian   = as.integer(format(date, "%j")),               # day of year, used by the interpolation
      site     = factor(site, levels = site_order),
      depth    = Depth,
      salinity = SalinityPPT,
      temp     = WaterTempC,
      do_mgl   = DO_Conc,
      do_sat   = DO_Sat,                                       # fraction (1 = 100 %), not %
      dist_km, plotting_shift
   )                                                          # pH dropped: never recorded

# Rows with an actual measurement (used for the sample markers)
obs <- hs0 |> drop_na(temp, salinity, do_mgl)

# Quick data check, printed to the console
last_survey <- max(hs0$date)
cat("Surveys loaded:", n_distinct(hs0$date),
    "| first:", format(min(hs0$date)), "| last:", format(last_survey), "\n")
cat("Station-depth rows without a measurement:", nrow(hs0) - nrow(obs), "\n")
if (ts_end |> is.na()) ts_end <- last_survey


# 3. Temp-oxy index -----------------------------------------------------------

# Deepest depth ever sampled at each site; deeper grid cells are not created
max_depths <- hs0 |> group_by(site) |> summarize(max_depth = max(depth))

# hs = full grid of survey date x site x depth (missing measurements stay NA;
# no infilling below the deepest sample), plus the temp-oxy index
hs <- expand_grid(
   date  = unique(hs0$date),
   site  = factor(site_order, levels = site_order),
   depth = sort(unique(hs0$depth))
) |>
   left_join(max_depths, by = "site") |>
   filter(depth <= max_depth) |>
   select(-max_depth) |>
   left_join(hs0, by = c("date", "site", "depth")) |>
   mutate(julian = as.integer(format(date, "%j"))) |>
   select(-dist_km, -plotting_shift) |>
   left_join(distinct(stations, site, dist_km, plotting_shift), by = "site") |>
   arrange(site, date, depth) |>
   mutate(
      # Categorical index (Howard Stiff's thresholds). 5 = good, 0 = catastrophic.
      # case_when takes the first matching line, so the order matters.
      idx_cat = case_when(
         temp < 12 & do_mgl > 4                ~ 5,
         between(temp, 12, 16) & do_mgl > 4    ~ 4,
         between(temp, 16, 18) & do_mgl > 4    ~ 3,
         temp < 18 & between(do_mgl, 3, 4)     ~ 2,
         between(temp, 18, 24) | between(do_mgl, 2, 3) ~ 1,
         temp > 24 | do_mgl < 2                ~ 0
      )
   )


# 4. Interpolation functions --------------------------------------------------

max_jul <- max(hs$julian)  # day of year of the latest survey

# Keep interpolated temp-oxy index values inside the index's real range (0-5).
#
# WHY THIS IS NEEDED
#   The measured index is always a whole category, 0 to 5. The interpolation
#   (mba.surf) fits a smooth B-spline surface through those points and does not
#   know the index is bounded, so where values sit at 0 or 5 and then change
#   sharply it bends slightly past the limit before coming back (spline
#   overshoot). In 2026 the time-series surface ran from about -0.4 to 5.5:
#   ~2% of grid cells were below 0 (all in hypoxic water) and ~12% above 5.
#   The biggest dip (-0.38, 5 km Center, 35 m, 9 Nov) sits in the 16-day gap
#   between the 28 Oct and 13 Nov surveys, just before the index jumped from
#   0 to 5. Longer gaps between surveys and sharp changes make overshoot larger.
#
# OLD METHOD (stretch), used up to 2026 and REPLACED
#   value_new = 5 * (value - min) / (max - min)
#   This moves EVERY value, not just the overshoot:
#   * Time series (one min/max for the whole year, -0.38 to 5.52):
#     0 -> 0.32, 2 -> 2.02, 4 -> 3.71, 5 -> 4.56. True 0s looked slightly
#     better and true 4-5s slightly worse than measured.
#   * Cross-sections (min/max recalculated for EACH survey): the worst spot of
#     every survey always became 0 (black, "catastrophic"), however good
#     conditions were. On 2 Dec 2026 the worst measured category was 2, but it
#     was drawn as 0. A survey with no variation (min = max) divided by zero
#     and was silently dropped from the animation.
#
# NEW METHOD (clamp)
#   Values below 0 are set to 0 and values above 5 are set to 5; everything in
#   between is left exactly as interpolated. A colour therefore means the same
#   category on every plot and every date, and it matches the measurements.
#
# CAVEAT (applies to both methods)
#   The index is categorical, so in-between values (e.g. 3.4 between a 3 and a
#   4) are a visual blend, not a real category. Between surveys, especially in
#   gaps > 10 days, the surface is an estimate; the sample markers show where
#   the measurements are.
clamp_index <- function(x) pmin(pmax(x, 0), 5)

# Day-of-year -> date for the analysis year
jul_to_date <- function(j) as.Date(paste0(curr_yr - 1, "-12-31")) + j

# Time x depth surface for one site (multilevel B-spline, package MBA).
# Interpolates over all surveys of the year; plots are cut to the window later.
# Settings are the same as in the original script.
intp_time <- function(station, var) {
   d <- hs |>
      filter(site == station, !is.na(.data[[var]])) |>
      select(julian, depth, all_of(var))
   s <- mba.surf(
      d, no.X = max_jul, no.Y = max_jul, extend = TRUE,
      # Initial lattice size: m = along x (days), n = along y (depth). Note the
      # order: m is x and n is y (checked against real MBA output, 7 Dec 2026;
      # the original script's comment had this the wrong way round).
      n = 1, m = 1,
      b.box = c(min(hs$julian), max(hs$julian),      # same date range for every site
                min(d$depth), max(d$depth))
   )$xyz.est
   # Matrix -> long table, rounded to whole days and metres
   # s$z has one row per x (day) and one column per depth; as.vector() reads
   # it column by column, so day must vary fastest in the grid below
   expand_grid(depth = s$y, julian = s$x) |>
      mutate(value = as.vector(s$z)) |>
      mutate(julian = round(julian), depth = round(depth)) |>
      summarize(value = mean(value), .by = c(julian, depth)) |>
      mutate(date = jul_to_date(julian), site = station)
}

# All four sites for one variable
intp_time_all <- function(var) {
   map_dfr(site_order, \(s) intp_time(s, var)) |>
      mutate(site = factor(site, levels = site_order))
}

# Distance x depth surface for one survey (cross-section along the inlet)
intp_xs <- function(var, survey_date) {
   d <- hs |>
      filter(date == survey_date) |>
      # Extend 5 km Center to 60 m (assumes the water below 50 m matches 50 m)
      add_row(depth = c(55, 60), site = factor("5km Center", levels = site_order)) |>
      arrange(site, depth) |>
      group_by(site) |>
      fill(everything(), .direction = "down") |>   # unsampled deeper depths take the value above
      ungroup() |>
      select(dist_km, depth, all_of(var)) |>
      filter(!is.na(.data[[var]]))
   # 61 x 61 grid over 0-5 km and 0-60 m. n = 6 (depth) and m = 1 (distance):
   # coarse along the inlet, so values blend smoothly between the 4 stations and
   # the section shows horizontal layers rather than columns at each station.
   s <- mba.surf(d, no.X = 61, no.Y = 61, extend = TRUE, n = 6, m = 1)$xyz.est
   expand_grid(depth = s$y, dist_km = s$x) |>   # dist_km varies fastest, as in s$z
      mutate(value = as.vector(s$z), date = survey_date)
}


# 5. Plot helpers -------------------------------------------------------------

# Colour palettes
idx_pal <- c("#252525", brewer.pal(n = 11, name = "RdYlGn")[-c(6, 11)])  # 0 (black) to 5 (green)

do_pal <- tibble(                                   # DO breakpoints in mg/L
   colour = idx_pal,
   value  = c(0, 1, 2, 3, 4, 6, 8, 10, 12, max(hs$do_mgl, na.rm = TRUE))
)

sal_pal <- tibble(                                  # salinity breakpoints (Howard's request)
   colour = brewer.pal(9, "Blues"),
   value  = c(0, 15, 25, 27, 29, 31, 33, 35, 40)
)

# Fill scales, one per variable. limits pin the palette to fixed values;
# oob = squish keeps slight interpolation overshoot at the end colours.
fill_temp <- scale_fill_distiller(
   palette = "RdYlGn", name = "Temperature (°C)", breaks = c(5, 10, 15, 20),
   limits = range(hs0$temp, na.rm = TRUE), oob = scales::squish
)
fill_do <- scale_fill_gradientn(
   colours = do_pal$colour, values = scales::rescale(do_pal$value),
   limits = range(do_pal$value), oob = scales::squish,
   name = "DO (mg/L)", breaks = c(0, 4, 8, 12)
)
fill_sal <- scale_fill_gradientn(
   colours = sal_pal$colour, values = scales::rescale(sal_pal$value),
   limits = range(sal_pal$value), oob = scales::squish,
   name = "Salinity (ppt)"
)
fill_idx <- scale_fill_gradientn(       # fixed 0-5 scale, so colours mean the same category everywhere
   colours = idx_pal, limits = c(0, 5), oob = scales::squish,
   name = "Temp-oxy\nindex"
)

# Time-series plot: one panel per site, depth down, date across.
#   surface        : interpolated values used for the colours
#   contour_bw     : spacing of contour lines (e.g. 2 = every 2 mg/L), or
#   contour_breaks : exact contour levels (overrides contour_bw)
#   contour_data   : surface the contour lines are traced on (default: same as colours).
#                    The index uses the UNCLAMPED surface here; see section 6.
plot_ts <- function(surface, fill_scale, contour_bw = NULL, contour_breaks = NULL,
                    contour_data = surface) {
   in_window <- \(d) filter(d, between(date, ts_start, ts_end))
   surface |>
      in_window() |>
      ggplot(aes(x = date, y = depth)) +
      facet_grid(site ~ ., scales = "free_y", space = "free_y") +
      geom_raster(aes(fill = value), interpolate = TRUE, alpha = 0.75) +
      geom_contour(data = in_window(contour_data), aes(z = value),
                   binwidth = contour_bw, breaks = contour_breaks,
                   colour = "black", alpha = 0.2) +
      geom_point(                                      # where samples were taken
         data = obs |> filter(between(date, ts_start, ts_end)),
         size = 0.3, alpha = 0.35, shape = 16
      ) +
      fill_scale +
      scale_y_reverse(expand = c(0, 0), labels = as.integer) +
      scale_x_date(limits = c(ts_start, ts_end), expand = c(0, 0),
                   date_breaks = ts_date_breaks, date_labels = ts_date_labels) +
      labs(y = "Depth (m)", x = NULL) +
      theme(
         strip.background  = element_rect(fill = "white"),
         legend.position   = c(0.98, 0.60),   # inside the top panel (ggplot2 >= 3.5 warns; still works)
         legend.direction  = "horizontal",
         legend.justification = c("right", "bottom"),
         legend.background = element_rect(colour = "black", fill = alpha("white", 0.75)),
         panel.spacing.y   = unit(1, "lines")
      )
}

# Bathymetry along the inlet (read off https://data.chs-shc.ca/map)
bathy <- tibble(
   dist_km = c(-0.1, -0.1, 0.5, 1, 1.5, 2, 2.5, 3, 3.5, 4, 4.5, 4.75, 4.8, 4.85, 5.01),
   depth   = c(61, 10, 12, 15, 18, 20, 24, 30, 33, 33, 35, 35, 46, 55, 61)
)

# Cross-section plot: distance from river mouth across, depth down
plot_xs <- function(surface, fill_scale, title = NULL) {
   ggplot(surface, aes(x = dist_km, y = depth)) +
      geom_raster(aes(fill = value), interpolate = TRUE, alpha = 0.75) +
      geom_point(                                      # where samples were taken
         data = obs |> semi_join(distinct(surface, date), by = "date"),
         aes(x = plotting_shift), size = 0.3, alpha = 0.35, shape = 16
      ) +
      geom_polygon(data = bathy, fill = "grey80", colour = "black") +
      fill_scale +
      scale_y_reverse(labels = as.integer) +
      coord_cartesian(xlim = c(0, 5.01), ylim = c(60, 0), expand = FALSE) +
      labs(y = "Depth (m)", x = "Distance from river mouth (km)", title = title) +
      theme(
         legend.position   = c(0.02, 0.02),
         legend.direction  = "horizontal",
         legend.justification = c("left", "bottom"),
         legend.background = element_rect(colour = "black")
      )
}

# Save a plot as PNG named R-PLOT_<name>_<today>.png (if save_plots is on)
save_plot <- function(plot, name, width, height) {
   if (!save_plots) return(invisible(NULL))
   dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
   ggsave(file.path(plot_dir, paste0("R-PLOT_", name, "_", Sys.Date(), ".png")),
          plot = plot, width = width, height = height, units = "in")
}


# 6. Time-series plots --------------------------------------------------------

# Dissolved oxygen
do_surf    <- intp_time_all("do_mgl")
do_ts_plot <- plot_ts(do_surf, fill_do, contour_bw = 2)
do_ts_plot
save_plot(do_ts_plot, "time series DO", width = 9, height = 7)

# Temp-oxy index (categorical).
# Colours: interpolated index clamped to 0-5, not stretched (see clamp_index()).
# Contour lines: drawn at the BOUNDARIES between categories (0.5, 1.5 ... 4.5)
#   and traced on the UNCLAMPED surface. Why: clamping turns every overshoot
#   area into a flat plateau at exactly 0 or 5; a contour line at level 0 or 5
#   then follows the plateau edge cell by cell and comes out as a staircase.
#   Lines at the half-way values avoid those plateaus, and each line now marks
#   where the index changes from one category to the next.
# Note: the small closed "eyes" along sampled depths (e.g. 5 km Center at
#   10-25 m) are expected. MBA reproduces each sample exactly, so a single
#   sample that differs from its neighbours (a 5 between 1s) becomes an
#   isolated island. They were also in the original script's plots.
idx_raw  <- intp_time_all("idx_cat")                          # unclamped, for contours
idx_surf <- idx_raw |> mutate(value = clamp_index(value))     # clamped, for colours
idx_ts_plot <- plot_ts(idx_surf, fill_idx,
                       contour_breaks = seq(0.5, 4.5, by = 1),
                       contour_data   = idx_raw)
idx_ts_plot
save_plot(idx_ts_plot, "time series temp-oxy index", width = 12, height = 7)

# Temperature surface: always computed, because the weekly summary (section 7) uses it
temp_surf <- intp_time_all("temp")

# Optional extra time series
if (make_extra_plots) {
   (temp_ts_plot <- plot_ts(temp_surf, fill_temp, contour_bw = 2))
   save_plot(temp_ts_plot, "time series temperature", width = 9, height = 7)
}

# Salinity: always drawn, because it is used to choose the halocline below.
# Negative salinity from interpolation overshoot is set to 0.
sal_surf <- intp_time_all("salinity") |> mutate(value = pmax(value, 0))
sal_ts_plot <- plot_ts(sal_surf, fill_sal, contour_bw = 5)
sal_ts_plot
save_plot(sal_ts_plot, "time series salinity", width = 9, height = 7)

# >>> SET THE HALOCLINE HERE <<<
# Look at the salinity plot above (recent surveys, right-hand side) and set
# the depth where salinity rises sharply. The weekly summary in section 7
# uses only depths at or below this value.
halocline_m <- 5   # metres; approximate halocline


# 7. Weekly summary (in-season bulletin) --------------------------------------

# Same method as the original script: summarises the INTERPOLATED surfaces
# (do_surf, temp_surf), not the raw measurements. Every interpolated day from
# `summary_days` before the latest survey up to the latest survey is included,
# at depths at or below `halocline_m`.
# Note: because these are interpolated values, min/max can fall outside the
# measured range, especially at depths a site was not sampled on those dates
# (e.g. Hohm Isle below 15 m), where the surface is extrapolated.
summary_start <- last_survey - summary_days

summarize_weekly <- function(surface, name) {
   surface |>
      filter(date >= summary_start, date <= last_survey, depth >= halocline_m) |>
      group_by(site) |>
      summarise(
         dataset    = name,
         start_date = min(date),
         end_date   = max(date),
         avg_value  = mean(value, na.rm = TRUE),
         min_value  = min(value, na.rm = TRUE),
         max_value  = max(value, na.rm = TRUE)
      )
}

summary_table <- bind_rows(
   summarize_weekly(do_surf,   "DO"),
   summarize_weekly(temp_surf, "Temp")
)

print(summary_table)


# 8. Inlet cross-sections -----------------------------------------------------

xs_day <- if (is.na(xs_date)) last_survey else as.Date(xs_date)
stopifnot("xs_date is not a survey date" = xs_day %in% hs$date)
xs_title <- paste("Survey date:", format(xs_day, "%d %b %Y"))

# Dissolved oxygen (Figure 5 in the in-season bulletin)
xs_do_plot <- plot_xs(intp_xs("do_mgl", xs_day), fill_do, xs_title)
xs_do_plot
save_plot(xs_do_plot, "inlet cross section DO", width = 8, height = 3)

# Temp-oxy index. Clamped to 0-5, not stretched per survey: see clamp_index().
xs_idx_plot <- plot_xs(
   intp_xs("idx_cat", xs_day) |> mutate(value = clamp_index(value)),
   fill_idx, xs_title
)
xs_idx_plot
save_plot(xs_idx_plot, "inlet cross section temp-oxy index", width = 8, height = 3)


# 9. Animation (optional, slow) -----------------------------------------------

if (make_animation) {
   library(gganimate)
   
   anim_days <- unique(hs$date[between(hs$date, anim_start, anim_end)])
   anim_data <- map_dfr(anim_days, \(d) intp_xs("idx_cat", d)) |>
      mutate(value = clamp_index(value))   # clamp, not stretch: see clamp_index()
   
   anim <- plot_xs(anim_data, fill_idx) +
      transition_time(date) +
      labs(title = "{frame_time}")
   
   animate(anim, width = 800, height = 400, fps = 20, duration = 45,
           renderer = gifski_renderer())
   anim_save(file.path(plot_dir, "inlet_cross-section_animation.gif"))
}
