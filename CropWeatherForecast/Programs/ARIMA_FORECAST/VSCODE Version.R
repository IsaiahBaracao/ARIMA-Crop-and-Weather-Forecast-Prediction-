# =============================================================================
#  SOCCSKSARGEN PROVINCES: Crop Trend, Crop-Weather Correlation, 10-Year Forecast
#  South Cotabato | North Cotabato | Sarangani | Sultan Kudarat
# -----------------------------------------------------------------------------
#  Each province is analysed ON ITS OWN: its own crops vs its own weather.
#  Provinces are NOT compared or correlated with each other.
#
#  For EACH province the script produces (in the Plots pane):
#    A  Trend line graphs (crops, weather)
#    B  Crop-weather correlation: overlay, by lag, rolling
#    C  10-year quarterly forecast: weather (ARIMA) -> crops (ARIMAX)
#    D  Crop + weather together, past and predicted
#    E  Model check: actual vs fitted, hold-out test
#  Then ONE interactive map (Viewer pane) with 4 clickable provinces; each
#  popup shows crop production + weather: first 10 yrs, last 10 yrs, forecast.
#
#  HOW TO RUN (RStudio)
#   1. Keep the 4 crop files and 4 weather files anywhere on your PC; the program
#      SEARCHES for them by name (it looks in 'data_dir' first - see Settings).
#   2. Open this script in RStudio, click "Source", and wait for the ">" prompt
#      (several minutes).
#      Use the arrows in the Plots pane to flip through the graphs.
#   Nothing is saved to disk.
# =============================================================================

# ---- 0. Packages -------------------------------------------------------------
pkgs <- c("readxl", "forecast", "dplyr", "tidyr", "ggplot2", "scales")
to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(to_install)) install.packages(to_install)
invisible(lapply(pkgs, library, character.only = TRUE))

# ---- 1. Settings (edit here) -------------------------------------------------
# WHERE TO LOOK FOR THE 8 RAW DATA FILES. The program SEARCHES for them by name,
# including all sub-folders, in this order (it stops as soon as it finds a file):
#   1) data_dir   2) the working folder, Desktop, Documents, Downloads
#   3) drive_roots (whole-drive search - last resort, can take a few minutes)
# Use / or \\ in paths, not a single \.
data_dir <- "D:/Curriculum Vitae/Program Files/R Programs/CropWeatherForecast/Raw Data"
drive_roots <- c("D:/", "C:/Users")      # set to character(0) to switch the drive search off

# File names are searched for (case, spaces vs underscores and a hidden .csv do not matter).
provinces <- list(
  list(name = "South Cotabato", label = "South Cotabato",
       exp_lat = 6.2813, exp_lon = 124.8552,
       crop_file = "South_Cotabato_Crop.xlsm",
       weather_file = "South_Cotabato_Weather.csv",
       color = "#1F4E79", gadm = "^(southcotabato|cotabatosouth)$",
       osm = c("South Cotabato, Philippines", "South Cotabato Province, Philippines")),
  list(name = "North Cotabato", label = "North Cotabato",
       exp_lat = 7.0264, exp_lon = 125.0738,
       crop_file = "NORTH COTABATO_CROPS.xlsm",
       weather_file = "NORTH COTABAT0_WEATHER.csv",
       color = "#2A9D8F", gadm = "^(cotabato|northcotabato|cotabatonorth|cotabatodelnorte)$",
       osm = c("North Cotabato, Philippines", "Cotabato Province, Philippines",
               "Province of Cotabato, Philippines", "Cotabato, Soccsksargen, Philippines",
               "Cotabato, Philippines")),
  list(name = "Sarangani", label = "Sarangani",
       exp_lat = 6.1148, exp_lon = 125.3521,
       crop_file = "sarangani crop.xlsm",
       weather_file = "Saranggani weather.csv",
       color = "#6A3D9A", gadm = "^sarangani$",
       osm = c("Sarangani, Philippines", "Sarangani Province, Philippines")),
  list(name = "Sultan Kudarat", label = "Sultan Kudarat",
       exp_lat = 6.6396, exp_lon = 124.6023,
       crop_file = "Sultan_Kudarat_Crop.xlsx",
       weather_file = "Sultan_Kudarat_Weather.csv",
       color = "#B8860B", gadm = "^sultankudarat$",
       osm = c("Sultan Kudarat, Philippines", "Sultan Kudarat Province, Philippines"))
)

# OPTIONAL: if a province outline does not appear on the map, download a boundary
# file for it (.geojson / .shp / .gpkg) and list it here, e.g.
#   custom_boundaries <- list("North Cotabato" = "D:/.../Raw Data/north_cotabato.geojson")
custom_boundaries <- list()

# Run only some provinces while testing, e.g. c("Sarangani")
run_provinces <- c("South Cotabato", "North Cotabato", "Sarangani", "Sultan Kudarat")

data_start_year <- 1987      # first year of the files
end_year        <- 2025      # last year of actual data
horizon_yrs     <- 10
freq            <- 4
h_fc            <- horizon_yrs * freq
holdout_yrs     <- 2         # years kept aside to test the models (2024-2025)

# TRUE = fast model search (nearly identical results); FALSE = exhaustive, much slower
fast_mode <- TRUE
# FALSE = Plots pane (normal); TRUE = every graph opens in its own window
separate_windows <- FALSE
# TRUE = also build the interactive map at the end (needs internet; Viewer pane)
show_map <- TRUE

# Weather variables used as DIRECT drivers of the crops (ARIMAX).
# GWETPROF is ~identical to GWETROOT and PW is missing before 2001, so they are
# not used as drivers.
drivers <- c("GWETROOT", "PRECTOTCORR")
# Lag in quarters between weather and crop (0 = same quarter, 1 = weather one quarter earlier)
driver_lag  <- 0
max_lag     <- 4      # lags shown in the correlation graph
roll_window <- 20     # rolling correlation window (quarters)
recent_yrs  <- 10     # popup: "first 10 yrs" and "last 10 yrs"

crop_names <- c("Irrigated Palay", "Rainfed Palay", "White Corn", "Yellow Corn")
weather_labels <- c(GWETPROF    = "Profile soil wetness",
                    GWETROOT    = "Root-zone soil wetness",
                    PRECTOTCORR = "Precipitation (mm/day)",
                    PW          = "Precipitable water (cm)")
w_bounds <- list(GWETPROF = c(0, 1), GWETROOT = c(0, 1),
                 PRECTOTCORR = c(0, Inf), PW = c(0, Inf))

col_crop <- "#1F4E79"; col_fc <- "#D95F02"
col_w <- c(GWETPROF = "#2A9D8F", GWETROOT = "#264653",
           PRECTOTCORR = "#6A3D9A", PW = "#B8860B")

fut_dates <- seq(as.Date(sprintf("%d-01-01", end_year + 1)), by = "quarter",
                 length.out = h_fc)
fc_start  <- as.Date(sprintf("%d-01-01", end_year + 1))
months <- c("JAN","FEB","MAR","APR","MAY","JUN","JUL","AUG","SEP","OCT","NOV","DEC")

# ---- 2. Helper functions -----------------------------------------------------
fit_arima <- function(y, xreg = NULL) {      # ARIMA, or ARIMAX when xreg is given
  if (fast_mode) {
    auto.arima(y, xreg = xreg, seasonal = TRUE, ic = "aicc")
  } else {
    auto.arima(y, xreg = xreg, seasonal = TRUE, stepwise = FALSE,
               approximation = FALSE, ic = "aicc")
  }
}

find_file <- function(f) {
  # Finds the file BY NAME, searching sub-folders too. Ignores upper/lower case,
  # spaces vs underscores, and a hidden .csv extension.
  norm <- function(x) gsub("[ _]+", "_", tolower(trimws(x)))
  want <- norm(tools::file_path_sans_ext(f))

  look_in <- function(root) {
    if (!dir.exists(root)) return(character(0))
    all <- suppressWarnings(list.files(root, recursive = TRUE, full.names = TRUE))
    nm  <- basename(all)
    ok  <- tolower(tools::file_ext(nm)) %in% c("csv", "xls", "xlsx", "xlsm") &
           !startsWith(nm, "~$") &                      # skip Excel temp files
           norm(tools::file_path_sans_ext(nm)) == want
    all[ok]
  }
  pick <- function(hits, where) {
    if (length(hits) > 1) {                             # duplicates: take the newest
      hits <- hits[order(file.mtime(hits), decreasing = TRUE)]
      message("Several copies of '", f, "' found; using the newest:\n  ",
              paste(hits, collapse = "\n  "))
    }
    hits[1]
  }

  home <- Sys.getenv("USERPROFILE", unset = path.expand("~"))
  stage2 <- unique(c(getwd(), file.path(home, c("Desktop", "Documents", "Downloads"))))

  hits <- look_in(data_dir)
  if (length(hits)) return(pick(hits))
  for (r in stage2) { hits <- look_in(r); if (length(hits)) return(pick(hits)) }

  for (r in drive_roots) {
    if (!dir.exists(r)) next
    message("Searching ", r, " for '", f, "' (this can take a few minutes)...")
    hits <- look_in(r)
    if (length(hits)) return(pick(hits))
  }
  message("File not found anywhere: ", f, "\n  -> please select it.")
  file.choose()
}
shift <- function(x, L) if (L == 0) x else c(rep(NA_real_, L), head(x, -L))
zs    <- function(x, ref = x) (x - mean(ref, na.rm = TRUE)) / sd(ref, na.rm = TRUE)
ma4   <- function(x) as.numeric(stats::filter(x, rep(1 / 4, 4), sides = 1))

ts_at <- function(x, date1) {                # quarterly ts starting at date1
  ts(x, start = c(as.integer(format(date1, "%Y")),
                  (as.integer(format(date1, "%m")) - 1) %/% 3 + 1),
     frequency = freq)
}

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title = element_text(face = "bold"),
                  legend.position = "bottom",
                  strip.text = element_text(face = "bold")))
save_plot <- function(p) {                   # show only, no saving
  if (separate_windows) dev.new(width = 12, height = 8, noRStudioGD = TRUE)
  print(p)
}
vline_fc <- geom_vline(xintercept = fc_start, linetype = "dashed", colour = "grey40")

# =============================================================================
#  3. ANALYSE ONE PROVINCE (graphs A-E) - returns the numbers for the map popup
# =============================================================================
analyze_province <- function(p) {
  pn <- p$name
  ttl <- function(x) paste0(pn, ": ", x)
  cat("\n\n#################################################################\n")
  cat("#  ", toupper(pn), "\n")
  cat("#################################################################\n")

  ## ---- 3.1 Crops: wide Excel layout -> quarterly data ----------------------
  raw  <- read_excel(find_file(p$crop_file), sheet = 1, col_names = FALSE,
                     col_types = "text")
  qrow <- which(apply(raw, 1, function(r) any(grepl("^Quarter", r))))[1]
  q_cols <- which(grepl("^Quarter", unlist(raw[qrow, ])))
  col1 <- trimws(raw[[1]])
  rows <- sapply(crop_names, function(cn) which(col1 == cn)[1])
  if (anyNA(rows)) stop(pn, ": could not find all 4 crops in the crop file.")

  # SAFETY CHECK 1: the province named inside the crop file must be this province
  lab <- paste(unique(trimws(unlist(raw[rows, 2]))), collapse = " / ")
  if (!grepl(p$label, lab, ignore.case = TRUE))
    stop(pn, ": the crop file '", p$crop_file, "' is labelled '", lab,
         "' - this looks like the wrong file.")
  cat("Check OK - crop file says:", lab, "\n")

  vals <- suppressWarnings(
    matrix(as.numeric(as.matrix(raw[rows, q_cols])), nrow = length(rows)))
  for (i in seq_len(nrow(vals)))                       # fill any gaps
    if (anyNA(vals[i, ])) vals[i, ] <- as.numeric(na.interp(ts(vals[i, ], frequency = freq)))

  all_dates <- seq(as.Date(sprintf("%d-01-01", data_start_year)), by = "quarter",
                   length.out = ncol(vals))
  first_pos <- which(colSums(vals > 0, na.rm = TRUE) > 0)[1]  # skip leading zeros
  keep <- first_pos:ncol(vals)
  hist_dates <- all_dates[keep]
  n <- length(keep)
  first_year <- as.integer(format(hist_dates[1], "%Y"))

  crop_df <- data.frame(date = hist_dates)
  for (i in seq_along(crop_names)) crop_df[[crop_names[i]]] <- vals[i, keep]
  crops <- crop_names

  ## ---- 3.2 Weather: NASA POWER csv -> quarterly means ----------------------
  lines <- trimws(readLines(find_file(p$weather_file), warn = FALSE))
  loc_line <- grep("Latitude", lines, value = TRUE)[1]
  lat <- as.numeric(sub(".*Latitude\\s+([-0-9.]+)\\s+Longitude\\s+([-0-9.]+).*", "\\1", loc_line))
  lon <- as.numeric(sub(".*Latitude\\s+([-0-9.]+)\\s+Longitude\\s+([-0-9.]+).*", "\\2", loc_line))
  # SAFETY CHECK 2: the weather point must be where this province is
  if (is.na(lat) || is.na(lon) || abs(lat - p$exp_lat) > 0.05 || abs(lon - p$exp_lon) > 0.05)
    stop(pn, ": the weather file '", p$weather_file, "' is located at ", lat, ", ", lon,
         " but ", pn, " should be near ", p$exp_lat, ", ", p$exp_lon,
         " - this looks like the wrong file.")
  cat(sprintf("Check OK - weather file location: %.4f N, %.4f E\n", lat, lon))
  hdr <- grep("^PARAMETER,", lines)[1]
  w   <- read.csv(text = paste(lines[hdr:length(lines)], collapse = "\n"),
                  stringsAsFactors = FALSE)
  w[months] <- lapply(w[months], function(x) ifelse(x == -999, NA, x))   # -999 = missing

  wq <- w %>%
    dplyr::select(PARAMETER, YEAR, all_of(months)) %>%
    pivot_longer(all_of(months), names_to = "month", values_to = "value") %>%
    mutate(q = (match(month, months) - 1) %/% 3 + 1) %>%
    group_by(PARAMETER, YEAR, q) %>%
    summarise(value = mean(value), .groups = "drop") %>%
    pivot_wider(names_from = PARAMETER, values_from = value) %>%
    arrange(YEAR, q) %>%
    mutate(date = as.Date(sprintf("%d-%02d-01", YEAR, (q - 1) * 3 + 1))) %>%
    dplyr::select(-YEAR, -q)

  wvars <- intersect(names(weather_labels), names(wq))
  dat <- crop_df %>% left_join(wq, by = "date")
  stopifnot(nrow(dat) == n)

  cat(sprintf("Data: %d quarters, %s to %d.  Weather point: %.4f N, %.4f E\n",
              n, format(hist_dates[1], "%Y Q1"), end_year, lat, lon))
  miss <- sapply(wvars, function(v) sum(is.na(dat[[v]])))
  cat("Missing weather quarters:", paste(names(miss), miss, sep = "=", collapse = ", "), "\n")

  # =========================================================================
  #  PART A - TREND LINE GRAPHS
  # =========================================================================
  crop_long <- dat %>%
    pivot_longer(all_of(crops), names_to = "crop", values_to = "value") %>%
    mutate(crop = factor(crop, levels = crops))

  pA1 <- ggplot(crop_long, aes(date, value)) +
    geom_line(colour = col_crop, linewidth = 0.5) +
    geom_smooth(method = "loess", span = 0.3, se = FALSE, colour = "grey30",
                linewidth = 0.7, linetype = "dashed") +
    facet_wrap(~crop, scales = "free_y", ncol = 2) +
    scale_y_continuous(labels = label_comma()) +
    labs(title = ttl("trend of quarterly crop production"),
         subtitle = "Dashed line = LOESS trend", x = NULL, y = "Metric tons")
  save_plot(pA1)

  w_long <- dat %>%
    pivot_longer(all_of(wvars), names_to = "var", values_to = "value") %>%
    mutate(label = factor(weather_labels[var], levels = weather_labels[wvars]))

  pA2 <- ggplot(w_long, aes(date, value, colour = var)) +
    geom_line(linewidth = 0.5, na.rm = TRUE) +
    geom_smooth(method = "loess", span = 0.3, se = FALSE, colour = "grey30",
                linewidth = 0.7, linetype = "dashed", na.rm = TRUE) +
    facet_wrap(~label, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = col_w, guide = "none") +
    labs(title = ttl("trend of quarterly weather variables"),
         subtitle = "Dashed line = LOESS trend. Precipitable water has no data before 2001.",
         x = NULL, y = NULL)
  save_plot(pA2)

  # =========================================================================
  #  PART B - CROP vs WEATHER CORRELATION (this province only)
  # =========================================================================
  cor_one <- function(x, y, L) {
    xs <- shift(x, L); ok <- complete.cases(xs, y)
    if (sum(ok) < 10 || sd(xs[ok]) == 0 || sd(y[ok]) == 0)
      return(c(r = NA, p = NA, n = sum(ok)))
    ct <- cor.test(xs[ok], y[ok])
    c(r = unname(ct$estimate), p = ct$p.value, n = sum(ok))
  }

  cor_tbl <- do.call(rbind, lapply(crops, function(cn) {
    do.call(rbind, lapply(wvars, function(v) {
      do.call(rbind, lapply(0:max_lag, function(L) {
        res <- cor_one(dat[[v]], dat[[cn]], L)
        data.frame(crop = cn, weather = v, lag_quarters = L,
                   r = res["r"], p_value = res["p"], n_quarters = res["n"],
                   row.names = NULL)
      }))
    }))
  }))
  cor_tbl$direction <- ifelse(is.na(cor_tbl$r), NA,
                              ifelse(cor_tbl$r > 0, "direct (+)", "inverse (-)"))
  cor_tbl$significant_5pct <- cor_tbl$p_value < 0.05

  cat("\n======== ", pn, " - CORRELATION: same quarter (lag 0) ========\n", sep = "")
  print(cor_tbl %>% filter(lag_quarters == 0) %>%
          mutate(r = round(r, 3), p_value = round(p_value, 4)) %>%
          dplyr::select(crop, weather, r, p_value, direction, n_quarters),
        row.names = FALSE)

  best <- cor_tbl %>% filter(!is.na(r)) %>% group_by(crop, weather) %>%
    slice_max(abs(r), n = 1, with_ties = FALSE) %>% ungroup()
  cat("\n======== ", pn, " - STRONGEST CORRELATION PER PAIR (lags 0-", max_lag,
      ") ========\n", sep = "")
  print(best %>% mutate(r = round(r, 3), p_value = round(p_value, 4)) %>%
          dplyr::select(crop, weather, lag_quarters, r, p_value, direction),
        row.names = FALSE)

  # B1: z-score overlay of crop vs weather drivers
  ov_hist <- do.call(rbind, lapply(crops, function(cn) {
    rbind(
      data.frame(crop = cn, date = dat$date, series = "Crop production",
                 z = ma4(zs(dat[[cn]]))),
      do.call(rbind, lapply(drivers, function(v)
        data.frame(crop = cn, date = dat$date, series = weather_labels[v],
                   z = ma4(zs(dat[[v]])))))
    )
  }))
  ov_hist$crop <- factor(ov_hist$crop, levels = crops)
  cols_ov <- c("Crop production" = "black", setNames(col_w[drivers], weather_labels[drivers]))
  lw_ov   <- c("Crop production" = 0.9, setNames(rep(0.6, length(drivers)), weather_labels[drivers]))

  pB1 <- ggplot(ov_hist, aes(date, z, colour = series, linewidth = series)) +
    geom_hline(yintercept = 0, colour = "grey70") +
    geom_line(na.rm = TRUE) +
    facet_wrap(~crop, ncol = 2) +
    scale_colour_manual(values = cols_ov, name = NULL) +
    scale_linewidth_manual(values = lw_ov, name = NULL) +
    labs(title = ttl("crop production vs its weather drivers (standardised)"),
         subtitle = "z-score, 4-quarter moving average. Lines moving together = direct relation",
         x = NULL, y = "Standard deviations")
  save_plot(pB1)

  # B2: correlation by lag
  cor_plot_df <- cor_tbl %>% mutate(crop = factor(crop, levels = crops))
  pB2 <- ggplot(cor_plot_df, aes(lag_quarters, r, colour = weather, group = weather)) +
    geom_hline(yintercept = 0, colour = "grey60") +
    geom_line(linewidth = 0.8, na.rm = TRUE) +
    geom_point(aes(shape = significant_5pct), size = 2.6, na.rm = TRUE) +
    facet_wrap(~crop, ncol = 2) +
    scale_colour_manual(values = col_w, labels = weather_labels[wvars], name = NULL) +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1),
                       labels = c(`TRUE` = "p < 0.05", `FALSE` = "not significant"),
                       name = NULL, na.translate = FALSE) +
    scale_y_continuous(limits = c(-1, 1)) +
    labs(title = ttl("correlation between its weather and crop production, by lag"),
         subtitle = "r > 0 = direct relation, r < 0 = inverse. Lag k = weather k quarters earlier",
         x = "Lag (quarters)", y = "Pearson r")
  save_plot(pB2)

  # B3: rolling correlation
  roll_cor <- function(x, y, win = roll_window) {
    nn <- length(x); r <- rep(NA_real_, nn)
    if (nn < win) return(r)
    for (i in win:nn) {
      xi <- x[(i - win + 1):i]; yi <- y[(i - win + 1):i]; ok <- complete.cases(xi, yi)
      if (sum(ok) >= 12 && sd(xi[ok]) > 0 && sd(yi[ok]) > 0) r[i] <- cor(xi[ok], yi[ok])
    }
    r
  }
  roll_df <- do.call(rbind, lapply(crops, function(cn)
    do.call(rbind, lapply(wvars, function(v)
      data.frame(crop = cn, weather = v, date = dat$date,
                 r = roll_cor(dat[[v]], dat[[cn]])))))) %>%
    mutate(crop = factor(crop, levels = crops),
           label = factor(weather_labels[weather], levels = weather_labels[wvars]))
  pB3 <- ggplot(roll_df, aes(date, r, colour = weather)) +
    geom_hline(yintercept = 0, colour = "grey60") +
    geom_line(linewidth = 0.6, na.rm = TRUE) +
    facet_grid(crop ~ label) +
    scale_colour_manual(values = col_w, guide = "none") +
    scale_y_continuous(limits = c(-1, 1)) +
    labs(title = ttl(sprintf("rolling %d-year correlation, weather vs crops", roll_window / freq)),
         subtitle = "Shows whether the relationship is stable over time",
         x = NULL, y = "Pearson r")
  save_plot(pB3)

  # =========================================================================
  #  PART C - FORECAST: weather (ARIMA) -> crops (ARIMAX)
  # =========================================================================
  w_fc <- data.frame(date = fut_dates)
  w_models <- list()
  for (v in wvars) {
    first <- which(!is.na(dat[[v]]))[1]
    x   <- ts_at(dat[[v]][first:n], dat$date[first])
    fit <- fit_arima(x)
    f   <- as.numeric(forecast(fit, h = h_fc)$mean)
    w_fc[[v]] <- pmin(pmax(f, w_bounds[[v]][1]), w_bounds[[v]][2])
    w_models[[v]] <- as.character(fit)
  }
  cat("\n======== ", pn, " - WEATHER ARIMA MODELS ========\n", sep = "")
  print(data.frame(variable = names(w_models), model = unlist(w_models)), row.names = FALSE)

  pC1 <- bind_rows(
    dat %>% dplyr::select(date, all_of(wvars)) %>% mutate(type = "Actual"),
    w_fc %>% mutate(type = "Forecast")
  ) %>%
    pivot_longer(all_of(wvars), names_to = "var", values_to = "value") %>%
    mutate(label = factor(weather_labels[var], levels = weather_labels[wvars])) %>%
    ggplot(aes(date, value, colour = type)) +
    geom_line(linewidth = 0.5, na.rm = TRUE) + vline_fc +
    facet_wrap(~label, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = c(Actual = col_crop, Forecast = col_fc), name = NULL) +
    labs(title = ttl(sprintf("weather forecast %d-%d (seasonal ARIMA)",
                             end_year + 1, end_year + horizon_yrs)),
         x = NULL, y = NULL)
  save_plot(pC1)

  # ARIMAX: crop ~ standardised weather drivers + ARIMA errors
  d_mean <- sapply(drivers, function(v) mean(dat[[v]], na.rm = TRUE))
  d_sd   <- sapply(drivers, function(v) sd(dat[[v]],  na.rm = TRUE))
  z_hist <- sapply(drivers, function(v) (dat[[v]]  - d_mean[v]) / d_sd[v])
  z_fut  <- sapply(drivers, function(v) (w_fc[[v]] - d_mean[v]) / d_sd[v])
  z_full <- rbind(z_hist, z_fut)
  z_lag  <- apply(z_full, 2, shift, L = driver_lag)

  use_idx   <- (driver_lag + 1):n
  xr_train  <- z_lag[use_idx, , drop = FALSE]
  xr_future <- z_lag[(n + 1):(n + h_fc), , drop = FALSE]

  fc_list <- list(); coef_list <- list(); info_list <- list(); fitted_list <- list()
  for (cn in crops) {
    y <- ts_at(dat[[cn]][use_idx], dat$date[driver_lag + 1])

    fit_x <- fit_arima(y, xreg = xr_train)
    fit_0 <- fit_arima(y)
    fx <- forecast(fit_x, xreg = xr_future, h = h_fc, level = c(80, 95))
    f0 <- forecast(fit_0, h = h_fc, level = 95)

    fc_list[[cn]] <- data.frame(
      crop = cn, date = fut_dates,
      arimax = pmax(as.numeric(fx$mean), 0),
      lo80 = pmax(as.numeric(fx$lower[, 1]), 0), hi80 = as.numeric(fx$upper[, 1]),
      lo95 = pmax(as.numeric(fx$lower[, 2]), 0), hi95 = as.numeric(fx$upper[, 2]),
      arima_no_weather = pmax(as.numeric(f0$mean), 0))

    fitted_list[[cn]] <- data.frame(
      crop = cn, date = hist_dates[use_idx], actual = dat[[cn]][use_idx],
      fitted = pmax(as.numeric(fitted(fit_x)), 0))

    cf <- coef(fit_x); se <- setNames(sqrt(diag(fit_x$var.coef)), names(cf))
    dn <- names(cf)[names(cf) %in% drivers]
    coef_list[[cn]] <- data.frame(
      crop = cn, driver = dn, effect_MT_per_1SD = unname(cf[dn]),
      std_error = unname(se[dn]), z = unname(cf[dn] / se[dn]),
      significant_5pct = abs(cf[dn] / se[dn]) > 1.96,
      direction = ifelse(cf[dn] > 0, "direct (+)", "inverse (-)"), row.names = NULL)

    info_list[[cn]] <- data.frame(
      crop = cn, ARIMAX_model = as.character(fit_x),
      AICc_ARIMAX = fit_x$aicc, AICc_ARIMA_only = fit_0$aicc,
      weather_improves_fit = fit_x$aicc < fit_0$aicc)
  }
  fc_all   <- bind_rows(fc_list)
  coef_all <- bind_rows(coef_list)
  info_all <- bind_rows(info_list)
  fc_all$crop <- factor(fc_all$crop, levels = crops)

  cat("\n======== ", pn, " - ARIMAX MODELS (crop ~ own weather, lag = ", driver_lag,
      ") ========\n", sep = "")
  print(info_all, row.names = FALSE)
  cat("\n======== ", pn, " - WEATHER EFFECT ON CROPS (per +1 SD of weather) ========\n", sep = "")
  print(coef_all %>% mutate(across(where(is.numeric), ~ round(.x, 2))), row.names = FALSE)

  pC2 <- ggplot() +
    geom_ribbon(data = fc_all, aes(date, ymin = lo95, ymax = hi95), fill = col_fc, alpha = 0.15) +
    geom_ribbon(data = fc_all, aes(date, ymin = lo80, ymax = hi80), fill = col_fc, alpha = 0.25) +
    geom_line(data = crop_long, aes(date, value, colour = "Actual"), linewidth = 0.5) +
    geom_line(data = fc_all, aes(date, arima_no_weather, colour = "ARIMA (no weather)"),
              linewidth = 0.7, linetype = "dashed") +
    geom_line(data = fc_all, aes(date, arimax, colour = "ARIMAX (weather-driven)"),
              linewidth = 0.9) +
    vline_fc +
    facet_wrap(~crop, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = c("Actual" = col_crop,
                                   "ARIMAX (weather-driven)" = col_fc,
                                   "ARIMA (no weather)" = "grey35"), name = NULL) +
    scale_y_continuous(labels = label_comma()) +
    labs(title = ttl(sprintf("crop production forecast %d-%d", end_year + 1, end_year + horizon_yrs)),
         subtitle = "Bands = 80% / 95% interval of the ARIMAX model (conditional on the weather forecast)",
         x = NULL, y = "Metric tons")
  save_plot(pC2)

  # =========================================================================
  #  PART D - RELATIONSHIP + PREDICTION
  # =========================================================================
  fc_wide <- fc_all %>% dplyr::select(crop, date, arimax) %>%
    pivot_wider(names_from = crop, values_from = arimax)
  crop_full <- bind_rows(dat %>% dplyr::select(date, all_of(crops)), fc_wide) %>%
    mutate(type = rep(c("Actual", "Forecast"), c(n, h_fc)))
  w_full <- bind_rows(dat %>% dplyr::select(date, all_of(drivers)),
                      w_fc %>% dplyr::select(date, all_of(drivers)))

  ovD <- do.call(rbind, lapply(crops, function(cn) {
    rbind(
      data.frame(crop = cn, date = crop_full$date, series = "Crop production",
                 z = ma4(zs(crop_full[[cn]], ref = dat[[cn]]))),
      do.call(rbind, lapply(drivers, function(v)
        data.frame(crop = cn, date = w_full$date, series = weather_labels[v],
                   z = ma4(zs(w_full[[v]], ref = dat[[v]])))))
    )
  }))
  ovD$crop <- factor(ovD$crop, levels = crops)

  pD1 <- ggplot(ovD, aes(date, z, colour = series, linewidth = series)) +
    annotate("rect", xmin = fc_start, xmax = max(fut_dates), ymin = -Inf, ymax = Inf,
             fill = col_fc, alpha = 0.07) +
    geom_hline(yintercept = 0, colour = "grey70") +
    geom_line(na.rm = TRUE) + vline_fc +
    facet_wrap(~crop, ncol = 2) +
    scale_colour_manual(values = cols_ov, name = NULL) +
    scale_linewidth_manual(values = lw_ov, name = NULL) +
    labs(title = ttl("crop vs its weather: actual and predicted (standardised)"),
         subtitle = sprintf("Shaded = forecast %d-%d. Crop forecast from ARIMAX, weather from ARIMA",
                            end_year + 1, end_year + horizon_yrs),
         x = NULL, y = "Standard deviations (4-quarter moving average)")
  save_plot(pD1)

  pD2 <- crop_full %>%
    pivot_longer(all_of(crops), names_to = "crop", values_to = "value") %>%
    mutate(year = as.integer(format(date, "%Y")), crop = factor(crop, levels = crops)) %>%
    group_by(crop, year, type) %>% summarise(total = sum(value), .groups = "drop") %>%
    ggplot(aes(year, total, colour = type, group = interaction(crop, type))) +
    geom_line(linewidth = 0.8) + geom_point(size = 1.3) +
    geom_vline(xintercept = end_year + 0.5, linetype = "dashed", colour = "grey40") +
    facet_wrap(~crop, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = c(Actual = col_crop, Forecast = col_fc), name = NULL) +
    scale_y_continuous(labels = label_comma()) +
    labs(title = ttl("annual production, actual vs forecast (ARIMAX)"),
         x = NULL, y = "Metric tons per year")
  save_plot(pD2)

  # =========================================================================
  #  PART E - MODEL CHECK
  # =========================================================================
  fitted_all <- bind_rows(fitted_list)
  fitted_all$crop <- factor(fitted_all$crop, levels = crops)

  pE1 <- fitted_all %>%
    pivot_longer(c(actual, fitted), names_to = "series", values_to = "value") %>%
    mutate(series = recode(series, actual = "Actual", fitted = "ARIMAX fitted")) %>%
    ggplot(aes(date, value, colour = series, linetype = series)) +
    geom_line(linewidth = 0.55) +
    facet_wrap(~crop, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = c("Actual" = col_crop, "ARIMAX fitted" = col_fc), name = NULL) +
    scale_linetype_manual(values = c("Actual" = "solid", "ARIMAX fitted" = "dashed"), name = NULL) +
    scale_y_continuous(labels = label_comma()) +
    labs(title = ttl("actual vs model-fitted production (in-sample)"),
         x = NULL, y = "Metric tons")
  save_plot(pE1)

  h_ho       <- holdout_yrs * freq
  test_rows  <- (n - h_ho + 1):n
  train_rows <- use_idx[use_idx < n - h_ho + 1]

  ho_list <- list(); ho_metric <- list()
  for (cn in crops) {
    y_tr <- ts_at(dat[[cn]][train_rows], dat$date[driver_lag + 1])
    y_te <- dat[[cn]][test_rows]

    fx <- fit_arima(y_tr, xreg = z_lag[train_rows, , drop = FALSE])
    f0 <- fit_arima(y_tr)
    p_x <- pmax(as.numeric(forecast(fx, xreg = z_lag[test_rows, , drop = FALSE],
                                    h = h_ho)$mean), 0)
    p_0 <- pmax(as.numeric(forecast(f0, h = h_ho)$mean), 0)

    ho_list[[cn]] <- data.frame(crop = cn, date = hist_dates[test_rows], Actual = y_te,
                                `ARIMAX (weather)` = p_x, `ARIMA (no weather)` = p_0,
                                check.names = FALSE)
    mm <- function(pp) c(RMSE = sqrt(mean((y_te - pp)^2)), MAE = mean(abs(y_te - pp)),
                         sMAPE_pct = mean(200 * abs(y_te - pp) / (abs(y_te) + abs(pp)), na.rm = TRUE))
    ho_metric[[cn]] <- rbind(data.frame(crop = cn, model = "ARIMAX (weather)", t(mm(p_x))),
                             data.frame(crop = cn, model = "ARIMA (no weather)", t(mm(p_0))))
  }
  ho_all <- bind_rows(ho_list); ho_all$crop <- factor(ho_all$crop, levels = crops)

  cat(sprintf("\n======== %s - HOLD-OUT TEST: trained to %d, predicted %d-%d ========\n",
              pn, end_year - holdout_yrs, end_year - holdout_yrs + 1, end_year))
  print(bind_rows(ho_metric) %>% mutate(across(where(is.numeric), ~ round(.x, 1))),
        row.names = FALSE)
  cat("(lower RMSE / MAE / sMAPE = better)\n")

  pE2 <- ho_all %>%
    pivot_longer(-c(crop, date), names_to = "series", values_to = "value") %>%
    ggplot(aes(date, value, colour = series, linetype = series)) +
    geom_line(linewidth = 0.9) + geom_point(size = 1.8) +
    facet_wrap(~crop, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = c("Actual" = col_crop, "ARIMAX (weather)" = col_fc,
                                   "ARIMA (no weather)" = "grey35"), name = NULL) +
    scale_linetype_manual(values = c("Actual" = "solid", "ARIMAX (weather)" = "solid",
                                     "ARIMA (no weather)" = "dashed"), name = NULL) +
    scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
    scale_y_continuous(labels = label_comma()) +
    labs(title = ttl(sprintf("hold-out test, actual vs predicted, %d-%d",
                             end_year - holdout_yrs + 1, end_year)),
         subtitle = "Models trained only on earlier data", x = NULL, y = "Metric tons")
  save_plot(pE2)

  # =========================================================================
  #  Numbers for the map popup (this province only)
  # =========================================================================
  yr_all <- as.integer(format(dat$date, "%Y"))
  ann    <- sapply(crops, function(cn) tapply(dat[[cn]], yr_all, sum))   # years x crops
  yrs    <- as.integer(rownames(ann))
  early_y  <- head(yrs, recent_yrs)
  recent_y <- tail(yrs, recent_yrs)

  crop_tbl <- data.frame(
    crop     = crops,
    early    = colMeans(ann[as.character(early_y),  , drop = FALSE]),
    recent   = colMeans(ann[as.character(recent_y), , drop = FALSE]),
    forecast = sapply(crops, function(cn) sum(fc_all$arimax[fc_all$crop == cn]) / horizon_yrs),
    row.names = NULL)
  crop_tbl$change_pct <- 100 * (crop_tbl$forecast / crop_tbl$recent - 1)

  qn <- recent_yrs * freq
  w_tbl <- do.call(rbind, lapply(wvars, function(v) {
    x <- dat[[v]][!is.na(dat[[v]])]
    data.frame(label = weather_labels[[v]], early = mean(head(x, qn)),
               recent = mean(tail(x, qn)), forecast = mean(w_fc[[v]]))
  }))
  w_tbl$change_pct <- 100 * (w_tbl$forecast / w_tbl$recent - 1)

  list(name = pn, color = p$color, lat = lat, lon = lon,
       crop_tbl = crop_tbl, w_tbl = w_tbl,
       early_lab  = sprintf("%d-%d", min(early_y),  max(early_y)),
       recent_lab = sprintf("%d-%d", min(recent_y), max(recent_y)),
       fc_lab     = sprintf("%d-%d", end_year + 1, end_year + horizon_yrs),
       data_note  = if (first_year > data_start_year)
         sprintf("Crop records for this province start in %d (earlier zeros are treated as no data).",
                 first_year) else NULL)
}

# =============================================================================
#  4. RUN EVERY PROVINCE
# =============================================================================
todo    <- Filter(function(p) p$name %in% run_provinces, provinces)
results <- list()
for (p in todo) results[[p$name]] <- analyze_province(p)

# =============================================================================
#  5. INTERACTIVE MAP - 4 clickable provinces (Viewer pane, needs internet)
# =============================================================================
if (show_map && length(results)) {

  cat("\n\nBuilding the map...\n")
  map_pkgs <- c("leaflet", "sf", "geodata", "htmltools")
  to_inst  <- map_pkgs[!map_pkgs %in% rownames(installed.packages())]
  if (length(to_inst)) install.packages(to_inst)
  invisible(lapply(map_pkgs, library, character.only = TRUE))

  fmt   <- function(x) format(round(x), big.mark = ",", scientific = FALSE)
  arrow <- function(pct) ifelse(pct >= 0,
    sprintf("<span style='color:#1a7f37'>&#9650; %+.0f%%</span>", pct),
    sprintf("<span style='color:#c62828'>&#9660; %+.0f%%</span>", pct))

  make_popup <- function(r) {
    crop_rows_html <- paste0(sprintf(
      "<tr><td>%s</td><td style='text-align:right'>%s</td><td style='text-align:right'>%s</td><td style='text-align:right'><b>%s</b></td><td style='text-align:right'>%s</td></tr>",
      r$crop_tbl$crop, fmt(r$crop_tbl$early), fmt(r$crop_tbl$recent),
      fmt(r$crop_tbl$forecast), arrow(r$crop_tbl$change_pct)), collapse = "")
    w_rows_html <- paste0(sprintf(
      "<tr><td>%s</td><td style='text-align:right'>%.2f</td><td style='text-align:right'>%.2f</td><td style='text-align:right'><b>%.2f</b></td><td style='text-align:right'>%s</td></tr>",
      r$w_tbl$label, r$w_tbl$early, r$w_tbl$recent, r$w_tbl$forecast,
      arrow(r$w_tbl$change_pct)), collapse = "")
    note <- if (!is.null(r$data_note))
      sprintf("<div style='color:#a15c00;margin:4px 0'>%s</div>", r$data_note) else ""

    sprintf("
<div style='font-family:Arial,sans-serif;font-size:12px;min-width:430px'>
<h3 style='margin:0 0 4px 0'>%s</h3>
<div style='color:#555;margin-bottom:6px'>Weather grid point: %.4f&deg;N, %.4f&deg;E</div>%s
<b>Average annual crop production (metric tons)</b>
<table style='width:100%%;border-collapse:collapse;margin:4px 0 10px 0' border='0' cellpadding='3'>
<tr style='border-bottom:1px solid #999'><th style='text-align:left'>Crop</th><th>%s</th><th>%s</th><th>Forecast %s</th><th>vs recent</th></tr>
%s
</table>
<b>Average annual weather</b>
<table style='width:100%%;border-collapse:collapse;margin-top:4px' border='0' cellpadding='3'>
<tr style='border-bottom:1px solid #999'><th style='text-align:left'>Variable</th><th>First 10 yrs</th><th>%s</th><th>Forecast %s</th><th>vs recent</th></tr>
%s
</table>
<div style='color:#777;margin-top:6px'>Crop forecast = ARIMAX (weather-driven); weather forecast = seasonal ARIMA. Precipitable water starts in 2001.</div>
</div>",
      r$name, r$lat, r$lon, note, r$early_lab, r$recent_lab, r$fc_lab, crop_rows_html,
      r$recent_lab, r$fc_lab, w_rows_html)
  }

  ## Province boundaries: GADM first, OpenStreetMap as backup
  all_sf <- tryCatch({
    sf::st_as_sf(geodata::gadm("PHL", level = 2, path = tempdir()))
  }, error = function(e) {
    message("GADM boundaries unavailable (", conditionMessage(e), "); trying OpenStreetMap.")
    NULL
  })

  norm_nm <- function(x) gsub("[^a-z]", "", tolower(x))      # "North Cotabato" -> "northcotabato"

  # A boundary is accepted only if it is centred near the province's weather point
  # AND is province-sized (rejects tiny city polygons such as Kidapawan or Cotabato City).
  near_point <- function(sfobj, lat, lon, max_deg = 1.5) {
    bb <- sf::st_bbox(sfobj)
    w <- bb[["xmax"]] - bb[["xmin"]]; h <- bb[["ymax"]] - bb[["ymin"]]
    abs((bb[["ymin"]] + bb[["ymax"]]) / 2 - lat) < max_deg &&
      abs((bb[["xmin"]] + bb[["xmax"]]) / 2 - lon) < max_deg &&
      w > 0.5 && h > 0.5 && w < 3 && h < 3
  }

  get_osm <- function(query, lat, lon) {
    Sys.sleep(1)                                   # be polite to the free service
    url <- paste0("https://nominatim.openstreetmap.org/search?q=",
                  utils::URLencode(query, reserved = TRUE),
                  "&format=geojson&polygon_geojson=1&limit=40")
    tmp <- tempfile(fileext = ".geojson")
    utils::download.file(url, tmp, quiet = TRUE, mode = "wb",
                         headers = c("User-Agent" = "R-region-crop-weather-map"))
    x <- sf::st_read(tmp, quiet = TRUE)
    x <- x[sf::st_geometry_type(x) %in% c("POLYGON", "MULTIPOLYGON"), ]
    if (nrow(x) == 0) stop("no polygon returned")
    x <- sf::st_transform(x, 4326)
    ok <- vapply(seq_len(nrow(x)), function(i) near_point(x[i, ], lat, lon), logical(1))
    if (!any(ok)) stop("no polygon near the province")
    x[which(ok)[1], ]
  }

  get_boundary <- function(p, lat, lon) {
    b <- NULL
    cf <- custom_boundaries[[p$name]]
    if (!is.null(cf) && file.exists(cf)) {
      b <- tryCatch(sf::st_transform(sf::st_read(cf, quiet = TRUE), 4326),
                    error = function(e) { message("Could not read ", cf); NULL })
      if (!is.null(b)) { message("Boundary for ", p$name, ": your file"); return(b) }
    }
    if (!is.null(all_sf)) {
      nm  <- norm_nm(all_sf$NAME_2)
      hit <- grepl(p$gadm, nm)
      if ("VARNAME_2" %in% names(all_sf)) {          # alternative names, e.g. "A|B"
        alt <- vapply(strsplit(as.character(all_sf$VARNAME_2), "\\|"),
                      function(z) any(grepl(p$gadm, norm_nm(z))), logical(1))
        hit <- hit | alt
      }
      cand <- all_sf[hit, ]
      if (nrow(cand) > 0) {
        cand <- sf::st_transform(cand, 4326)
        if (near_point(cand, lat, lon)) { b <- cand; message("Boundary for ", p$name, ": GADM") }
      }
      if (is.null(b)) {
        near <- grep(substr(norm_nm(p$name), 1, 6), nm, value = FALSE)
        message("GADM has no match for ", p$name, ". Similar names: ",
                paste(unique(all_sf$NAME_2[near]), collapse = ", "))
      }
    }
    if (is.null(b)) {
      for (q in p$osm) {
        b <- tryCatch(get_osm(q, lat, lon), error = function(e) NULL)
        if (!is.null(b)) { message("Boundary for ", p$name, ": OpenStreetMap (", q, ")"); break }
      }
    }
    if (is.null(b)) message("No boundary found for ", p$name, "; showing its marker only.")
    b
  }

  mp <- leaflet() %>%
    addProviderTiles(providers$OpenStreetMap,      group = "Street map") %>%
    addProviderTiles(providers$Esri.WorldStreetMap, group = "Street map (Esri)") %>%
    addProviderTiles(providers$Esri.WorldImagery,   group = "Satellite")

  has_poly <- FALSE
  for (p in todo) {
    r <- results[[p$name]]
    popup <- make_popup(r)
    b <- get_boundary(p, r$lat, r$lon)
    if (!is.null(b)) {
      has_poly <- TRUE
      mp <- mp %>% addPolygons(data = b, group = "Province boundaries",
                               color = r$color, weight = 2.5, fillColor = r$color,
                               fillOpacity = 0.18, label = r$name, popup = popup,
                               popupOptions = popupOptions(maxWidth = 560),
                               highlightOptions = highlightOptions(weight = 4, fillOpacity = 0.3))
    }
    mp <- mp %>%
      addRectangles(lng1 = r$lon - 0.3125, lat1 = r$lat - 0.25,
                    lng2 = r$lon + 0.3125, lat2 = r$lat + 0.25,
                    group = "Weather grid cells (NASA POWER)",
                    color = r$color, weight = 1.5, dashArray = "6", fillOpacity = 0.03,
                    label = paste(r$name, "weather grid cell")) %>%
      addCircleMarkers(lng = r$lon, lat = r$lat, radius = 10, color = "white",
                       weight = 2, fillColor = r$color, fillOpacity = 1,
                       group = "Province markers (click)",
                       label = r$name,
                       labelOptions = labelOptions(noHide = TRUE, direction = "top",
                                                   offset = c(0, -8)),
                       popup = popup, popupOptions = popupOptions(maxWidth = 560))
  }

  lats <- sapply(results, `[[`, "lat"); lons <- sapply(results, `[[`, "lon")
  legend_html <- paste0(
    "<div style='background:white;padding:6px 10px;border-radius:4px;font-family:Arial'>",
    "<b>Click a province for crops &amp; weather</b><br>",
    paste(sprintf("<span style='color:%s'>&#9632;</span> %s",
                  sapply(results, `[[`, "color"), names(results)), collapse = "<br>"),
    "</div>")

  mp <- mp %>%
    fitBounds(min(lons) - 0.6, min(lats) - 0.5, max(lons) + 0.6, max(lats) + 0.5) %>%
    addLayersControl(
      baseGroups    = c("Street map", "Street map (Esri)", "Satellite"),
      overlayGroups = c(if (has_poly) "Province boundaries",
                        "Weather grid cells (NASA POWER)", "Province markers (click)"),
      options = layersControlOptions(collapsed = FALSE)) %>%
    addScaleBar(position = "bottomleft") %>%
    addControl(html = HTML(legend_html), position = "topright")

  print(mp)    # opens in the RStudio Viewer pane (interactive R)

  # When R is run without a viewer (VS Code "Run Code" button, Rscript), print()
  # cannot show the map. Then save it as an HTML file and open it in the browser.
  if (!interactive()) {
    map_file <- file.path(getwd(), "Cotabato_Region_Map.html")
    htmlwidgets::saveWidget(mp, map_file, selfcontained = FALSE)
    utils::browseURL(map_file)
    cat("Map saved and opened in your browser:", map_file, "\n")
  }
  cat("Map is in the VIEWER pane. Click a province or its marker for the summary.\n")
}

cat("\nDone! Graphs are in the Plots pane (use the arrows); the map is in the Viewer pane.\n")