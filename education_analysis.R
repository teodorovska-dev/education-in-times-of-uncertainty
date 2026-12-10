# EDUCATION IN TIMES OF UNCERTAINTY
# Time Series Analysis of Educational Interest in Ukraine


# Stage 1: Data Preparation & Quality Audit

# 1. Load required packages
packages <- c(
  "readr",
  "dplyr",
  "tidyr",
  "ggplot2",
  "scales",
  "lubridate",
  "forecast",
  "patchwork"
)

missing_packages <- packages[
  !vapply(
    packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  install.packages(missing_packages)
}

invisible(
  lapply(
    packages,
    library,
    character.only = TRUE
  )
)


# 2. Configure project directories
directories <- c(
  "data/raw",
  "data/processed",
  "outputs/figures",
  "outputs/tables",
  "outputs/forecasts"
)

for (directory in directories) {
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# 3. Import the original Google Trends dataset
input_file <- "data/raw/education_trends.csv"

if (!file.exists(input_file)) {
  stop("Input dataset not found: ", input_file)
}

raw_data <- read_csv(
  file = input_file,
  skip = 2,
  locale = locale(encoding = "UTF-8"),
  col_types = cols(
    .default = col_double(),
    `Місяць` = col_character()
  ),
  show_col_types = FALSE
)

stopifnot(nrow(problems(raw_data)) == 0L)

cat("\n=== RAW DATASET ===\n")

cat("Rows:", nrow(raw_data), "\n")
cat("Columns:", ncol(raw_data), "\n\n")

print(head(raw_data))
print(names(raw_data))

# 4. Standardize column names and data types
education <- raw_data %>%
  rename(
    date = `Місяць`,
    masters = `магістратура: (Україна)`,
    phd = `аспірантура: (Україна)`,
    internships = `стажування: (Україна)`,
    professional_development =
      `курси підвищення кваліфікації: (Україна)`,
    erasmus = `Erasmus: (Україна)`
  ) %>%
  mutate(
    date = as.Date(paste0(date, "-01"))
  ) %>%
  arrange(date)

series_names <- c(
  "masters",
  "phd",
  "internships",
  "professional_development",
  "erasmus"
)

series_labels <- c(
  masters = "Master's Degree",
  phd = "PhD Studies",
  internships = "Internships",
  professional_development =
    "Professional Development",
  erasmus = "Erasmus"
)

cat("\n=== STANDARDIZED DATA ===\n")

print(head(education))
str(education)

# 5. Validate time series consistency
stopifnot(
  ncol(education) == 6L,
  nrow(education) > 0L,
  !anyNA(education$date)
)

expected_dates <- seq.Date(
  from = min(education$date),
  to = max(education$date),
  by = "month"
)

missing_dates <- setdiff(
  expected_dates,
  education$date
)

duplicate_dates <- sum(
  duplicated(education$date)
)

interest_matrix <- as.matrix(
  education[series_names]
)

missing_values <- sum(
  is.na(interest_matrix)
)

zero_values <- sum(
  interest_matrix == 0,
  na.rm = TRUE
)

invalid_values <- sum(
  !is.na(interest_matrix) &
    (
      !is.finite(interest_matrix) |
        interest_matrix < 0 |
        interest_matrix > 100
    )
)

regular_series <- identical(
  education$date,
  expected_dates
)

cat("\n=== DATA QUALITY AUDIT ===\n")

cat(
  "Start date:",
  format(min(education$date), "%Y-%m"),
  "\n"
)

cat(
  "End date:",
  format(max(education$date), "%Y-%m"),
  "\n"
)

cat("Monthly observations:", nrow(education), "\n")
cat("Time series:", length(series_names), "\n")
cat("Total index values:", length(interest_matrix), "\n")

cat("Missing months:", length(missing_dates), "\n")
cat("Duplicate dates:", duplicate_dates, "\n")
cat("Missing values:", missing_values, "\n")
cat("Zero values:", zero_values, "\n")
cat("Invalid values:", invalid_values, "\n")
cat("Regular monthly series:", regular_series, "\n")

stopifnot(
  length(missing_dates) == 0L,
  duplicate_dates == 0L,
  missing_values == 0L,
  invalid_values == 0L,
  regular_series
)

# 6. Transform the dataset into long format
education_long <- education %>%
  pivot_longer(
    cols = all_of(series_names),
    names_to = "series",
    values_to = "interest"
  ) %>%
  mutate(
    series = factor(
      series,
      levels = series_names
    ),
    series_label = factor(
      series_labels[as.character(series)],
      levels = unname(series_labels)
    ),
    year = year(date),
    month = month(date),
    month_name = factor(
      month.abb[month],
      levels = month.abb,
      ordered = TRUE
    ),
    quarter = quarter(date)
  ) %>%
  arrange(date, series)

stopifnot(
  nrow(education_long) ==
    nrow(education) * length(series_names)
)

cat("\n=== LONG FORMAT ===\n")

cat("Rows:", nrow(education_long), "\n")
cat("Columns:", ncol(education_long), "\n\n")

print(head(education_long, 10))

# 7. Calculate descriptive statistics for each series
series_summary <- education_long %>%
  group_by(series, series_label) %>%
  summarise(
    observations = n(),
    missing = sum(is.na(interest)),
    zeros = sum(interest == 0, na.rm = TRUE),
    
    minimum = min(interest),
    maximum = max(interest),
    
    mean = mean(interest),
    median = median(interest),
    sd = sd(interest),
    iqr = IQR(interest),
    
    cv_percent = if (mean > 0) {
      100 * sd / mean
    } else {
      NA_real_
    },
    
    peak_date = date[which.max(interest)],
    
    .groups = "drop"
  )

cat("\n=== SERIES SUMMARY ===\n")

print(
  series_summary %>%
    mutate(
      across(
        c(mean, median, sd, iqr, cv_percent),
        ~ round(.x, 2)
      )
    ),
  width = Inf
)

# 8. Inspect zero-valued observations
zero_observations <- education_long %>%
  filter(interest == 0) %>%
  select(
    date,
    series,
    series_label,
    interest
  )

cat("\n=== ZERO-VALUED OBSERVATIONS ===\n")

print(zero_observations)

# 9. Create regular monthly time series objects
start_year <- year(min(education$date))
start_month <- month(min(education$date))

education_ts <- setNames(
  lapply(
    series_names,
    function(series_name) {
      ts(
        education[[series_name]],
        start = c(start_year, start_month),
        frequency = 12
      )
    }
  ),
  series_names
)

cat("\n=== TIME SERIES OBJECTS ===\n")

for (series_name in names(education_ts)) {
  
  current_ts <- education_ts[[series_name]]
  
  cat(
    "\nSeries:",
    series_labels[[series_name]],
    "\n"
  )
  
  cat("Start:", start(current_ts), "\n")
  cat("End:", end(current_ts), "\n")
  cat("Frequency:", frequency(current_ts), "\n")
  cat("Observations:", length(current_ts), "\n")
}

# 10. Save processed datasets and audit results
write_csv(
  education,
  "data/processed/education_wide.csv"
)

write_csv(
  education_long,
  "data/processed/education_long.csv"
)

write_csv(
  series_summary,
  "outputs/tables/01_series_summary.csv"
)

write_csv(
  zero_observations,
  "outputs/tables/01_zero_observations.csv"
)

saveRDS(
  education_ts,
  "data/processed/education_time_series.rds"
)

cat("\n=== STAGE 1 COMPLETED ===\n")

cat("Processed datasets saved successfully.\n")
cat("Time series objects created successfully.\n")
cat("Data quality checks passed.\n")


# Stage 2: Visual Identity & Long-Term Evolution
# Graph 01: Five Paths. Different Futures.

# 1. Load visualization packages

viz_packages <- c(
  "ggplot2", "dplyr", "tidyr", "readr",
  "patchwork", "showtext", "sysfonts"
)

missing_viz_packages <- viz_packages[
  !vapply(
    viz_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_viz_packages) > 0L) {
  install.packages(missing_viz_packages)
}

invisible(
  lapply(
    viz_packages,
    library,
    character.only = TRUE
  )
)

# 2. Load and validate the prepared dataset

education_plot <- read_csv(
  "data/processed/education_wide.csv",
  col_types = cols(
    date = col_date(),
    .default = col_double()
  ),
  show_col_types = FALSE
)

stopifnot(
  nrow(education_plot) == 155L,
  inherits(education_plot$date, "Date"),
  !anyNA(education_plot),
  
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  )
)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# 3. Define the electric color palette

COLORS <- c(
  background = "#08090D",
  panel      = "#11131A",
  grid       = "#292C36",
  text       = "#F4F5F8",
  secondary  = "#A4A7B5",
  muted      = "#828899",
  event      = "#777D8D",
  positive   = "#B6FF40",
  negative   = "#FF408E"
)

series_palette <- c(
  masters                  = "#00D9FF",
  phd                      = "#B18CFF",
  internships              = "#B6FF40",
  professional_development = "#FFB020",
  erasmus                  = "#FF408E"
)

series_names <- names(series_palette)

series_labels <- c(
  masters                  = "Master's Degree",
  phd                      = "PhD Studies",
  internships              = "Internships",
  professional_development = "Professional Development",
  erasmus                  = "Erasmus"
)

stopifnot(
  all(series_names %in% names(education_plot))
)

# 4. Register the project typography

register_google_font <- function(name, alias, fallback) {
  
  if (alias %in% sysfonts::font_families()) {
    return(alias)
  }
  
  tryCatch(
    {
      sysfonts::font_add_google(
        name = name,
        family = alias
      )
      
      alias
    },
    
    error = function(e) {
      
      message(
        "Font unavailable: ",
        name,
        ". Using ",
        fallback,
        "."
      )
      
      fallback
    }
  )
}

FONT <- list(
  heading = register_google_font(
    "Space Grotesk",
    "space_grotesk",
    "sans"
  ),
  
  body = register_google_font(
    "Manrope",
    "manrope",
    "sans"
  ),
  
  mono = register_google_font(
    "IBM Plex Mono",
    "ibm_plex_mono",
    "mono"
  )
)

showtext_auto(enable = TRUE)
showtext_opts(dpi = 96)

cat("\n=== RESEARCH TYPOGRAPHY ===\n")

print(FONT)

# 5. Define the reusable dark editorial theme

theme_research <- function(base_size = 11) {
  
  theme_minimal(
    base_size = base_size,
    base_family = FONT$body
  ) +
    
    theme(
      
      plot.background = element_rect(
        fill = COLORS[["background"]],
        color = NA
      ),
      
      panel.background = element_rect(
        fill = COLORS[["background"]],
        color = NA
      ),
      
      text = element_text(
        family = FONT$body,
        color = COLORS[["text"]]
      ),
      
      plot.title = element_text(
        family = FONT$heading,
        face = "bold",
        size = 28,
        color = COLORS[["text"]],
        lineheight = 0.95,
        margin = margin(b = 8)
      ),
      
      plot.subtitle = element_text(
        family = FONT$body,
        size = 10.5,
        color = COLORS[["secondary"]],
        lineheight = 1.25,
        margin = margin(b = 12)
      ),
      
      plot.caption = element_text(
        family = FONT$mono,
        size = 7.5,
        color = COLORS[["muted"]],
        hjust = 0,
        lineheight = 1.4,
        margin = margin(t = 12)
      ),
      
      axis.title = element_blank(),
      
      axis.text = element_text(
        family = FONT$mono,
        size = 8,
        color = COLORS[["secondary"]]
      ),
      
      axis.text.x = element_text(
        margin = margin(t = 6)
      ),
      
      axis.text.y = element_text(
        margin = margin(r = 7)
      ),
      
      axis.ticks = element_blank(),
      axis.line = element_blank(),
      
      panel.grid.major.y = element_line(
        color = COLORS[["grid"]],
        linewidth = 0.35
      ),
      
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      
      legend.position = "none",
      
      plot.title.position = "plot",
      plot.caption.position = "plot",
      
      plot.margin = margin(
        t = 8,
        r = 15,
        b = 8,
        l = 15
      )
    )
}

# 6. Define the reusable export function

save_research_plot <- function(
    plot,
    filename,
    width = 7.2,
    height = 12.8,
    dpi = 300
) {
  
  showtext_opts(dpi = dpi)
  
  on.exit(
    showtext_opts(dpi = 96),
    add = TRUE
  )
  
  output_path <- file.path(
    "outputs/figures",
    filename
  )
  
  ggsave(
    filename = output_path,
    plot = plot,
    device = "png",
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    bg = COLORS[["background"]]
  )
  
  message(
    "Figure saved: ",
    output_path
  )
  
  invisible(output_path)
}

# 7. Prepare the time series for visualization

graph01_data <- education_plot %>%
  
  pivot_longer(
    cols = all_of(series_names),
    names_to = "series",
    values_to = "interest"
  ) %>%
  
  mutate(
    series = factor(
      series,
      levels = series_names
    ),
    
    series_label = factor(
      series_labels[as.character(series)],
      levels = unname(series_labels)
    )
  ) %>%
  
  arrange(series, date)

stopifnot(
  nrow(graph01_data) ==
    nrow(education_plot) * length(series_names),
  
  all(
    is.finite(graph01_data$interest)
  ),
  
  all(
    graph01_data$interest >= 0 &
      graph01_data$interest <= 100
  )
)

# 8. Identify the first historical maximum of each series

graph01_peaks <- graph01_data %>%
  
  group_by(series, series_label) %>%
  
  arrange(
    date,
    .by_group = TRUE
  ) %>%
  
  slice_max(
    order_by = interest,
    n = 1,
    with_ties = FALSE
  ) %>%
  
  ungroup() %>%
  
  mutate(
    peak_month = paste(
      month.abb[
        as.integer(format(date, "%m"))
      ],
      format(date, "%Y")
    )
  )

stopifnot(
  nrow(graph01_peaks) ==
    length(series_names)
)

cat("\n=== GRAPH 01: HISTORICAL PEAKS ===\n")

print(
  graph01_peaks %>%
    select(
      series_label,
      date,
      interest
    ),
  width = Inf
)

# 9. Define the shared timeline and event markers

graph01_start <- min(graph01_data$date)

graph01_end <- max(graph01_data$date)

graph01_xlim <- c(
  graph01_start - 10,
  graph01_end + 30
)

graph01_xbreaks <- seq.Date(
  from = as.Date("2014-01-01"),
  to = as.Date("2026-01-01"),
  by = "2 years"
)

pandemic_date <- as.Date("2020-03-01")

invasion_date <- as.Date("2022-02-01")

historical_events <- tibble(
  date = c(
    pandemic_date,
    invasion_date
  ),
  
  event = c(
    "COVID-19 pandemic",
    "Full-scale invasion"
  ),
  
  date_label = c(
    "MAR 2020",
    "FEB 2022"
  ),
  
  line_type = c(
    "dotted",
    "dashed"
  )
)

# 10. Create the compact historical event legend

graph01_event_legend <- ggplot() +
  
  annotate(
    "segment",
    
    x = 0.005,
    xend = 0.065,
    
    y = 0.5,
    yend = 0.5,
    
    color = COLORS[["secondary"]],
    linewidth = 0.65,
    linetype = "dotted"
  ) +
  
  annotate(
    "text",
    
    x = 0.080,
    y = 0.5,
    
    label = "MAR 2020 - COVID-19 pandemic",
    
    family = FONT$body,
    size = 2.9,
    
    color = COLORS[["secondary"]],
    
    hjust = 0
  ) +
  
  annotate(
    "segment",
    
    x = 0.505,
    xend = 0.565,
    
    y = 0.5,
    yend = 0.5,
    
    color = COLORS[["secondary"]],
    
    linewidth = 0.65,
    
    linetype = "dashed"
  ) +
  
  annotate(
    "text",
    
    x = 0.580,
    y = 0.5,
    
    label = "FEB 2022 - Full-scale invasion",
    
    family = FONT$body,
    
    size = 2.9,
    
    color = COLORS[["secondary"]],
    
    hjust = 0
  ) +
  
  scale_x_continuous(
    limits = c(0, 1),
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    expand = expansion(mult = 0)
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    
    panel.background = element_blank(),
    
    panel.border = element_blank(),
    
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 2,
      l = 15
    )
  )

# 11. Build an individual time series panel

create_series_panel <- function(
    series_id,
    panel_number,
    show_x_axis = FALSE
) {
  
  panel_data <- graph01_data %>%
    filter(series == series_id)
  
  peak_data <- graph01_peaks %>%
    filter(series == series_id)
  
  accent <- series_palette[[series_id]]
  
  panel_label <- series_labels[[series_id]]
  
  y_breaks <- pretty(
    c(
      0,
      max(panel_data$interest)
    ),
    n = 4
  )
  
  y_breaks <- y_breaks[
    y_breaks >= 0
  ]
  
  y_upper <- max(
    y_breaks,
    panel_data$interest
  )
  
  peak_label <- paste0(
    "PEAK ",
    peak_data$interest,
    "  /  ",
    toupper(peak_data$peak_month)
  )
  
  panel_title <- sprintf(
    "%02d  /  %s",
    panel_number,
    toupper(panel_label)
  )
  
  p <- ggplot(
    panel_data,
    
    aes(
      x = date,
      y = interest
    )
  ) +
    
    geom_area(
      fill = accent,
      alpha = 0.045
    ) +
    
    geom_vline(
      data = historical_events,
      
      aes(
        xintercept = date,
        linetype = line_type
      ),
      
      color = COLORS[["event"]],
      
      linewidth = 0.5,
      
      alpha = 0.85,
      
      show.legend = FALSE
    ) +
    
    scale_linetype_identity() +
    
    geom_line(
      color = accent,
      
      linewidth = 0.8,
      
      lineend = "round",
      
      linejoin = "round"
    ) +
    
    geom_point(
      data = peak_data,
      
      color = accent,
      
      size = 5,
      
      alpha = 0.15
    ) +
    
    geom_point(
      data = peak_data,
      
      shape = 21,
      
      fill = accent,
      
      color = COLORS[["background"]],
      
      size = 3.1,
      
      stroke = 0.65
    ) +
    
    scale_x_date(
      limits = graph01_xlim,
      
      breaks = graph01_xbreaks,
      
      date_labels = "%Y",
      
      expand = expansion(mult = 0)
    ) +
    
    scale_y_continuous(
      limits = c(
        0,
        y_upper
      ),
      
      breaks = y_breaks,
      
      expand = expansion(
        mult = c(0, 0.08)
      )
    ) +
    
    labs(
      title = panel_title,
      subtitle = peak_label
    ) +
    
    theme_research() +
    
    theme(
      
      plot.title = element_text(
        family = FONT$heading,
        
        face = "bold",
        
        size = 13,
        
        color = accent,
        
        margin = margin(b = 3)
      ),
      
      plot.subtitle = element_text(
        family = FONT$mono,
        
        size = 8,
        
        color = COLORS[["secondary"]],
        
        margin = margin(b = 7)
      ),
      
      panel.grid.major.y = element_line(
        color = COLORS[["grid"]],
        
        linewidth = 0.35
      ),
      
      plot.margin = margin(
        t = 10,
        
        r = 15,
        
        b = 12,
        
        l = 15
      )
    )
  
  if (!show_x_axis) {
    
    p <- p +
      
      theme(
        axis.text.x = element_blank(),
        
        axis.ticks.x = element_blank()
      )
    
  } else {
    
    p <- p +
      
      theme(
        axis.text.x = element_text(
          family = FONT$mono,
          
          size = 8.5,
          
          color = COLORS[["secondary"]],
          
          margin = margin(t = 8)
        )
      )
  }
  
  p
}

# 12. Create all five time series panels

panel_masters <- create_series_panel(
  series_id = "masters",
  panel_number = 1
)

panel_phd <- create_series_panel(
  series_id = "phd",
  panel_number = 2
)

panel_internships <- create_series_panel(
  series_id = "internships",
  panel_number = 3
)

panel_professional <- create_series_panel(
  series_id = "professional_development",
  panel_number = 4
)

panel_erasmus <- create_series_panel(
  series_id = "erasmus",
  panel_number = 5,
  show_x_axis = TRUE
)

# 13. Create the editorial header and footer

graph01_text <- function(
    label,
    top,
    size,
    family = FONT$body,
    color = COLORS[["secondary"]],
    face = "plain",
    x = grid::unit(15, "pt"),
    lineheight = 1.05
) {
  
  grid::textGrob(
    
    label = label,
    
    x = x,
    
    y = grid::unit(1, "npc") -
      grid::unit(top, "pt"),
    
    just = c(
      "left",
      "top"
    ),
    
    gp = grid::gpar(
      fontfamily = family,
      
      fontsize = size,
      
      fontface = face,
      
      col = color,
      
      lineheight = lineheight
    )
  )
}

graph01_rule <- function(top) {
  
  y <- grid::unit(1, "npc") -
    grid::unit(top, "pt")
  
  grid::segmentsGrob(
    
    x0 = grid::unit(
      15,
      "pt"
    ),
    
    x1 = grid::unit(1, "npc") -
      grid::unit(15, "pt"),
    
    y0 = y,
    
    y1 = y,
    
    gp = grid::gpar(
      col = COLORS[["grid"]],
      
      lwd = 0.8
    )
  )
}

graph01_wrap_text <- function(grob) {
  
  patchwork::wrap_elements(
    full = grob,
    
    clip = FALSE
  ) +
    
    theme_void() +
    
    theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        0, 0, 0, 0
      )
    )
}

graph01_header <- graph01_wrap_text(
  
  grid::grobTree(
    
    graph01_text(
      label = "01 / LONG-TERM EVOLUTION",
      top = 3,
      size = 9,
      family = FONT$mono,
      color = COLORS[["secondary"]]
    ),
    
    graph01_text(
      label = "Five paths. Different futures.",
      top = 23,
      size = 29,
      family = FONT$heading,
      color = COLORS[["text"]],
      face = "bold",
      lineheight = 1
    ),
    
    graph01_text(
      label = paste0(
        "Exploring nearly thirteen years of educational ",
        "search interest in Ukraine."
      ),
      top = 65,
      size = 10.2,
      family = FONT$body,
      color = COLORS[["secondary"]]
    ),
    
    graph01_rule(
      top = 91
    )
  )
)

graph01_right_column <- grid::unit(
  0.53,
  "npc"
)

graph01_footer <- graph01_wrap_text(
  
  grid::grobTree(
    
    graph01_rule(
      top = 0
    ),
    
    graph01_text(
      label = "DATA SOURCE",
      top = 10,
      size = 7.6,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold"
    ),
    
    graph01_text(
      label = "Google Trends | Ukraine",
      top = 21,
      size = 7.8
    ),
    
    graph01_text(
      label = "JAN 2014 - NOV 2026",
      top = 31,
      size = 7.1,
      family = FONT$mono
    ),
    
    graph01_text(
      label = "HOW TO READ",
      top = 10,
      size = 7.6,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold",
      
      x = graph01_right_column
    ),
    
    graph01_text(
      label = "Index 0-100 | Independent y-scales",
      top = 21,
      size = 7.8,
      x = graph01_right_column
    ),
    
    graph01_text(
      label = "Peak marker: first occurrence of maximum",
      top = 31,
      size = 7.8,
      x = graph01_right_column
    ),
    
    graph01_text(
      label = "EDUCATION IN TIMES OF UNCERTAINTY  /  01",
      top = 44,
      size = 7.0,
      family = FONT$mono,
      color = COLORS[["muted"]]
    )
  )
)

# 14. Assemble the editorial poster

graph01 <- wrap_plots(
  
  graph01_header,
  
  graph01_event_legend,
  
  panel_masters,
  
  panel_phd,
  
  panel_internships,
  
  panel_professional,
  
  panel_erasmus,
  
  graph01_footer,
  
  ncol = 1,
  
  heights = grid::unit(
    c(
      1.38,
      0.30,
      1,
      1,
      1,
      1,
      1,
      0.62
    ),
    
    c(
      "in",
      "in",
      rep("null", 5),
      "in"
    )
  )
  
) +
  
  plot_annotation(
    
    theme = theme(
      
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        t = 10,
        r = 20,
        b = 10,
        l = 20
      )
    )
  )

# 15. Display and export the final visualization

print(graph01)

save_research_plot(
  plot = graph01,
  filename = "01_five_paths_different_futures.png",
  width = 8.0,
  height = 11.3,
  dpi = 300
)

cat("\n=== GRAPH 01 COMPLETED ===\n")

cat(
  "Visualization: Small Multiples Line Chart\n"
)

cat(
  "Series:",
  length(series_names),
  "\n"
)

cat(
  "Observations:",
  nrow(graph01_data),
  "\n"
)

cat(
  "Resolution: 2160 x 3840 pixels\n"
)

cat(
  "Aspect ratio: 9:16\n"
)

cat(
  "Output: outputs/figures/01_five_paths_different_futures.png\n"
)


# Stage 3: Volatility & Disruptions
# Graph 02: When Stability Breaks.


# 1. Validate the required project objects

stopifnot(
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot"),
  
  all(series_names %in% names(education_plot)),
  
  !anyNA(education_plot),
  
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  )
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. Define the anomaly detection parameters

graph02_threshold <- 3.5

graph02_min_scale <- 1

graph02_bar_width <- 12

graph02_palette <- c(
  Increase = COLORS[["positive"]],
  Decrease = COLORS[["negative"]],
  Unchanged = COLORS[["event"]]
)

stopifnot(
  all(
    as.numeric(diff(education_plot$date)) >
      2 * graph02_bar_width
  )
)


# 3. Calculate monthly changes

graph02_data <- education_plot %>%
  
  pivot_longer(
    cols = all_of(series_names),
    names_to = "series",
    values_to = "interest"
  ) %>%
  
  mutate(
    series = factor(
      series,
      levels = series_names
    ),
    
    series_label = factor(
      series_labels[as.character(series)],
      levels = unname(series_labels)
    ),
    
    month = as.integer(format(date, "%m"))
  ) %>%
  
  arrange(series, date) %>%
  
  group_by(series) %>%
  
  mutate(
    previous_date = lag(date),
    
    previous_interest = lag(interest),
    
    delta = interest - previous_interest
  ) %>%
  
  ungroup() %>%
  
  filter(!is.na(delta)) %>%
  
  mutate(
    direction = case_when(
      delta > 0 ~ "Increase",
      delta < 0 ~ "Decrease",
      TRUE ~ "Unchanged"
    ),
    
    direction = factor(
      direction,
      levels = names(graph02_palette)
    ),
    
    lower = pmin(
      previous_interest,
      interest
    ),
    
    upper = pmax(
      previous_interest,
      interest
    ),
    
    xmin = date - graph02_bar_width,
    
    xmax = date + graph02_bar_width,
    
    connector_start =
      previous_date + graph02_bar_width,
    
    connector_end =
      date - graph02_bar_width
  )


# 4. Estimate typical seasonal monthly changes

graph02_data <- graph02_data %>%
  
  group_by(series, month) %>%
  
  mutate(
    expected_change = median(
      delta,
      na.rm = TRUE
    ),
    
    change_residual =
      delta - expected_change
  ) %>%
  
  ungroup()


# 5. Calculate robust standardized scores

graph02_data <- graph02_data %>%
  
  group_by(series) %>%
  
  mutate(
    residual_center = median(
      change_residual,
      na.rm = TRUE
    ),
    
    raw_mad = median(
      abs(
        change_residual - residual_center
      ),
      na.rm = TRUE
    ),
    
    robust_scale = pmax(
      graph02_min_scale,
      1.4826 * raw_mad
    ),
    
    robust_score = (
      change_residual - residual_center
    ) / robust_scale,
    
    is_unusual =
      abs(robust_score) >= graph02_threshold
  ) %>%
  
  ungroup()

stopifnot(
  nrow(graph02_data) ==
    (nrow(education_plot) - 1L) *
    length(series_names),
  
  all(is.finite(graph02_data$robust_score)),
  
  all(
    graph02_data$lower <=
      graph02_data$upper
  ),
  
  all(
    graph02_data$upper -
      graph02_data$lower ==
      abs(graph02_data$delta)
  ),
  
  all(
    graph02_data$connector_start <
      graph02_data$connector_end
  )
)


# 6. Verify the telescoping sum of monthly changes

graph02_consistency <- graph02_data %>%
  
  group_by(series) %>%
  
  summarise(
    initial_interest =
      first(previous_interest),
    
    final_interest =
      last(interest),
    
    total_change =
      sum(delta),
    
    expected_total_change =
      final_interest - initial_interest,
    
    consistent = isTRUE(
      all.equal(
        total_change,
        expected_total_change
      )
    ),
    
    .groups = "drop"
  )

stopifnot(
  all(graph02_consistency$consistent)
)

cat("\n=== GRAPH 02: CHANGE CONSISTENCY ===\n")

print(
  graph02_consistency,
  width = Inf
)


# 7. Calculate summary statistics

graph02_summary <- graph02_data %>%
  
  group_by(series, series_label) %>%
  
  summarise(
    observations = n(),
    
    increases = sum(delta > 0),
    
    decreases = sum(delta < 0),
    
    unchanged = sum(delta == 0),
    
    mean_absolute_change =
      mean(abs(delta)),
    
    median_absolute_change =
      median(abs(delta)),
    
    max_increase = max(delta),
    
    max_increase_date =
      date[which.max(delta)],
    
    max_decrease = min(delta),
    
    max_decrease_date =
      date[which.min(delta)],
    
    unusual_changes =
      sum(is_unusual),
    
    unusual_percent =
      100 * unusual_changes / observations,
    
    maximum_robust_score =
      max(abs(robust_score)),
    
    most_unusual_date =
      date[which.max(abs(robust_score))],
    
    most_unusual_delta =
      delta[which.max(abs(robust_score))],
    
    robust_scale =
      first(robust_scale),
    
    .groups = "drop"
  )

stopifnot(
  all(
    graph02_summary$increases +
      graph02_summary$decreases +
      graph02_summary$unchanged ==
      graph02_summary$observations
  )
)

cat("\n=== GRAPH 02: VOLATILITY SUMMARY ===\n")

print(
  graph02_summary %>%
    
    mutate(
      across(
        c(
          mean_absolute_change,
          median_absolute_change,
          unusual_percent,
          maximum_robust_score,
          robust_scale
        ),
        
        ~ round(.x, 2)
      )
    ),
  
  width = Inf
)


# 8. Extract potentially unusual changes

graph02_anomalies <- graph02_data %>%
  
  filter(is_unusual) %>%
  
  select(
    date,
    series,
    series_label,
    previous_interest,
    interest,
    delta,
    expected_change,
    change_residual,
    robust_scale,
    robust_score,
    direction
  ) %>%
  
  arrange(
    series,
    desc(abs(robust_score))
  )

cat("\n=== GRAPH 02: UNUSUAL MONTHLY CHANGES ===\n")

print(
  graph02_anomalies %>%
    
    mutate(
      across(
        c(
          expected_change,
          change_residual,
          robust_scale,
          robust_score
        ),
        
        ~ round(.x, 2)
      )
    ),
  
  n = Inf,
  width = Inf
)


# 9. Export the analytical tables

write_csv(
  graph02_data,
  "outputs/tables/02_monthly_changes.csv"
)

write_csv(
  graph02_summary,
  "outputs/tables/02_volatility_summary.csv"
)

write_csv(
  graph02_anomalies,
  "outputs/tables/02_unusual_changes.csv"
)

write_csv(
  graph02_consistency,
  "outputs/tables/02_change_consistency.csv"
)


# 10. Define the shared timeline

graph02_start <- min(education_plot$date)

graph02_end <- max(education_plot$date)

graph02_xlim <- c(
  graph02_start - 14,
  graph02_end + 30
)

graph02_xbreaks <- seq.Date(
  from = as.Date("2014-01-01"),
  to = as.Date("2026-01-01"),
  by = "2 years"
)

graph02_events <- tibble(
  date = as.Date(
    c(
      "2020-03-01",
      "2022-02-01"
    )
  ),
  
  event = c(
    "COVID-19 pandemic",
    "Full-scale invasion"
  ),
  
  line_type = c(
    "dotted",
    "dashed"
  )
)


# 11. Prepare the initial observation of each series

graph02_baseline <- graph02_data %>%
  
  group_by(series) %>%
  
  slice_head(n = 1) %>%
  
  ungroup() %>%
  
  transmute(
    series,
    date = previous_date,
    interest = previous_interest,
    xmin = date - graph02_bar_width,
    xmax = date + graph02_bar_width
  )

stopifnot(
  nrow(graph02_baseline) ==
    length(series_names)
)


# 12. Define a compact date formatter

format_graph02_month <- function(x) {
  
  paste(
    toupper(
      month.abb[
        as.integer(format(x, "%m"))
      ]
    ),
    
    format(x, "%Y")
  )
}


# 13. Create the graphical legend

graph02_legend <- ggplot() +
  
  annotate(
    "rect",
    
    xmin = 0.005,
    xmax = 0.027,
    
    ymin = 0.65,
    ymax = 0.86,
    
    fill = COLORS[["positive"]],
    
    color = NA
  ) +
  
  annotate(
    "text",
    
    x = 0.039,
    y = 0.755,
    
    label = "Increase",
    
    family = FONT$body,
    
    size = 2.9,
    
    color = COLORS[["secondary"]],
    
    hjust = 0
  ) +
  
  annotate(
    "rect",
    
    xmin = 0.235,
    xmax = 0.257,
    
    ymin = 0.65,
    ymax = 0.86,
    
    fill = COLORS[["negative"]],
    
    color = NA
  ) +
  
  annotate(
    "text",
    
    x = 0.269,
    y = 0.755,
    
    label = "Decrease",
    
    family = FONT$body,
    
    size = 2.9,
    
    color = COLORS[["secondary"]],
    
    hjust = 0
  ) +
  
  annotate(
    "segment",
    
    x = 0.465,
    xend = 0.487,
    
    y = 0.755,
    yend = 0.755,
    
    color = COLORS[["event"]],
    
    linewidth = 0.9
  ) +
  
  annotate(
    "text",
    
    x = 0.499,
    y = 0.755,
    
    label = "Start / flat",
    
    family = FONT$body,
    
    size = 2.9,
    
    color = COLORS[["secondary"]],
    
    hjust = 0
  ) +
  
  annotate(
    "point",
    
    x = 0.735,
    y = 0.755,
    
    shape = 23,
    
    size = 2.3,
    
    stroke = 0.6,
    
    fill = COLORS[["background"]],
    
    color = COLORS[["text"]]
  ) +
  
  annotate(
    "text",
    
    x = 0.755,
    y = 0.755,
    
    label = "Unusual",
    
    family = FONT$body,
    
    size = 2.9,
    
    color = COLORS[["secondary"]],
    
    hjust = 0
  ) +
  
  annotate(
    "segment",
    
    x = 0.005,
    xend = 0.065,
    
    y = 0.25,
    yend = 0.25,
    
    color = COLORS[["secondary"]],
    
    linewidth = 0.65,
    
    linetype = "dotted"
  ) +
  
  annotate(
    "text",
    
    x = 0.080,
    y = 0.25,
    
    label = "MAR 2020 - COVID-19 pandemic",
    
    family = FONT$body,
    
    size = 2.9,
    
    color = COLORS[["secondary"]],
    
    hjust = 0
  ) +
  
  annotate(
    "segment",
    
    x = 0.505,
    xend = 0.565,
    
    y = 0.25,
    yend = 0.25,
    
    color = COLORS[["secondary"]],
    
    linewidth = 0.65,
    
    linetype = "dashed"
  ) +
  
  annotate(
    "text",
    
    x = 0.580,
    y = 0.25,
    
    label = "FEB 2022 - Full-scale invasion",
    
    family = FONT$body,
    
    size = 2.9,
    
    color = COLORS[["secondary"]],
    
    hjust = 0
  ) +
  
  scale_x_continuous(
    limits = c(0, 1),
    
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    
    expand = expansion(mult = 0)
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      
      color = NA
    ),
    
    panel.background = element_blank(),
    
    panel.border = element_blank(),
    
    plot.margin = margin(
      t = 0,
      r = 15,
      b = 2,
      l = 15
    )
  )


# 14. Define the individual waterfall panel

create_waterfall_panel <- function(
    series_id,
    panel_number,
    show_x_axis = FALSE
) {
  
  panel_data <- graph02_data %>%
    filter(series == series_id)
  
  panel_summary <- graph02_summary %>%
    filter(series == series_id)
  
  baseline_data <- graph02_baseline %>%
    filter(series == series_id)
  
  changed_data <- panel_data %>%
    filter(delta != 0)
  
  unchanged_data <- panel_data %>%
    filter(delta == 0)
  
  unusual_data <- panel_data %>%
    filter(is_unusual)
  
  accent <- series_palette[[series_id]]
  
  panel_label <- series_labels[[series_id]]
  
  y_breaks <- pretty(
    c(
      0,
      panel_data$upper,
      baseline_data$interest
    ),
    
    n = 4
  )
  
  y_breaks <- y_breaks[
    y_breaks >= 0
  ]
  
  y_upper <- max(
    y_breaks,
    panel_data$upper,
    baseline_data$interest
  )
  
  panel_title <- sprintf(
    "%02d / %s",
    panel_number,
    toupper(panel_label)
  )
  
  rise_label <- paste0(
    "RISE ",
    
    sprintf(
      "%+g",
      panel_summary$max_increase
    ),
    
    " (",
    
    format_graph02_month(
      panel_summary$max_increase_date
    ),
    
    ")"
  )
  
  fall_label <- paste0(
    "FALL ",
    
    sprintf(
      "%+g",
      panel_summary$max_decrease
    ),
    
    " (",
    
    format_graph02_month(
      panel_summary$max_decrease_date
    ),
    
    ")"
  )
  
  unusual_label <- paste0(
    panel_summary$unusual_changes,
    " FLAGS"
  )
  
  panel_subtitle <- paste(
    rise_label,
    fall_label,
    unusual_label,
    sep = "   |   "
  )
  
  p <- ggplot() +
    
    geom_vline(
      data = graph02_events,
      
      aes(
        xintercept = date,
        linetype = line_type
      ),
      
      color = COLORS[["event"]],
      
      linewidth = 0.5,
      
      alpha = 0.85,
      
      show.legend = FALSE
    ) +
    
    scale_linetype_identity() +
    
    geom_segment(
      data = panel_data,
      
      aes(
        x = connector_start,
        xend = connector_end,
        y = previous_interest,
        yend = previous_interest
      ),
      
      color = COLORS[["muted"]],
      
      linewidth = 0.3,
      
      alpha = 0.70
    ) +
    
    geom_rect(
      data = baseline_data,
      
      aes(
        xmin = xmin,
        xmax = xmax,
        ymin = 0,
        ymax = interest
      ),
      
      fill = COLORS[["event"]],
      
      color = NA,
      
      alpha = 0.85
    ) +
    
    geom_rect(
      data = changed_data,
      
      aes(
        xmin = xmin,
        xmax = xmax,
        ymin = lower,
        ymax = upper,
        fill = direction
      ),
      
      color = NA,
      
      alpha = 0.95
    ) +
    
    geom_segment(
      data = unchanged_data,
      
      aes(
        x = xmin,
        xend = xmax,
        y = interest,
        yend = interest
      ),
      
      color = COLORS[["event"]],
      
      linewidth = 0.65
    ) +
    
    geom_point(
      data = unusual_data,
      
      aes(
        x = date,
        y = interest
      ),
      
      shape = 23,
      
      size = 1.85,
      
      stroke = 0.55,
      
      fill = COLORS[["background"]],
      
      color = COLORS[["text"]]
    ) +
    
    scale_fill_manual(
      values = graph02_palette,
      
      drop = FALSE
    ) +
    
    scale_x_date(
      limits = graph02_xlim,
      
      breaks = graph02_xbreaks,
      
      date_labels = "%Y",
      
      expand = expansion(mult = 0)
    ) +
    
    scale_y_continuous(
      limits = c(
        0,
        y_upper
      ),
      
      breaks = y_breaks,
      
      expand = expansion(
        mult = c(0, 0.08)
      )
    ) +
    
    labs(
      title = panel_title,
      
      subtitle = panel_subtitle
    ) +
    
    theme_research() +
    
    theme(
      panel.border = element_blank(),
      
      plot.title = element_text(
        family = FONT$heading,
        
        face = "bold",
        
        size = 13,
        
        color = accent,
        
        margin = margin(b = 3)
      ),
      
      plot.subtitle = element_text(
        family = FONT$mono,
        
        size = 8,
        
        color = COLORS[["secondary"]],
        
        margin = margin(b = 7)
      ),
      
      axis.text.y = element_text(
        family = FONT$mono,
        
        size = 8,
        
        color = COLORS[["secondary"]],
        
        margin = margin(r = 7)
      ),
      
      panel.grid.major.y = element_line(
        color = COLORS[["grid"]],
        
        linewidth = 0.35
      ),
      
      panel.grid.major.x =
        element_blank(),
      
      panel.grid.minor =
        element_blank(),
      
      legend.position = "none",
      
      plot.margin = margin(
        t = 10,
        r = 15,
        b = 12,
        l = 15
      )
    )
  
  if (!show_x_axis) {
    
    p <- p +
      
      theme(
        axis.text.x = element_blank(),
        
        axis.ticks.x = element_blank()
      )
    
  } else {
    
    p <- p +
      
      theme(
        axis.text.x = element_text(
          family = FONT$mono,
          
          size = 8.5,
          
          color = COLORS[["secondary"]],
          
          margin = margin(t = 8)
        )
      )
  }
  
  p
}


# 15. Create all five waterfall panels

waterfall_masters <- create_waterfall_panel(
  series_id = "masters",
  panel_number = 1
)

waterfall_phd <- create_waterfall_panel(
  series_id = "phd",
  panel_number = 2
)

waterfall_internships <- create_waterfall_panel(
  series_id = "internships",
  panel_number = 3
)

waterfall_professional <- create_waterfall_panel(
  series_id = "professional_development",
  panel_number = 4
)

waterfall_erasmus <- create_waterfall_panel(
  series_id = "erasmus",
  panel_number = 5,
  show_x_axis = TRUE
)


# 16. Create the editorial header and footer

graph02_text <- function(
    label,
    top,
    size,
    family = FONT$body,
    color = COLORS[["secondary"]],
    face = "plain",
    x = grid::unit(15, "pt"),
    lineheight = 1.05
) {
  
  grid::textGrob(
    label = label,
    
    x = x,
    
    y = grid::unit(1, "npc") -
      grid::unit(top, "pt"),
    
    just = c(
      "left",
      "top"
    ),
    
    gp = grid::gpar(
      fontfamily = family,
      
      fontsize = size,
      
      fontface = face,
      
      col = color,
      
      lineheight = lineheight
    )
  )
}

graph02_rule <- function(top) {
  
  y <- grid::unit(1, "npc") -
    grid::unit(top, "pt")
  
  grid::segmentsGrob(
    x0 = grid::unit(
      15,
      "pt"
    ),
    
    x1 = grid::unit(1, "npc") -
      grid::unit(15, "pt"),
    
    y0 = y,
    
    y1 = y,
    
    gp = grid::gpar(
      col = COLORS[["grid"]],
      
      lwd = 0.8
    )
  )
}

graph02_wrap_text <- function(grob) {
  
  patchwork::wrap_elements(
    full = grob,
    
    clip = FALSE
  ) +
    
    theme_void() +
    
    theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        0, 0, 0, 0
      )
    )
}

graph02_header <- graph02_wrap_text(
  
  grid::grobTree(
    
    graph02_text(
      label = "02 / VOLATILITY & DISRUPTIONS",
      
      top = 3,
      
      size = 9,
      
      family = FONT$mono,
      
      color = COLORS[["secondary"]]
    ),
    
    graph02_text(
      label = "When stability breaks.",
      
      top = 23,
      
      size = 29,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold",
      
      lineheight = 1
    ),
    
    graph02_text(
      label = paste0(
        "Monthly rises, falls and departures ",
        "from typical seasonal behavior."
      ),
      
      top = 65,
      
      size = 10.2,
      
      family = FONT$body,
      
      color = COLORS[["secondary"]]
    ),
    
    graph02_rule(
      top = 91
    )
  )
)

graph02_right_column <- grid::unit(
  0.53,
  "npc"
)

graph02_footer <- graph02_wrap_text(
  
  grid::grobTree(
    
    graph02_rule(
      top = 0
    ),
    
    graph02_text(
      label = "DATA SOURCE",
      
      top = 10,
      
      size = 7.8,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold"
    ),
    
    graph02_text(
      label = "Google Trends | Ukraine",
      
      top = 21,
      
      size = 7.8
    ),
    
    graph02_text(
      label = "JAN 2014 - NOV 2026",
      
      top = 31,
      
      size = 7.1,
      
      family = FONT$mono
    ),
    
    graph02_text(
      label = "Floating bars | Independent y-scales",
      
      top = 42,
      
      size = 7.8
    ),
    
    graph02_text(
      label = "Extremes: first occurrence",
      
      top = 52,
      
      size = 7.8
    ),
    
    graph02_text(
      label = "FLAG METHOD",
      
      top = 10,
      
      size = 7.8,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold",
      
      x = graph02_right_column
    ),
    
    graph02_text(
      label = "Calendar-month median change (full sample)",
      
      top = 21,
      
      size = 7.8,
      
      x = graph02_right_column
    ),
    
    graph02_text(
      label = "|z| >= 3.5 | Changes in index points",
      
      top = 31,
      
      size = 7.1,
      
      family = FONT$mono,
      
      x = graph02_right_column
    ),
    
    graph02_text(
      label = "Robust scale: max(1, 1.4826 x MAD)",
      
      top = 42,
      
      size = 7.1,
      
      family = FONT$mono,
      
      x = graph02_right_column
    ),
    
    graph02_text(
      label = "Exploratory flags; not causal evidence",
      
      top = 52,
      
      size = 7.8,
      
      x = graph02_right_column
    ),
    
    graph02_text(
      label = "EDUCATION IN TIMES OF UNCERTAINTY  /  02",
      
      top = 65,
      
      size = 7,
      
      family = FONT$mono,
      
      color = COLORS[["muted"]]
    )
  )
)


# 17. Assemble the editorial poster

graph02 <- wrap_plots(
  graph02_header,
  
  graph02_legend,
  
  waterfall_masters,
  
  waterfall_phd,
  
  waterfall_internships,
  
  waterfall_professional,
  
  waterfall_erasmus,
  
  graph02_footer,
  
  ncol = 1,
  
  heights = grid::unit(
    
    c(
      1.38,
      0.48,
      1,
      1,
      1,
      1,
      1,
      1.06
    ),
    
    c(
      "in",
      "in",
      rep("null", 5),
      "in"
    )
  )
  
) +
  
  plot_annotation(
    
    theme = theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        t = 10,
        r = 20,
        b = 10,
        l = 20
      )
    )
  )


# 18. Display and export the final visualization

print(graph02)

save_research_plot(
  plot = graph02,
  
  filename = "02_when_stability_breaks.png",
  
  width = 8.0,
  
  height = 11.3,
  
  dpi = 300
)


# 19. Print the final analytical report

cat("\n=== GRAPH 02 COMPLETED ===\n")

cat(
  "Visualization: Small Multiples Waterfall Chart\n"
)

cat(
  "Time series:",
  length(series_names),
  "\n"
)

cat(
  "Monthly changes:",
  nrow(graph02_data),
  "\n"
)

cat(
  "Positive changes:",
  sum(graph02_data$delta > 0),
  "\n"
)

cat(
  "Negative changes:",
  sum(graph02_data$delta < 0),
  "\n"
)

cat(
  "Unchanged observations:",
  sum(graph02_data$delta == 0),
  "\n"
)

cat(
  "Potentially unusual changes:",
  sum(graph02_data$is_unusual),
  "\n"
)

cat(
  "Unusual change share:",
  sprintf(
    "%.2f%%",
    100 * mean(graph02_data$is_unusual)
  ),
  "\n"
)

cat(
  "Robust score threshold:",
  graph02_threshold,
  "\n"
)

cat(
  "Minimum robust scale:",
  graph02_min_scale,
  "\n"
)

cat(
  "Change consistency:",
  all(graph02_consistency$consistent),
  "\n"
)

cat(
  "Waterfall geometry:",
  all(
    graph02_data$connector_start <
      graph02_data$connector_end
  ),
  "\n"
)

cat("Resolution: 2400 x 3390 pixels\n")

cat("Format: A4 portrait proportions\n")

cat("Design: Dark Editorial / Electric\n")

cat(
  "Output: outputs/figures/02_when_stability_breaks.png\n"
)


# Stage 4: Changing Educational Interests
# Graph 03: The Shifting Landscape.

# 1. Validate the required project objects

stopifnot(
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot"),
  
  all(series_names %in% names(education_plot)),
  !anyNA(education_plot),
  
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  )
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. Prepare the monthly educational interest data

graph03_monthly <- education_plot %>%
  pivot_longer(
    cols = all_of(series_names),
    names_to = "series",
    values_to = "interest"
  ) %>%
  mutate(
    series = factor(
      series,
      levels = series_names
    ),
    
    series_label = factor(
      series_labels[as.character(series)],
      levels = unname(series_labels)
    ),
    
    year = as.integer(format(date, "%Y")),
    
    month = as.integer(format(date, "%m")),
    
    quarter = (month - 1L) %/% 3L + 1L,
    
    quarter_date = as.Date(
      sprintf(
        "%04d-%02d-01",
        year,
        (quarter - 1L) * 3L + 1L
      )
    )
  ) %>%
  arrange(series, date)

stopifnot(
  nrow(graph03_monthly) ==
    nrow(education_plot) * length(series_names),
  
  all(is.finite(graph03_monthly$interest)),
  
  all(
    graph03_monthly$interest >= 0 &
      graph03_monthly$interest <= 100
  )
)


# 3. Aggregate monthly data into complete quarters

graph03_quarterly_all <- graph03_monthly %>%
  group_by(
    series,
    series_label,
    year,
    quarter,
    quarter_date
  ) %>%
  summarise(
    months = n_distinct(date),
    
    quarterly_interest = mean(interest),
    
    .groups = "drop"
  )

graph03_incomplete_quarters <-
  graph03_quarterly_all %>%
  filter(months != 3L)

graph03_quarterly <-
  graph03_quarterly_all %>%
  filter(months == 3L) %>%
  arrange(quarter_date, series)

cat("\n=== GRAPH 03: INCOMPLETE QUARTERS ===\n")

print(
  graph03_incomplete_quarters,
  width = Inf
)

stopifnot(
  all(graph03_quarterly$months == 3L),
  
  !anyNA(graph03_quarterly$quarterly_interest),
  
  all(graph03_quarterly$quarterly_interest >= 0),
  
  nrow(graph03_quarterly) ==
    n_distinct(graph03_quarterly$quarter_date) *
    length(series_names)
)


# 4. Calculate the composition of educational interest

graph03_composition <- graph03_quarterly %>%
  group_by(quarter_date) %>%
  mutate(
    total_interest = sum(quarterly_interest),
    
    interest_share =
      100 * quarterly_interest / total_interest
  ) %>%
  ungroup()

stopifnot(
  all(graph03_composition$total_interest > 0),
  
  all(is.finite(graph03_composition$interest_share))
)


# 5. Verify the consistency of quarterly composition

graph03_share_check <- graph03_composition %>%
  group_by(quarter_date) %>%
  summarise(
    series_count = n_distinct(series),
    
    total_share = sum(interest_share),
    
    .groups = "drop"
  )

stopifnot(
  all(
    graph03_share_check$series_count ==
      length(series_names)
  ),
  
  all(
    abs(graph03_share_check$total_share - 100) <
      1e-8
  )
)


# 6. Define the stream layer order

graph03_stack_order <- c(
  "erasmus",
  "professional_development",
  "internships",
  "phd",
  "masters"
)

stopifnot(
  setequal(
    graph03_stack_order,
    series_names
  )
)


# 7. Calculate the centered streamgraph boundaries

graph03_stream <- graph03_composition %>%
  mutate(
    stack_order = match(
      as.character(series),
      graph03_stack_order
    )
  ) %>%
  arrange(
    quarter_date,
    stack_order
  ) %>%
  group_by(quarter_date) %>%
  mutate(
    baseline =
      -total_interest / 2,
    
    cumulative_interest =
      cumsum(quarterly_interest),
    
    ymin =
      baseline +
      cumulative_interest -
      quarterly_interest,
    
    ymax =
      baseline +
      cumulative_interest,
    
    midpoint =
      (ymin + ymax) / 2
  ) %>%
  ungroup()


# 8. Validate the streamgraph geometry

stopifnot(
  all(
    graph03_stream$ymax >=
      graph03_stream$ymin
  ),
  
  all(
    abs(
      graph03_stream$ymax -
        graph03_stream$ymin -
        graph03_stream$quarterly_interest
    ) < 1e-8
  )
)

graph03_geometry_check <- graph03_stream %>%
  group_by(quarter_date) %>%
  summarise(
    lower_boundary = min(ymin),
    
    upper_boundary = max(ymax),
    
    stream_width =
      upper_boundary - lower_boundary,
    
    total_interest =
      first(total_interest),
    
    centered =
      abs(
        lower_boundary +
          upper_boundary
      ) < 1e-8,
    
    consistent_width =
      abs(
        stream_width -
          total_interest
      ) < 1e-8,
    
    .groups = "drop"
  )

stopifnot(
  all(graph03_geometry_check$centered),
  
  all(graph03_geometry_check$consistent_width)
)

cat("\n=== GRAPH 03: GEOMETRY VALIDATION ===\n")

cat(
  "Centered baseline:",
  all(graph03_geometry_check$centered),
  "\n"
)

cat(
  "Correct stream thickness:",
  all(graph03_geometry_check$consistent_width),
  "\n"
)


# 9. Identify the dominant direction in each quarter

graph03_dominance <- graph03_composition %>%
  group_by(quarter_date) %>%
  mutate(
    is_dominant =
      quarterly_interest ==
      max(quarterly_interest)
  ) %>%
  ungroup() %>%
  filter(is_dominant) %>%
  select(
    quarter_date,
    year,
    quarter,
    series,
    series_label,
    quarterly_interest,
    interest_share
  )

graph03_dominance_summary <-
  graph03_dominance %>%
  group_by(
    series,
    series_label
  ) %>%
  summarise(
    dominant_quarters =
      n_distinct(quarter_date),
    
    .groups = "drop"
  )

graph03_dominance_summary <-
  tibble(
    series = factor(
      series_names,
      levels = series_names
    ),
    
    series_label = factor(
      unname(series_labels),
      levels = unname(series_labels)
    )
  ) %>%
  left_join(
    graph03_dominance_summary,
    
    by = c(
      "series",
      "series_label"
    )
  ) %>%
  mutate(
    dominant_quarters =
      coalesce(dominant_quarters, 0L),
    
    dominant_share =
      100 * dominant_quarters /
      n_distinct(graph03_composition$quarter_date)
  ) %>%
  arrange(desc(dominant_quarters))

graph03_dominance_ties <- graph03_dominance %>%
  count(
    quarter_date,
    name = "dominant_series"
  ) %>%
  filter(dominant_series > 1L)

cat("\n=== GRAPH 03: QUARTERLY DOMINANCE ===\n")

print(
  graph03_dominance_summary %>%
    mutate(
      dominant_share =
        round(dominant_share, 2)
    ),
  
  width = Inf
)

cat(
  "Quarters with shared dominance:",
  nrow(graph03_dominance_ties),
  "\n"
)


# 10. Identify the maximum relative share of each pathway

graph03_peak_shares <- graph03_composition %>%
  arrange(quarter_date) %>%
  group_by(
    series,
    series_label
  ) %>%
  slice_max(
    order_by = interest_share,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(
    series,
    series_label,
    year,
    quarter,
    quarterly_interest,
    interest_share
  )

cat("\n=== GRAPH 03: MAXIMUM RELATIVE SHARES ===\n")

print(
  graph03_peak_shares %>%
    mutate(
      quarterly_interest =
        round(quarterly_interest, 2),
      
      interest_share =
        round(interest_share, 2)
    ),
  
  width = Inf
)


# 11. Compare equivalent calendar periods

graph03_first_year <- min(
  graph03_monthly$year
)

graph03_last_year <- max(
  graph03_monthly$year
)

graph03_last_complete_quarter <-
  graph03_quarterly %>%
  filter(
    year == graph03_last_year
  ) %>%
  summarise(
    last_quarter = max(quarter)
  ) %>%
  pull(last_quarter)

graph03_comparison_month <-
  graph03_last_complete_quarter * 3L

graph03_period_comparison <-
  graph03_monthly %>%
  filter(
    year %in% c(
      graph03_first_year,
      graph03_last_year
    ),
    
    month <= graph03_comparison_month
  ) %>%
  group_by(
    year,
    series,
    series_label
  ) %>%
  summarise(
    observations = n(),
    
    mean_interest = mean(interest),
    
    .groups = "drop"
  ) %>%
  group_by(year) %>%
  mutate(
    total_mean_interest =
      sum(mean_interest),
    
    share =
      100 * mean_interest /
      total_mean_interest
  ) %>%
  ungroup()

stopifnot(
  all(
    graph03_period_comparison$observations ==
      graph03_comparison_month
  )
)

graph03_share_change <-
  graph03_period_comparison %>%
  select(
    series,
    series_label,
    year,
    share
  ) %>%
  mutate(
    period = if_else(
      year == graph03_first_year,
      "initial_share",
      "latest_share"
    )
  ) %>%
  select(-year) %>%
  pivot_wider(
    names_from = period,
    values_from = share
  ) %>%
  mutate(
    change_pp =
      latest_share - initial_share
  ) %>%
  arrange(desc(change_pp))

stopifnot(
  abs(sum(graph03_share_change$initial_share) - 100) <
    1e-8,
  
  abs(sum(graph03_share_change$latest_share) - 100) <
    1e-8,
  
  abs(sum(graph03_share_change$change_pp)) <
    1e-8
)

cat("\n=== GRAPH 03: MATCHED-PERIOD COMPARISON ===\n")

cat(
  "Compared years:",
  graph03_first_year,
  "and",
  graph03_last_year,
  "\n"
)

cat(
  "Calendar months:",
  1,
  "to",
  graph03_comparison_month,
  "\n"
)

print(
  graph03_share_change %>%
    mutate(
      across(
        c(
          initial_share,
          latest_share,
          change_pp
        ),
        
        ~ round(.x, 2)
      )
    ),
  
  width = Inf
)


# 12. Export the analytical tables

write_csv(
  graph03_composition,
  "outputs/tables/03_quarterly_composition.csv"
)

write_csv(
  graph03_stream,
  "outputs/tables/03_stream_geometry.csv"
)

write_csv(
  graph03_dominance,
  "outputs/tables/03_quarterly_dominance.csv"
)

write_csv(
  graph03_dominance_summary,
  "outputs/tables/03_dominance_summary.csv"
)

write_csv(
  graph03_dominance_ties,
  "outputs/tables/03_dominance_ties.csv"
)

write_csv(
  graph03_peak_shares,
  "outputs/tables/03_peak_shares.csv"
)

write_csv(
  graph03_period_comparison,
  "outputs/tables/03_matched_period_comparison.csv"
)

write_csv(
  graph03_share_change,
  "outputs/tables/03_share_changes.csv"
)

write_csv(
  graph03_incomplete_quarters,
  "outputs/tables/03_excluded_quarters.csv"
)

write_csv(
  graph03_geometry_check,
  "outputs/tables/03_geometry_validation.csv"
)


# 13. Configure the shared timeline

graph03_start <- min(
  graph03_stream$quarter_date
)

graph03_end <- max(
  graph03_stream$quarter_date
)

graph03_xbreaks <- seq.Date(
  from = as.Date("2014-01-01"),
  to = as.Date("2026-01-01"),
  by = "2 years"
)

graph03_events <- tibble(
  date = as.Date(
    c(
      "2020-03-01",
      "2022-02-01"
    )
  ),
  
  event = c(
    "MAR 2020",
    "FEB 2022"
  ),
  
  event_label = c(
    "COVID-19 pandemic",
    "Full-scale invasion"
  ),
  
  line_type = c(
    "dotted",
    "dashed"
  )
)


# 14. Define the streamgraph vertical limits

graph03_max_height <- max(
  graph03_stream$total_interest
) / 2

graph03_ylim <- c(
  -graph03_max_height * 1.06,
  graph03_max_height * 1.30
)

graph03_events <- graph03_events %>%
  mutate(
    label_y =
      graph03_max_height * 1.19,
    
    subtitle_y =
      graph03_max_height * 1.06
  )


# 15. Create the graphical legend

graph03_legend_data <- tibble(
  series = series_names,
  
  x = c(
    0.000,
    0.205,
    0.380,
    0.560,
    0.865
  ),
  
  label = unname(
    series_labels[series_names]
  ),
  
  accent = unname(
    series_palette[series_names]
  )
)

graph03_legend <- ggplot(
  graph03_legend_data
) +
  
  geom_rect(
    aes(
      xmin = x,
      xmax = x + 0.012,
      ymin = 0.27,
      ymax = 0.73,
      fill = accent
    ),
    
    color = NA
  ) +
  
  geom_text(
    aes(
      x = x + 0.020,
      y = 0.50,
      label = label
    ),
    
    family = FONT$body,
    
    size = 3.15,
    
    color = COLORS[["text"]],
    
    hjust = 0
  ) +
  
  scale_fill_identity() +
  
  scale_x_continuous(
    limits = c(0, 1),
    
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    
    expand = expansion(mult = 0)
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    
    panel.background = element_blank(),
    
    panel.border = element_blank(),
    
    plot.margin = margin(
      t = 0,
      r = 8,
      b = 0,
      l = 8
    )
  )


# 16. Build the centered streamgraph

graph03_main <- ggplot(
  graph03_stream,
  
  aes(
    x = quarter_date,
    group = series
  )
) +
  
  geom_vline(
    xintercept = graph03_xbreaks,
    
    color = COLORS[["grid"]],
    
    linewidth = 0.35
  ) +
  
  geom_ribbon(
    aes(
      ymin = ymin,
      ymax = ymax,
      fill = series
    ),
    
    alpha = 0.96,
    
    color = COLORS[["background"]],
    
    linewidth = 0.22
  ) +
  
  geom_segment(
    data = graph03_events,
    
    aes(
      x = date,
      xend = date,
      
      y = -graph03_max_height * 1.03,
      
      yend =
        subtitle_y -
        graph03_max_height * 0.06,
      
      linetype = line_type
    ),
    
    inherit.aes = FALSE,
    
    color = COLORS[["text"]],
    
    linewidth = 0.45,
    
    alpha = 0.65
  ) +
  
  scale_linetype_identity() +
  
  geom_text(
    data = graph03_events,
    
    aes(
      x = date,
      y = label_y,
      label = event
    ),
    
    inherit.aes = FALSE,
    
    family = FONT$mono,
    
    fontface = "bold",
    
    size = 3.2,
    
    color = COLORS[["text"]]
  ) +
  
  geom_text(
    data = graph03_events,
    
    aes(
      x = date,
      y = subtitle_y,
      label = event_label
    ),
    
    inherit.aes = FALSE,
    
    family = FONT$body,
    
    size = 2.8,
    
    color = COLORS[["secondary"]]
  ) +
  
  scale_fill_manual(
    values = series_palette,
    
    breaks = series_names,
    
    drop = FALSE
  ) +
  
  scale_x_date(
    limits = c(
      graph03_start,
      graph03_end + 15
    ),
    
    breaks = graph03_xbreaks,
    
    date_labels = "%Y",
    
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = graph03_ylim,
    
    breaks = NULL,
    
    expand = expansion(mult = 0)
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  theme_research() +
  
  theme(
    axis.title = element_blank(),
    
    axis.text.y = element_blank(),
    
    axis.ticks = element_blank(),
    
    axis.line = element_blank(),
    
    panel.grid = element_blank(),
    
    panel.border = element_blank(),
    
    legend.position = "none",
    
    axis.text.x = element_text(
      family = FONT$mono,
      
      size = 10,
      
      color = COLORS[["secondary"]],
      
      margin = margin(t = 9)
    ),
    
    plot.margin = margin(
      t = 0,
      r = 8,
      b = 8,
      l = 8
    )
  )


# 17. Create the editorial header and footer

graph03_text <- function(
    label,
    top,
    size,
    family = FONT$body,
    color = COLORS[["secondary"]],
    face = "plain",
    x = grid::unit(8, "pt"),
    lineheight = 1.05
) {
  
  grid::textGrob(
    label = label,
    
    x = x,
    
    y = grid::unit(1, "npc") -
      grid::unit(top, "pt"),
    
    just = c(
      "left",
      "top"
    ),
    
    gp = grid::gpar(
      fontfamily = family,
      
      fontsize = size,
      
      fontface = face,
      
      col = color,
      
      lineheight = lineheight
    )
  )
}

graph03_rule <- function(top) {
  
  y <- grid::unit(1, "npc") -
    grid::unit(top, "pt")
  
  grid::segmentsGrob(
    x0 = grid::unit(
      8,
      "pt"
    ),
    
    x1 = grid::unit(1, "npc") -
      grid::unit(8, "pt"),
    
    y0 = y,
    
    y1 = y,
    
    gp = grid::gpar(
      col = COLORS[["grid"]],
      
      lwd = 0.8
    )
  )
}

graph03_wrap_text <- function(grob) {
  
  patchwork::wrap_elements(
    full = grob,
    
    clip = FALSE
  ) +
    
    theme_void() +
    
    theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        0, 0, 0, 0
      )
    )
}

graph03_header <- graph03_wrap_text(
  
  grid::grobTree(
    
    graph03_text(
      label = "03 / CHANGING EDUCATIONAL INTERESTS",
      
      top = 3,
      
      size = 10,
      
      family = FONT$mono,
      
      color = COLORS[["secondary"]]
    ),
    
    graph03_text(
      label = "The shifting landscape.",
      
      top = 21,
      
      size = 40,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold"
    ),
    
    graph03_text(
      label = paste0(
        "Five educational pathways and an evolving ",
        "balance of search interest."
      ),
      
      top = 72,
      
      size = 12,
      
      family = FONT$body,
      
      color = COLORS[["secondary"]]
    ),
    
    graph03_rule(
      top = 93
    )
  )
)

graph03_right_column <- grid::unit(
  0.53,
  "npc"
)

graph03_footer <- graph03_wrap_text(
  
  grid::grobTree(
    
    graph03_rule(
      top = 0
    ),
    
    graph03_text(
      label = "DATA SOURCE",
      
      top = 9,
      
      size = 8.5,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold"
    ),
    
    graph03_text(
      label = "Google Trends | Ukraine | Q1 2014 - Q3 2026",
      
      top = 22,
      
      size = 8.5
    ),
    
    graph03_text(
      label = "Complete quarters only | Incomplete Q4 2026 excluded",
      
      top = 34,
      
      size = 8.5
    ),
    
    graph03_text(
      label = "EDUCATION IN TIMES OF UNCERTAINTY  /  03",
      
      top = 48,
      
      size = 7.5,
      
      family = FONT$mono,
      
      color = COLORS[["muted"]]
    ),
    
    graph03_text(
      label = "HOW TO READ",
      
      top = 9,
      
      size = 8.5,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold",
      
      x = graph03_right_column
    ),
    
    graph03_text(
      label = "Band thickness: quarterly mean search index",
      
      top = 22,
      
      size = 8.5,
      
      x = graph03_right_column
    ),
    
    graph03_text(
      label = "Centered baseline | Vertical position is not an index value",
      
      top = 34,
      
      size = 8.5,
      
      x = graph03_right_column
    ),
    
    graph03_text(
      label = "Quarter-start positions | Linear connections | No smoothing",
      
      top = 46,
      
      size = 8.5,
      
      x = graph03_right_column
    )
  )
)


# 18. Assemble the editorial visualization

graph03 <- wrap_plots(
  graph03_header,
  
  graph03_legend,
  
  graph03_main,
  
  graph03_footer,
  
  ncol = 1,
  
  heights = grid::unit(
    c(
      1.36,
      0.28,
      1,
      0.84
    ),
    
    c(
      "in",
      "in",
      "null",
      "in"
    )
  )
) +
  
  plot_annotation(
    
    theme = theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        t = 14,
        
        r = 28,
        
        b = 12,
        
        l = 28
      )
    )
  )


# 19. Display and export the final visualization

print(graph03)

save_research_plot(
  plot = graph03,
  
  filename = "03_the_shifting_landscape.png",
  
  width = 12.8,
  
  height = 7.2,
  
  dpi = 300
)


# 20. Print the final analytical report

cat("\n=== GRAPH 03 COMPLETED ===\n")

cat(
  "Visualization: Centered Stream Graph\n"
)

cat(
  "Educational pathways:",
  length(series_names),
  "\n"
)

cat(
  "Original monthly observations:",
  nrow(graph03_monthly),
  "\n"
)

cat(
  "Complete quarters:",
  n_distinct(
    graph03_composition$quarter_date
  ),
  "\n"
)

cat(
  "Quarterly index values:",
  nrow(graph03_composition),
  "\n"
)

cat(
  "Excluded incomplete quarters:",
  n_distinct(
    graph03_incomplete_quarters$quarter_date
  ),
  "\n"
)

cat(
  "Composition consistency:",
  all(
    abs(
      graph03_share_check$total_share - 100
    ) < 1e-8
  ),
  "\n"
)

cat(
  "Geometry consistency:",
  all(
    graph03_geometry_check$consistent_width
  ),
  "\n"
)

cat(
  "Centered baseline:",
  all(
    graph03_geometry_check$centered
  ),
  "\n"
)

cat(
  "Quarters with shared dominance:",
  nrow(graph03_dominance_ties),
  "\n"
)

cat("Aggregation: Quarterly mean\n")

cat("Baseline: Centered\n")

cat("Quarterly positioning: Quarter start\n")

cat("Additional smoothing: None\n")

cat("Resolution: 3840 x 2160 pixels\n")

cat("Aspect ratio: 16:9\n")

cat("Design: Dark Editorial / Electric\n")

cat(
  "Output: outputs/figures/03_the_shifting_landscape.png\n"
)



# Stage 5: Seasonal Intelligence
# Graph 04: The Hidden Calendar.


# 1. Validate the required project objects

stopifnot(
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot"),
  
  all(series_names %in% names(education_plot)),
  !anyNA(education_plot),
  
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  )
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. Prepare the monthly educational interest data

graph04_monthly <- education_plot %>%
  pivot_longer(
    cols = all_of(series_names),
    names_to = "series",
    values_to = "interest"
  ) %>%
  mutate(
    series = factor(
      series,
      levels = series_names
    ),
    
    series_label = factor(
      series_labels[as.character(series)],
      levels = unname(series_labels)
    ),
    
    year = as.integer(
      format(date, "%Y")
    ),
    
    month = as.integer(
      format(date, "%m")
    )
  ) %>%
  arrange(series, date)

stopifnot(
  nrow(graph04_monthly) ==
    nrow(education_plot) * length(series_names),
  
  all(is.finite(graph04_monthly$interest)),
  
  all(
    graph04_monthly$interest >= 0 &
      graph04_monthly$interest <= 100
  )
)


# 3. Identify complete calendar years

graph04_year_audit <- graph04_monthly %>%
  group_by(year, series) %>%
  summarise(
    observations = n(),
    
    distinct_months =
      n_distinct(month),
    
    complete_year =
      observations == 12L &
      distinct_months == 12L,
    
    .groups = "drop"
  )

graph04_complete_years <-
  graph04_year_audit %>%
  group_by(year) %>%
  summarise(
    series_count = n_distinct(series),
    
    all_complete = all(complete_year),
    
    .groups = "drop"
  ) %>%
  filter(
    all_complete,
    
    series_count ==
      length(series_names)
  ) %>%
  pull(year)

graph04_excluded_years <- setdiff(
  unique(graph04_monthly$year),
  graph04_complete_years
)

stopifnot(
  length(graph04_complete_years) >= 2L
)

graph04_complete <- graph04_monthly %>%
  filter(
    year %in% graph04_complete_years
  )

stopifnot(
  nrow(graph04_complete) ==
    length(graph04_complete_years) *
    length(series_names) *
    12L
)

cat("\n=== GRAPH 04: YEAR COMPLETENESS ===\n")

cat(
  "Complete years:",
  length(graph04_complete_years),
  "\n"
)

cat(
  "Included period:",
  min(graph04_complete_years),
  "-",
  max(graph04_complete_years),
  "\n"
)

cat(
  "Excluded years:",
  paste(
    graph04_excluded_years,
    collapse = ", "
  ),
  "\n"
)


# 4. Calculate annual mean interest

graph04_annual_means <- graph04_complete %>%
  group_by(
    series,
    series_label,
    year
  ) %>%
  summarise(
    observations = n(),
    
    annual_mean = mean(interest),
    
    annual_min = min(interest),
    
    annual_max = max(interest),
    
    annual_range =
      annual_max - annual_min,
    
    .groups = "drop"
  )

stopifnot(
  all(
    graph04_annual_means$observations == 12L
  ),
  
  all(
    graph04_annual_means$annual_mean > 0
  )
)


# 5. Calculate relative monthly deviations

graph04_deviations <- graph04_complete %>%
  left_join(
    graph04_annual_means %>%
      select(
        series,
        year,
        annual_mean
      ),
    
    by = c(
      "series",
      "year"
    )
  ) %>%
  mutate(
    deviation_index =
      interest - annual_mean,
    
    deviation_percent =
      100 * deviation_index /
      annual_mean
  )

stopifnot(
  nrow(graph04_deviations) ==
    nrow(graph04_complete),
  
  all(
    is.finite(
      graph04_deviations$deviation_percent
    )
  ),
  
  all(
    graph04_deviations$deviation_percent >=
      -100 - 1e-8
  )
)


# 6. Verify annual normalization consistency

graph04_normalization_check <-
  graph04_deviations %>%
  group_by(series, year) %>%
  summarise(
    mean_deviation =
      mean(deviation_percent),
    
    consistent =
      abs(mean_deviation) < 1e-8,
    
    .groups = "drop"
  )

stopifnot(
  all(
    graph04_normalization_check$consistent
  )
)

cat("\n=== GRAPH 04: NORMALIZATION CHECK ===\n")

cat(
  "Annual deviations centered at zero:",
  all(
    graph04_normalization_check$consistent
  ),
  "\n"
)


# 7. Estimate typical monthly seasonal profiles

graph04_seasonal_profile <-
  graph04_deviations %>%
  group_by(
    series,
    series_label,
    month
  ) %>%
  summarise(
    years = n_distinct(year),
    
    seasonal_effect =
      median(deviation_percent),
    
    mean_effect =
      mean(deviation_percent),
    
    lower_quartile =
      quantile(
        deviation_percent,
        probs = 0.25,
        names = FALSE
      ),
    
    upper_quartile =
      quantile(
        deviation_percent,
        probs = 0.75,
        names = FALSE
      ),
    
    seasonal_iqr =
      IQR(deviation_percent),
    
    positive_years =
      sum(deviation_percent > 0),
    
    negative_years =
      sum(deviation_percent < 0),
    
    neutral_years =
      sum(deviation_percent == 0),
    
    .groups = "drop"
  ) %>%
  mutate(
    month_name = factor(
      month.abb[month],
      levels = month.abb,
      ordered = TRUE
    ),
    
    direction_consistency =
      case_when(
        seasonal_effect > 0 ~
          100 * positive_years / years,
        
        seasonal_effect < 0 ~
          100 * negative_years / years,
        
        TRUE ~
          100 * neutral_years / years
      )
  ) %>%
  arrange(series, month)

stopifnot(
  nrow(graph04_seasonal_profile) ==
    length(series_names) * 12L,
  
  all(
    graph04_seasonal_profile$years ==
      length(graph04_complete_years)
  ),
  
  all(
    graph04_seasonal_profile$positive_years +
      graph04_seasonal_profile$negative_years +
      graph04_seasonal_profile$neutral_years ==
      graph04_seasonal_profile$years
  ),
  
  all(
    graph04_seasonal_profile$direction_consistency >= 0 &
      graph04_seasonal_profile$direction_consistency <= 100
  )
)

cat("\n=== GRAPH 04: SEASONAL PROFILES ===\n")

print(
  graph04_seasonal_profile %>%
    select(
      series_label,
      month_name,
      seasonal_effect,
      seasonal_iqr,
      direction_consistency
    ) %>%
    mutate(
      across(
        c(
          seasonal_effect,
          seasonal_iqr,
          direction_consistency
        ),
        ~ round(.x, 2)
      )
    ),
  
  n = Inf,
  width = Inf
)


# 8. Identify typical peak and trough months

graph04_seasonal_summary <-
  graph04_seasonal_profile %>%
  group_by(
    series,
    series_label
  ) %>%
  summarise(
    peak_month =
      month[which.max(seasonal_effect)],
    
    peak_month_label =
      month.abb[peak_month],
    
    peak_effect =
      max(seasonal_effect),
    
    peak_consistency =
      direction_consistency[
        which.max(seasonal_effect)
      ],
    
    trough_month =
      month[which.min(seasonal_effect)],
    
    trough_month_label =
      month.abb[trough_month],
    
    trough_effect =
      min(seasonal_effect),
    
    trough_consistency =
      direction_consistency[
        which.min(seasonal_effect)
      ],
    
    seasonal_range =
      peak_effect - trough_effect,
    
    typical_absolute_effect =
      mean(abs(seasonal_effect)),
    
    above_average_months =
      sum(seasonal_effect > 0),
    
    below_average_months =
      sum(seasonal_effect < 0),
    
    .groups = "drop"
  ) %>%
  arrange(
    desc(seasonal_range)
  )

stopifnot(
  nrow(graph04_seasonal_summary) ==
    length(series_names),
  
  all(
    graph04_seasonal_summary$seasonal_range >= 0
  )
)

cat("\n=== GRAPH 04: SEASONAL SUMMARY ===\n")

print(
  graph04_seasonal_summary %>%
    mutate(
      across(
        c(
          peak_effect,
          trough_effect,
          seasonal_range,
          peak_consistency,
          trough_consistency,
          typical_absolute_effect
        ),
        ~ round(.x, 2)
      )
    ),
  
  width = Inf
)


# 9. Define the heatmap color scale

graph04_colors <- c(
  low = "#FF408E",
  middle = "#171923",
  high = "#00D9FF"
)

graph04_max_effect <- max(
  abs(
    graph04_seasonal_profile$seasonal_effect
  )
)

graph04_color_limit <- 100

graph04_color_breaks <- c(
  -100,
  -50,
  0,
  50,
  100
)

graph04_color_labels <- c(
  "-100%",
  "-50%",
  "0%",
  "+50%",
  "+100% or more"
)

graph04_color_function <-
  scales::div_gradient_pal(
    low = graph04_colors[["low"]],
    mid = graph04_colors[["middle"]],
    high = graph04_colors[["high"]],
    space = "Lab"
  )


# 10. Select readable text colors for each cell

graph04_luminance <- function(hex) {
  
  rgb <- as.numeric(
    grDevices::col2rgb(hex)
  ) / 255
  
  linear_rgb <- ifelse(
    rgb <= 0.04045,
    
    rgb / 12.92,
    
    ((rgb + 0.055) / 1.055)^2.4
  )
  
  sum(
    linear_rgb *
      c(
        0.2126,
        0.7152,
        0.0722
      )
  )
}

graph04_contrast_ink <- function(hex) {
  
  luminance <-
    graph04_luminance(hex)
  
  light_ink <- "#F4F5F8"
  
  dark_ink <- "#08090D"
  
  light_luminance <-
    graph04_luminance(light_ink)
  
  dark_luminance <-
    graph04_luminance(dark_ink)
  
  light_contrast <- (
    max(luminance, light_luminance) + 0.05
  ) / (
    min(luminance, light_luminance) + 0.05
  )
  
  dark_contrast <- (
    max(luminance, dark_luminance) + 0.05
  ) / (
    min(luminance, dark_luminance) + 0.05
  )
  
  if (light_contrast >= dark_contrast) {
    light_ink
  } else {
    dark_ink
  }
}


# 11. Prepare the heatmap cell labels

graph04_plot_data <-
  graph04_seasonal_profile %>%
  mutate(
    row_id =
      length(series_names) -
      match(
        as.character(series),
        series_names
      ) + 1L,
    
    color_effect = pmax(
      -graph04_color_limit,
      
      pmin(
        graph04_color_limit,
        seasonal_effect
      )
    ),
    
    color_is_capped =
      abs(seasonal_effect) >
      graph04_color_limit,
    
    scaled_effect = (
      color_effect +
        graph04_color_limit
    ) / (
      2 * graph04_color_limit
    ),
    
    cell_fill =
      graph04_color_function(
        scaled_effect
      ),
    
    text_color = vapply(
      cell_fill,
      graph04_contrast_ink,
      character(1)
    ),
    
    rounded_effect =
      round(seasonal_effect),
    
    cell_label = case_when(
      rounded_effect > 0 ~
        paste0(
          "+",
          rounded_effect,
          "%"
        ),
      
      rounded_effect < 0 ~
        paste0(
          rounded_effect,
          "%"
        ),
      
      TRUE ~ "0%"
    )
  )

stopifnot(
  !anyNA(graph04_plot_data$row_id),
  
  !anyNA(graph04_plot_data$cell_fill),
  
  !anyNA(graph04_plot_data$text_color),
  
  all(
    graph04_plot_data$scaled_effect >= 0 &
      graph04_plot_data$scaled_effect <= 1
  ),
  
  all(
    graph04_plot_data$seasonal_effect ==
      graph04_seasonal_profile$seasonal_effect
  )
)

graph04_capped_cells <- graph04_plot_data %>%
  filter(color_is_capped) %>%
  select(
    series,
    series_label,
    month,
    month_name,
    seasonal_effect,
    color_effect,
    cell_label
  )

cat("\n=== GRAPH 04: COLOR SCALE DIAGNOSTICS ===\n")

print(
  graph04_capped_cells,
  width = Inf
)


# 12. Prepare the educational pathway labels

graph04_short_labels <- c(
  masters = "Master's Degree",
  
  phd = "PhD Studies",
  
  internships = "Internships",
  
  professional_development =
    "Professional Dev.",
  
  erasmus = "Erasmus"
)

graph04_row_labels <- tibble(
  series = series_names,
  
  row_id = rev(
    seq_along(series_names)
  ),
  
  pathway = unname(
    graph04_short_labels[series_names]
  ),
  
  accent = unname(
    series_palette[series_names]
  )
)

stopifnot(
  !anyNA(graph04_row_labels$pathway),
  
  !anyNA(graph04_row_labels$accent)
)


# 13. Export the analytical tables

write_csv(
  graph04_year_audit,
  "outputs/tables/04_year_completeness.csv"
)

write_csv(
  graph04_annual_means,
  "outputs/tables/04_annual_means.csv"
)

write_csv(
  graph04_deviations,
  "outputs/tables/04_monthly_deviations.csv"
)

write_csv(
  graph04_seasonal_profile,
  "outputs/tables/04_seasonal_profiles.csv"
)

write_csv(
  graph04_seasonal_summary,
  "outputs/tables/04_seasonal_summary.csv"
)

write_csv(
  graph04_normalization_check,
  "outputs/tables/04_normalization_check.csv"
)

write_csv(
  graph04_capped_cells,
  "outputs/tables/04_color_scale_diagnostics.csv"
)


# 14. Construct the seasonal heatmap

graph04_main <- ggplot(
  graph04_plot_data
) +
  
  geom_tile(
    aes(
      x = month,
      y = row_id,
      fill = seasonal_effect
    ),
    
    width = 0.91,
    
    height = 0.79,
    
    color = COLORS[["background"]],
    
    linewidth = 0.45
  ) +
  
  geom_text(
    aes(
      x = month,
      y = row_id,
      
      label = cell_label,
      
      color = text_color
    ),
    
    family = FONT$mono,
    
    fontface = "bold",
    
    size = 4.1
  ) +
  
  geom_text(
    data = graph04_row_labels,
    
    aes(
      x = 0.24,
      
      y = row_id,
      
      label = pathway,
      
      color = accent
    ),
    
    inherit.aes = FALSE,
    
    family = FONT$heading,
    
    fontface = "bold",
    
    size = 4.0,
    
    hjust = 1
  ) +
  
  scale_color_identity() +
  
  scale_fill_gradient2(
    low = graph04_colors[["low"]],
    
    mid = graph04_colors[["middle"]],
    
    high = graph04_colors[["high"]],
    
    midpoint = 0,
    
    limits = c(
      -graph04_color_limit,
      graph04_color_limit
    ),
    
    breaks = graph04_color_breaks,
    
    labels = graph04_color_labels,
    
    oob = scales::squish,
    
    space = "Lab",
    
    name = "Deviation from annual mean"
  ) +
  
  scale_x_continuous(
    breaks = 1:12,
    
    labels = toupper(month.abb),
    
    position = "top",
    
    limits = c(-2.7, 12.55),
    
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = c(
      0.5,
      length(series_names) + 0.5
    ),
    
    breaks = NULL,
    
    expand = expansion(mult = 0)
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  guides(
    fill = guide_colorbar(
      title.position = "top",
      
      title.hjust = 0.5,
      
      direction = "horizontal",
      
      barwidth = grid::unit(
        90,
        "mm"
      ),
      
      barheight = grid::unit(
        3.5,
        "mm"
      ),
      
      ticks = FALSE
    )
  ) +
  
  theme_research() +
  
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    
    panel.background =
      element_blank(),
    
    panel.border =
      element_blank(),
    
    panel.grid =
      element_blank(),
    
    axis.text.x.top = element_text(
      family = FONT$mono,
      
      face = "bold",
      
      size = 10,
      
      color = COLORS[["secondary"]],
      
      margin = margin(b = 9)
    ),
    
    axis.text.y =
      element_blank(),
    
    axis.ticks =
      element_blank(),
    
    axis.title =
      element_blank(),
    
    axis.line =
      element_blank(),
    
    legend.position = "bottom",
    
    legend.direction = "horizontal",
    
    legend.background =
      element_blank(),
    
    legend.key =
      element_blank(),
    
    legend.title = element_text(
      family = FONT$body,
      
      size = 10,
      
      color = COLORS[["secondary"]]
    ),
    
    legend.text = element_text(
      family = FONT$mono,
      
      size = 9,
      
      color = COLORS[["secondary"]]
    ),
    
    legend.margin = margin(
      t = 6,
      r = 0,
      b = 3,
      l = 0
    ),
    
    legend.box.margin = margin(
      t = 8,
      r = 0,
      b = 8,
      l = 0
    ),
    
    plot.margin = margin(
      t = 10,
      r = 8,
      b = 8,
      l = 8
    )
  )


# 15. Create the editorial header and footer

graph04_text <- function(
    label,
    top,
    size,
    family = FONT$body,
    color = COLORS[["secondary"]],
    face = "plain",
    x = grid::unit(8, "pt"),
    lineheight = 1.05
) {
  
  grid::textGrob(
    label = label,
    
    x = x,
    
    y = grid::unit(1, "npc") -
      grid::unit(top, "pt"),
    
    just = c(
      "left",
      "top"
    ),
    
    gp = grid::gpar(
      fontfamily = family,
      
      fontsize = size,
      
      fontface = face,
      
      col = color,
      
      lineheight = lineheight
    )
  )
}

graph04_rule <- function(top) {
  
  y <- grid::unit(1, "npc") -
    grid::unit(top, "pt")
  
  grid::segmentsGrob(
    x0 = grid::unit(
      8,
      "pt"
    ),
    
    x1 = grid::unit(1, "npc") -
      grid::unit(8, "pt"),
    
    y0 = y,
    
    y1 = y,
    
    gp = grid::gpar(
      col = COLORS[["grid"]],
      
      lwd = 0.8
    )
  )
}

graph04_wrap_text <- function(grob) {
  
  patchwork::wrap_elements(
    full = grob,
    
    clip = FALSE
  ) +
    
    theme_void() +
    
    theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        0, 0, 0, 0
      )
    )
}

graph04_header <- graph04_wrap_text(
  
  grid::grobTree(
    
    graph04_text(
      label = "04 / SEASONAL INTELLIGENCE",
      
      top = 3,
      
      size = 10,
      
      family = FONT$mono,
      
      color = COLORS[["secondary"]]
    ),
    
    graph04_text(
      label = "The hidden calendar.",
      
      top = 21,
      
      size = 40,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold"
    ),
    
    graph04_text(
      label = paste0(
        "Recurring monthly patterns beyond ",
        "changes in annual search interest."
      ),
      
      top = 72,
      
      size = 12,
      
      family = FONT$body,
      
      color = COLORS[["secondary"]]
    ),
    
    graph04_rule(
      top = 93
    )
  )
)

graph04_right_column <- grid::unit(
  0.53,
  "npc"
)

graph04_footer <- graph04_wrap_text(
  
  grid::grobTree(
    
    graph04_rule(
      top = 0
    ),
    
    graph04_text(
      label = "DATA SOURCE",
      
      top = 9,
      
      size = 8.5,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold"
    ),
    
    graph04_text(
      label = paste0(
        "Google Trends | Ukraine | ",
        min(graph04_complete_years),
        " - ",
        max(graph04_complete_years)
      ),
      
      top = 22,
      
      size = 8.5
    ),
    
    graph04_text(
      label = paste0(
        length(graph04_complete_years),
        " complete calendar years | ",
        paste(
          graph04_excluded_years,
          collapse = ", "
        ),
        " excluded"
      ),
      
      top = 34,
      
      size = 8.5
    ),
    
    graph04_text(
      label = "EDUCATION IN TIMES OF UNCERTAINTY  /  04",
      
      top = 48,
      
      size = 7.5,
      
      family = FONT$mono,
      
      color = COLORS[["muted"]]
    ),
    
    graph04_text(
      label = "HOW TO READ",
      
      top = 9,
      
      size = 8.5,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold",
      
      x = graph04_right_column
    ),
    
    graph04_text(
      label = "Median monthly deviation from each year's mean",
      
      top = 22,
      
      size = 8.5,
      
      x = graph04_right_column
    ),
    
    graph04_text(
      label = "Positive: above average | Negative: below average",
      
      top = 34,
      
      size = 8.5,
      
      x = graph04_right_column
    ),
    
    graph04_text(
      label = "Color capped at +100%; labels retain rounded values",
      
      top = 46,
      
      size = 8.5,
      
      x = graph04_right_column
    )
  )
)


# 16. Assemble the editorial visualization

graph04 <- wrap_plots(
  graph04_header,
  
  graph04_main,
  
  graph04_footer,
  
  ncol = 1,
  
  heights = grid::unit(
    c(
      1.36,
      1,
      0.84
    ),
    
    c(
      "in",
      "null",
      "in"
    )
  )
  
) +
  
  plot_annotation(
    
    theme = theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        t = 14,
        
        r = 28,
        
        b = 12,
        
        l = 28
      )
    )
  )


# 17. Display and export the final visualization

print(graph04)

save_research_plot(
  plot = graph04,
  
  filename = "04_the_hidden_calendar.png",
  
  width = 12.8,
  
  height = 7.2,
  
  dpi = 300
)


# 18. Print the final analytical report

cat("\n=== GRAPH 04 COMPLETED ===\n")

cat(
  "Visualization: Seasonal Heatmap\n"
)

cat(
  "Educational pathways:",
  length(series_names),
  "\n"
)

cat(
  "Calendar months: 12\n"
)

cat(
  "Complete years:",
  length(graph04_complete_years),
  "\n"
)

cat(
  "Original monthly observations:",
  nrow(graph04_monthly),
  "\n"
)

cat(
  "Observations used:",
  nrow(graph04_complete),
  "\n"
)

cat(
  "Excluded observations:",
  nrow(graph04_monthly) -
    nrow(graph04_complete),
  "\n"
)

cat(
  "Heatmap cells:",
  nrow(graph04_plot_data),
  "\n"
)

cat(
  "Observations per cell:",
  length(graph04_complete_years),
  "\n"
)

cat(
  "Normalization consistency:",
  all(
    graph04_normalization_check$consistent
  ),
  "\n"
)

cat(
  "Minimum seasonal effect:",
  round(
    min(graph04_seasonal_profile$seasonal_effect),
    2
  ),
  "%\n"
)

cat(
  "Maximum seasonal effect:",
  round(
    max(graph04_seasonal_profile$seasonal_effect),
    2
  ),
  "%\n"
)

cat(
  "Cells with capped color intensity:",
  nrow(graph04_capped_cells),
  "\n"
)

cat(
  "Original seasonal values preserved:",
  all(
    graph04_plot_data$seasonal_effect ==
      graph04_seasonal_profile$seasonal_effect
  ),
  "\n"
)

cat("Seasonal estimator: Median\n")

cat("Normalization: Within-year mean\n")

cat("Color scale: Symmetric around zero\n")

cat("Color limits: -100% to +100%\n")

cat("Out-of-range colors: Saturated\n")

cat("Cell labels: Original rounded deviations\n")

cat("Resolution: 3840 x 2160 pixels\n")

cat("Aspect ratio: 16:9\n")

cat("Design: Dark Editorial / Electric\n")

cat(
  "Output: outputs/figures/04_the_hidden_calendar.png\n"
)



# Stage 6: Long-Term Trend Analysis
# Graph 05: Beneath the Fluctuations.


# 1. Validate the required project objects

stopifnot(
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot"),
  
  all(series_names %in% names(education_plot)),
  !anyNA(education_plot),
  
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  )
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. Prepare the monthly educational interest data

graph05_monthly <- education_plot %>%
  pivot_longer(
    cols = all_of(series_names),
    names_to = "series",
    values_to = "interest"
  ) %>%
  mutate(
    series = factor(
      series,
      levels = series_names
    ),
    
    series_label = factor(
      series_labels[as.character(series)],
      levels = unname(series_labels)
    ),
    
    year = as.integer(format(date, "%Y")),
    
    month = as.integer(format(date, "%m"))
  ) %>%
  arrange(series, date)

stopifnot(
  nrow(graph05_monthly) ==
    nrow(education_plot) * length(series_names),
  
  all(is.finite(graph05_monthly$interest)),
  
  all(
    graph05_monthly$interest >= 0 &
      graph05_monthly$interest <= 100
  )
)


# 3. Define the centered moving average weights

graph05_period <- 12L

graph05_weights <- c(
  0.5,
  rep(1, graph05_period - 1L),
  0.5
) / graph05_period

stopifnot(
  length(graph05_weights) == 13L,
  
  abs(sum(graph05_weights) - 1) < 1e-10,
  
  isTRUE(
    all.equal(
      graph05_weights,
      rev(graph05_weights)
    )
  )
)

cat("\n=== GRAPH 05: MOVING AVERAGE WEIGHTS ===\n")

print(graph05_weights)

cat(
  "Sum of weights:",
  sum(graph05_weights),
  "\n"
)


# 4. Estimate the trend-cycle component

graph05_trend <- graph05_monthly %>%
  group_by(series) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    trend = as.numeric(
      stats::filter(
        interest,
        filter = graph05_weights,
        method = "convolution",
        sides = 2,
        circular = FALSE
      )
    )
  ) %>%
  ungroup()


# 5. Validate the moving average results

graph05_trend_audit <- graph05_trend %>%
  group_by(
    series,
    series_label
  ) %>%
  summarise(
    observations = n(),
    
    valid_trend_values =
      sum(!is.na(trend)),
    
    unavailable_values =
      sum(is.na(trend)),
    
    first_trend_date =
      min(date[!is.na(trend)]),
    
    last_trend_date =
      max(date[!is.na(trend)]),
    
    left_endpoint_missing =
      sum(is.na(head(trend, 6L))),
    
    right_endpoint_missing =
      sum(is.na(tail(trend, 6L))),
    
    .groups = "drop"
  )

stopifnot(
  all(
    graph05_trend_audit$unavailable_values ==
      graph05_period
  ),
  
  all(
    graph05_trend_audit$valid_trend_values ==
      nrow(education_plot) - graph05_period
  ),
  
  all(
    graph05_trend_audit$left_endpoint_missing == 6L
  ),
  
  all(
    graph05_trend_audit$right_endpoint_missing == 6L
  ),
  
  all(
    graph05_trend$trend[
      !is.na(graph05_trend$trend)
    ] > 0
  ),
  
  all(
    is.finite(
      graph05_trend$trend[
        !is.na(graph05_trend$trend)
      ]
    )
  )
)

cat("\n=== GRAPH 05: TREND VALIDATION ===\n")

print(
  graph05_trend_audit,
  width = Inf
)


# 6. Calculate the baseline interest level

graph05_baseline_year <- 2014L

graph05_baseline <- graph05_monthly %>%
  filter(year == graph05_baseline_year) %>%
  group_by(
    series,
    series_label
  ) %>%
  summarise(
    baseline_observations = n(),
    
    baseline_interest =
      mean(interest),
    
    .groups = "drop"
  )

stopifnot(
  nrow(graph05_baseline) ==
    length(series_names),
  
  all(
    graph05_baseline$baseline_observations == 12L
  ),
  
  all(
    graph05_baseline$baseline_interest > 0
  )
)

cat("\n=== GRAPH 05: BASELINE INTEREST ===\n")

print(
  graph05_baseline %>%
    mutate(
      baseline_interest =
        round(baseline_interest, 3)
    ),
  
  width = Inf
)


# 7. Normalize the trend relative to the baseline year

graph05_trend <- graph05_trend %>%
  left_join(
    graph05_baseline %>%
      select(
        series,
        baseline_interest
      ),
    
    by = "series"
  ) %>%
  mutate(
    trend_ratio =
      trend / baseline_interest,
    
    trend_change_percent =
      100 * (trend_ratio - 1),
    
    log2_growth =
      log2(trend_ratio)
  )

stopifnot(
  !anyNA(
    graph05_trend$baseline_interest
  ),
  
  all(
    is.finite(
      graph05_trend$trend_ratio[
        !is.na(graph05_trend$trend)
      ]
    )
  )
)


# 8. Prepare the valid trend observations

graph05_plot_data <- graph05_trend %>%
  filter(
    !is.na(trend),
    !is.na(trend_ratio)
  ) %>%
  arrange(series, date)

stopifnot(
  nrow(graph05_plot_data) ==
    length(series_names) *
    (
      nrow(education_plot) -
        graph05_period
    ),
  
  all(
    graph05_plot_data$trend_ratio > 0
  )
)

graph05_first_trend_date <-
  min(graph05_plot_data$date)

graph05_last_trend_date <-
  max(graph05_plot_data$date)


# 9. Calculate the long-term trend statistics

graph05_summary <- graph05_plot_data %>%
  group_by(
    series,
    series_label
  ) %>%
  summarise(
    baseline_interest =
      first(baseline_interest),
    
    initial_trend =
      first(trend),
    
    initial_trend_date =
      first(date),
    
    latest_trend =
      last(trend),
    
    latest_trend_date =
      last(date),
    
    latest_ratio =
      last(trend_ratio),
    
    change_from_baseline =
      100 * (latest_ratio - 1),
    
    peak_trend =
      max(trend),
    
    peak_ratio =
      max(trend_ratio),
    
    peak_trend_date =
      date[which.max(trend)],
    
    minimum_trend =
      min(trend),
    
    minimum_ratio =
      min(trend_ratio),
    
    minimum_trend_date =
      date[which.min(trend)],
    
    change_from_trend_peak =
      100 * (
        latest_trend / peak_trend - 1
      ),
    
    .groups = "drop"
  ) %>%
  arrange(desc(latest_ratio))

stopifnot(
  nrow(graph05_summary) ==
    length(series_names),
  
  all(
    graph05_summary$latest_ratio > 0
  ),
  
  all(
    graph05_summary$peak_ratio >=
      graph05_summary$latest_ratio
  )
)

cat("\n=== GRAPH 05: LONG-TERM TREND SUMMARY ===\n")

print(
  graph05_summary %>%
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 2)
      )
    ),
  
  width = Inf
)


# 10. Calculate changes over the latest twelve trend months

graph05_recent_change <- graph05_plot_data %>%
  group_by(
    series,
    series_label
  ) %>%
  arrange(
    date,
    .by_group = TRUE
  ) %>%
  mutate(
    previous_year_trend =
      lag(trend, 12),
    
    annual_trend_change =
      100 * (
        trend / previous_year_trend - 1
      )
  ) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  select(
    series,
    series_label,
    date,
    previous_year_trend,
    trend,
    annual_trend_change
  ) %>%
  arrange(desc(annual_trend_change))

stopifnot(
  nrow(graph05_recent_change) ==
    length(series_names),
  
  all(
    is.finite(
      graph05_recent_change$annual_trend_change
    )
  )
)

cat("\n=== GRAPH 05: RECENT TREND MOVEMENT ===\n")

print(
  graph05_recent_change %>%
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 2)
      )
    ),
  
  width = Inf
)


# 11. Export the analytical tables

write_csv(
  graph05_baseline,
  "outputs/tables/05_baseline_interest.csv"
)

write_csv(
  graph05_trend,
  "outputs/tables/05_trend_components.csv"
)

write_csv(
  graph05_summary,
  "outputs/tables/05_long_term_trend_summary.csv"
)

write_csv(
  graph05_recent_change,
  "outputs/tables/05_recent_trend_changes.csv"
)

write_csv(
  graph05_trend_audit,
  "outputs/tables/05_trend_validation.csv"
)


# 12. Define the historical reference events

graph05_events <- tibble(
  date = as.Date(
    c(
      "2020-03-01",
      "2022-02-01"
    )
  ),
  
  event = c(
    "COVID-19 pandemic",
    "Full-scale invasion"
  ),
  
  line_type = c(
    "dotted",
    "dashed"
  )
)


# 13. Configure the logarithmic growth scale

graph05_min_ratio <- min(
  graph05_plot_data$trend_ratio
)

graph05_max_ratio <- max(
  graph05_plot_data$trend_ratio
)

graph05_min_power <- min(
  -1,
  floor(log2(graph05_min_ratio))
)

graph05_max_power <- max(
  1,
  ceiling(log2(graph05_max_ratio))
)

graph05_ybreaks <- 2 ^ seq(
  graph05_min_power,
  graph05_max_power,
  by = 1
)

graph05_ylim <- c(
  2 ^ graph05_min_power,
  2 ^ graph05_max_power
)

graph05_format_multiplier <- function(x) {
  
  paste0(
    format(
      x,
      trim = TRUE,
      scientific = FALSE,
      digits = 4
    ),
    "\u00D7"
  )
}

stopifnot(
  all(graph05_ylim > 0),
  
  1 %in% graph05_ybreaks,
  
  min(graph05_plot_data$trend_ratio) >=
    graph05_ylim[1],
  
  max(graph05_plot_data$trend_ratio) <=
    graph05_ylim[2]
)


# 14. Configure the horizontal timeline

graph05_xbreaks <- seq.Date(
  from = as.Date("2014-01-01"),
  to = as.Date("2026-01-01"),
  by = "2 years"
)

graph05_xlim <- c(
  min(education_plot$date),
  max(education_plot$date)
)

graph05_format_month <- function(x) {
  
  paste(
    toupper(
      month.abb[
        as.integer(format(x, "%m"))
      ]
    ),
    format(x, "%Y")
  )
}

graph05_source_period <- paste(
  graph05_format_month(
    min(education_plot$date)
  ),
  
  graph05_format_month(
    max(education_plot$date)
  ),
  
  sep = " - "
)

graph05_trend_period <- paste(
  graph05_format_month(
    graph05_first_trend_date
  ),
  
  graph05_format_month(
    graph05_last_trend_date
  ),
  
  sep = " - "
)


# 15. Prepare the latest trend markers

graph05_endpoints <- graph05_plot_data %>%
  group_by(series) %>%
  slice_max(
    order_by = date,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()

stopifnot(
  nrow(graph05_endpoints) ==
    length(series_names),
  
  all(
    graph05_endpoints$date ==
      graph05_last_trend_date
  )
)


# 16. Prepare the graphical legend

graph05_legend_labels <- c(
  masters = "Master's Degree",
  phd = "PhD Studies",
  internships = "Internships",
  professional_development = "Professional Development",
  erasmus = "Erasmus"
)

graph05_legend_data <- graph05_endpoints %>%
  mutate(
    series = as.character(series)
  ) %>%
  arrange(
    match(series, series_names)
  ) %>%
  mutate(
    x = c(
      0.000,
      0.230,
      0.420,
      0.600,
      0.865
    ),
    
    accent = unname(
      series_palette[series]
    ),
    
    multiplier_label = sprintf(
      "%.2f\u00D7",
      trend_ratio
    ),
    
    label = paste(
      unname(graph05_legend_labels[series]),
      multiplier_label
    )
  )

stopifnot(
  identical(
    graph05_legend_data$series,
    series_names
  ),
  
  !anyNA(graph05_legend_data$label),
  
  !anyNA(graph05_legend_data$accent)
)

graph05_legend <- ggplot(
  graph05_legend_data
) +
  
  geom_segment(
    aes(
      x = x,
      xend = x + 0.025,
      y = 0.5,
      yend = 0.5,
      color = accent
    ),
    
    linewidth = 1.4,
    
    lineend = "round"
  ) +
  
  geom_text(
    aes(
      x = x + 0.034,
      y = 0.5,
      label = label
    ),
    
    family = FONT$body,
    
    size = 3.1,
    
    color = COLORS[["text"]],
    
    hjust = 0
  ) +
  
  scale_color_identity() +
  
  scale_x_continuous(
    limits = c(0, 1),
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    expand = expansion(mult = 0)
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    
    panel.background = element_blank(),
    
    panel.border = element_blank(),
    
    plot.margin = margin(
      t = 0,
      r = 8,
      b = 0,
      l = 8
    )
  )


# 17. Build the long-term trend visualization

graph05_main <- ggplot(
  graph05_plot_data,
  
  aes(
    x = date,
    y = trend_ratio,
    color = series,
    group = series
  )
) +
  
  geom_hline(
    yintercept = graph05_ybreaks[
      graph05_ybreaks != 1
    ],
    
    color = COLORS[["grid"]],
    
    linewidth = 0.35
  ) +
  
  geom_vline(
    xintercept = graph05_xbreaks,
    
    color = COLORS[["grid"]],
    
    linewidth = 0.25,
    
    alpha = 0.65
  ) +
  
  geom_hline(
    yintercept = 1,
    
    color = COLORS[["secondary"]],
    
    linewidth = 0.65,
    
    linetype = "solid",
    
    alpha = 0.85
  ) +
  
  geom_vline(
    data = graph05_events,
    
    aes(
      xintercept = date,
      linetype = line_type
    ),
    
    color = COLORS[["event"]],
    
    linewidth = 0.55,
    
    alpha = 0.85,
    
    show.legend = FALSE
  ) +
  
  scale_linetype_identity() +
  
  geom_line(
    linewidth = 1.25,
    
    lineend = "round",
    
    linejoin = "round"
  ) +
  
  geom_point(
    data = graph05_endpoints,
    
    size = 5.2,
    
    alpha = 0.12,
    
    show.legend = FALSE
  ) +
  
  geom_point(
    data = graph05_endpoints,
    
    size = 2.5,
    
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = series_palette,
    
    breaks = series_names,
    
    labels = unname(
      graph05_legend_labels[series_names]
    ),
    
    drop = FALSE
  ) +
  
  scale_x_date(
    limits = graph05_xlim,
    
    breaks = graph05_xbreaks,
    
    date_labels = "%Y",
    
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    trans = "log2",
    
    limits = graph05_ylim,
    
    breaks = graph05_ybreaks,
    
    labels = graph05_format_multiplier,
    
    expand = expansion(
      mult = c(0.055, 0.09)
    )
  ) +
  
  theme_research() +
  
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    
    panel.background = element_blank(),
    
    panel.border = element_blank(),
    
    panel.grid = element_blank(),
    
    axis.text.y = element_text(
      family = FONT$mono,
      
      size = 10,
      
      color = COLORS[["secondary"]],
      
      margin = margin(r = 10)
    ),
    
    axis.text.x = element_text(
      family = FONT$mono,
      
      size = 10,
      
      color = COLORS[["secondary"]],
      
      margin = margin(t = 9)
    ),
    
    axis.title = element_blank(),
    
    axis.ticks = element_blank(),
    
    axis.line = element_blank(),
    
    legend.position = "none",
    
    plot.margin = margin(
      t = 8,
      r = 8,
      b = 8,
      l = 8
    )
  )


# 18. Create the editorial header and footer

graph05_text <- function(
    label,
    top,
    size,
    family = FONT$body,
    color = COLORS[["secondary"]],
    face = "plain",
    x = grid::unit(8, "pt"),
    lineheight = 1.05
) {
  
  grid::textGrob(
    label = label,
    
    x = x,
    
    y = grid::unit(1, "npc") -
      grid::unit(top, "pt"),
    
    just = c(
      "left",
      "top"
    ),
    
    gp = grid::gpar(
      fontfamily = family,
      
      fontsize = size,
      
      fontface = face,
      
      col = color,
      
      lineheight = lineheight
    )
  )
}

graph05_rule <- function(top) {
  
  y <- grid::unit(1, "npc") -
    grid::unit(top, "pt")
  
  grid::segmentsGrob(
    x0 = grid::unit(
      8,
      "pt"
    ),
    
    x1 = grid::unit(1, "npc") -
      grid::unit(8, "pt"),
    
    y0 = y,
    
    y1 = y,
    
    gp = grid::gpar(
      col = COLORS[["grid"]],
      
      lwd = 0.8
    )
  )
}

graph05_wrap_text <- function(grob) {
  
  patchwork::wrap_elements(
    full = grob,
    
    clip = FALSE
  ) +
    
    theme_void() +
    
    theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        0, 0, 0, 0
      )
    )
}

graph05_header <- graph05_wrap_text(
  
  grid::grobTree(
    
    graph05_text(
      label = "05 / LONG-TERM TRENDS",
      
      top = 3,
      
      size = 10,
      
      family = FONT$mono,
      
      color = COLORS[["secondary"]]
    ),
    
    graph05_text(
      label = "Beneath the fluctuations.",
      
      top = 21,
      
      size = 40,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold"
    ),
    
    graph05_text(
      label = paste0(
        "Long-term search interest relative to ",
        "each pathway's 2014 annual mean."
      ),
      
      top = 72,
      
      size = 12,
      
      family = FONT$body,
      
      color = COLORS[["secondary"]]
    ),
    
    graph05_rule(
      top = 93
    )
  )
)

graph05_right_column <- grid::unit(
  0.53,
  "npc"
)

graph05_footer <- graph05_wrap_text(
  
  grid::grobTree(
    
    graph05_rule(
      top = 0
    ),
    
    graph05_text(
      label = "DATA SOURCE",
      
      top = 9,
      
      size = 8.5,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold"
    ),
    
    graph05_text(
      label = paste0(
        "Google Trends | Ukraine | ",
        graph05_source_period
      ),
      
      top = 22,
      
      size = 8.5
    ),
    
    graph05_text(
      label = paste0(
        "Trend: ",
        graph05_trend_period,
        " | No endpoint extrapolation"
      ),
      
      top = 34,
      
      size = 8.5
    ),
    
    graph05_text(
      label = "EDUCATION IN TIMES OF UNCERTAINTY  /  05",
      
      top = 48,
      
      size = 7.5,
      
      family = FONT$mono,
      
      color = COLORS[["muted"]]
    ),
    
    graph05_text(
      label = "HOW TO READ",
      
      top = 9,
      
      size = 8.5,
      
      family = FONT$heading,
      
      color = COLORS[["text"]],
      
      face = "bold",
      
      x = graph05_right_column
    ),
    
    graph05_text(
      label = paste0(
        "Centered 2\u00D712 moving average | ",
        "Log2 scale | 2014 mean = 1\u00D7"
      ),
      
      top = 22,
      
      size = 8.5,
      
      x = graph05_right_column
    ),
    
    graph05_text(
      label = paste0(
        "Legend values: latest trend multipliers ",
        "(MAY 2026)"
      ),
      
      top = 34,
      
      size = 8.5,
      
      x = graph05_right_column
    ),
    
    graph05_text(
      label = paste0(
        "Dotted: COVID-19 (Mar 2020) | ",
        "Dashed: invasion (Feb 2022)"
      ),
      
      top = 46,
      
      size = 8.5,
      
      x = graph05_right_column
    )
  )
)


# 19. Assemble the editorial visualization

graph05 <- wrap_plots(
  graph05_header,
  
  graph05_legend,
  
  graph05_main,
  
  graph05_footer,
  
  ncol = 1,
  
  heights = grid::unit(
    c(
      1.36,
      0.28,
      1,
      0.84
    ),
    
    c(
      "in",
      "in",
      "null",
      "in"
    )
  )
) +
  
  plot_annotation(
    
    theme = theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        
        color = NA
      ),
      
      plot.margin = margin(
        t = 14,
        r = 28,
        b = 12,
        l = 28
      )
    )
  )


# 20. Display and export the final visualization

print(graph05)

save_research_plot(
  plot = graph05,
  
  filename = "05_beneath_the_fluctuations.png",
  
  width = 12.8,
  
  height = 7.2,
  
  dpi = 300
)


# 21. Print the final analytical report

cat("\n=== GRAPH 05 COMPLETED ===\n")

cat(
  "Visualization: Relative Long-Term Trend Chart\n"
)

cat(
  "Educational pathways:",
  length(series_names),
  "\n"
)

cat(
  "Original observations:",
  nrow(graph05_monthly),
  "\n"
)

cat(
  "Valid trend observations:",
  nrow(graph05_plot_data),
  "\n"
)

cat(
  "Unavailable endpoint values:",
  sum(is.na(graph05_trend$trend)),
  "\n"
)

cat(
  "Unavailable left endpoint values per series:",
  6,
  "\n"
)

cat(
  "Unavailable right endpoint values per series:",
  6,
  "\n"
)

cat(
  "First trend date:",
  format(
    graph05_first_trend_date,
    "%Y-%m"
  ),
  "\n"
)

cat(
  "Last trend date:",
  format(
    graph05_last_trend_date,
    "%Y-%m"
  ),
  "\n"
)

cat(
  "Trend estimator: Centered 2x12 moving average\n"
)

cat(
  "Baseline year:",
  graph05_baseline_year,
  "\n"
)

cat(
  "Baseline multiplier: 1x\n"
)

cat(
  "Vertical scale: Logarithmic, base 2\n"
)

cat(
  "Endpoint extrapolation: None\n"
)

cat(
  "Legend values: Latest trend multipliers\n"
)

cat(
  "Highest relative trend:",
  as.character(
    graph05_summary$series_label[1]
  ),
  "\n"
)

cat(
  "Highest relative trend multiplier:",
  sprintf(
    "%.2fx",
    graph05_summary$latest_ratio[1]
  ),
  "\n"
)

cat("Resolution: 3840 x 2160 pixels\n")

cat("Aspect ratio: 16:9\n")

cat("Design: Dark Editorial / Electric\n")

cat(
  "Output: outputs/figures/05_beneath_the_fluctuations.png\n"
)



# Stage 7: Autocorrelation Structure
# Graph 06: The Memory of Time.

# 1. Validate the required project objects

library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(patchwork)

stopifnot(
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot")
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. Define the autocorrelation parameters

graph06_max_lag <- 36L

graph06_annual_lags <- c(
  12L,
  24L,
  36L
)

graph06_key_lags <- c(
  1L,
  2L,
  6L,
  8L,
  12L,
  24L,
  36L
)

graph06_confidence_level <- 0.95

graph06_z_value <- qnorm(
  (1 + graph06_confidence_level) / 2
)

graph06_variants <- c(
  "Original",
  "First difference"
)

graph06_statistics <- c(
  "ACF",
  "PACF"
)


# 3. Validate the monthly time series

stopifnot(
  all(series_names %in% names(education_plot)),
  !anyNA(education_plot),
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  ),
  nrow(education_plot) >
    graph06_max_lag + 1L
)

graph06_series_audit <- tibble(
  series = series_names,
  series_label = unname(
    series_labels[series_names]
  ),
  original_observations = nrow(education_plot),
  differenced_observations = nrow(education_plot) - 1L,
  original_sd = vapply(
    series_names,
    function(id) {
      sd(education_plot[[id]])
    },
    numeric(1)
  ),
  differenced_sd = vapply(
    series_names,
    function(id) {
      sd(diff(education_plot[[id]]))
    },
    numeric(1)
  )
)

stopifnot(
  all(graph06_series_audit$original_sd > 0),
  all(graph06_series_audit$differenced_sd > 0)
)

cat("\n=== GRAPH 06: SERIES VALIDATION ===\n")

print(
  graph06_series_audit,
  width = Inf
)


# 4. Define the ACF and PACF calculation function

calculate_graph06_correlations <- function(
    values,
    series_id,
    variant_name
) {
  
  values <- as.numeric(values)
  
  n_obs <- length(values)
  
  stopifnot(
    n_obs > graph06_max_lag,
    all(is.finite(values)),
    sd(values) > 0
  )
  
  acf_result <- stats::acf(
    values,
    lag.max = graph06_max_lag,
    type = "correlation",
    plot = FALSE,
    demean = TRUE,
    na.action = na.fail
  )
  
  pacf_result <- stats::pacf(
    values,
    lag.max = graph06_max_lag,
    plot = FALSE,
    na.action = na.fail
  )
  
  acf_data <- tibble(
    lag = as.integer(
      as.numeric(acf_result$lag)
    ),
    coefficient = as.numeric(
      acf_result$acf
    ),
    statistic = "ACF"
  ) %>%
    filter(lag > 0L)
  
  pacf_data <- tibble(
    lag = as.integer(
      as.numeric(pacf_result$lag)
    ),
    coefficient = as.numeric(
      pacf_result$acf
    ),
    statistic = "PACF"
  )
  
  reference_limit <-
    graph06_z_value / sqrt(n_obs)
  
  bind_rows(
    acf_data,
    pacf_data
  ) %>%
    mutate(
      series = series_id,
      series_label = series_labels[[series_id]],
      variant = variant_name,
      observations = n_obs,
      upper_bound = reference_limit,
      lower_bound = -reference_limit,
      exceeds_reference =
        abs(coefficient) > reference_limit,
      is_annual_lag =
        lag %in% graph06_annual_lags
    )
}


# 5. Calculate correlations for both data representations

graph06_results <- bind_rows(
  
  lapply(
    series_names,
    function(series_id) {
      
      original_values <-
        education_plot[[series_id]]
      
      differenced_values <-
        diff(original_values)
      
      bind_rows(
        calculate_graph06_correlations(
          values = original_values,
          series_id = series_id,
          variant_name = "Original"
        ),
        calculate_graph06_correlations(
          values = differenced_values,
          series_id = series_id,
          variant_name = "First difference"
        )
      )
    }
  )
  
) %>%
  mutate(
    series = factor(
      series,
      levels = series_names
    ),
    series_label = factor(
      series_label,
      levels = unname(series_labels)
    ),
    statistic = factor(
      statistic,
      levels = graph06_statistics
    ),
    variant = factor(
      variant,
      levels = graph06_variants
    )
  ) %>%
  arrange(
    series,
    variant,
    statistic,
    lag
  )


# 6. Validate the correlation results

graph06_expected_rows <-
  length(series_names) *
  length(graph06_variants) *
  length(graph06_statistics) *
  graph06_max_lag

stopifnot(
  nrow(graph06_results) ==
    graph06_expected_rows,
  !anyNA(graph06_results),
  all(
    is.finite(
      graph06_results$coefficient
    )
  ),
  all(
    abs(graph06_results$coefficient) <=
      1 + 1e-8
  ),
  all(
    graph06_results$lag >= 1L &
      graph06_results$lag <= graph06_max_lag
  )
)

graph06_lag_audit <- graph06_results %>%
  group_by(
    series,
    variant,
    statistic
  ) %>%
  summarise(
    calculated_lags = n(),
    unique_lags = n_distinct(lag),
    first_lag = min(lag),
    last_lag = max(lag),
    consistent =
      calculated_lags == graph06_max_lag &
      unique_lags == graph06_max_lag &
      first_lag == 1L &
      last_lag == graph06_max_lag,
    .groups = "drop"
  )

stopifnot(
  all(graph06_lag_audit$consistent)
)

cat("\n=== GRAPH 06: CORRELATION VALIDATION ===\n")

cat(
  "Expected coefficients:",
  graph06_expected_rows,
  "\n"
)

cat(
  "Calculated coefficients:",
  nrow(graph06_results),
  "\n"
)

cat(
  "Lag consistency:",
  all(graph06_lag_audit$consistent),
  "\n"
)


# 7. Calculate summary statistics

graph06_summary <- graph06_results %>%
  group_by(
    series,
    series_label,
    variant,
    statistic
  ) %>%
  summarise(
    observations = first(observations),
    calculated_lags = n(),
    reference_limit = first(upper_bound),
    exceeding_lags = sum(exceeds_reference),
    exceeding_share =
      100 * exceeding_lags /
      calculated_lags,
    positive_exceedances = sum(
      coefficient > upper_bound
    ),
    negative_exceedances = sum(
      coefficient < lower_bound
    ),
    strongest_lag =
      lag[which.max(abs(coefficient))],
    strongest_coefficient =
      coefficient[which.max(abs(coefficient))],
    annual_lags_exceeding = sum(
      is_annual_lag & exceeds_reference
    ),
    .groups = "drop"
  )

cat("\n=== GRAPH 06: AUTOCORRELATION SUMMARY ===\n")

print(
  graph06_summary %>%
    mutate(
      across(
        c(
          reference_limit,
          exceeding_share,
          strongest_coefficient
        ),
        ~ round(.x, 3)
      )
    ),
  n = Inf,
  width = Inf
)


# 8. Extract the key correlation lags

graph06_selected_lags <- graph06_results %>%
  filter(
    lag %in% graph06_key_lags
  ) %>%
  select(
    series,
    series_label,
    variant,
    statistic,
    lag,
    coefficient
  ) %>%
  pivot_wider(
    names_from = lag,
    values_from = coefficient,
    names_prefix = "lag_"
  ) %>%
  arrange(
    series,
    variant,
    statistic
  )

cat("\n=== GRAPH 06: KEY CORRELATION LAGS ===\n")

print(
  graph06_selected_lags %>%
    mutate(
      across(
        starts_with("lag_"),
        ~ round(.x, 3)
      )
    ),
  n = Inf,
  width = Inf
)


# 9. Compare original and first-differenced series

graph06_difference_comparison <-
  graph06_results %>%
  select(
    series,
    series_label,
    statistic,
    lag,
    variant,
    coefficient
  ) %>%
  mutate(
    variant = if_else(
      variant == "Original",
      "original",
      "first_difference"
    )
  ) %>%
  pivot_wider(
    names_from = variant,
    values_from = coefficient
  ) %>%
  mutate(
    coefficient_change =
      first_difference - original,
    absolute_dependence_reduction =
      abs(original) -
      abs(first_difference)
  ) %>%
  arrange(
    series,
    statistic,
    lag
  )

cat("\n=== GRAPH 06: EFFECT OF DIFFERENCING ===\n")

print(
  graph06_difference_comparison %>%
    filter(
      statistic == "ACF",
      lag %in% c(1L, 12L, 24L, 36L)
    ) %>%
    mutate(
      across(
        c(
          original,
          first_difference,
          coefficient_change,
          absolute_dependence_reduction
        ),
        ~ round(.x, 3)
      )
    ),
  n = Inf,
  width = Inf
)


# 10. Identify annual correlation patterns

graph06_seasonal_summary <- graph06_results %>%
  filter(
    is_annual_lag,
    statistic == "ACF"
  ) %>%
  select(
    series,
    series_label,
    variant,
    lag,
    coefficient,
    exceeds_reference
  ) %>%
  arrange(
    series,
    variant,
    lag
  )

cat("\n=== GRAPH 06: ANNUAL AUTOCORRELATIONS ===\n")

print(
  graph06_seasonal_summary %>%
    mutate(
      coefficient = round(coefficient, 3)
    ),
  n = Inf,
  width = Inf
)


# 11. Export the analytical tables

write_csv(
  graph06_results,
  "outputs/tables/06_acf_pacf_coefficients.csv"
)

write_csv(
  graph06_summary,
  "outputs/tables/06_autocorrelation_summary.csv"
)

write_csv(
  graph06_selected_lags,
  "outputs/tables/06_key_correlation_lags.csv"
)

write_csv(
  graph06_difference_comparison,
  "outputs/tables/06_differencing_comparison.csv"
)

write_csv(
  graph06_seasonal_summary,
  "outputs/tables/06_annual_autocorrelations.csv"
)

write_csv(
  graph06_lag_audit,
  "outputs/tables/06_lag_validation.csv"
)

write_csv(
  graph06_series_audit,
  "outputs/tables/06_series_validation.csv"
)


# 12. Define compact pathway labels and colors

graph06_short_labels <- c(
  masters = "MASTER'S\nDEGREE",
  phd = "PHD\nSTUDIES",
  internships = "INTERNSHIPS",
  professional_development =
    "PROFESSIONAL\nDEVELOPMENT",
  erasmus = "ERASMUS"
)

graph06_strip_colors <- stats::setNames(
  unname(series_palette[series_names]),
  unname(graph06_short_labels[series_names])
)

stopifnot(
  !anyNA(series_palette[series_names]),
  !anyNA(graph06_short_labels[series_names])
)


# 13. Prepare the original-series visualization data

graph06_plot_data <- graph06_results %>%
  filter(
    variant == "Original"
  ) %>%
  mutate(
    pathway = factor(
      graph06_short_labels[
        as.character(series)
      ],
      levels = unname(
        graph06_short_labels[series_names]
      )
    ),
    statistic = factor(
      statistic,
      levels = c("ACF", "PACF")
    )
  )

stopifnot(
  nrow(graph06_plot_data) ==
    length(series_names) *
    length(graph06_statistics) *
    graph06_max_lag
)


# 14. Prepare the reference bounds

graph06_bounds <- graph06_plot_data %>%
  distinct(
    pathway,
    statistic,
    upper_bound,
    lower_bound
  )

stopifnot(
  nrow(graph06_bounds) ==
    length(series_names) *
    length(graph06_statistics)
)

graph06_reference_limit <- unique(
  graph06_bounds$upper_bound
)

stopifnot(
  length(graph06_reference_limit) == 1L
)

cat("\n=== GRAPH 06: REFERENCE BOUNDS ===\n")

cat(
  "Original series:",
  sprintf(
    "+/- %.4f",
    graph06_reference_limit
  ),
  "\n"
)

cat(
  "First-differenced series:",
  sprintf(
    "+/- %.4f",
    graph06_z_value /
      sqrt(nrow(education_plot) - 1L)
  ),
  "\n"
)


# 15. Build the faceted ACF and PACF matrix

graph06_matrix <- ggplot(
  graph06_plot_data,
  aes(
    x = lag,
    y = coefficient
  )
) +
  geom_hline(
    yintercept = c(
      -1,
      -0.5,
      0.5,
      1
    ),
    color = COLORS[["grid"]],
    linewidth = 0.28
  ) +
  geom_vline(
    xintercept = graph06_annual_lags,
    color = COLORS[["event"]],
    linewidth = 0.35,
    linetype = "dotted",
    alpha = 0.65
  ) +
  geom_rect(
    data = graph06_bounds,
    aes(
      xmin = 0.4,
      xmax = graph06_max_lag + 0.6,
      ymin = lower_bound,
      ymax = upper_bound
    ),
    inherit.aes = FALSE,
    fill = COLORS[["secondary"]],
    color = NA,
    alpha = 0.035
  ) +
  geom_hline(
    data = graph06_bounds,
    aes(yintercept = upper_bound),
    color = COLORS[["secondary"]],
    linewidth = 0.35,
    linetype = "dashed",
    alpha = 0.8
  ) +
  geom_hline(
    data = graph06_bounds,
    aes(yintercept = lower_bound),
    color = COLORS[["secondary"]],
    linewidth = 0.35,
    linetype = "dashed",
    alpha = 0.8
  ) +
  geom_hline(
    yintercept = 0,
    color = COLORS[["secondary"]],
    linewidth = 0.45
  ) +
  geom_segment(
    aes(
      xend = lag,
      y = 0,
      yend = coefficient,
      color = series
    ),
    linewidth = 0.58,
    lineend = "round"
  ) +
  geom_point(
    aes(color = series),
    size = 0.95
  ) +
  geom_point(
    data = graph06_plot_data %>%
      filter(is_annual_lag),
    aes(color = series),
    size = 1.9
  ) +
  scale_color_manual(
    values = series_palette,
    breaks = series_names,
    drop = FALSE
  ) +
  scale_x_continuous(
    limits = c(
      0.4,
      graph06_max_lag + 0.6
    ),
    breaks = c(
      1,
      12,
      24,
      36
    ),
    expand = expansion(mult = 0)
  ) +
  scale_y_continuous(
    limits = c(-1, 1),
    breaks = c(
      -1,
      -0.5,
      0,
      0.5,
      1
    ),
    expand = expansion(
      mult = c(0.035, 0.035)
    )
  ) +
  facet_grid(
    rows = vars(pathway),
    cols = vars(statistic),
    switch = "y",
    scales = "fixed"
  ) +
  labs(
    x = "Lag (months)",
    y = NULL
  ) +
  theme_research() +
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid = element_blank(),
    strip.text.x = element_text(
      family = FONT$heading,
      face = "bold",
      size = 15.5,
      color = COLORS[["text"]],
      margin = margin(b = 8)
    ),
    strip.text.y.left = element_text(
      family = FONT$heading,
      face = "bold",
      angle = 0,
      size = 7.8,
      color = COLORS[["text"]],
      hjust = 1,
      lineheight = 1.05,
      margin = margin(r = 8)
    ),
    strip.background = element_blank(),
    strip.placement = "outside",
    panel.spacing.x = grid::unit(
      12,
      "pt"
    ),
    panel.spacing.y = grid::unit(
      14,
      "pt"
    ),
    axis.text = element_text(
      family = FONT$mono,
      size = 7.1,
      color = COLORS[["secondary"]]
    ),
    axis.text.x = element_text(
      margin = margin(t = 5)
    ),
    axis.text.y = element_text(
      margin = margin(r = 5)
    ),
    axis.title.x = element_text(
      family = FONT$mono,
      size = 9.2,
      color = COLORS[["secondary"]],
      margin = margin(t = 9)
    ),
    axis.title.y = element_blank(),
    axis.ticks = element_blank(),
    axis.line = element_blank(),
    legend.position = "none",
    plot.margin = margin(
      t = 8,
      r = 6,
      b = 10,
      l = 6
    )
  )


# 16. Construct the colored facet labels

graph06_matrix_grob <- ggplot2::ggplotGrob(graph06_matrix)

graph06_strip_indices <- which(
  grepl("^strip-l", graph06_matrix_grob$layout$name)
)

graph06_strip_indices <- graph06_strip_indices[
  order(graph06_matrix_grob$layout$t[graph06_strip_indices])
]

stopifnot(
  length(graph06_strip_indices) == length(series_names),
  !anyDuplicated(graph06_matrix_grob$layout$t[graph06_strip_indices])
)

graph06_strip_columns <- unique(
  graph06_matrix_grob$layout$l[graph06_strip_indices]
)

stopifnot(
  length(graph06_strip_columns) == 1L,
  all(
    graph06_matrix_grob$layout$l[graph06_strip_indices] ==
      graph06_matrix_grob$layout$r[graph06_strip_indices]
  )
)

graph06_strip_width <- grid::unit(78, "pt")

graph06_matrix_grob$widths[graph06_strip_columns] <-
  graph06_strip_width

for (j in seq_along(graph06_strip_indices)) {
  i <- graph06_strip_indices[j]
  series_id <- series_names[j]
  
  graph06_matrix_grob$grobs[[i]] <- grid::textGrob(
    label = unname(graph06_short_labels[series_id]),
    x = grid::unit(1, "npc") - grid::unit(8, "pt"),
    y = grid::unit(0.5, "npc"),
    just = c("right", "centre"),
    gp = grid::gpar(
      fontfamily = FONT$heading,
      fontface = "bold",
      fontsize = 7.8,
      col = unname(series_palette[series_id]),
      lineheight = 1.05
    )
  )
  
  graph06_matrix_grob$layout$clip[i] <- "off"
}

graph06_matrix_colored <- patchwork::wrap_elements(
  full = graph06_matrix_grob,
  clip = FALSE
) +
  theme_void() +
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    plot.margin = margin(0, 0, 0, 0)
  )


# 17. Create the editorial header and footer

graph06_text <- function(
    label,
    top,
    size,
    family = FONT$body,
    color = COLORS[["secondary"]],
    face = "plain",
    x = grid::unit(15, "pt"),
    lineheight = 1.05
) {
  
  grid::textGrob(
    label = label,
    x = x,
    y = grid::unit(1, "npc") -
      grid::unit(top, "pt"),
    just = c(
      "left",
      "top"
    ),
    gp = grid::gpar(
      fontfamily = family,
      fontsize = size,
      fontface = face,
      col = color,
      lineheight = lineheight
    )
  )
}

graph06_rule <- function(top) {
  
  y <- grid::unit(1, "npc") -
    grid::unit(top, "pt")
  
  grid::segmentsGrob(
    x0 = grid::unit(15, "pt"),
    x1 = grid::unit(1, "npc") -
      grid::unit(15, "pt"),
    y0 = y,
    y1 = y,
    gp = grid::gpar(
      col = COLORS[["grid"]],
      lwd = 0.8
    )
  )
}

graph06_wrap_text <- function(grob) {
  
  patchwork::wrap_elements(
    full = grob,
    clip = FALSE
  ) +
    theme_void() +
    theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        color = NA
      ),
      plot.margin = margin(
        0, 0, 0, 0
      )
    )
}

graph06_header <- graph06_wrap_text(
  
  grid::grobTree(
    
    graph06_text(
      label = "06 / AUTOCORRELATION STRUCTURE",
      top = 3,
      size = 9,
      family = FONT$mono,
      color = COLORS[["secondary"]]
    ),
    
    graph06_text(
      label = "The memory of time.",
      top = 23,
      size = 29,
      family = FONT$heading,
      color = COLORS[["text"]],
      face = "bold",
      lineheight = 1
    ),
    
    graph06_text(
      label = paste0(
        "Short-term and seasonal dependencies ",
        "across 36 monthly lags."
      ),
      top = 65,
      size = 10.2,
      family = FONT$body,
      color = COLORS[["secondary"]]
    ),
    
    graph06_rule(
      top = 91
    )
  )
)

graph06_right_column <- grid::unit(
  0.53,
  "npc"
)

graph06_footer <- graph06_wrap_text(
  
  grid::grobTree(
    
    graph06_rule(
      top = 0
    ),
    
    graph06_text(
      label = "DATA SOURCE",
      top = 10,
      size = 7.8,
      family = FONT$heading,
      color = COLORS[["text"]],
      face = "bold"
    ),
    
    graph06_text(
      label = "Google Trends | Ukraine",
      top = 21,
      size = 7.8
    ),
    
    graph06_text(
      label = "JAN 2014 - NOV 2026 | Original series",
      top = 31,
      size = 7.1,
      family = FONT$mono
    ),
    
    graph06_text(
      label = "Lags 1-36 | Lag zero excluded",
      top = 42,
      size = 7.8
    ),
    
    graph06_text(
      label = "ACF: overall | PACF: partial dependence",
      top = 52,
      size = 7.8
    ),
    
    graph06_text(
      label = "HOW TO READ",
      top = 10,
      size = 7.8,
      family = FONT$heading,
      color = COLORS[["text"]],
      face = "bold",
      x = graph06_right_column
    ),
    
    graph06_text(
      label = "Dashed: approx. 95% white-noise bounds",
      top = 21,
      size = 7.8,
      x = graph06_right_column
    ),
    
    graph06_text(
      label = paste0(
        "Reference bounds: \u00B1",
        sprintf("%.3f", graph06_reference_limit),
        " (pointwise)"
      ),
      top = 31,
      size = 7.8,
      x = graph06_right_column
    ),
    
    graph06_text(
      label = "Dotted lines / larger dots: lags 12, 24, 36",
      top = 42,
      size = 7.8,
      x = graph06_right_column
    ),
    
    graph06_text(
      label = "Raw-series correlations may reflect trends",
      top = 52,
      size = 7.8,
      x = graph06_right_column
    ),
    
    graph06_text(
      label = "EDUCATION IN TIMES OF UNCERTAINTY  /  06",
      top = 65,
      size = 7,
      family = FONT$mono,
      color = COLORS[["muted"]]
    )
  )
)


# 18. Assemble the final A4 visualization

graph06 <- patchwork::wrap_plots(
  list(
    graph06_header,
    graph06_matrix_colored,
    graph06_footer
  ),
  ncol = 1,
  heights = grid::unit(
    c(
      1.38,
      1,
      1.02
    ),
    c(
      "in",
      "null",
      "in"
    )
  )
) +
  plot_annotation(
    theme = theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        color = NA
      ),
      plot.margin = margin(
        t = 10,
        r = 20,
        b = 10,
        l = 20
      )
    )
  )


# 19. Display, export and print the final analytical report

print(graph06)

save_research_plot(
  plot = graph06,
  filename = "06_the_memory_of_time.png",
  width = 8.0,
  height = 11.3,
  dpi = 300
)

cat("\n=== GRAPH 06 COMPLETED ===\n")

cat(
  "Visualization: ACF and PACF Matrix\n"
)

cat(
  "Educational pathways:",
  length(series_names),
  "\n"
)

cat(
  "Original observations per series:",
  nrow(education_plot),
  "\n"
)

cat(
  "Differenced observations per series:",
  nrow(education_plot) - 1L,
  "\n"
)

cat(
  "Maximum lag:",
  graph06_max_lag,
  "months\n"
)

cat(
  "Annual lags:",
  paste(
    graph06_annual_lags,
    collapse = ", "
  ),
  "\n"
)

cat(
  "Total calculated coefficients:",
  nrow(graph06_results),
  "\n"
)

cat(
  "Plotted coefficients:",
  nrow(graph06_plot_data),
  "\n"
)

cat(
  "Data representations: Original and first difference\n"
)

cat(
  "Displayed representation: Original series\n"
)

cat(
  "Reference level: Approximate 95% white-noise bounds\n"
)

cat(
  "Correlation scale: Fixed from -1 to +1\n"
)

cat(
  "Lag zero: Excluded\n"
)

cat(
  "Lag validation:",
  all(graph06_lag_audit$consistent),
  "\n"
)

cat(
  "Resolution: 2400 x 3390 pixels\n"
)

cat(
  "Format: A4 portrait proportions\n"
)

cat(
  "Design: Dark Editorial / Electric\n"
)

cat(
  "Output: outputs/figures/06_the_memory_of_time.png\n"
)




# Stage 8: Selected Temporal Dependencies
# Graph 07: Does the Past Predict the Present?


# 1. Validate the project objects and monthly data

library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(patchwork)

stopifnot(
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot"),
  all(series_names %in% names(education_plot)),
  inherits(education_plot$date, "Date"),
  !anyNA(education_plot),
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  ),
  nrow(education_plot) > 37L
)

if (!exists("graph06_results")) {
  stop("Run Stage 7: Graph 06 (The Memory of Time) before Stage 8.")
}

stopifnot(
  all(
    c(
      "series", "variant", "statistic",
      "lag", "coefficient", "observations"
    ) %in% names(graph06_results)
  )
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. Define the selected pathways and lag-specific research questions

graph07_series <- c(
  "masters",
  "phd",
  "internships"
)

graph07_selection <- tibble::tibble(
  series = rep(graph07_series, each = 4L),
  lag_months = c(
    1L, 6L, 12L, 24L,
    1L, 2L, 12L, 36L,
    1L, 8L, 12L, 36L
  ),
  lag_order = rep(1:4, 3L),
  reason = c(
    "Short-term baseline",
    "Weak half-year dependence",
    "Annual recurrence",
    "Two-year recurrence",
    "Strong short-term dependence",
    "Positive ACF / negative PACF",
    "Annual comparison",
    "Long-lag contrast",
    "Short-term baseline",
    "Intermediate ACF peak",
    "Annual comparison",
    "Weak long-lag dependence"
  )
) %>%
  mutate(
    series_label = unname(series_labels[series])
  )

stopifnot(
  all(graph07_series %in% series_names),
  all(graph07_series %in% names(series_palette)),
  nrow(graph07_selection) == 12L,
  !anyDuplicated(graph07_selection[c("series", "lag_months")]),
  all(graph07_selection$lag_months > 0L),
  all(graph07_selection$lag_months <= 36L),
  all(graph07_selection$lag_months < nrow(education_plot)),
  !anyNA(graph07_selection)
)


# 3. Extract and independently validate the ACF and PACF coefficients

graph07_reference <- graph06_results %>%
  filter(
    variant == "Original",
    statistic %in% c("ACF", "PACF")
  ) %>%
  transmute(
    series = as.character(series),
    lag_months = as.integer(lag),
    statistic = as.character(statistic),
    coefficient = as.numeric(coefficient),
    observations = as.integer(observations)
  ) %>%
  semi_join(
    graph07_selection,
    by = c("series", "lag_months")
  )

stopifnot(
  nrow(graph07_reference) == 24L,
  !anyDuplicated(graph07_reference[c("series", "lag_months", "statistic")]),
  all(graph07_reference$observations == nrow(education_plot)),
  all(is.finite(graph07_reference$coefficient))
)

graph07_reference_wide <- graph07_reference %>%
  select(-observations) %>%
  pivot_wider(
    names_from = statistic,
    values_from = coefficient
  ) %>%
  rename(
    acf = ACF,
    pacf = PACF
  )

graph07_selection <- graph07_selection %>%
  left_join(
    graph07_reference_wide,
    by = c("series", "lag_months")
  ) %>%
  mutate(
    reference_limit = stats::qnorm(0.975) / sqrt(nrow(education_plot))
  )

stopifnot(
  !anyNA(graph07_selection),
  nrow(graph07_selection) == 12L
)

graph07_reference_audit <- bind_rows(
  lapply(
    graph07_series,
    function(id) {
      x <- education_plot[[id]]
      
      stopifnot(
        is.numeric(x),
        all(is.finite(x)),
        stats::sd(x) > 0
      )
      
      selected <- graph07_selection %>%
        filter(series == id)
      
      a <- as.numeric(
        stats::acf(
          x,
          lag.max = 36L,
          type = "correlation",
          plot = FALSE,
          demean = TRUE,
          na.action = na.fail
        )$acf
      )
      
      p <- as.numeric(
        stats::pacf(
          x,
          lag.max = 36L,
          plot = FALSE,
          na.action = na.fail
        )$acf
      )
      
      selected %>%
        transmute(
          series,
          lag_months,
          acf_error = abs(acf - a[lag_months + 1L]),
          pacf_error = abs(pacf - p[lag_months]),
          consistent = acf_error < 1e-10 & pacf_error < 1e-10
        )
    }
  )
)

stopifnot(all(graph07_reference_audit$consistent))


# 4. Prepare the selected monthly time series

graph07_monthly <- education_plot %>%
  select(date, all_of(graph07_series)) %>%
  pivot_longer(
    cols = all_of(graph07_series),
    names_to = "series",
    values_to = "interest"
  ) %>%
  mutate(
    series_label = unname(series_labels[series])
  ) %>%
  arrange(match(series, graph07_series), date)

stopifnot(
  nrow(graph07_monthly) == nrow(education_plot) * length(graph07_series),
  is.numeric(graph07_monthly$interest),
  all(is.finite(graph07_monthly$interest)),
  all(graph07_monthly$interest >= 0 & graph07_monthly$interest <= 100)
)


# 5. Construct and validate the lagged observation pairs

graph07_pairs <- bind_rows(
  lapply(
    seq_len(nrow(graph07_selection)),
    function(i) {
      id <- graph07_selection$series[[i]]
      k <- graph07_selection$lag_months[[i]]
      
      graph07_monthly %>%
        filter(series == id) %>%
        arrange(date) %>%
        mutate(
          lag_months = k,
          lagged_date = dplyr::lag(date, n = k),
          lagged_interest = dplyr::lag(interest, n = k),
          current_interest = interest
        ) %>%
        filter(!is.na(lagged_date)) %>%
        select(
          series,
          series_label,
          lag_months,
          date,
          lagged_date,
          lagged_interest,
          current_interest
        )
    }
  )
) %>%
  mutate(
    current_month_id = as.integer(format(date, "%Y")) * 12L +
      as.integer(format(date, "%m")),
    lagged_month_id = as.integer(format(lagged_date, "%Y")) * 12L +
      as.integer(format(lagged_date, "%m")),
    actual_lag = current_month_id - lagged_month_id
  ) %>%
  arrange(match(series, graph07_series), lag_months, date)

stopifnot(
  !anyNA(graph07_pairs),
  all(graph07_pairs$actual_lag == graph07_pairs$lag_months),
  all(graph07_pairs$lagged_date < graph07_pairs$date),
  !anyDuplicated(graph07_pairs[c("series", "lag_months", "date")]),
  nrow(graph07_pairs) == sum(nrow(education_plot) - graph07_selection$lag_months)
)

graph07_pair_audit <- graph07_pairs %>%
  group_by(series, series_label, lag_months) %>%
  summarise(
    pairs = n(),
    expected_pairs = nrow(education_plot) - first(lag_months),
    first_current_date = min(date),
    last_current_date = max(date),
    first_lagged_date = min(lagged_date),
    last_lagged_date = max(lagged_date),
    consistent = pairs == expected_pairs,
    .groups = "drop"
  )

stopifnot(
  nrow(graph07_pair_audit) == 12L,
  all(graph07_pair_audit$consistent)
)


# 6. Calculate Pearson and first-difference correlations

graph07_safe_cor <- function(x, y) {
  if (
    length(x) < 3L ||
    length(x) != length(y) ||
    any(!is.finite(x)) ||
    any(!is.finite(y)) ||
    stats::sd(x) == 0 ||
    stats::sd(y) == 0
  ) {
    return(NA_real_)
  }
  
  stats::cor(x, y, method = "pearson")
}

graph07_correlation_summary <- graph07_pairs %>%
  group_by(series, series_label, lag_months) %>%
  arrange(date, .by_group = TRUE) %>%
  summarise(
    observations = n(),
    pearson_r = graph07_safe_cor(lagged_interest, current_interest),
    difference_r = graph07_safe_cor(diff(lagged_interest), diff(current_interest)),
    mean_absolute_gap = mean(abs(current_interest - lagged_interest)),
    identical_values = sum(current_interest == lagged_interest),
    identical_percent = 100 * identical_values / observations,
    .groups = "drop"
  ) %>%
  left_join(
    graph07_selection,
    by = c("series", "series_label", "lag_months")
  ) %>%
  mutate(
    pearson_minus_acf = pearson_r - acf
  ) %>%
  arrange(match(series, graph07_series), lag_order)

stopifnot(
  nrow(graph07_correlation_summary) == 12L,
  all(is.finite(graph07_correlation_summary$pearson_r)),
  all(abs(graph07_correlation_summary$pearson_r) <= 1 + 1e-10),
  all(
    is.na(graph07_correlation_summary$difference_r) |
      abs(graph07_correlation_summary$difference_r) <= 1 + 1e-10
  ),
  all(
    graph07_correlation_summary$identical_percent >= 0 &
      graph07_correlation_summary$identical_percent <= 100
  ),
  all(
    graph07_correlation_summary$observations ==
      nrow(education_plot) - graph07_correlation_summary$lag_months
  )
)


# 7. Compare shared and pathway-specific lag relationships

graph07_lag_comparison <- graph07_correlation_summary %>%
  group_by(series, series_label) %>%
  summarise(
    lag_1 = pearson_r[lag_months == 1L],
    lag_12 = pearson_r[lag_months == 12L],
    correlation_difference = lag_12 - lag_1,
    strongest_selected_lag = lag_months[which.max(abs(pearson_r))],
    strongest_selected_r = pearson_r[which.max(abs(pearson_r))],
    weakest_selected_lag = lag_months[which.min(abs(pearson_r))],
    weakest_selected_r = pearson_r[which.min(abs(pearson_r))],
    .groups = "drop"
  ) %>%
  arrange(match(series, graph07_series))

stopifnot(nrow(graph07_lag_comparison) == 3L)


# 8. Aggregate coincident coordinates and validate frequencies

graph07_points <- graph07_pairs %>%
  count(
    series,
    series_label,
    lag_months,
    lagged_interest,
    current_interest,
    name = "frequency"
  ) %>%
  arrange(match(series, graph07_series), lag_months, desc(frequency))

graph07_frequency_audit <- graph07_points %>%
  group_by(series, series_label, lag_months) %>%
  summarise(
    unique_coordinates = n(),
    represented_pairs = sum(frequency),
    maximum_overlap = max(frequency),
    .groups = "drop"
  ) %>%
  left_join(
    graph07_pair_audit %>%
      select(series, lag_months, expected_pairs),
    by = c("series", "lag_months")
  ) %>%
  mutate(
    consistent = represented_pairs == expected_pairs
  )

stopifnot(
  nrow(graph07_frequency_audit) == 12L,
  all(graph07_frequency_audit$consistent),
  sum(graph07_points$frequency) == nrow(graph07_pairs),
  all(graph07_points$frequency > 0L)
)


# 9. Define the common frequency scale and pathway axis limits

graph07_max_frequency <- max(graph07_points$frequency)
graph07_max_point_size <- 5.2

graph07_size_breaks <- sort(
  unique(c(1L, 5L, 10L, 20L, graph07_max_frequency))
)

graph07_size_breaks <- graph07_size_breaks[
  graph07_size_breaks <= graph07_max_frequency
]

if (length(graph07_size_breaks) > 2L) {
  last_index <- length(graph07_size_breaks)
  
  if (graph07_size_breaks[last_index] - graph07_size_breaks[last_index - 1L] < 3L) {
    graph07_size_breaks <- graph07_size_breaks[-(last_index - 1L)]
  }
}

graph07_axis_specs <- setNames(
  lapply(
    graph07_series,
    function(id) {
      peak <- max(education_plot[[id]])
      breaks <- pretty(c(0, peak), n = 3)
      breaks <- breaks[breaks >= 0]
      
      list(
        limits = c(0, max(peak, breaks)),
        breaks = breaks
      )
    }
  ),
  graph07_series
)

graph07_size_scale <- function() {
  scale_size_area(
    max_size = graph07_max_point_size,
    limits = c(0, graph07_max_frequency),
    breaks = graph07_size_breaks,
    guide = "none"
  )
}


# 10. Export the analytical tables

write_csv(graph07_selection, "outputs/tables/07_selected_lags.csv")
write_csv(graph07_reference_audit, "outputs/tables/07_acf_pacf_validation.csv")
write_csv(graph07_pairs, "outputs/tables/07_lagged_pairs.csv")
write_csv(graph07_pair_audit, "outputs/tables/07_lag_pair_validation.csv")
write_csv(graph07_correlation_summary, "outputs/tables/07_temporal_correlations.csv")
write_csv(graph07_lag_comparison, "outputs/tables/07_lag_comparison.csv")
write_csv(graph07_points, "outputs/tables/07_lag_point_frequencies.csv")
write_csv(graph07_frequency_audit, "outputs/tables/07_frequency_validation.csv")


# 11. Define the editorial text and layout helpers

graph07_text <- function(
    label,
    top,
    size,
    family = FONT$body,
    color = COLORS[["secondary"]],
    face = "plain",
    x = grid::unit(10, "pt"),
    hjust = "left"
) {
  grid::textGrob(
    label = label,
    x = x,
    y = grid::unit(1, "npc") - grid::unit(top, "pt"),
    just = c(hjust, "top"),
    gp = grid::gpar(
      fontfamily = family,
      fontsize = size,
      fontface = face,
      col = color,
      lineheight = 1.05
    )
  )
}

graph07_rule <- function(top) {
  y <- grid::unit(1, "npc") - grid::unit(top, "pt")
  
  grid::segmentsGrob(
    x0 = grid::unit(10, "pt"),
    x1 = grid::unit(1, "npc") - grid::unit(10, "pt"),
    y0 = y,
    y1 = y,
    gp = grid::gpar(
      col = COLORS[["grid"]],
      lwd = 0.8
    )
  )
}

graph07_wrap <- function(grob) {
  patchwork::wrap_elements(
    full = grob,
    clip = FALSE
  ) +
    theme_void() +
    theme(
      plot.background = element_rect(
        fill = COLORS[["background"]],
        color = NA
      ),
      plot.margin = margin(0, 0, 0, 0)
    )
}

graph07_signed <- function(x) {
  ifelse(
    is.na(x),
    "NA",
    sprintf("%+.2f", ifelse(abs(x) < 0.005, 0, x))
  )
}


# 12. Define the pathway profiles and lag annotations

graph07_profile_labels <- c(
  masters = "ANNUAL RECURRENCE",
  phd = "SHORT-TERM DEPENDENCE",
  internships = "PERSISTENCE AND DECAY"
)

graph07_panel_notes <- list(
  masters = c(
    `1` = "Short-term dependence",
    `6` = "Half-year contrast",
    `12` = "Annual recurrence",
    `24` = "Two-year recurrence"
  ),
  phd = c(
    `1` = "Short-term dependence",
    `2` = "ACF / PACF contrast",
    `12` = "Annual relationship",
    `36` = "Long-lag contrast"
  ),
  internships = c(
    `1` = "Short-term dependence",
    `8` = "Intermediate persistence",
    `12` = "Annual relationship",
    `36` = "Weak long-lag dependence"
  )
)

graph07_insight_titles <- c(
  masters = "Annual recurrence dominates.",
  phd = "Short-term dependence dominates.",
  internships = "Persistence weakens at longer lags."
)

graph07_insight_lines <- c(
  masters = "Strong annual correlations contrast with weak six-month dependence.",
  phd = "Positive lag-2 correlation contrasts with negative partial autocorrelation.",
  internships = "Moderate lag-8 dependence contrasts with a near-zero lag-36 relationship."
)

stopifnot(
  all(vapply(graph07_series, function(id) {
    selected <- graph07_selection$lag_months[graph07_selection$series == id]
    setequal(names(graph07_panel_notes[[id]]), as.character(selected))
  }, logical(1)))
)


# 13. Create the page header

graph07_create_header <- function(id, page_number, total_pages) {
  accent <- series_palette[[id]]
  
  graph07_wrap(
    grid::grobTree(
      graph07_text(
        "07 / SELECTED TEMPORAL DEPENDENCIES",
        top = 3,
        size = 8.4,
        family = FONT$mono
      ),
      graph07_text(
        sprintf("%02d / %02d", page_number, total_pages),
        top = 3,
        size = 8.4,
        family = FONT$mono,
        x = grid::unit(1, "npc") - grid::unit(10, "pt"),
        hjust = "right"
      ),
      graph07_text(
        "Does the past predict the present?",
        top = 22,
        size = 25,
        family = FONT$heading,
        color = COLORS[["text"]],
        face = "bold"
      ),
      graph07_text(
        "Selected lag relationships identified through ACF and PACF analysis.",
        top = 58,
        size = 10
      ),
      graph07_rule(79),
      graph07_text(
        sprintf("%02d / %s", page_number, toupper(series_labels[[id]])),
        top = 89,
        size = 14,
        family = FONT$heading,
        color = accent,
        face = "bold"
      ),
      graph07_text(
        graph07_profile_labels[[id]],
        top = 110,
        size = 8.5,
        family = FONT$mono
      )
    )
  )
}


# 14. Create the individual lag scatterplots

graph07_create_panel <- function(id, k) {
  panel_data <- graph07_points %>%
    filter(series == id, lag_months == k) %>%
    arrange(desc(frequency))
  
  info <- graph07_correlation_summary %>%
    filter(series == id, lag_months == k)
  
  axis <- graph07_axis_specs[[id]]
  accent <- series_palette[[id]]
  panel_note <- graph07_panel_notes[[id]][[as.character(k)]]
  
  stopifnot(
    nrow(info) == 1L,
    nrow(panel_data) > 0L,
    sum(panel_data$frequency) == info$observations,
    length(panel_note) == 1L
  )
  
  ggplot(
    panel_data,
    aes(x = lagged_interest, y = current_interest)
  ) +
    geom_abline(
      slope = 1,
      intercept = 0,
      color = COLORS[["secondary"]],
      linewidth = 0.42,
      linetype = "dashed",
      alpha = 0.65
    ) +
    geom_point(
      aes(size = frequency),
      shape = 21,
      fill = accent,
      color = COLORS[["background"]],
      stroke = 0.10,
      alpha = 0.92
    ) +
    graph07_size_scale() +
    scale_x_continuous(
      limits = axis$limits,
      breaks = axis$breaks,
      expand = expansion(mult = c(0.065, 0.085))
    ) +
    scale_y_continuous(
      limits = axis$limits,
      breaks = axis$breaks,
      expand = expansion(mult = c(0.065, 0.085))
    ) +
    coord_fixed(ratio = 1) +
    labs(
      title = sprintf(
        "LAG %02d  /  r = %s",
        k,
        graph07_signed(info$pearson_r)
      ),
      subtitle = sprintf(
        "ACF %s  |  PACF %s  |  n %d",
        graph07_signed(info$acf),
        graph07_signed(info$pacf),
        info$observations
      ),
      caption = panel_note
    ) +
    theme_research() +
    theme(
      panel.background = element_blank(),
      panel.border = element_blank(),
      panel.grid.major.y = element_line(
        color = COLORS[["grid"]],
        linewidth = 0.35
      ),
      panel.grid.major.x = element_line(
        color = COLORS[["grid"]],
        linewidth = 0.28
      ),
      panel.grid.minor = element_blank(),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(
        family = FONT$heading,
        face = "bold",
        size = 14,
        color = accent,
        margin = margin(b = 5)
      ),
      plot.subtitle = element_text(
        family = FONT$mono,
        size = 8.5,
        color = COLORS[["secondary"]],
        margin = margin(b = 8)
      ),
      plot.caption = element_text(
        family = FONT$body,
        size = 9,
        color = COLORS[["secondary"]],
        hjust = 0.5,
        margin = margin(t = 6)
      ),
      axis.text = element_text(
        family = FONT$mono,
        size = 8.5,
        color = COLORS[["secondary"]]
      ),
      axis.text.x = element_text(margin = margin(t = 4)),
      axis.text.y = element_text(margin = margin(r = 5)),
      axis.title = element_blank(),
      axis.ticks = element_blank(),
      axis.line = element_blank(),
      legend.position = "none",
      plot.margin = margin(7, 10, 7, 10)
    )
}


# 15. Build the twelve selected lag panels

graph07_panel_rows <- setNames(
  lapply(
    graph07_series,
    function(id) {
      current <- graph07_selection %>%
        filter(series == id) %>%
        arrange(lag_order)
      
      lapply(
        current$lag_months,
        function(k) {
          graph07_create_panel(id, k)
        }
      )
    }
  ),
  graph07_series
)

graph07_panels <- do.call(c, unname(graph07_panel_rows))

stopifnot(
  length(graph07_panel_rows) == 3L,
  all(lengths(graph07_panel_rows) == 4L),
  length(graph07_panels) == 12L
)


# 16. Create the shared point-frequency legend

graph07_legend_data <- tibble::tibble(
  frequency = graph07_size_breaks,
  x = seq(0.39, 0.86, length.out = length(graph07_size_breaks)),
  y = 0.5
)

graph07_legend <- ggplot(graph07_legend_data) +
  annotate(
    "text",
    x = 0.31,
    y = 0.5,
    label = "Coincident pairs",
    family = FONT$body,
    size = 3,
    color = COLORS[["secondary"]],
    hjust = 1
  ) +
  geom_point(
    aes(x = x, y = y, size = frequency),
    shape = 21,
    fill = COLORS[["secondary"]],
    color = COLORS[["background"]],
    stroke = 0.10,
    alpha = 0.92
  ) +
  geom_text(
    aes(x = x + 0.032, y = y, label = frequency),
    hjust = 0,
    family = FONT$mono,
    size = 2.9,
    color = COLORS[["secondary"]]
  ) +
  graph07_size_scale() +
  scale_x_continuous(
    limits = c(0, 1),
    expand = expansion(mult = 0)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    expand = expansion(mult = 0)
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    plot.margin = margin(0, 10, 0, 10)
  )


# 17. Create the pathway-specific analytical insight

graph07_create_insight <- function(id) {
  accent <- series_palette[[id]]
  
  graph07_wrap(
    grid::grobTree(
      grid::segmentsGrob(
        x0 = grid::unit(10, "pt"),
        x1 = grid::unit(10, "pt"),
        y0 = grid::unit(1, "npc") - grid::unit(5, "pt"),
        y1 = grid::unit(1, "npc") - grid::unit(36, "pt"),
        gp = grid::gpar(col = accent, lwd = 2.2)
      ),
      graph07_text(
        graph07_insight_titles[[id]],
        top = 4,
        size = 11,
        family = FONT$heading,
        color = accent,
        face = "bold",
        x = grid::unit(19, "pt")
      ),
      graph07_text(
        graph07_insight_lines[[id]],
        top = 21,
        size = 9,
        x = grid::unit(19, "pt")
      )
    )
  )
}


# 18. Create the two-column methodological footer

graph07_month_label <- function(d) {
  paste(
    toupper(month.abb[as.integer(format(d, "%m"))]),
    format(d, "%Y")
  )
}

graph07_period <- paste(
  graph07_month_label(min(education_plot$date)),
  graph07_month_label(max(education_plot$date)),
  sep = " - "
)

graph07_create_footer <- function(page_number, total_pages) {
  right <- grid::unit(0.52, "npc")
  
  graph07_wrap(
    grid::grobTree(
      graph07_rule(1),
      graph07_text(
        "DATA SOURCE",
        top = 10,
        size = 8,
        family = FONT$heading,
        color = COLORS[["text"]],
        face = "bold"
      ),
      graph07_text("Google Trends | Ukraine", 23, 8),
      graph07_text(graph07_period, 35, 7.8, FONT$mono),
      graph07_text("Raw monthly indices | Lags from Graph 06", 47, 8),
      graph07_text("ACF and Pearson use different", 59, 8),
      graph07_text("centering and normalization.", 71, 8),
      graph07_text(
        sprintf(
          "EDUCATION IN TIMES OF UNCERTAINTY  /  07  /  %d OF %d",
          page_number,
          total_pages
        ),
        top = 86,
        size = 7.1,
        family = FONT$mono,
        color = COLORS[["muted"]]
      ),
      graph07_text(
        "HOW TO READ",
        top = 10,
        size = 8,
        family = FONT$heading,
        color = COLORS[["text"]],
        face = "bold",
        x = right
      ),
      graph07_text("X: lagged index | Y: current index", 23, 8, x = right),
      graph07_text("r: Pearson correlation | n: pairs", 35, 8, x = right),
      graph07_text("Point area: frequency | Dashed: X = Y", 47, 8, x = right),
      graph07_text("Equal X/Y scales | Scales vary by pathway", 59, 8, x = right),
      graph07_text("Shared trends may inflate correlations.", 71, 8, x = right),
      graph07_text("Exploratory, not forecast validation.", 83, 8, x = right)
    )
  )
}


# 19. Assemble the three portrait A4 pages

graph07_page_width <- 210 / 25.4
graph07_page_height <- 297 / 25.4
graph07_dpi <- 300

graph07_layout <- "
AA
BC
DE
FF
GG
HH
"

graph07_create_page <- function(id, page_number, total_pages) {
  current_panels <- graph07_panel_rows[[id]]
  
  stopifnot(length(current_panels) == 4L)
  
  page_elements <- c(
    list(graph07_create_header(id, page_number, total_pages)),
    current_panels,
    list(
      graph07_legend,
      graph07_create_insight(id),
      graph07_create_footer(page_number, total_pages)
    )
  )
  
  patchwork::wrap_plots(
    page_elements,
    design = graph07_layout,
    widths = c(1, 1),
    heights = grid::unit(
      c(1.78, 1, 1, 0.34, 0.58, 1.40),
      c("in", "null", "null", "in", "in", "in")
    )
  ) +
    patchwork::plot_annotation(
      theme = theme(
        plot.background = element_rect(
          fill = COLORS[["background"]],
          color = NA
        ),
        plot.margin = margin(12, 18, 12, 18)
      )
    )
}

graph07_pages <- setNames(
  lapply(
    seq_along(graph07_series),
    function(i) {
      graph07_create_page(
        id = graph07_series[[i]],
        page_number = i,
        total_pages = length(graph07_series)
      )
    }
  ),
  graph07_series
)

graph07_page_1 <- graph07_pages[["masters"]]
graph07_page_2 <- graph07_pages[["phd"]]
graph07_page_3 <- graph07_pages[["internships"]]

stopifnot(length(graph07_pages) == 3L)


# 20. Export and display the final visualization pages

graph07_filenames <- sprintf(
  "07_does_the_past_predict_the_present_page_%d.png",
  seq_along(graph07_pages)
)

for (i in seq_along(graph07_pages)) {
  save_research_plot(
    plot = graph07_pages[[i]],
    filename = graph07_filenames[[i]],
    width = graph07_page_width,
    height = graph07_page_height,
    dpi = graph07_dpi
  )
}

stopifnot(
  all(file.exists(file.path("outputs/figures", graph07_filenames)))
)

print(graph07_page_1)
print(graph07_page_2)
print(graph07_page_3)


# 21. Print the final analytical report

cat("\n=== GRAPH 07: SELECTED TEMPORAL DEPENDENCIES ===\n")

print(
  graph07_correlation_summary %>%
    select(
      series,
      lag_months,
      observations,
      acf,
      pacf,
      pearson_r,
      difference_r,
      mean_absolute_gap,
      identical_percent
    ) %>%
    mutate(
      across(
        c(acf, pacf, pearson_r, difference_r,
          mean_absolute_gap, identical_percent),
        ~ round(.x, 3)
      )
    ),
  n = Inf,
  width = Inf
)

cat("\n=== GRAPH 07: PAIR AND FREQUENCY VALIDATION ===\n")

print(graph07_pair_audit, n = Inf, width = Inf)
print(graph07_frequency_audit, n = Inf, width = Inf)

cat("\n=== GRAPH 07 COMPLETED ===\n")
cat("Selected pathways:", length(graph07_series), "\n")
cat("Lag panels:", length(graph07_panels), "\n")
cat("Total lagged pairs:", nrow(graph07_pairs), "\n")
cat("Unique plotted coordinates:", nrow(graph07_points), "\n")
cat("Maximum coincident frequency:", graph07_max_frequency, "\n")
cat("ACF / PACF consistency:", all(graph07_reference_audit$consistent), "\n")
cat("Pair alignment:", all(graph07_pair_audit$consistent), "\n")
cat("Frequency consistency:", all(graph07_frequency_audit$consistent), "\n")
cat("Pages:", length(graph07_pages), "\n")
cat("Format: A4 portrait | 210 x 297 mm | 300 DPI\n")
cat("Exported files:\n")
cat(paste0(" - outputs/figures/", graph07_filenames), sep = "\n")




# Stage 9: Time Series Decomposition
# Graph 08: Anatomy of Change.


# 1. Load the packages and validate the required project objects

library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)

stopifnot(
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot"),
  
  all(series_names %in% names(education_plot)),
  
  !anyNA(education_plot),
  
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  )
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. Configure the robust STL decomposition

graph08_frequency <- 12L

graph08_seasonal_window <- 7L

graph08_trend_window <- 23L

graph08_low_pass_window <- 13L

graph08_robust <- TRUE

graph08_components <- c(
  "Trend",
  "Seasonality",
  "Remainder"
)

graph08_start <- c(
  as.integer(
    format(min(education_plot$date), "%Y")
  ),
  
  as.integer(
    format(min(education_plot$date), "%m")
  )
)

cat("\n=== GRAPH 08: STL PARAMETERS ===\n")

cat("Seasonal period:", graph08_frequency, "\n")
cat("Seasonal window:", graph08_seasonal_window, "\n")
cat("Trend window:", graph08_trend_window, "\n")
cat("Low-pass window:", graph08_low_pass_window, "\n")
cat("Robust decomposition:", graph08_robust, "\n")


# 3. Create monthly time series objects

graph08_ts <- setNames(
  lapply(
    series_names,
    
    function(series_id) {
      
      values <- education_plot[[series_id]]
      
      stopifnot(
        all(is.finite(values)),
        all(values >= 0),
        sd(values) > 0,
        length(values) > 2 * graph08_frequency
      )
      
      ts(
        values,
        start = graph08_start,
        frequency = graph08_frequency
      )
    }
  ),
  
  series_names
)


# 4. Perform robust STL decomposition

graph08_fits <- lapply(
  
  graph08_ts,
  
  function(current_ts) {
    
    stats::stl(
      current_ts,
      
      s.window = graph08_seasonal_window,
      
      t.window = graph08_trend_window,
      
      l.window = graph08_low_pass_window,
      
      s.degree = 1,
      
      t.degree = 1,
      
      l.degree = 1,
      
      s.jump = 1,
      
      t.jump = 1,
      
      l.jump = 1,
      
      robust = graph08_robust,
      
      inner = 2,
      
      outer = 15
    )
  }
)


# 5. Extract the decomposition components

graph08_decomposition <- bind_rows(
  
  lapply(
    
    series_names,
    
    function(series_id) {
      
      fit <- graph08_fits[[series_id]]
      
      components <- fit$time.series
      
      tibble(
        date = education_plot$date,
        
        series = series_id,
        
        series_label =
          series_labels[[series_id]],
        
        observed =
          as.numeric(graph08_ts[[series_id]]),
        
        trend =
          as.numeric(components[, "trend"]),
        
        seasonal =
          as.numeric(components[, "seasonal"]),
        
        remainder =
          as.numeric(components[, "remainder"]),
        
        robust_weight =
          as.numeric(fit$weights)
      )
    }
  )
  
) %>%
  
  mutate(
    series = factor(
      series,
      levels = series_names
    ),
    
    series_label = factor(
      series_label,
      levels = unname(series_labels)
    ),
    
    reconstructed =
      trend + seasonal + remainder,
    
    reconstruction_error =
      observed - reconstructed,
    
    seasonally_adjusted =
      observed - seasonal,
    
    year = as.integer(
      format(date, "%Y")
    ),
    
    month = as.integer(
      format(date, "%m")
    )
  ) %>%
  
  arrange(series, date)


# 6. Validate the decomposition results

stopifnot(
  nrow(graph08_decomposition) ==
    nrow(education_plot) *
    length(series_names),
  
  !anyNA(graph08_decomposition),
  
  all(
    is.finite(
      graph08_decomposition$trend
    )
  ),
  
  all(
    is.finite(
      graph08_decomposition$seasonal
    )
  ),
  
  all(
    is.finite(
      graph08_decomposition$remainder
    )
  ),
  
  all(
    graph08_decomposition$robust_weight >= 0 &
      graph08_decomposition$robust_weight <= 1
  ),
  
  max(
    abs(
      graph08_decomposition$reconstruction_error
    )
  ) < 1e-8
)

graph08_validation <- graph08_decomposition %>%
  
  group_by(series, series_label) %>%
  
  summarise(
    observations = n(),
    
    trend_values =
      sum(is.finite(trend)),
    
    seasonal_values =
      sum(is.finite(seasonal)),
    
    remainder_values =
      sum(is.finite(remainder)),
    
    max_reconstruction_error =
      max(abs(reconstruction_error)),
    
    reconstruction_valid =
      max_reconstruction_error < 1e-8,
    
    .groups = "drop"
  )

cat("\n=== GRAPH 08: DECOMPOSITION VALIDATION ===\n")

print(
  graph08_validation,
  width = Inf
)


# 7. Define the component strength estimator

graph08_component_strength <- function(
    remainder,
    component
) {
  
  residual_variance <- var(remainder)
  
  combined_variance <- var(
    component + remainder
  )
  
  if (
    !is.finite(combined_variance) ||
    combined_variance <= 0
  ) {
    
    return(NA_real_)
  }
  
  max(
    0,
    
    min(
      1,
      
      1 - residual_variance /
        combined_variance
    )
  )
}


# 8. Calculate trend and seasonal strength

graph08_strength <- graph08_decomposition %>%
  
  group_by(series, series_label) %>%
  
  summarise(
    observations = n(),
    
    observed_variance =
      var(observed),
    
    trend_variance =
      var(trend),
    
    seasonal_variance =
      var(seasonal),
    
    remainder_variance =
      var(remainder),
    
    trend_strength =
      graph08_component_strength(
        remainder,
        trend
      ),
    
    seasonal_strength =
      graph08_component_strength(
        remainder,
        seasonal
      ),
    
    remainder_sd =
      sd(remainder),
    
    remainder_mae =
      mean(abs(remainder)),
    
    remainder_rmse =
      sqrt(mean(remainder^2)),
    
    .groups = "drop"
  )

stopifnot(
  !anyNA(graph08_strength$trend_strength),
  
  !anyNA(graph08_strength$seasonal_strength),
  
  all(
    graph08_strength$trend_strength >= 0 &
      graph08_strength$trend_strength <= 1
  ),
  
  all(
    graph08_strength$seasonal_strength >= 0 &
      graph08_strength$seasonal_strength <= 1
  )
)

cat("\n=== GRAPH 08: COMPONENT STRENGTH ===\n")

print(
  graph08_strength %>%
    
    select(
      series_label,
      trend_strength,
      seasonal_strength,
      remainder_sd,
      remainder_mae
    ) %>%
    
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  
  width = Inf
)


# 9. Calculate the typical seasonal profile

graph08_seasonal_profile <-
  graph08_decomposition %>%
  
  group_by(
    series,
    series_label,
    month
  ) %>%
  
  summarise(
    observations = n(),
    
    mean_seasonal_effect =
      mean(seasonal),
    
    median_seasonal_effect =
      median(seasonal),
    
    seasonal_effect_sd =
      sd(seasonal),
    
    .groups = "drop"
  ) %>%
  
  mutate(
    month_name = factor(
      month.abb[month],
      levels = month.abb,
      ordered = TRUE
    )
  )


# 10. Identify typical seasonal peaks and troughs

graph08_seasonal_summary <-
  graph08_seasonal_profile %>%
  
  arrange(series, month) %>%
  
  group_by(series, series_label) %>%
  
  summarise(
    peak_month =
      month.abb[
        month[which.max(mean_seasonal_effect)]
      ],
    
    peak_effect =
      max(mean_seasonal_effect),
    
    trough_month =
      month.abb[
        month[which.min(mean_seasonal_effect)]
      ],
    
    trough_effect =
      min(mean_seasonal_effect),
    
    seasonal_range =
      peak_effect - trough_effect,
    
    .groups = "drop"
  ) %>%
  
  left_join(
    
    graph08_strength %>%
      
      select(
        series,
        seasonal_strength
      ),
    
    by = "series"
  )

cat("\n=== GRAPH 08: SEASONAL SUMMARY ===\n")

print(
  graph08_seasonal_summary %>%
    
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  
  width = Inf
)


# 11. Analyze the estimated trend component

graph08_trend_summary <-
  graph08_decomposition %>%
  
  group_by(series, series_label) %>%
  
  summarise(
    initial_trend =
      first(trend),
    
    initial_date =
      first(date),
    
    final_trend =
      last(trend),
    
    final_date =
      last(date),
    
    trend_change =
      final_trend - initial_trend,
    
    peak_trend =
      max(trend),
    
    peak_trend_date =
      date[which.max(trend)],
    
    minimum_trend =
      min(trend),
    
    minimum_trend_date =
      date[which.min(trend)],
    
    .groups = "drop"
  ) %>%
  
  left_join(
    
    graph08_strength %>%
      
      select(
        series,
        trend_strength
      ),
    
    by = "series"
  )

cat("\n=== GRAPH 08: TREND SUMMARY ===\n")

print(
  graph08_trend_summary %>%
    
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  
  width = Inf
)


# 12. Identify the largest unexplained fluctuations

graph08_remainder_summary <-
  graph08_decomposition %>%
  
  group_by(series, series_label) %>%
  
  summarise(
    maximum_positive_remainder =
      max(remainder),
    
    positive_remainder_date =
      date[which.max(remainder)],
    
    maximum_negative_remainder =
      min(remainder),
    
    negative_remainder_date =
      date[which.min(remainder)],
    
    largest_absolute_remainder =
      remainder[which.max(abs(remainder))],
    
    largest_remainder_date =
      date[which.max(abs(remainder))],
    
    mean_remainder =
      mean(remainder),
    
    median_remainder =
      median(remainder),
    
    remainder_sd =
      sd(remainder),
    
    .groups = "drop"
  )

cat("\n=== GRAPH 08: REMAINDER SUMMARY ===\n")

print(
  graph08_remainder_summary %>%
    
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  
  width = Inf
)


# 13. Extract the five largest residual observations

graph08_largest_residuals <-
  graph08_decomposition %>%
  
  group_by(series, series_label) %>%
  
  slice_max(
    order_by = abs(remainder),
    n = 5,
    with_ties = FALSE
  ) %>%
  
  ungroup() %>%
  
  select(
    series,
    series_label,
    date,
    observed,
    trend,
    seasonal,
    remainder,
    robust_weight
  ) %>%
  
  arrange(
    series,
    desc(abs(remainder))
  )

cat("\n=== GRAPH 08: LARGEST RESIDUALS ===\n")

print(
  graph08_largest_residuals %>%
    
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  
  n = Inf,
  width = Inf
)


# 14. Compare trend and seasonal strength

graph08_strength_comparison <-
  graph08_strength %>%
  
  select(
    series,
    series_label,
    trend_strength,
    seasonal_strength
  ) %>%
  
  mutate(
    strength_difference =
      trend_strength - seasonal_strength,
    
    stronger_component = case_when(
      abs(strength_difference) < 1e-10 ~
        "Equal",
      
      strength_difference > 0 ~
        "Trend",
      
      TRUE ~
        "Seasonality"
    )
  )

cat("\n=== GRAPH 08: COMPONENT COMPARISON ===\n")

print(
  graph08_strength_comparison %>%
    
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  
  width = Inf
)


# 15. Export the analytical tables and STL models

write_csv(
  graph08_decomposition,
  "outputs/tables/08_stl_components.csv"
)

write_csv(
  graph08_validation,
  "outputs/tables/08_decomposition_validation.csv"
)

write_csv(
  graph08_strength,
  "outputs/tables/08_component_strength.csv"
)

write_csv(
  graph08_seasonal_profile,
  "outputs/tables/08_seasonal_profiles.csv"
)

write_csv(
  graph08_seasonal_summary,
  "outputs/tables/08_seasonal_summary.csv"
)

write_csv(
  graph08_trend_summary,
  "outputs/tables/08_trend_summary.csv"
)

write_csv(
  graph08_remainder_summary,
  "outputs/tables/08_remainder_summary.csv"
)

write_csv(
  graph08_largest_residuals,
  "outputs/tables/08_largest_residuals.csv"
)

write_csv(
  graph08_strength_comparison,
  "outputs/tables/08_strength_comparison.csv"
)

saveRDS(
  graph08_fits,
  "data/processed/08_stl_models.rds"
)


# 16. Prepare the visualization dataset

graph08_plot_data <- graph08_decomposition %>%
  select(date, series, series_label, trend, seasonal, remainder) %>%
  pivot_longer(
    cols = c(trend, seasonal, remainder),
    names_to = "component",
    values_to = "value"
  ) %>%
  mutate(
    component = factor(
      component,
      levels = c("trend", "seasonal", "remainder"),
      labels = graph08_components
    )
  ) %>%
  arrange(series, component, date)

stopifnot(
  nrow(graph08_plot_data) == nrow(education_plot) * length(series_names) * 3L,
  !anyNA(graph08_plot_data),
  all(is.finite(graph08_plot_data$value))
)


# 17. Configure the page geometry and shared timeline

graph08_page_groups <- list(
  c("masters", "phd"),
  c("internships"),
  c("professional_development", "erasmus")
)

graph08_page_count <- length(graph08_page_groups)

graph08_short_labels <- c(
  masters = "MASTER'S DEGREE",
  phd = "PHD STUDIES",
  internships = "INTERNSHIPS",
  professional_development = "PROFESSIONAL DEVELOPMENT",
  erasmus = "ERASMUS"
)

graph08_xlim <- range(education_plot$date)
graph08_xbreaks <- seq.Date(
  from = as.Date("2014-01-01"),
  to = as.Date("2026-01-01"),
  by = "2 years"
)
graph08_width <- 297 / 25.4
graph08_height <- 210 / 25.4

graph08_format_month <- function(x) {
  paste(toupper(month.abb[as.integer(format(x, "%m"))]), format(x, "%Y"))
}

graph08_source_period <- paste(
  graph08_format_month(min(education_plot$date)),
  graph08_format_month(max(education_plot$date)),
  sep = " - "
)

stopifnot(
  graph08_page_count == 3L,
  identical(lengths(graph08_page_groups), c(2L, 1L, 2L)),
  identical(
    unlist(graph08_page_groups, use.names = FALSE),
    as.character(series_names)
  ),
  all(graph08_xbreaks >= graph08_xlim[1]),
  all(graph08_xbreaks <= graph08_xlim[2])
)


# 18. Define the editorial text elements

graph08_text <- function(label, top, size, family = FONT$body,
                         color = COLORS[["secondary"]], face = "plain",
                         x = grid::unit(0, "npc"), hjust = "left") {
  grid::textGrob(
    label = label,
    x = x,
    y = grid::unit(1, "npc") - grid::unit(top, "pt"),
    just = c(hjust, "top"),
    gp = grid::gpar(
      fontfamily = family,
      fontsize = size,
      fontface = face,
      col = color,
      lineheight = 1.1
    )
  )
}

graph08_rule <- function(top) {
  y <- grid::unit(1, "npc") - grid::unit(top, "pt")
  grid::segmentsGrob(
    x0 = grid::unit(0, "npc"),
    x1 = grid::unit(1, "npc"),
    y0 = y,
    y1 = y,
    gp = grid::gpar(col = COLORS[["grid"]], lwd = 0.8)
  )
}


# 19. Create the decomposition panels

create_graph08_component_panel <- function(series_id, component_id) {
  panel_data <- graph08_plot_data %>%
    filter(series == series_id, component == component_id) %>%
    arrange(date)
  
  stopifnot(nrow(panel_data) == nrow(education_plot))
  
  accent <- series_palette[[series_id]]
  show_x <- component_id == "Remainder"
  p <- ggplot(panel_data, aes(x = date, y = value))
  
  if (component_id != "Trend") {
    p <- p + geom_hline(
      yintercept = 0,
      color = COLORS[["event"]],
      linewidth = 0.42
    )
  }
  
  if (component_id == "Remainder") {
    p <- p +
      geom_segment(
        aes(xend = date, y = 0, yend = value),
        color = accent,
        linewidth = 0.34,
        alpha = 0.9
      ) +
      geom_point(color = accent, size = 0.65, alpha = 0.9)
  } else {
    p <- p + geom_line(
      color = accent,
      linewidth = if (component_id == "Seasonality") 0.78 else 0.9,
      lineend = "round",
      linejoin = "round"
    )
  }
  
  p +
    scale_x_date(
      limits = graph08_xlim,
      breaks = graph08_xbreaks,
      date_labels = "%Y",
      expand = expansion(mult = c(0.035, 0.035))
    ) +
    scale_y_continuous(
      breaks = scales::breaks_pretty(n = 3),
      expand = expansion(mult = c(0.10, 0.10))
    ) +
    theme_research() +
    theme(
      plot.background = element_rect(fill = COLORS[["background"]], color = NA),
      panel.background = element_blank(),
      panel.border = element_blank(),
      panel.grid.major.y = element_line(color = COLORS[["grid"]], linewidth = 0.35),
      panel.grid.major.x = element_line(color = COLORS[["grid"]], linewidth = 0.23),
      panel.grid.minor = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank(),
      axis.line = element_blank(),
      axis.text.y = element_text(
        family = FONT$mono, size = 7.5, color = COLORS[["secondary"]],
        margin = margin(r = 5)
      ),
      axis.text.x = if (show_x) {
        element_text(
          family = FONT$mono, size = 7.5, color = COLORS[["secondary"]],
          margin = margin(t = 5)
        )
      } else {
        element_blank()
      },
      legend.position = "none",
      plot.margin = margin(t = 3, r = 6, b = 3, l = 3)
    )
}


# 20. Create the pathway and component headings

create_graph08_series_header <- function(series_id) {
  current_strength <- graph08_strength %>% filter(series == series_id)
  stopifnot(nrow(current_strength) == 1L)
  
  title_label <- sprintf(
    "%02d / %s", match(series_id, series_names), graph08_short_labels[[series_id]]
  )
  strength_label <- sprintf(
    "F(T) = %.2f  |  F(S) = %.2f",
    current_strength$trend_strength,
    current_strength$seasonal_strength
  )
  
  grid::grobTree(
    graph08_text(
      title_label, 3, 11.6, family = FONT$heading,
      color = series_palette[[series_id]], face = "bold",
      x = grid::unit(0.5, "npc"), hjust = "centre"
    ),
    graph08_text(
      strength_label, 20, 8.2, family = FONT$mono,
      x = grid::unit(0.5, "npc"), hjust = "centre"
    )
  )
}

create_graph08_component_header <- function(component_id) {
  grid::textGrob(
    label = toupper(component_id),
    x = grid::unit(1, "npc") - grid::unit(7, "pt"),
    y = grid::unit(0.5, "npc"),
    just = c("right", "centre"),
    gp = grid::gpar(
      fontfamily = FONT$heading,
      fontface = "bold",
      fontsize = 9.0,
      col = COLORS[["text"]]
    )
  )
}


# 21. Create the fixed-height page header

create_graph08_page_header <- function(page_index) {
  grid::grobTree(
    graph08_text(
      "08 / TIME SERIES DECOMPOSITION", 0, 9.2, family = FONT$mono
    ),
    graph08_text(
      sprintf("%02d / %02d", page_index, graph08_page_count), 0, 9.2, family = FONT$mono,
      x = grid::unit(1, "npc"), hjust = "right"
    ),
    graph08_text(
      "Anatomy of change.", 17, 28, family = FONT$heading,
      color = COLORS[["text"]], face = "bold"
    ),
    graph08_text(
      "Separating long-term trends, seasonal rhythms and irregular fluctuations.",
      57, 10.3
    ),
    graph08_rule(77)
  )
}


# 22. Create the fixed-height page footer

create_graph08_page_footer <- function(page_index) {
  right <- grid::unit(0.53, "npc")
  
  grid::grobTree(
    graph08_rule(0),
    graph08_text("DATA SOURCE", 8, 8.0, family = FONT$heading,
                 color = COLORS[["text"]], face = "bold"),
    graph08_text(paste("Google Trends | Ukraine |", graph08_source_period), 19, 7.8),
    graph08_text("Robust additive STL | Period: 12 months", 30, 7.8),
    graph08_text("Observed = Trend + Seasonal + Remainder", 41, 7.8),
    graph08_text("HOW TO READ", 8, 8.0, family = FONT$heading,
                 color = COLORS[["text"]], face = "bold", x = right),
    graph08_text("Independent y-scales | Index points", 19, 7.8, x = right),
    graph08_text("F(T): trend strength | F(S): seasonal strength", 30, 7.8, x = right),
    graph08_text("Strength: 0-1 | Higher values indicate stronger components", 41, 7.8, x = right),
    graph08_text(
      "Remainder: variation not captured by trend or seasonality.",
      52, 7.8, x = right
    ),
    graph08_text(
      sprintf(
        "EDUCATION IN TIMES OF UNCERTAINTY  /  08  /  %d OF %d",
        page_index, graph08_page_count
      ),
      56, 7.0, family = FONT$mono, color = COLORS[["muted"]]
    )
  )
}


# 23. Align the component panels within each pathway

create_graph08_series_grobs <- function(series_id) {
  grobs <- lapply(graph08_components, function(component_id) {
    ggplot2::ggplotGrob(create_graph08_component_panel(series_id, component_id))
  })
  
  stopifnot(length(unique(vapply(grobs, function(g) length(g$widths), integer(1)))) == 1L)
  
  common_widths <- do.call(grid::unit.pmax, lapply(grobs, function(g) g$widths))
  
  lapply(grobs, function(g) {
    g$widths <- common_widths
    g
  })
}


# 24. Assemble the landscape page

create_graph08_page <- function(series_ids, page_index) {
  n <- length(series_ids)
  plot_cols <- seq.int(2L, 2L * n, by = 2L)
  total_cols <- 2L * n
  plot_rows <- c(4L, 6L, 8L)
  
  widths <- grid::unit(76, "pt")
  for (i in seq_len(n)) {
    widths <- grid::unit.c(widths, grid::unit(1, "null"))
    if (i < n) widths <- grid::unit.c(widths, grid::unit(12, "pt"))
  }
  
  heights <- grid::unit.c(
    grid::unit(84, "pt"),
    grid::unit(35, "pt"),
    grid::unit(4, "pt"),
    grid::unit(1, "null"),
    grid::unit(10, "pt"),
    grid::unit(1.2, "null"),
    grid::unit(10, "pt"),
    grid::unit(1, "null"),
    grid::unit(8, "pt"),
    grid::unit(68, "pt")
  )
  
  place <- function(grob, row, col) {
    grid::grobTree(
      grob,
      vp = grid::viewport(layout.pos.row = row, layout.pos.col = col, clip = "off")
    )
  }
  
  children <- list(
    place(create_graph08_page_header(page_index), 1L, c(1L, total_cols)),
    place(create_graph08_page_footer(page_index), 10L, c(1L, total_cols))
  )
  
  for (j in seq_along(graph08_components)) {
    children[[length(children) + 1L]] <- place(
      create_graph08_component_header(graph08_components[[j]]), plot_rows[[j]], 1L
    )
  }
  
  for (i in seq_along(series_ids)) {
    series_id <- series_ids[[i]]
    col <- plot_cols[[i]]
    children[[length(children) + 1L]] <- place(
      create_graph08_series_header(series_id), 2L, col
    )
    
    panels <- create_graph08_series_grobs(series_id)
    for (j in seq_along(panels)) {
      children[[length(children) + 1L]] <- place(panels[[j]], plot_rows[[j]], col)
    }
  }
  
  content <- grid::gTree(
    children = do.call(grid::gList, children),
    vp = grid::viewport(
      width = grid::unit(1, "npc") - grid::unit(40, "pt"),
      height = grid::unit(1, "npc") - grid::unit(32, "pt"),
      layout = grid::grid.layout(
        nrow = length(heights), ncol = total_cols,
        widths = widths, heights = heights
      )
    )
  )
  
  grid::grobTree(
    grid::rectGrob(gp = grid::gpar(fill = COLORS[["background"]], col = NA)),
    content
  )
}


# 25. Build the final pages

graph08_page_1 <- create_graph08_page(graph08_page_groups[[1]], 1L)
graph08_page_2 <- create_graph08_page(graph08_page_groups[[2]], 2L)
graph08_page_3 <- create_graph08_page(graph08_page_groups[[3]], 3L)

graph08_pages <- list(
  graph08_page_1,
  graph08_page_2,
  graph08_page_3
)

graph08_filenames <- sprintf(
  "08_anatomy_of_change_page_%d.png",
  seq_len(graph08_page_count)
)

stopifnot(length(graph08_pages) == length(graph08_filenames))


# 26. Export the landscape A4 visualizations

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

for (i in seq_along(graph08_pages)) {
  save_research_plot(
    plot = graph08_pages[[i]],
    filename = graph08_filenames[[i]],
    width = graph08_width,
    height = graph08_height,
    dpi = 300
  )
}

stopifnot(
  all(file.exists(file.path("outputs/figures", graph08_filenames)))
)


# 27. Display the decomposition pages

if (interactive() && all(grDevices::dev.size("in") >= c(8, 6))) {
  for (page in graph08_pages) {
    grid::grid.newpage()
    grid::grid.draw(page)
  }
}


# 28. Report the decomposition results

cat("\n=== GRAPH 08 COMPLETED ===\n")
cat("Layout: Three A4 landscape pages | Pathways in columns\n")
cat("Pages:", graph08_page_count, "\n")
for (i in seq_along(graph08_page_groups)) {
  cat(
    sprintf("Page %d:", i),
    paste(unname(series_labels[graph08_page_groups[[i]]]), collapse = " | "),
    "\n"
  )
}
cat("Educational pathways:", length(series_names), "\n")
cat("Observations per series:", nrow(education_plot), "\n")
cat("Total component values:", nrow(graph08_plot_data), "\n")
cat("Seasonal period:", graph08_frequency, "months\n")
cat("Seasonal window:", graph08_seasonal_window, "\n")
cat("Trend window:", graph08_trend_window, "\n")
cat("Robust estimation:", graph08_robust, "\n")
cat("Maximum reconstruction error:",
    format(max(abs(graph08_decomposition$reconstruction_error)), scientific = TRUE), "\n")
cat("Reconstruction consistency:", all(graph08_validation$reconstruction_valid), "\n")
cat("Exported files:\n")
for (filename in graph08_filenames) {
  cat(" -", filename, "\n")
}



# Stage 10: Crisis-Era Shifts
# Graph 09: Education Under Pressure.

# 1. Validate the required project objects

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(patchwork)

stopifnot(
  exists("education_plot"), exists("series_names"),
  exists("series_labels"), exists("series_palette"),
  exists("COLORS"), exists("FONT"),
  exists("theme_research"), exists("save_research_plot"),
  inherits(education_plot$date, "Date"),
  all(series_names %in% names(education_plot)),
  !anyNA(education_plot),
  all(format(education_plot$date, "%d") == "01"),
  identical(education_plot$date, seq.Date(
    min(education_plot$date), max(education_plot$date), by = "month"
  ))
)

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# 2. Define balanced comparison periods

graph09_events <- tibble(
  event_id = c("pandemic", "invasion"),
  event_label = c("COVID-19 pandemic", "Full-scale invasion"),
  event_date = as.Date(c("2020-03-01", "2022-02-01")),
  before_start = as.Date(c("2019-03-01", "2018-02-01")),
  before_end = as.Date(c("2020-02-01", "2022-01-01")),
  after_start = as.Date(c("2020-06-01", "2022-06-01")),
  after_end = as.Date(c("2021-05-01", "2026-05-01")),
  window_months = c(12L, 48L),
  excluded_months = c(3L, 4L)
)

# 3. Prepare monthly educational interest data

graph09_monthly <- education_plot %>%
  pivot_longer(cols = all_of(series_names), names_to = "series", values_to = "interest") %>%
  mutate(
    series = factor(series, levels = series_names),
    series_label = factor(series_labels[as.character(series)], levels = unname(series_labels[series_names]))
  ) %>%
  arrange(series, date)

stopifnot(
  !anyNA(graph09_monthly),
  all(is.finite(graph09_monthly$interest)),
  all(graph09_monthly$interest >= 0 & graph09_monthly$interest <= 100)
)

# 4. Construct calendar-matched windows

create_graph09_windows <- function(event_index, window_months = NULL) {
  event <- graph09_events[event_index, ]
  n <- if (is.null(window_months)) event$window_months else as.integer(window_months)
  stopifnot(n > 0L, n %% 12L == 0L)
  
  before_dates <- sort(seq.Date(event$before_end, by = "-1 month", length.out = n))
  after_dates <- seq.Date(event$after_start, by = "month", length.out = n)
  earlier_dates <- sort(seq.Date(event$before_end, by = "-1 month", length.out = 2L * n)[(n + 1L):(2L * n)])
  
  match_calendar <- function(dates) {
    dates[order(as.integer(format(dates, "%m")), dates)]
  }
  
  windows <- tibble(
    event_id = event$event_id,
    event_label = event$event_label,
    event_date = event$event_date,
    window_months = n,
    month = as.integer(format(match_calendar(before_dates), "%m")),
    earlier_date = match_calendar(earlier_dates),
    before_date = match_calendar(before_dates),
    after_date = match_calendar(after_dates)
  ) %>%
    group_by(month) %>%
    mutate(month_occurrence = row_number()) %>%
    ungroup() %>%
    arrange(before_date)
  
  stopifnot(
    nrow(windows) == n,
    all(tabulate(windows$month, nbins = 12L) == n / 12L),
    all(format(windows$earlier_date, "%m") == format(windows$before_date, "%m")),
    all(format(windows$before_date, "%m") == format(windows$after_date, "%m")),
    !anyDuplicated(windows$earlier_date), !anyDuplicated(windows$before_date),
    !anyDuplicated(windows$after_date),
    all(windows$earlier_date < windows$before_date),
    all(windows$before_date < event$event_date),
    all(windows$after_date >= event$after_start),
    all(c(windows$earlier_date, windows$before_date, windows$after_date) %in% education_plot$date)
  )
  
  windows
}

graph09_windows <- bind_rows(lapply(seq_len(nrow(graph09_events)), create_graph09_windows))

# 5. Audit the observation periods

graph09_period_audit <- graph09_windows %>%
  group_by(event_id, event_label, event_date, window_months) %>%
  summarise(
    earlier_start = min(earlier_date), earlier_end = max(earlier_date),
    before_start = min(before_date), before_end = max(before_date),
    after_start = min(after_date), after_end = max(after_date),
    matched_months = n(), unique_months = n_distinct(month),
    calendar_repetitions = n() / 12L,
    .groups = "drop"
  ) %>%
  left_join(graph09_events %>% select(event_id, excluded_months), by = "event_id") %>%
  arrange(event_date)

stopifnot(
  nrow(graph09_windows) == sum(graph09_events$window_months),
  all(graph09_period_audit$before_start == graph09_events$before_start),
  all(graph09_period_audit$before_end == graph09_events$before_end),
  all(graph09_period_audit$after_start == graph09_events$after_start),
  all(graph09_period_audit$after_end == graph09_events$after_end),
  all(graph09_period_audit$unique_months == 12L),
  all(graph09_period_audit$matched_months == graph09_events$window_months),
  graph09_events$after_end[1] < graph09_events$event_date[2]
)

cat("\n=== GRAPH 09: PERIOD VALIDATION ===\n")
print(graph09_period_audit, n = Inf, width = Inf)

# 6. Extract matched observations by calendar month and occurrence

create_graph09_pairs <- function(windows) {
  windows %>%
    pivot_longer(cols = c(earlier_date, before_date, after_date), names_to = "period", values_to = "date") %>%
    mutate(period = sub("_date$", "", period)) %>%
    tidyr::crossing(series = factor(series_names, levels = series_names)) %>%
    left_join(graph09_monthly, by = c("date", "series")) %>%
    select(event_id, event_label, event_date, window_months, month, month_occurrence, series, series_label, period, interest) %>%
    pivot_wider(names_from = period, values_from = interest) %>%
    left_join(
      windows %>% select(event_id, window_months, month, month_occurrence, earlier_date, before_date, after_date),
      by = c("event_id", "window_months", "month", "month_occurrence")
    ) %>%
    arrange(event_date, series, before_date) %>%
    mutate(previous_change = before - earlier, observed_change = after - before)
}

graph09_pairs <- create_graph09_pairs(graph09_windows)

stopifnot(!anyNA(graph09_pairs), nrow(graph09_pairs) == length(series_names) * sum(graph09_events$window_months))

# 7. Validate matched observation counts

graph09_pair_validation <- graph09_pairs %>%
  group_by(event_id, series, series_label, window_months) %>%
  summarise(
    observations = n(), unique_months = n_distinct(month),
    valid = observations == first(window_months) && unique_months == 12L &&
      all(tabulate(month, nbins = 12L) == first(window_months) / 12L) &&
      n_distinct(before_date) == observations && n_distinct(after_date) == observations,
    .groups = "drop"
  )

stopifnot(all(graph09_pair_validation$valid))

# 8. Define safe descriptive statistics

graph09_relative <- function(before, after) {
  ifelse(before > 0, 100 * (after - before) / before, NA_real_)
}

graph09_safe_cor <- function(x, y) {
  if (length(x) < 3L || length(x) != length(y) || anyNA(x) || anyNA(y) || sd(x) == 0 || sd(y) == 0) return(NA_real_)
  stats::cor(x, y, method = "pearson")
}

graph09_profiles <- graph09_pairs %>%
  group_by(event_id, series, month) %>%
  summarise(before_profile = mean(before), after_profile = mean(after), .groups = "drop") %>%
  group_by(event_id, series) %>%
  summarise(profile_correlation = graph09_safe_cor(before_profile, after_profile), .groups = "drop")

# 9. Calculate before-and-after summary statistics

graph09_summary <- graph09_pairs %>%
  group_by(event_id, event_label, event_date, series, series_label, window_months) %>%
  summarise(
    matched_months = n(),
    earlier_mean = mean(earlier), before_mean = mean(before), after_mean = mean(after),
    before_median = median(before), after_median = median(after),
    before_sd = sd(before), after_sd = sd(after),
    previous_absolute_change = before_mean - earlier_mean,
    absolute_change = after_mean - before_mean,
    median_monthly_change = median(observed_change), change_iqr = IQR(observed_change),
    increased_months = sum(observed_change > 0), decreased_months = sum(observed_change < 0),
    unchanged_months = sum(observed_change == 0),
    after_peak = max(after), after_peak_date = min(after_date[after == max(after)]),
    .groups = "drop"
  ) %>%
  left_join(graph09_profiles, by = c("event_id", "series")) %>%
  mutate(
    previous_growth_percent = graph09_relative(earlier_mean, before_mean),
    relative_change = graph09_relative(before_mean, after_mean),
    median_relative_change = graph09_relative(before_median, after_median),
    increase_share = 100 * increased_months / matched_months,
    decrease_share = 100 * decreased_months / matched_months,
    unchanged_share = 100 * unchanged_months / matched_months,
    variability_ratio = if_else(before_sd > 0, after_sd / before_sd, NA_real_),
    response = case_when(relative_change > 1e-10 ~ "Growth", relative_change < -1e-10 ~ "Decline", TRUE ~ "Unchanged")
  ) %>%
  arrange(event_date, series)

stopifnot(
  nrow(graph09_summary) == length(series_names) * nrow(graph09_events),
  all(graph09_summary$before_mean > 0), all(graph09_summary$earlier_mean > 0),
  all(is.finite(graph09_summary$relative_change)),
  all(graph09_summary$matched_months == graph09_summary$window_months),
  all(graph09_summary$increased_months + graph09_summary$decreased_months + graph09_summary$unchanged_months == graph09_summary$matched_months),
  all(abs(graph09_summary$increase_share + graph09_summary$decrease_share + graph09_summary$unchanged_share - 100) < 1e-8)
)

cat("\n=== GRAPH 09: BEFORE-AND-AFTER SUMMARY ===\n")
print(graph09_summary %>% select(event_label, series_label, matched_months, before_mean, after_mean, absolute_change, relative_change, response) %>% mutate(across(where(is.numeric), ~ round(.x, 2))), n = Inf, width = Inf)

# 10. Retain descriptive consistency and baseline diagnostics

graph09_consistency <- graph09_summary %>%
  select(event_id, event_label, series, series_label, relative_change, median_monthly_change, median_relative_change, increased_months, decreased_months, unchanged_months, increase_share, decrease_share, unchanged_share, profile_correlation, variability_ratio)

graph09_pretrend_comparison <- graph09_summary %>%
  select(event_id, event_label, series, series_label, window_months, earlier_mean, before_mean, after_mean, previous_growth_percent, relative_change, previous_absolute_change, absolute_change)

graph09_event_comparison <- graph09_summary %>%
  select(series, series_label, event_id, relative_change) %>%
  pivot_wider(names_from = event_id, values_from = relative_change) %>%
  mutate(response_pattern = case_when(
    pandemic > 1e-10 & invasion > 1e-10 ~ "Growth in both windows",
    pandemic < -1e-10 & invasion < -1e-10 ~ "Decline in both windows",
    pandemic < -1e-10 & invasion > 1e-10 ~ "Decline then growth",
    pandemic > 1e-10 & invasion < -1e-10 ~ "Growth then decline",
    TRUE ~ "Includes an unchanged window"
  ))

# 11. Assess sensitivity to the wartime window length

graph09_invasion_index <- match("invasion", graph09_events$event_id)

graph09_window_sensitivity <- bind_rows(lapply(c(12L, 24L, 36L, 48L), function(n) {
  create_graph09_pairs(create_graph09_windows(graph09_invasion_index, n)) %>%
    group_by(series, series_label, window_months) %>%
    summarise(
      before_start = min(before_date), before_end = max(before_date),
      after_start = min(after_date), after_end = max(after_date),
      matched_months = n(), before_mean = mean(before), after_mean = mean(after),
      relative_change = graph09_relative(before_mean, after_mean), .groups = "drop"
    )
})) %>% arrange(series, window_months)

stopifnot(
  nrow(graph09_window_sensitivity) == 4L * length(series_names),
  all(graph09_window_sensitivity$matched_months == graph09_window_sensitivity$window_months),
  all(is.finite(graph09_window_sensitivity$relative_change)),
  isTRUE(all.equal(graph09_window_sensitivity$relative_change[graph09_window_sensitivity$window_months == 48L], graph09_summary$relative_change[graph09_summary$event_id == "invasion"]))
)

cat("\n=== GRAPH 09: WINDOW SENSITIVITY ===\n")
print(graph09_window_sensitivity %>% mutate(across(where(is.numeric), ~ round(.x, 2))), n = Inf, width = Inf)

# 12. Assess the influence of the May 2024 PhD peak

graph09_phd_pairs <- graph09_pairs %>% filter(event_id == "invasion", series == "phd")
graph09_peak_date <- as.Date("2024-05-01")

stopifnot(nrow(graph09_phd_pairs) == 48L, sum(graph09_phd_pairs$after_date == graph09_peak_date) == 1L)

graph09_phd_sensitivity <- bind_rows(list(
  all_months = graph09_phd_pairs,
  excluding_peak_matched_pair = graph09_phd_pairs %>% filter(after_date != graph09_peak_date),
  excluding_all_may = graph09_phd_pairs %>% filter(month != 5L)
), .id = "scenario") %>%
  group_by(scenario) %>%
  summarise(
    matched_months = n(), before_mean = mean(before), after_mean = mean(after),
    before_median = median(before), after_median = median(after),
    relative_change = graph09_relative(before_mean, after_mean),
    median_relative_change = graph09_relative(before_median, after_median), .groups = "drop"
  )

stopifnot(
  all(graph09_phd_sensitivity$matched_months[match(c("all_months", "excluding_peak_matched_pair", "excluding_all_may"), graph09_phd_sensitivity$scenario)] == c(48L, 47L, 44L)),
  all(is.finite(graph09_phd_sensitivity$relative_change))
)

graph09_phd_peak <- graph09_phd_pairs %>%
  filter(after_date == graph09_peak_date) %>%
  transmute(peak_date = after_date, peak_interest = after, matched_baseline_date = before_date, matched_baseline_interest = before)

graph09_phd_annual <- graph09_phd_pairs %>%
  mutate(cycle = as.integer(format(after_date, "%Y")) - 2022L + as.integer(month >= 6L)) %>%
  group_by(cycle) %>%
  summarise(start = min(after_date), end = max(after_date), months = n(), mean_interest = mean(after), peak_interest = max(after), .groups = "drop") %>%
  mutate(relative_to_full_baseline = graph09_relative(mean(graph09_phd_pairs$before), mean_interest))

stopifnot(nrow(graph09_phd_annual) == 4L, all(graph09_phd_annual$months == 12L))

cat("\n=== GRAPH 09: PHD PEAK SENSITIVITY ===\n")
print(graph09_phd_peak, width = Inf)
print(graph09_phd_sensitivity %>% mutate(across(where(is.numeric), ~ round(.x, 2))), n = Inf, width = Inf)
print(graph09_phd_annual %>% mutate(across(where(is.numeric), ~ round(.x, 2))), n = Inf, width = Inf)

# 13. Export analytical tables

graph09_tables <- list(
  "09_matched_windows.csv" = graph09_windows,
  "09_period_validation.csv" = graph09_period_audit,
  "09_matched_observations.csv" = graph09_pairs,
  "09_pair_validation.csv" = graph09_pair_validation,
  "09_crisis_response_summary.csv" = graph09_summary,
  "09_response_consistency.csv" = graph09_consistency,
  "09_pretrend_comparison.csv" = graph09_pretrend_comparison,
  "09_event_comparison.csv" = graph09_event_comparison,
  "09_window_sensitivity.csv" = graph09_window_sensitivity,
  "09_phd_peak_sensitivity.csv" = graph09_phd_sensitivity,
  "09_phd_peak_observation.csv" = graph09_phd_peak,
  "09_phd_annual_cycles.csv" = graph09_phd_annual
)

for (filename in names(graph09_tables)) {
  write_csv(graph09_tables[[filename]], file.path("outputs/tables", filename))
}

# 14. Define the visualization palette

graph09_response_palette <- c(
  Growth = COLORS[["positive"]],
  
  Decline = COLORS[["negative"]],
  
  Unchanged = COLORS[["muted"]]
)

graph09_short_labels <- c(
  masters = "MASTER'S DEGREE",
  
  phd = "PHD STUDIES",
  
  internships = "INTERNSHIPS",
  
  professional_development =
    "PROFESSIONAL\nDEVELOPMENT",
  
  erasmus = "ERASMUS"
)

# 15. Define the common horizontal scale

graph09_min_change <- min(0, graph09_summary$relative_change)
graph09_max_change <- max(0, graph09_summary$relative_change)
graph09_span <- max(100, graph09_max_change - graph09_min_change)
graph09_axis_padding <- max(15, graph09_span * 0.18)

graph09_axis_limits <- c(
  min(-100, floor((graph09_min_change - graph09_axis_padding) / 10) * 10),
  max(100, ceiling((graph09_max_change + graph09_axis_padding) / 10) * 10) + 25
)

graph09_positive_breaks <- pretty(c(0, graph09_axis_limits[2] - 25), n = 3)
graph09_axis_breaks <- sort(unique(c(-100, 0, graph09_positive_breaks)))
graph09_axis_breaks <- graph09_axis_breaks[
  graph09_axis_breaks >= max(-100, graph09_axis_limits[1]) &
    graph09_axis_breaks <= graph09_axis_limits[2]
]

graph09_label_gap <- diff(graph09_axis_limits) * 0.015

graph09_axis_formatter <- function(x) {
  
  ifelse(
    x == 0,
    "0%",
    sprintf("%+g%%", x)
  )
}

# 16. Prepare the plotting dataset

graph09_plot_data <- graph09_summary %>%
  mutate(
    row_id =
      length(series_names) -
      match(
        as.character(series),
        series_names
      ) + 1L,
    
    response = factor(
      response,
      levels = names(
        graph09_response_palette
      )
    ),
    
    change_label = case_when(
      
      abs(relative_change) < 0.05 ~
        "0.0%",
      
      TRUE ~
        sprintf(
          "%+.1f%%",
          relative_change
        )
    ),
    
    label_x = if_else(
      
      relative_change < 0,
      
      relative_change -
        graph09_label_gap,
      
      relative_change +
        graph09_label_gap
    ),
    
    label_hjust = if_else(
      relative_change < 0,
      1,
      0
    )
  )

stopifnot(
  !anyNA(graph09_plot_data$row_id),
  
  all(
    graph09_plot_data$label_x > graph09_axis_limits[1] &
      graph09_plot_data$label_x < graph09_axis_limits[2]
  )
)

# 17. Prepare the educational pathway labels

graph09_label_data <- tibble(
  series = series_names,
  
  row_id = rev(
    seq_along(series_names)
  ),
  
  pathway = unname(
    graph09_short_labels[
      series_names
    ]
  ),
  
  accent = unname(
    series_palette[
      series_names
    ]
  )
)

# 18. Build the shared pathway label column

graph09_label_panel <- ggplot(
  graph09_label_data
) +
  
  geom_text(
    aes(
      x = 0,
      y = row_id,
      label = pathway,
      color = accent
    ),
    
    family = FONT$heading,
    
    fontface = "bold",
    
    size = 3.9,
    
    hjust = 0,
    
    lineheight = 0.95
  ) +
  
  scale_color_identity() +
  
  scale_x_continuous(
    limits = c(0, 1),
    breaks = NULL,
    labels = NULL,
    
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = c(
      0.5,
      length(series_names) + 0.5
    ),
    
    breaks = NULL,
    
    expand = expansion(mult = 0)
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  labs(
    title = " ",
    subtitle = " \n \n "
  ) +
  
  theme_research() +
  
  theme(
    plot.background = element_rect(
      fill = COLORS[["background"]],
      color = NA
    ),
    
    panel.background = element_blank(),
    
    panel.border = element_blank(),
    
    panel.grid = element_blank(),
    
    axis.text = element_blank(),
    axis.text.x = element_blank(),
    axis.text.x.bottom = element_blank(),
    axis.text.x.top = element_blank(),
    axis.text.y = element_blank(),
    
    axis.title = element_blank(),
    
    axis.ticks = element_blank(),
    
    plot.title = element_text(
      family = FONT$heading,
      
      size = 17,
      
      margin = margin(b = 5)
    ),
    
    plot.subtitle = element_text(
      family = FONT$body,
      
      size = 9,
      
      margin = margin(b = 12)
    ),
    
    plot.margin = margin(
      t = 5,
      r = 5,
      b = 5,
      l = 8
    )
  )

# 19. Define the individual event comparison panel

create_graph09_panel <- function(
    event_name,
    panel_title,
    panel_subtitle
) {
  
  panel_data <- graph09_plot_data %>%
    filter(event_id == event_name)
  
  stopifnot(
    nrow(panel_data) ==
      length(series_names)
  )
  
  ggplot(
    panel_data,
    
    aes(
      y = row_id
    )
  ) +
    
    geom_vline(
      xintercept =
        graph09_axis_breaks[
          graph09_axis_breaks != 0
        ],
      
      color = COLORS[["grid"]],
      
      linewidth = 0.28
    ) +
    
    geom_vline(
      xintercept = 0,
      
      color = COLORS[["secondary"]],
      
      linewidth = 0.65
    ) +
    
    geom_col(
      aes(
        x = relative_change,
        
        fill = response
      ),
      
      orientation = "y",
      
      width = 0.56,
      
      color = NA
    ) +
    
    geom_point(
      data = panel_data %>%
        filter(response == "Unchanged"),
      
      aes(x = 0),
      
      shape = 21,
      
      size = 2.5,
      
      fill = COLORS[["muted"]],
      
      color = COLORS[["background"]],
      
      stroke = 0.3
    ) +
    
    geom_text(
      aes(
        x = label_x,
        
        label = change_label,
        
        hjust = label_hjust,
        
        color = response
      ),
      
      family = FONT$mono,
      
      fontface = "bold",
      
      size = 3.8
    ) +
    
    scale_fill_manual(
      values = graph09_response_palette,
      
      drop = FALSE
    ) +
    
    scale_color_manual(
      values = graph09_response_palette,
      
      drop = FALSE
    ) +
    
    scale_x_continuous(
      limits = graph09_axis_limits,
      
      breaks = graph09_axis_breaks,
      
      labels = graph09_axis_formatter,
      
      expand = expansion(mult = 0)
    ) +
    
    scale_y_continuous(
      limits = c(
        0.5,
        length(series_names) + 0.5
      ),
      
      breaks = NULL,
      
      expand = expansion(mult = 0)
    ) +
    
    coord_cartesian(
      clip = "off"
    ) +
    
    labs(
      title = panel_title,
      
      subtitle = panel_subtitle
    ) +
    
    theme_research() +
    
    theme(
      
      plot.background = element_rect(
        fill = COLORS[["background"]],
        color = NA
      ),
      
      panel.background = element_blank(),
      
      panel.border = element_blank(),
      
      panel.grid = element_blank(),
      
      plot.title = element_text(
        family = FONT$heading,
        
        face = "bold",
        
        size = 17,
        
        color = COLORS[["text"]],
        
        hjust = 0.5,
        
        margin = margin(b = 5)
      ),
      
      plot.subtitle = element_text(
        family = FONT$body,
        
        size = 9,
        
        color = COLORS[["secondary"]],
        
        hjust = 0.5,
        
        margin = margin(b = 12)
      ),
      
      axis.text.x = element_text(
        family = FONT$mono,
        
        size = 8.5,
        
        color = COLORS[["secondary"]],
        
        margin = margin(t = 8)
      ),
      
      axis.text.y = element_blank(),
      
      axis.title = element_blank(),
      
      axis.ticks = element_blank(),
      
      axis.line = element_blank(),
      
      legend.position = "none",
      
      plot.margin = margin(
        t = 5,
        r = 17,
        b = 5,
        l = 17
      )
    )
}

# 20. Create both historical event panels

graph09_pandemic_panel <- create_graph09_panel(
  event_name = "pandemic",
  
  panel_title = "COVID-19 pandemic",
  
  panel_subtitle = paste0(
    "MAR 2019 - FEB 2020\n",
    "vs JUN 2020 - MAY 2021\n",
    "12 vs 12 months"
  )
)

graph09_invasion_panel <- create_graph09_panel(
  event_name = "invasion",
  
  panel_title = "Full-scale invasion",
  
  panel_subtitle = paste0(
    "FEB 2018 - JAN 2022\n",
    "vs JUN 2022 - MAY 2026\n",
    "48 vs 48 months"
  )
)

# 21. Create the editorial header and footer

graph09_text <- function(
    label,
    top,
    size,
    family = FONT$body,
    color = COLORS[["secondary"]],
    face = "plain",
    x = grid::unit(8, "pt")
) {
  grid::textGrob(
    label = label,
    x = x,
    y = grid::unit(1, "npc") - grid::unit(top, "pt"),
    just = c("left", "top"),
    gp = grid::gpar(
      fontfamily = family,
      fontsize = size,
      fontface = face,
      col = color,
      lineheight = 1.05
    )
  )
}

graph09_rule <- function(top) {
  y <- grid::unit(1, "npc") - grid::unit(top, "pt")
  grid::segmentsGrob(
    x0 = grid::unit(8, "pt"),
    x1 = grid::unit(1, "npc") - grid::unit(8, "pt"),
    y0 = y,
    y1 = y,
    gp = grid::gpar(col = COLORS[["grid"]], lwd = 0.8)
  )
}

graph09_wrap_text <- function(grob) {
  patchwork::wrap_elements(full = grob, clip = FALSE) +
    theme_void() +
    theme(
      plot.background = element_rect(
        fill = COLORS[["background"]], color = NA
      ),
      plot.margin = margin(0, 0, 0, 0)
    )
}

graph09_header <- graph09_wrap_text(
  grid::grobTree(
    graph09_text(
      "09 / CRISIS-ERA SHIFTS", 3, 10,
      family = FONT$mono
    ),
    graph09_text(
      "Education under pressure.", 21, 40,
      family = FONT$heading,
      color = COLORS[["text"]], face = "bold"
    ),
    graph09_text(
      "Changes in mean search interest across balanced pre-event and crisis-era windows.",
      72, 12
    ),
    graph09_rule(93)
  )
)

graph09_middle_column <- grid::unit(0.35, "npc")
graph09_right_column <- grid::unit(0.69, "npc")

graph09_phd_all <- graph09_phd_sensitivity$relative_change[
  graph09_phd_sensitivity$scenario == "all_months"
]

graph09_phd_without_may <- graph09_phd_sensitivity$relative_change[
  graph09_phd_sensitivity$scenario == "excluding_all_may"
]

stopifnot(
  length(graph09_phd_all) == 1L,
  length(graph09_phd_without_may) == 1L,
  is.finite(graph09_phd_all),
  is.finite(graph09_phd_without_may)
)

graph09_footer <- graph09_wrap_text(
  grid::grobTree(
    graph09_rule(0),
    graph09_text(
      "DATA SOURCE & PERIODS", 9, 8.5,
      family = FONT$heading, color = COLORS[["text"]], face = "bold"
    ),
    graph09_text("Google Trends | Ukraine", 23, 8.5),
    graph09_text("Complete annual cycles in both windows", 35, 8.5),
    graph09_text("Excluded: MAR-MAY 2020 / FEB-MAY 2022", 47, 8.5),
    graph09_text("Pre-invasion baseline includes pandemic years", 59, 8.5),
    graph09_text(
      "HOW TO READ", 9, 8.5,
      family = FONT$heading, color = COLORS[["text"]], face = "bold",
      x = graph09_middle_column
    ),
    graph09_text("Relative change in mean index | Common linear scale",
                 23, 8.5, x = graph09_middle_column),
    graph09_text("Green: growth | Pink: decline | Gray: no change",
                 35, 8.5, x = graph09_middle_column),
    graph09_text("Different window lengths | Descriptive, not causal",
                 47, 8.5, x = graph09_middle_column),
    graph09_text("Not formal structural-break estimates",
                 59, 8.5, x = graph09_middle_column),
    graph09_text(
      "SENSITIVITY ANALYSIS / PHD STUDIES", 9, 8.5,
      family = FONT$heading, color = series_palette[["phd"]],
      face = "bold", x = graph09_right_column
    ),
    graph09_text(
      sprintf("%+.1f%%  \u2192  %+.1f%%",
              graph09_phd_all, graph09_phd_without_may),
      22, 15.5, family = FONT$mono,
      color = series_palette[["phd"]], face = "bold",
      x = graph09_right_column
    ),
    graph09_text("All months vs. excluding May from both periods", 43, 8.5,
                 x = graph09_right_column),
    graph09_text(
      sprintf("MAY 2024 | Peak index: %g", graph09_phd_peak$peak_interest),
      56, 8.5, x = graph09_right_column
    ),
    graph09_text(
      "EDUCATION IN TIMES OF UNCERTAINTY  /  09", 75, 7.5,
      family = FONT$mono, color = COLORS[["muted"]]
    )
  )
)

# 22. Assemble the final editorial visualization

graph09_main <- patchwork::wrap_plots(
  graph09_label_panel,
  graph09_pandemic_panel,
  graph09_invasion_panel,
  nrow = 1,
  widths = c(0.72, 1.70, 1.70)
)

graph09 <- patchwork::wrap_plots(
  graph09_header,
  graph09_main,
  graph09_footer,
  ncol = 1,
  heights = grid::unit(
    c(1.36, 1, 1.27),
    c("in", "null", "in")
  )
) +
  plot_annotation(
    theme = theme(
      plot.background = element_rect(
        fill = COLORS[["background"]], color = NA
      ),
      plot.margin = margin(t = 14, r = 28, b = 12, l = 28)
    )
  )

# 23. Display and export the final visualization

print(graph09)

save_research_plot(
  plot = graph09,
  
  filename =
    "09_education_under_pressure.png",
  
  width = 12.8,
  
  height = 7.2,
  
  dpi = 300
)

# 24. Print the final analytical report

cat("\n=== GRAPH 09 COMPLETED ===\n")
cat("COVID-19: 12 before / 12 after\n")
cat("Full-scale invasion: 48 before / 48 after\n")
cat("Matched observation pairs:", nrow(graph09_pairs), "\n")
cat("Calendar matching:", all(graph09_pair_validation$valid), "\n")
cat("Calculated event responses:", nrow(graph09_summary), "\n")
cat("Peak and window sensitivity: calculated\n")
cat("Causal interpretation: not supported\n")
cat("Resolution: 3840 x 2160 pixels | Aspect ratio: 16:9\n")
cat("Output: outputs/figures/09_education_under_pressure.png\n")




# Stage 11: Forecast Validation and Historical Backtesting
# Graph 10: The Limits of Predictability.


# 1. Load the required packages and project objects

graph10_packages <- c("forecast", "dplyr", "tidyr", "readr", "ggplot2", "patchwork", "scales")

graph10_missing_packages <- graph10_packages[
  !vapply(graph10_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(graph10_missing_packages) > 0L) {
  install.packages(graph10_missing_packages)
}

stopifnot(all(vapply(graph10_packages, requireNamespace, logical(1), quietly = TRUE)))

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
})

if (!exists("education_plot")) {
  education_plot <- readr::read_csv(
    "data/processed/education_wide.csv",
    col_types = readr::cols(date = readr::col_date(), .default = readr::col_double()),
    show_col_types = FALSE
  )
}

stopifnot(
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot")
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/forecasts",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. Configure the forecasting experiment

graph10_horizons <- c(1L, 3L, 12L)

graph10_models <- c(
  "SNAIVE",
  "NAIVE",
  "ETS",
  "AUTO_ARIMA"
)

graph10_model_labels <- c(
  SNAIVE = "SEASONAL NAIVE",
  NAIVE = "NAIVE",
  ETS = "ETS",
  AUTO_ARIMA = "AUTO ARIMA"
)

graph10_frequency <- 12L

graph10_validation_size <- 36L

graph10_test_size <- 24L

graph10_min_training <- 72L

graph10_n <- nrow(education_plot)

graph10_annual_horizon <- 12L

graph10_annual_origin <- graph10_n - graph10_annual_horizon

graph10_rolling_end <- graph10_annual_origin

graph10_annual_targets <- seq.int(
  graph10_annual_origin + 1L,
  graph10_n
)

graph10_cutoff <- graph10_rolling_end - graph10_test_size

graph10_validation_start <-
  graph10_cutoff -
  graph10_validation_size + 1L

graph10_common_test_start <-
  graph10_cutoff +
  max(graph10_horizons)

graph10_ts_start <- c(
  as.integer(
    format(min(education_plot$date), "%Y")
  ),
  as.integer(
    format(min(education_plot$date), "%m")
  )
)

graph10_package_version <- as.character(
  packageVersion("forecast")
)


# 3. Validate the monthly dataset

stopifnot(
  graph10_n == 155L,
  length(series_names) == 5L,
  !anyDuplicated(series_names),
  inherits(education_plot$date, "Date"),
  min(education_plot$date) == as.Date("2014-01-01"),
  max(education_plot$date) == as.Date("2026-11-01"),
  education_plot$date[graph10_annual_origin] == as.Date("2025-11-01"),
  all(series_names %in% names(education_plot)),
  
  !anyNA(education_plot),
  
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  ),
  
  graph10_validation_start -
    max(graph10_horizons) >=
    graph10_min_training,
  
  graph10_common_test_start <= graph10_rolling_end
)

for (series_id in series_names) {
  
  values <- education_plot[[series_id]]
  
  stopifnot(
    all(is.finite(values)),
    all(values >= 0 & values <= 100),
    sd(values) > 0
  )
}


# 4. Define the validation and test target periods

graph10_validation_targets <- seq.int(
  graph10_validation_start,
  graph10_cutoff
)

graph10_test_targets <- seq.int(
  graph10_cutoff + 1L,
  graph10_rolling_end
)

graph10_common_test_targets <- seq.int(
  graph10_common_test_start,
  graph10_rolling_end
)

graph10_periods <- tibble(
  period = c(
    "Initial history",
    "Validation targets",
    "Test period",
    "Common test targets",
    "Annual training history",
    "Annual holdout"
  ),
  
  start_index = c(
    1L,
    graph10_validation_start,
    graph10_cutoff + 1L,
    graph10_common_test_start,
    1L,
    graph10_annual_origin + 1L
  ),
  
  end_index = c(
    graph10_validation_start - 1L,
    graph10_cutoff,
    graph10_rolling_end,
    graph10_rolling_end,
    graph10_annual_origin,
    graph10_n
  )
) %>%
  mutate(
    start_date =
      education_plot$date[start_index],
    
    end_date =
      education_plot$date[end_index],
    
    observations =
      end_index - start_index + 1L
  )

cat("\n=== GRAPH 10: EXPERIMENT PERIODS ===\n")

print(
  graph10_periods,
  width = Inf
)

cat(
  "Forecast package version:",
  graph10_package_version,
  "\n"
)


# 5. Calculate fixed seasonal MASE scaling factors

graph10_scales <- bind_rows(
  
  lapply(
    
    series_names,
    
    function(series_id) {
      
      values <- education_plot[[series_id]][
        seq_len(graph10_cutoff)
      ]
      
      seasonal_errors <- abs(
        diff(
          values,
          lag = graph10_frequency
        )
      )
      
      tibble(
        series = series_id,
        
        scaling_observations =
          length(seasonal_errors),
        
        mase_scale =
          mean(seasonal_errors),
        
        scaling_end_date =
          education_plot$date[graph10_cutoff]
      )
    }
  )
)

stopifnot(
  all(is.finite(graph10_scales$mase_scale)),
  
  all(graph10_scales$mase_scale > 0)
)

cat("\n=== GRAPH 10: MASE SCALING FACTORS ===\n")

print(
  graph10_scales,
  width = Inf
)


# 6. Define the forecasting model dispatcher

graph10_forecast_model <- function(
    training_values,
    model_id,
    h
) {
  
  training_ts <- ts(
    as.numeric(training_values),
    
    start = graph10_ts_start,
    
    frequency = graph10_frequency
  )
  
  result <- switch(
    
    model_id,
    
    "SNAIVE" = {
      
      forecast::snaive(
        training_ts,
        h = h,
        level = c(80, 95)
      )
    },
    
    "NAIVE" = {
      
      forecast::naive(
        training_ts,
        h = h,
        level = c(80, 95)
      )
    },
    
    "ETS" = {
      
      fitted_model <- forecast::ets(
        training_ts,
        
        model = "ZZZ",
        
        restrict = TRUE,
        
        allow.multiplicative.trend = FALSE
      )
      
      forecast::forecast(
        fitted_model,
        
        h = h,
        
        level = c(80, 95)
      )
    },
    
    "AUTO_ARIMA" = {
      
      fitted_model <- forecast::auto.arima(
        training_ts,
        
        seasonal = TRUE,
        
        stepwise = TRUE,
        
        approximation = TRUE,
        
        ic = "aicc"
      )
      
      forecast::forecast(
        fitted_model,
        
        h = h,
        
        level = c(80, 95)
      )
    },
    
    stop(
      "Unknown forecasting model: ",
      model_id
    )
  )
  
  stopifnot(
    length(result$mean) == h
  )
  
  result
}


# 7. Define the bounded forecast transformation

graph10_bound_forecast <- function(x) {
  
  pmin(
    100,
    pmax(
      0,
      as.numeric(x)
    )
  )
}


# 8. Construct the rolling validation plan

graph10_validation_plan <- tidyr::expand_grid(
  series = series_names,
  
  horizon = graph10_horizons,
  
  target_index =
    graph10_validation_targets,
  
  model = graph10_models
) %>%
  mutate(
    origin_index =
      target_index - horizon,
    
    phase = "Validation"
  )

stopifnot(
  all(
    graph10_validation_plan$origin_index >=
      graph10_min_training
  ),
  
  all(
    graph10_validation_plan$target_index <=
      graph10_cutoff
  ),
  
  all(
    graph10_validation_plan$origin_index <
      graph10_validation_plan$target_index
  )
)

cat("\n=== GRAPH 10: VALIDATION PLAN ===\n")

cat(
  "Forecast evaluations:",
  nrow(graph10_validation_plan),
  "\n"
)

cat(
  "Earliest training endpoint:",
  format(
    education_plot$date[
      min(graph10_validation_plan$origin_index)
    ],
    "%Y-%m"
  ),
  "\n"
)


# 9. Define a safe rolling-origin evaluation function

run_graph10_plan <- function(plan) {
  
  stopifnot(
    nrow(plan) > 0L,
    
    all(
      plan$target_index -
        plan$origin_index ==
        plan$horizon
    ),
    
    all(
      plan$origin_index >=
        graph10_min_training
    ),
    
    all(
      plan$target_index <= graph10_rolling_end
    )
  )
  
  
  groups <- plan %>%
    arrange(
      series,
      origin_index,
      model,
      horizon
    ) %>%
    group_by(
      series,
      origin_index,
      model
    ) %>%
    group_split(
      .keep = TRUE
    )
  
  result_list <- vector(
    "list",
    length(groups)
  )
  
  total_fits <- length(groups)
  
  current_series <- NULL
  
  for (i in seq_along(groups)) {
    
    current_plan <- groups[[i]]
    
    series_id <- current_plan$series[1]
    
    model_id <- current_plan$model[1]
    
    origin <- current_plan$origin_index[1]
    
    max_h <- max(current_plan$horizon)
    
    values <- education_plot[[series_id]]
    
    
    training_values <- values[
      seq_len(origin)
    ]
    
    warning_messages <- character()
    
    error_message <- NA_character_
    
    if (!identical(current_series, series_id)) {
      
      current_series <- series_id
      
      message(
        unique(current_plan$phase),
        " | ",
        current_series
      )
    }
    
    if (i %% 50L == 0L || i == total_fits) {
      
      message(
        "Model evaluations: ",
        i,
        "/",
        total_fits
      )
    }
    
    
    fitted_forecast <- tryCatch(
      
      withCallingHandlers(
        
        graph10_forecast_model(
          training_values =
            training_values,
          
          model_id = model_id,
          
          h = max_h
        ),
        
        warning = function(w) {
          
          warning_messages <<- c(
            warning_messages,
            conditionMessage(w)
          )
          
          invokeRestart(
            "muffleWarning"
          )
        }
      ),
      
      error = function(e) {
        
        error_message <<-
          conditionMessage(e)
        
        NULL
      }
    )
    
    
    if (is.null(fitted_forecast)) {
      
      raw_prediction <- rep(
        NA_real_,
        nrow(current_plan)
      )
      
    } else {
      
      raw_prediction <- as.numeric(
        fitted_forecast$mean
      )[current_plan$horizon]
      
      if (any(!is.finite(raw_prediction))) {
        
        error_message <-
          "Non-finite forecast values"
        
        raw_prediction[
          !is.finite(raw_prediction)
        ] <- NA_real_
      }
    }
    
    prediction <-
      graph10_bound_forecast(
        raw_prediction
      )
    
    
    actual <- values[
      current_plan$target_index
    ]
    
    result_list[[i]] <- current_plan %>%
      mutate(
        origin_date =
          education_plot$date[
            origin_index
          ],
        
        target_date =
          education_plot$date[
            target_index
          ],
        
        training_observations =
          origin_index,
        
        actual = actual,
        
        raw_prediction =
          raw_prediction,
        
        prediction =
          prediction,
        
        error =
          actual - prediction,
        
        absolute_error =
          abs(error),
        
        squared_error =
          error^2,
        
        was_clipped =
          !is.na(raw_prediction) &
          (
            raw_prediction < 0 |
              raw_prediction > 100
          ),
        
        fit_error =
          error_message,
        
        fit_warning = if (
          length(warning_messages) > 0L
        ) {
          paste(
            unique(warning_messages),
            collapse = " | "
          )
        } else {
          NA_character_
        }
      )
  }
  
  bind_rows(result_list) %>%
    arrange(
      series,
      horizon,
      target_index,
      model
    )
}


# 10. Run rolling-origin validation

cat("\n=== GRAPH 10: RUNNING VALIDATION ===\n")

graph10_validation_predictions <-
  run_graph10_plan(
    graph10_validation_plan
  )

stopifnot(
  nrow(graph10_validation_predictions) ==
    nrow(graph10_validation_plan),
  
  all(
    graph10_validation_predictions$target_index -
      graph10_validation_predictions$origin_index ==
      graph10_validation_predictions$horizon
  ),
  
  all(
    graph10_validation_predictions$target_date >
      graph10_validation_predictions$origin_date
  )
)

write_csv(
  graph10_validation_predictions,
  
  "outputs/forecasts/10_validation_predictions.csv"
)


# 11. Calculate validation metrics

graph10_validation_scores <-
  graph10_validation_predictions %>%
  group_by(
    series,
    horizon,
    model
  ) %>%
  summarise(
    expected_predictions = n(),
    
    valid_predictions =
      sum(is.finite(prediction)),
    
    failed_predictions =
      sum(!is.finite(prediction)),
    
    clipped_predictions =
      sum(was_clipped),
    
    complete =
      all(is.finite(prediction)),
    
    MAE = if (complete) {
      mean(absolute_error)
    } else {
      NA_real_
    },
    
    RMSE = if (complete) {
      sqrt(mean(squared_error))
    } else {
      NA_real_
    },
    
    Bias = if (complete) {
      mean(error)
    } else {
      NA_real_
    },
    
    .groups = "drop"
  ) %>%
  left_join(
    graph10_scales %>%
      select(
        series,
        mase_scale
      ),
    
    by = "series"
  ) %>%
  mutate(
    MASE = MAE / mase_scale
  )

stopifnot(
  nrow(graph10_validation_scores) ==
    length(series_names) *
    length(graph10_horizons) *
    length(graph10_models),
  
  all(
    graph10_validation_scores$expected_predictions ==
      graph10_validation_size
  )
)

cat("\n=== GRAPH 10: VALIDATION SCORES ===\n")

print(
  graph10_validation_scores %>%
    mutate(
      across(
        c(MAE, RMSE, MASE, Bias),
        ~ round(.x, 3)
      )
    ),
  
  n = Inf,
  width = Inf
)


# 12. Select the best model for every series and horizon

graph10_selected_models <-
  graph10_validation_scores %>%
  
  
  filter(
    complete,
    is.finite(MAE)
  ) %>%
  
  mutate(
    model_priority =
      match(
        model,
        graph10_models
      )
  ) %>%
  
  group_by(
    series,
    horizon
  ) %>%
  
  
  arrange(
    MAE,
    model_priority,
    
    .by_group = TRUE
  ) %>%
  
  slice_head(n = 1L) %>%
  
  ungroup() %>%
  
  transmute(
    series,
    
    series_label =
      unname(series_labels[series]),
    
    horizon,
    
    selected_model = model,
    
    validation_MAE = MAE,
    
    validation_RMSE = RMSE,
    
    validation_MASE = MASE,
    
    validation_Bias = Bias,
    
    validation_predictions =
      valid_predictions
  ) %>%
  
  arrange(
    match(series, series_names),
    horizon
  )

stopifnot(
  nrow(graph10_selected_models) ==
    length(series_names) *
    length(graph10_horizons),
  
  all(
    graph10_selected_models$validation_predictions ==
      graph10_validation_size
  )
)

cat("\n=== GRAPH 10: SELECTED MODELS ===\n")

print(
  graph10_selected_models %>%
    mutate(
      across(
        c(
          validation_MAE,
          validation_RMSE,
          validation_MASE,
          validation_Bias
        ),
        
        ~ round(.x, 3)
      )
    ),
  
  n = Inf,
  width = Inf
)

write_csv(
  graph10_validation_scores,
  
  "outputs/tables/10_validation_scores.csv"
)

write_csv(
  graph10_selected_models,
  
  "outputs/tables/10_selected_models.csv"
)


# 13. Construct the independent rolling test plan

graph10_test_grid <- tidyr::expand_grid(
  series = series_names,
  
  horizon = graph10_horizons,
  
  target_index =
    graph10_test_targets
) %>%
  mutate(
    origin_index =
      target_index - horizon
  ) %>%
  
  
  filter(
    origin_index >= graph10_cutoff
  )


graph10_selected_test_plan <-
  graph10_test_grid %>%
  left_join(
    
    graph10_selected_models %>%
      select(
        series,
        horizon,
        selected_model
      ),
    
    by = c(
      "series",
      "horizon"
    )
  ) %>%
  rename(
    model = selected_model
  )


graph10_benchmark_test_plan <-
  graph10_test_grid %>%
  mutate(
    model = "SNAIVE"
  )


graph10_test_plan <- bind_rows(
  graph10_selected_test_plan,
  
  graph10_benchmark_test_plan
) %>%
  distinct(
    series,
    horizon,
    target_index,
    origin_index,
    model
  ) %>%
  mutate(
    phase = "Test"
  )

stopifnot(
  !anyNA(graph10_test_plan),
  
  all(
    graph10_test_plan$target_index >
      graph10_cutoff
  ),
  
  all(
    graph10_test_plan$origin_index >=
      graph10_cutoff
  ),
  
  all(
    graph10_test_plan$origin_index <
      graph10_test_plan$target_index
  )
)


# 14. Run the independent test evaluation

cat("\n=== GRAPH 10: RUNNING TEST EVALUATION ===\n")

graph10_test_predictions <-
  run_graph10_plan(
    graph10_test_plan
  )

stopifnot(
  nrow(graph10_test_predictions) ==
    nrow(graph10_test_plan),
  
  all(
    graph10_test_predictions$origin_index >=
      graph10_cutoff
  ),
  
  all(
    graph10_test_predictions$target_index -
      graph10_test_predictions$origin_index ==
      graph10_test_predictions$horizon
  )
)

write_csv(
  graph10_test_predictions,
  
  "outputs/forecasts/10_test_predictions.csv"
)


# 15. Export model fitting diagnostics

graph10_fit_diagnostics <- bind_rows(
  graph10_validation_predictions,
  
  graph10_test_predictions
) %>%
  filter(
    !is.na(fit_error) |
      !is.na(fit_warning)
  ) %>%
  distinct(
    phase,
    series,
    model,
    origin_date,
    fit_error,
    fit_warning
  )

write_csv(
  graph10_fit_diagnostics,
  
  "outputs/tables/10_fit_diagnostics.csv"
)

if (
  any(
    !is.finite(
      graph10_test_predictions$prediction
    )
  )
) {
  
  stop(
    paste0(
      "At least one selected test model or benchmark ",
      "failed. Inspect 10_fit_diagnostics.csv. ",
      "Do not silently remove failed test forecasts."
    )
  )
}


# 16. Define the test scoring function

calculate_graph10_test_scores <- function(
    predictions,
    evaluation_name
) {
  
  predictions %>%
    
    group_by(
      series,
      horizon,
      model
    ) %>%
    
    summarise(
      test_predictions = n(),
      
      test_MAE =
        mean(absolute_error),
      
      test_RMSE =
        sqrt(mean(squared_error)),
      
      test_Bias =
        mean(error),
      
      clipped_predictions =
        sum(was_clipped),
      
      .groups = "drop"
    ) %>%
    
    left_join(
      
      graph10_scales %>%
        select(
          series,
          mase_scale
        ),
      
      by = "series"
    ) %>%
    
    mutate(
      test_MASE =
        test_MAE / mase_scale,
      
      evaluation =
        evaluation_name
    )
}


# 17. Calculate test scores for both evaluation sets

graph10_all_test_scores <-
  calculate_graph10_test_scores(
    
    predictions =
      graph10_test_predictions,
    
    evaluation_name =
      "All available targets"
  )

graph10_common_test_predictions <-
  graph10_test_predictions %>%
  filter(
    target_index %in%
      graph10_common_test_targets
  )

graph10_common_test_scores <-
  calculate_graph10_test_scores(
    
    predictions =
      graph10_common_test_predictions,
    
    evaluation_name =
      "Common targets"
  )

stopifnot(
  all(
    graph10_common_test_scores$test_predictions ==
      length(graph10_common_test_targets)
  )
)

graph10_test_scores <- bind_rows(
  graph10_all_test_scores,
  
  graph10_common_test_scores
)


# 18. Extract the selected-model test performance

graph10_selected_test_scores <-
  graph10_test_scores %>%
  
  inner_join(
    
    graph10_selected_models,
    
    by = c(
      "series",
      "horizon",
      "model" = "selected_model"
    )
  ) %>%
  
  rename(
    selected_model = model
  )


# 19. Extract the seasonal naive benchmark performance

graph10_benchmark_scores <-
  graph10_test_scores %>%
  
  filter(
    model == "SNAIVE"
  ) %>%
  
  transmute(
    series,
    
    horizon,
    
    evaluation,
    
    benchmark_predictions =
      test_predictions,
    
    benchmark_MAE =
      test_MAE,
    
    benchmark_RMSE =
      test_RMSE,
    
    benchmark_MASE =
      test_MASE
  )


# 20. Calculate forecast skill against the test benchmark

graph10_accuracy <-
  graph10_selected_test_scores %>%
  
  left_join(
    
    graph10_benchmark_scores,
    
    by = c(
      "series",
      "horizon",
      "evaluation"
    )
  ) %>%
  
  mutate(
    forecast_skill = if_else(
      
      benchmark_MAE > 0,
      
      100 * (
        1 - test_MAE / benchmark_MAE
      ),
      
      NA_real_
    ),
    
    beats_seasonal_naive =
      test_MAE <
      benchmark_MAE - 1e-10,
    
    accuracy_class = case_when(
      test_MASE < 1 - 1e-10 ~
        "Below historical benchmark",
      
      test_MASE > 1 + 1e-10 ~
        "Above historical benchmark",
      
      TRUE ~
        "Equal to historical benchmark"
    )
  ) %>%
  
  arrange(
    evaluation,
    match(series, series_names),
    horizon
  )

stopifnot(
  nrow(graph10_accuracy) ==
    2L *
    length(series_names) *
    length(graph10_horizons),
  
  all(
    graph10_accuracy$test_predictions ==
      graph10_accuracy$benchmark_predictions
  ),
  
  all(
    is.finite(graph10_accuracy$test_MASE)
  ),
  
  all(
    graph10_accuracy$test_MASE >= 0
  )
)


# 21. Create the final comparable accuracy matrix

graph10_results <- graph10_accuracy %>%
  filter(
    evaluation == "Common targets"
  ) %>%
  arrange(
    match(series, series_names),
    horizon
  )

stopifnot(
  nrow(graph10_results) == 15L,
  
  all(
    graph10_results$test_predictions ==
      length(graph10_common_test_targets)
  )
)

cat("\n=== GRAPH 10: INDEPENDENT TEST RESULTS ===\n")

print(
  graph10_results %>%
    select(
      series_label,
      
      horizon,
      
      selected_model,
      
      test_predictions,
      
      validation_MAE,
      
      test_MAE,
      
      test_RMSE,
      
      test_MASE,
      
      benchmark_MASE,
      
      forecast_skill
    ) %>%
    mutate(
      across(
        c(
          validation_MAE,
          
          test_MAE,
          
          test_RMSE,
          
          test_MASE,
          
          benchmark_MASE,
          
          forecast_skill
        ),
        
        ~ round(.x, 3)
      )
    ),
  
  n = Inf,
  width = Inf
)


# 22. Compare forecast accuracy across horizons

graph10_horizon_summary <-
  graph10_results %>%
  group_by(horizon) %>%
  summarise(
    educational_pathways = n(),
    
    mean_MASE =
      mean(test_MASE),
    
    median_MASE =
      median(test_MASE),
    
    minimum_MASE =
      min(test_MASE),
    
    maximum_MASE =
      max(test_MASE),
    
    below_historical_benchmark =
      sum(test_MASE < 1),
    
    beating_seasonal_naive =
      sum(beats_seasonal_naive),
    
    .groups = "drop"
  )

cat("\n=== GRAPH 10: HORIZON SUMMARY ===\n")

print(
  graph10_horizon_summary %>%
    mutate(
      across(
        c(
          mean_MASE,
          
          median_MASE,
          
          minimum_MASE,
          
          maximum_MASE
        ),
        
        ~ round(.x, 3)
      )
    ),
  
  width = Inf
)


# 23. Compare predictability across educational pathways

graph10_pathway_summary <-
  graph10_results %>%
  group_by(
    series,
    series_label
  ) %>%
  summarise(
    investigated_horizons = n(),
    
    mean_MASE =
      mean(test_MASE),
    
    median_MASE =
      median(test_MASE),
    
    minimum_MASE =
      min(test_MASE),
    
    maximum_MASE =
      max(test_MASE),
    
    best_horizon =
      horizon[which.min(test_MASE)],
    
    worst_horizon =
      horizon[which.max(test_MASE)],
    
    below_historical_benchmark =
      sum(test_MASE < 1),
    
    beating_seasonal_naive =
      sum(beats_seasonal_naive),
    
    .groups = "drop"
  ) %>%
  arrange(mean_MASE)

cat("\n=== GRAPH 10: PATHWAY SUMMARY ===\n")

print(
  graph10_pathway_summary %>%
    mutate(
      across(
        c(
          mean_MASE,
          
          median_MASE,
          
          minimum_MASE,
          
          maximum_MASE
        ),
        
        ~ round(.x, 3)
      )
    ),
  
  width = Inf
)


# 24. Analyze changes in forecast accuracy with horizon

graph10_horizon_comparison <-
  graph10_results %>%
  select(
    series,
    series_label,
    horizon,
    test_MASE
  ) %>%
  pivot_wider(
    names_from = horizon,
    
    values_from = test_MASE,
    
    names_prefix = "MASE_h"
  ) %>%
  mutate(
    change_h1_to_h3 =
      MASE_h3 - MASE_h1,
    
    change_h3_to_h12 =
      MASE_h12 - MASE_h3,
    
    change_h1_to_h12 =
      MASE_h12 - MASE_h1,
    
    annual_better_than_quarterly =
      MASE_h12 < MASE_h3,
    
    monotonically_increasing_error =
      MASE_h1 <= MASE_h3 &
      MASE_h3 <= MASE_h12
  )

cat("\n=== GRAPH 10: HORIZON COMPARISON ===\n")

print(
  graph10_horizon_comparison %>%
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  
  width = Inf
)


# 25. Validate temporal separation and test coverage

graph10_audit <- tibble(
  check = c(
    "Regular monthly observations",
    
    "Validation targets before test period",
    
    "No future information in training",
    
    "Test origins after model selection",
    
    "Complete selected-model test predictions",
    
    "Equal common test coverage",
    
    "Positive MASE scaling factors",
    
    "All model-horizon combinations selected"
  ),
  
  passed = c(
    identical(
      education_plot$date,
      seq.Date(
        min(education_plot$date),
        max(education_plot$date),
        by = "month"
      )
    ),
    
    max(graph10_validation_targets) <
      min(graph10_test_targets),
    
    all(
      graph10_validation_predictions$origin_index <
        graph10_validation_predictions$target_index
    ) &&
      all(
        graph10_test_predictions$origin_index <
          graph10_test_predictions$target_index
      ),
    
    all(
      graph10_test_predictions$origin_index >=
        graph10_cutoff
    ),
    
    all(
      is.finite(
        graph10_test_predictions$prediction
      )
    ),
    
    all(
      graph10_results$test_predictions ==
        length(graph10_common_test_targets)
    ),
    
    all(
      graph10_scales$mase_scale > 0
    ),
    
    nrow(graph10_selected_models) ==
      length(series_names) *
      length(graph10_horizons)
  )
)

stopifnot(
  all(graph10_audit$passed),
  max(graph10_test_targets) < min(graph10_annual_targets),
  length(graph10_common_test_targets) == 13L
)

cat("\n=== GRAPH 10: EXPERIMENT VALIDATION ===\n")

print(
  graph10_audit,
  n = Inf,
  width = Inf
)


# 26. Export all analytical tables

graph10_export_tables <- list(
  experiment_periods =
    graph10_periods,
  
  mase_scaling =
    graph10_scales,
  
  validation_scores =
    graph10_validation_scores,
  
  selected_models =
    graph10_selected_models,
  
  test_scores =
    graph10_test_scores,
  
  forecast_accuracy =
    graph10_accuracy,
  
  common_test_results =
    graph10_results,
  
  horizon_summary =
    graph10_horizon_summary,
  
  pathway_summary =
    graph10_pathway_summary,
  
  horizon_comparison =
    graph10_horizon_comparison,
  
  experiment_validation =
    graph10_audit,
  
  fit_diagnostics =
    graph10_fit_diagnostics
)

for (
  table_name in names(graph10_export_tables)
) {
  
  write_csv(
    graph10_export_tables[[table_name]],
    
    file.path(
      "outputs/tables",
      
      paste0(
        "10_",
        table_name,
        ".csv"
      )
    )
  )
}


# 27. Prepare the independent annual holdout

graph10_annual_selected <- graph10_selected_models %>%
  filter(horizon == graph10_annual_horizon)

stopifnot(
  nrow(graph10_annual_selected) == length(series_names),
  !anyDuplicated(graph10_annual_selected$series),
  max(graph10_validation_targets) < min(graph10_annual_targets),
  max(graph10_common_test_targets) < min(graph10_annual_targets),
  length(graph10_annual_targets) == 12L,
  graph10_annual_origin == 143L
)

graph10_annual_scales <- bind_rows(lapply(series_names, function(series_id) {
  training_values <- education_plot[[series_id]][seq_len(graph10_annual_origin)]
  seasonal_errors <- abs(diff(training_values, lag = graph10_frequency))
  
  tibble(
    series = series_id,
    mase_scale = mean(seasonal_errors),
    scaling_observations = length(seasonal_errors),
    scaling_end_date = education_plot$date[graph10_annual_origin]
  )
}))

stopifnot(
  all(is.finite(graph10_annual_scales$mase_scale)),
  all(graph10_annual_scales$mase_scale > 0)
)


# 28. Fit the selected annual models and seasonal naive benchmark

graph10_annual_plan <- bind_rows(
  graph10_annual_selected %>% transmute(series, model = selected_model),
  tibble(series = series_names, model = "SNAIVE")
) %>%
  distinct(series, model) %>%
  arrange(match(series, series_names), model)

graph10_annual_runs <- lapply(seq_len(nrow(graph10_annual_plan)), function(i) {
  series_id <- graph10_annual_plan$series[i]
  model_id <- graph10_annual_plan$model[i]
  training_values <- education_plot[[series_id]][seq_len(graph10_annual_origin)]
  fit_warnings <- character()
  fit_error <- NA_character_
  
  message("Annual holdout | ", series_id, " | ", model_id)
  
  fitted <- tryCatch(
    withCallingHandlers(
      graph10_forecast_model(training_values, model_id, graph10_annual_horizon),
      warning = function(w) {
        fit_warnings <<- c(fit_warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      fit_error <<- conditionMessage(e)
      NULL
    }
  )
  
  extract_interval <- function(interval, level) {
    if (is.null(interval) || is.null(fitted)) {
      return(rep(NA_real_, graph10_annual_horizon))
    }
    
    index <- match(level, as.numeric(fitted$level))
    
    if (is.na(index) || nrow(as.matrix(interval)) != graph10_annual_horizon ||
        index > ncol(as.matrix(interval))) {
      return(rep(NA_real_, graph10_annual_horizon))
    }
    
    as.numeric(as.matrix(interval)[, index])
  }
  
  raw_prediction <- if (is.null(fitted)) {
    rep(NA_real_, graph10_annual_horizon)
  } else {
    as.numeric(fitted$mean)
  }
  
  raw_lower80 <- extract_interval(fitted$lower, 80)
  raw_upper80 <- extract_interval(fitted$upper, 80)
  raw_lower95 <- extract_interval(fitted$lower, 95)
  raw_upper95 <- extract_interval(fitted$upper, 95)
  
  tibble(
    series = series_id,
    model = model_id,
    origin_index = graph10_annual_origin,
    origin_date = education_plot$date[graph10_annual_origin],
    target_index = graph10_annual_targets,
    target_date = education_plot$date[graph10_annual_targets],
    horizon = seq_len(graph10_annual_horizon),
    training_observations = length(training_values),
    actual = education_plot[[series_id]][graph10_annual_targets],
    raw_prediction = raw_prediction,
    prediction = graph10_bound_forecast(raw_prediction),
    raw_lower80 = raw_lower80,
    raw_upper80 = raw_upper80,
    raw_lower95 = raw_lower95,
    raw_upper95 = raw_upper95,
    lower80 = graph10_bound_forecast(raw_lower80),
    upper80 = graph10_bound_forecast(raw_upper80),
    lower95 = graph10_bound_forecast(raw_lower95),
    upper95 = graph10_bound_forecast(raw_upper95),
    fit_error = fit_error,
    fit_warning = if (length(fit_warnings)) {
      paste(unique(fit_warnings), collapse = " | ")
    } else {
      NA_character_
    }
  ) %>%
    mutate(
      error = actual - prediction,
      absolute_error = abs(error),
      squared_error = error^2,
      covered80 = actual >= lower80 & actual <= upper80,
      covered95 = actual >= lower95 & actual <= upper95,
      was_clipped = raw_prediction != prediction
    )
})

graph10_annual_predictions <- bind_rows(graph10_annual_runs) %>%
  arrange(match(series, series_names), model, horizon)

write_csv(
  graph10_annual_predictions %>%
    distinct(series, model, origin_date, fit_error, fit_warning),
  "outputs/tables/10_annual_fit_diagnostics.csv"
)

stopifnot(
  nrow(graph10_annual_predictions) == nrow(graph10_annual_plan) * 12L,
  !anyDuplicated(graph10_annual_predictions[c("series", "model", "horizon")]),
  all(graph10_annual_predictions$origin_index == graph10_annual_origin),
  all(graph10_annual_predictions$target_index - graph10_annual_predictions$origin_index ==
        graph10_annual_predictions$horizon),
  all(is.na(graph10_annual_predictions$fit_error)),
  all(is.finite(as.matrix(graph10_annual_predictions[c(
    "actual", "raw_prediction", "prediction",
    "raw_lower80", "raw_upper80", "raw_lower95", "raw_upper95",
    "lower80", "upper80", "lower95", "upper95"
  )]))),
  all(graph10_annual_predictions$raw_lower95 <= graph10_annual_predictions$raw_lower80 + 1e-10),
  all(graph10_annual_predictions$raw_lower80 <= graph10_annual_predictions$raw_upper80 + 1e-10),
  all(graph10_annual_predictions$raw_upper80 <= graph10_annual_predictions$raw_upper95 + 1e-10),
  all(graph10_annual_predictions$lower95 <= graph10_annual_predictions$lower80 + 1e-10),
  all(graph10_annual_predictions$lower80 <= graph10_annual_predictions$upper80 + 1e-10),
  all(graph10_annual_predictions$upper80 <= graph10_annual_predictions$upper95 + 1e-10),
  all(graph10_annual_predictions$lower95 >= 0),
  all(graph10_annual_predictions$upper95 <= 100)
)


# 29. Score the annual predictions on all twelve unseen months

graph10_annual_scores <- graph10_annual_predictions %>%
  group_by(series, model) %>%
  summarise(
    test_predictions = n(),
    test_MAE = mean(absolute_error),
    test_RMSE = sqrt(mean(squared_error)),
    test_Bias = mean(error),
    covered80 = sum(covered80),
    covered95 = sum(covered95),
    coverage80 = covered80 / test_predictions,
    coverage95 = covered95 / test_predictions,
    clipped_predictions = sum(was_clipped),
    .groups = "drop"
  ) %>%
  left_join(graph10_annual_scales %>% select(series, mase_scale), by = "series") %>%
  mutate(test_MASE = test_MAE / mase_scale)

graph10_annual_benchmark <- graph10_annual_scores %>%
  filter(model == "SNAIVE") %>%
  transmute(series, benchmark_MAE = test_MAE, benchmark_MASE = test_MASE)

graph10_annual_results <- graph10_annual_selected %>%
  inner_join(graph10_annual_scores, by = c("series", "selected_model" = "model")) %>%
  left_join(graph10_annual_benchmark, by = "series") %>%
  mutate(
    forecast_skill = if_else(benchmark_MAE > 0,
                             100 * (1 - test_MAE / benchmark_MAE), NA_real_),
    beats_seasonal_naive = test_MAE < benchmark_MAE - 1e-10,
    origin_date = education_plot$date[graph10_annual_origin],
    test_start = min(education_plot$date[graph10_annual_targets]),
    test_end = max(education_plot$date[graph10_annual_targets])
  ) %>%
  arrange(match(series, series_names))

graph10_annual_selected_predictions <- graph10_annual_predictions %>%
  inner_join(graph10_annual_selected %>% select(series, selected_model),
             by = c("series", "model" = "selected_model")) %>%
  left_join(graph10_annual_predictions %>%
              filter(model == "SNAIVE") %>%
              select(series, target_index, benchmark_prediction = prediction),
            by = c("series", "target_index")) %>%
  arrange(match(series, series_names), horizon)

stopifnot(
  nrow(graph10_annual_results) == 5L,
  all(graph10_annual_results$test_predictions == 12L),
  nrow(graph10_annual_selected_predictions) == 60L,
  all(is.finite(graph10_annual_results$test_MASE)),
  all(is.finite(graph10_annual_selected_predictions$benchmark_prediction))
)

graph10_annual_audit <- tibble(
  check = c(
    "Final holdout disjoint from validation and rolling test",
    "All annual forecasts share the same training endpoint",
    "Twelve annual forecasts per selected model",
    "Complete selected annual predictions",
    "Annual MASE scaling ends at forecast origin",
    "Annual interval coverage is a proportion between zero and one",
    "Annual interval counts and coverage are internally consistent",
    "Annual 80% coverage does not exceed 95% coverage",
    "Annual benchmark and selected forecasts share identical targets"
  ),
  passed = c(
    max(c(graph10_validation_targets, graph10_test_targets)) < min(graph10_annual_targets),
    all(graph10_annual_predictions$origin_index == graph10_annual_origin) &&
      all(graph10_annual_predictions$training_observations == 143L),
    all(graph10_annual_results$test_predictions == 12L),
    nrow(graph10_annual_selected_predictions) == 60L &&
      all(is.finite(graph10_annual_selected_predictions$prediction)),
    all(graph10_annual_scales$scaling_end_date == education_plot$date[graph10_annual_origin]),
    all(is.finite(graph10_annual_scores$coverage80)) &&
      all(is.finite(graph10_annual_scores$coverage95)) &&
      all(graph10_annual_scores$coverage80 >= 0 & graph10_annual_scores$coverage80 <= 1) &&
      all(graph10_annual_scores$coverage95 >= 0 & graph10_annual_scores$coverage95 <= 1),
    all(graph10_annual_scores$test_predictions == graph10_annual_horizon) &&
      all(abs(graph10_annual_scores$coverage80 * graph10_annual_scores$test_predictions -
                graph10_annual_scores$covered80) < 1e-10) &&
      all(abs(graph10_annual_scores$coverage95 * graph10_annual_scores$test_predictions -
                graph10_annual_scores$covered95) < 1e-10),
    all(graph10_annual_scores$covered80 <= graph10_annual_scores$covered95) &&
      all(graph10_annual_scores$coverage80 <= graph10_annual_scores$coverage95),
    !anyDuplicated(graph10_annual_selected_predictions[c("series", "target_index")]) &&
      all(is.finite(graph10_annual_selected_predictions$benchmark_prediction)) &&
      all(graph10_annual_selected_predictions$target_index ==
            graph10_annual_origin + graph10_annual_selected_predictions$horizon) &&
      setequal(graph10_annual_selected_predictions$target_index, graph10_annual_targets)
  )
)

stopifnot(all(graph10_annual_audit$passed))

cat("\n=== GRAPH 10: ANNUAL FIXED-ORIGIN BACKTEST ===\n")
print(graph10_annual_results, n = Inf, width = Inf)

cat("\n=== GRAPH 10: ANNUAL PREDICTION INTERVAL COVERAGE ===\n")

print(
  graph10_annual_results %>%
    transmute(
      series_label,
      test_predictions,
      covered80,
      covered95,
      coverage80_percent = round(100 * coverage80, 1),
      coverage95_percent = round(100 * coverage95, 1)
    ),
  n = Inf,
  width = Inf
)

print(graph10_annual_audit, n = Inf, width = Inf)


# 30. Export the annual holdout for Graph 11

write_csv(graph10_annual_predictions, "outputs/forecasts/10_annual_all_predictions.csv")
write_csv(graph10_annual_selected_predictions, "outputs/forecasts/10_annual_selected_predictions.csv")
write_csv(graph10_annual_results, "outputs/tables/10_annual_test_results.csv")
write_csv(graph10_annual_scores, "outputs/tables/10_annual_all_scores.csv")
write_csv(graph10_annual_scales, "outputs/tables/10_annual_mase_scaling.csv")
write_csv(graph10_annual_audit, "outputs/tables/10_annual_audit.csv")

saveRDS(
  list(
    experiment_id = "annual_backtest_2026_v1",
    origin_date = education_plot$date[graph10_annual_origin],
    predictions = graph10_annual_selected_predictions,
    results = graph10_annual_results,
    audit = graph10_annual_audit
  ),
  "data/processed/10_annual_backtest.rds"
)


# 31. Save the selected forecasting configuration

graph10_configuration <- list(
  experiment_id = "annual_backtest_2026_v1",
  evaluation_protocol = "Pre-holdout rolling test and final fixed-origin annual holdout",
  annual_origin = graph10_annual_origin,
  annual_origin_date = education_plot$date[graph10_annual_origin],
  annual_targets = graph10_annual_targets,
  annual_target_dates = education_plot$date[graph10_annual_targets],
  annual_horizon = graph10_annual_horizon,
  annual_mase_scaling = graph10_annual_scales,
  annual_results = graph10_annual_results,
  rolling_test_end = graph10_rolling_end,
  
  selected_models =
    graph10_selected_models,
  
  horizons =
    graph10_horizons,
  
  candidate_models =
    graph10_models,
  
  frequency =
    graph10_frequency,
  
  ts_start =
    graph10_ts_start,
  
  validation_targets =
    graph10_validation_targets,
  
  test_targets =
    graph10_test_targets,
  
  common_test_targets =
    graph10_common_test_targets,
  
  selection_cutoff =
    graph10_cutoff,
  
  selection_metric =
    "Validation MAE",
  
  comparison_metric =
    "Test MASE",
  
  forecast_bounds =
    c(0, 100),
  
  forecast_package_version =
    graph10_package_version,
  
  mase_scaling =
    graph10_scales,
  
  model_settings = list(
    
    ETS = list(
      model = "ZZZ",
      
      restrict = TRUE,
      
      allow.multiplicative.trend = FALSE
    ),
    
    AUTO_ARIMA = list(
      seasonal = TRUE,
      
      stepwise = TRUE,
      
      approximation = TRUE,
      
      ic = "aicc"
    )
  )
)

saveRDS(
  graph10_configuration,
  
  "data/processed/10_forecast_configuration.rds"
)


# 32. Validate the updated forecast evaluation results

stopifnot(
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("save_research_plot")
)

if (!exists("graph10_configuration") ||
    !identical(graph10_configuration$experiment_id, "annual_backtest_2026_v1")) {
  stop("Run the updated Stage 11 from the beginning before plotting.")
}

stopifnot(
  all(c("series", "horizon", "selected_model", "test_MASE",
        "test_predictions") %in% names(graph10_results)),
  length(series_names) == 5L,
  identical(as.integer(graph10_horizons), c(1L, 3L, 12L)),
  nrow(graph10_results) == 15L,
  !anyDuplicated(graph10_results[c("series", "horizon")]),
  setequal(graph10_results$series, series_names),
  setequal(graph10_results$horizon, graph10_horizons),
  all(is.finite(graph10_results$test_MASE)),
  all(graph10_results$test_MASE >= 0),
  all(is.finite(graph10_results$test_predictions)),
  length(unique(graph10_results$test_predictions)) == 1L,
  all(graph10_results$test_predictions == 13L),
  max(graph10_test_targets) == graph10_annual_origin
)


# 33. Prepare the heatmap colors, labels and evaluation period

graph10_heatmap_colors <- c(
  low = "#0A889E",
  low_mid = "#146E82",
  middle = "#191A24",
  high = "#A52C5C"
)

graph10_color_max <- 4

graph10_color_positions <- c(0, 0.5, 1, graph10_color_max) /
  graph10_color_max

graph10_color_breaks <- c(0, 0.5, 1, 2, 3, graph10_color_max)

graph10_color_function <- scales::gradient_n_pal(
  colours = unname(graph10_heatmap_colors),
  values = graph10_color_positions,
  space = "Lab"
)

graph10_model_display <- c(
  SNAIVE = "SEASONAL NAIVE",
  NAIVE = "NAIVE",
  ETS = "ETS",
  AUTO_ARIMA = "AUTO ARIMA"
)

graph10_pathway_display <- c(
  masters = "Master's Degree",
  phd = "PhD Studies",
  internships = "Internships",
  professional_development = "Professional\nDevelopment",
  erasmus = "Erasmus"
)

graph10_plot_data <- graph10_results %>%
  mutate(
    column_id = match(horizon, graph10_horizons),
    row_id = match(series, series_names),
    mase_label = if_else(
      abs(test_MASE - 1) > 1e-10 & round(test_MASE, 2) == 1,
      sprintf("%.3f", test_MASE),
      sprintf("%.2f", test_MASE)
    ),
    model_label = unname(graph10_model_display[as.character(selected_model)]),
    color_MASE = pmin(test_MASE, graph10_color_max),
    cell_fill = graph10_color_function(color_MASE / graph10_color_max)
  ) %>%
  arrange(row_id, column_id)

graph10_test_period <- graph10_periods %>%
  filter(period == "Common test targets")

stopifnot(
  nrow(graph10_test_period) == 1L,
  all(graph10_plot_data$test_predictions == graph10_test_period$observations),
  !anyNA(graph10_plot_data[c("column_id", "row_id", "model_label", "cell_fill")]),
  !anyNA(graph10_pathway_display[series_names]),
  !anyNA(series_palette[series_names]),
  all(graph10_plot_data$color_MASE >= 0 &
        graph10_plot_data$color_MASE <= graph10_color_max),
  all(graph10_plot_data$test_MASE == graph10_results$test_MASE[
    match(
      paste(graph10_plot_data$series, graph10_plot_data$horizon),
      paste(graph10_results$series, graph10_results$horizon)
    )
  ])
)

graph10_format_month <- function(x) {
  x <- as.Date(x)
  paste(toupper(month.abb[as.integer(format(x, "%m"))]), format(x, "%Y"))
}

graph10_test_period_label <- paste(
  graph10_format_month(graph10_test_period$start_date),
  graph10_format_month(graph10_test_period$end_date),
  sep = " - "
)

graph10_target_count <- as.integer(graph10_test_period$observations)


# 34. Define the editorial graphic elements

graph10_text <- function(label, x, y, size,
                         family = FONT$body,
                         color = COLORS[["secondary"]],
                         face = "plain",
                         hjust = 0,
                         vjust = 0.5,
                         lineheight = 1.05) {
  if (!grid::is.unit(x)) x <- grid::unit(x, "npc")
  if (!grid::is.unit(y)) y <- grid::unit(y, "npc")
  grid::textGrob(
    label = label,
    x = x, y = y,
    hjust = hjust, vjust = vjust,
    gp = grid::gpar(
      fontfamily = family, fontsize = size,
      fontface = face, col = color, lineheight = lineheight
    )
  )
}

graph10_top <- function(pt) {
  grid::unit(1, "npc") - grid::unit(pt, "pt")
}

graph10_rule <- function(top) {
  grid::segmentsGrob(
    x0 = grid::unit(8, "pt"),
    x1 = grid::unit(1, "npc") - grid::unit(8, "pt"),
    y0 = graph10_top(top),
    y1 = graph10_top(top),
    gp = grid::gpar(col = COLORS[["grid"]], lwd = 0.8)
  )
}

graph10_wrap <- function(grob) {
  patchwork::wrap_elements(full = grob, clip = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(
        fill = COLORS[["background"]], color = NA
      ),
      plot.margin = ggplot2::margin(0, 0, 0, 0)
    )
}

graph10_left <- grid::unit(8, "pt")
graph10_right <- grid::unit(0.53, "npc")

graph10_header <- graph10_wrap(grid::grobTree(
  graph10_text("10 / FORECAST VALIDATION", graph10_left,
               graph10_top(3), 10, FONT$mono, vjust = 1),
  graph10_text("The limits of predictability.", graph10_left,
               graph10_top(21), 40, FONT$heading,
               COLORS[["text"]], "bold", vjust = 1),
  graph10_text(
    "Rolling-origin errors before the final 12-month holdout.",
    graph10_left, graph10_top(72), 12, vjust = 1
  ),
  graph10_rule(93)
))

graph10_footer <- graph10_wrap(grid::grobTree(
  graph10_rule(0),
  graph10_text("DATA SOURCE", graph10_left, graph10_top(9),
               8.5, FONT$heading, COLORS[["text"]], "bold", vjust = 1),
  graph10_text(paste("Google Trends | Ukraine |", graph10_test_period_label),
               graph10_left, graph10_top(22), 8.5, vjust = 1),
  graph10_text(paste(graph10_target_count, "common targets per cell | Rolling-origin test"),
               graph10_left, graph10_top(34), 8.5, vjust = 1),
  graph10_text("Model selection through NOV 2023 | Annual holdout excluded", graph10_left,
               graph10_top(46), 8.5, vjust = 1),
  graph10_text("EDUCATION IN TIMES OF UNCERTAINTY  /  10", graph10_left,
               graph10_top(60), 7.5, FONT$mono, COLORS[["muted"]], vjust = 1),
  graph10_text("HOW TO READ", graph10_right, graph10_top(9),
               8.5, FONT$heading, COLORS[["text"]], "bold", vjust = 1),
  graph10_text("Large value: test MASE | Small label: selected model", graph10_right,
               graph10_top(22), 8.5, vjust = 1),
  graph10_text("MASE = 1: seasonal-naive MAE scale through NOV 2023", graph10_right,
               graph10_top(34), 8.5, vjust = 1),
  graph10_text("Exact-horizon errors | Color capped at 4; labels are uncapped", graph10_right,
               graph10_top(46), 8.5, vjust = 1),
  graph10_text("Final annual holdout evaluated separately in Graph 11", graph10_right,
               graph10_top(58), 8.5, vjust = 1)
))


# 35. Construct the forecast accuracy matrix

graph10_column_centers <- c(0.355, 0.605, 0.855)
graph10_row_centers <- seq(0.835, 0.115, length.out = 5)
graph10_cell_width <- 0.232
graph10_cell_height <- 0.164

graph10_number_size <- 21
graph10_model_size <- 8.5
graph10_number_offset <- grid::unit(8, "pt")
graph10_model_offset <- grid::unit(12, "pt")

graph10_matrix_grobs <- list()

graph10_column_labels <- c("01 MONTH", "03 MONTHS", "12 MONTHS")

for (i in seq_along(graph10_column_centers)) {
  graph10_matrix_grobs[[length(graph10_matrix_grobs) + 1L]] <-
    graph10_text(
      graph10_column_labels[i], graph10_column_centers[i], 0.962,
      11, FONT$mono, COLORS[["text"]], "bold", hjust = 0.5
    )
}

for (i in seq_along(series_names)) {
  series_id <- series_names[i]
  graph10_matrix_grobs[[length(graph10_matrix_grobs) + 1L]] <-
    graph10_text(
      graph10_pathway_display[[series_id]], graph10_left, graph10_row_centers[i],
      12, FONT$heading, series_palette[[series_id]], "bold", hjust = 0
    )
}

for (i in seq_len(nrow(graph10_plot_data))) {
  cell <- graph10_plot_data[i, ]
  cell_x <- grid::unit(graph10_column_centers[cell$column_id], "npc")
  cell_y <- grid::unit(graph10_row_centers[cell$row_id], "npc")
  
  graph10_matrix_grobs <- c(graph10_matrix_grobs, list(
    grid::rectGrob(
      x = cell_x, y = cell_y,
      width = grid::unit(graph10_cell_width, "npc"),
      height = grid::unit(graph10_cell_height, "npc"),
      gp = grid::gpar(fill = cell$cell_fill, col = NA)
    ),
    graph10_text(
      cell$mase_label, cell_x, cell_y + graph10_number_offset,
      graph10_number_size, FONT$heading, COLORS[["text"]],
      "bold", hjust = 0.5
    ),
    graph10_text(
      cell$model_label, cell_x, cell_y - graph10_model_offset,
      graph10_model_size, FONT$mono, "#D8DAE3", hjust = 0.5
    )
  ))
}

graph10_matrix <- graph10_wrap(
  do.call(grid::grobTree, graph10_matrix_grobs)
)


# 36. Construct the shared error scale and assemble the visualization

graph10_legend_left <- 0.29
graph10_legend_width <- 0.42
graph10_legend_steps <- 240L

graph10_legend_grobs <- list(
  graph10_text("Rolling test MASE | Lower is better", 0.5, 0.85, 10,
               hjust = 0.5)
)

for (i in seq_len(graph10_legend_steps)) {
  position <- (i - 0.5) / graph10_legend_steps
  graph10_legend_grobs[[length(graph10_legend_grobs) + 1L]] <-
    grid::rectGrob(
      x = grid::unit(graph10_legend_left + position * graph10_legend_width, "npc"),
      y = grid::unit(0.56, "npc"),
      width = grid::unit(graph10_legend_width / graph10_legend_steps + 0.0002, "npc"),
      height = grid::unit(3.1, "mm"),
      gp = grid::gpar(fill = graph10_color_function(position), col = NA)
    )
}

for (value in graph10_color_breaks) {
  tick_x <- graph10_legend_left + graph10_legend_width * value / graph10_color_max
  graph10_legend_grobs <- c(graph10_legend_grobs, list(
    grid::segmentsGrob(
      x0 = grid::unit(tick_x, "npc"), x1 = grid::unit(tick_x, "npc"),
      y0 = grid::unit(0.56, "npc") - grid::unit(1.55, "mm"),
      y1 = grid::unit(0.56, "npc") + grid::unit(1.55, "mm"),
      gp = grid::gpar(col = COLORS[["secondary"]], lwd = 0.6,
                      lty = if (value == 1) "solid" else "dotted")
    ),
    graph10_text(if (value == graph10_color_max) "4.0+" else sprintf("%.1f", value),
                 tick_x, 0.25, 8.5, FONT$mono,
                 if (value == 1) COLORS[["text"]] else COLORS[["secondary"]],
                 if (value == 1) "bold" else "plain", hjust = 0.5)
  ))
}

graph10_legend <- graph10_wrap(
  do.call(grid::grobTree, graph10_legend_grobs)
)

graph10 <- patchwork::wrap_plots(
  graph10_header,
  graph10_matrix,
  graph10_legend,
  graph10_footer,
  ncol = 1,
  heights = grid::unit(c(1.36, 1, 0.79, 1.05),
                       c("in", "null", "in", "in"))
) +
  patchwork::plot_annotation(
    theme = ggplot2::theme(
      plot.background = ggplot2::element_rect(
        fill = COLORS[["background"]], color = NA
      ),
      plot.margin = ggplot2::margin(t = 14, r = 28, b = 12, l = 28)
    )
  )


# 37. Display and export the final visualization

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

print(graph10)

save_research_plot(
  plot = graph10,
  filename = "10_the_limits_of_predictability.png",
  width = 12.8,
  height = 7.2,
  dpi = 300
)


# 38. Print the final analytical report

cat("\n=== GRAPH 10 COMPLETED ===\n")
cat("Visualization: Forecast Accuracy Heatmap\n")
cat("Educational pathways:", length(series_names), "\n")
cat("Forecast horizons:", paste(graph10_horizons, collapse = ", "), "months\n")
cat("Pre-holdout common test period:", graph10_test_period_label, "\n")
cat("Common test targets per cell:", graph10_target_count, "\n")
cat("Model-horizon combinations:", nrow(graph10_results), "\n")
cat("Selected test forecasts on common targets:", sum(graph10_results$test_predictions), "\n")
cat("Models below historical MASE benchmark:", sum(graph10_results$test_MASE < 1),
    "/", nrow(graph10_results), "\n")

if ("beats_seasonal_naive" %in% names(graph10_results)) {
  cat("Models beating seasonal naive on test targets:",
      sum(graph10_results$beats_seasonal_naive), "/", nrow(graph10_results), "\n")
}

if (exists("graph10_validation_predictions")) {
  cat("Validation forecast evaluations:", nrow(graph10_validation_predictions), "\n")
  cat("Validation forecast failures:",
      sum(!is.finite(graph10_validation_predictions$prediction)), "\n")
}

if (exists("graph10_test_predictions")) {
  cat("Test forecast evaluations:", nrow(graph10_test_predictions), "\n")
  cat("Test forecast failures:",
      sum(!is.finite(graph10_test_predictions$prediction)), "\n")
}

if (exists("graph10_audit")) {
  cat("Temporal separation checks:", all(graph10_audit$passed), "\n")
}

cat("Model selection: Validation MAE\n")
cat("Primary test metric: MASE\n")
cat("Benchmark: Seasonal Naive\n")
cat("Evaluation: Expanding rolling origin before annual holdout\n")
cat("Annual origin: NOV 2025 | 143 training months\n")
cat("Annual holdout: DEC 2025 - NOV 2026 | 12 months\n")
cat("Annual selected forecasts:", nrow(graph10_annual_selected_predictions), "\n")
cat("Annual audit checks passed:", sum(graph10_annual_audit$passed),
    "/", nrow(graph10_annual_audit), "\n")
cat("Annual coverage stored as proportions (0-1).\n")
cat("Heatmap color cap:", graph10_color_max, "| Numeric MASE labels uncapped\n")
cat("Forecast bounds: 0-100\n")
cat("Resolution: 3840 x 2160 pixels\n")
cat("Aspect ratio: 16:9\n")
cat("Design: Dark Editorial / Electric\n")
cat("Output: outputs/figures/10_the_limits_of_predictability.png\n")



# Stage 12: Historical Forecast Evaluation
# Graph 11: Forecast Meets Reality.


# 1. Load the project packages and visualization settings

graph11_packages <- c("dplyr", "tidyr", "readr", "ggplot2", "patchwork")

stopifnot(all(vapply(graph11_packages, requireNamespace, logical(1), quietly = TRUE)))

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
})

if (!exists("education_plot")) {
  education_plot <- readr::read_csv(
    "data/processed/education_wide.csv",
    col_types = readr::cols(date = readr::col_date(), .default = readr::col_double()),
    show_col_types = FALSE
  )
}

stopifnot(
  exists("series_names"), exists("series_labels"),
  exists("series_palette"), exists("COLORS"), exists("FONT"),
  exists("theme_research"), exists("save_research_plot"),
  length(series_names) == 5L,
  all(series_names %in% names(education_plot)),
  all(series_names %in% names(series_labels)),
  all(series_names %in% names(series_palette)),
  inherits(education_plot$date, "Date"),
  identical(education_plot$date, seq.Date(as.Date("2014-01-01"),
                                          as.Date("2026-11-01"), by = "month")),
  all(vapply(education_plot[series_names], function(x) {
    is.numeric(x) && all(is.finite(x) & x >= 0 & x <= 100)
  }, logical(1)))
)

for (path in c("outputs/tables", "outputs/forecasts", "outputs/figures", "data/processed")) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}


# 2. Load the independent annual experiment from Graph 10

graph11_backtest_path <- "data/processed/10_annual_backtest.rds"
graph11_config_path <- "data/processed/10_forecast_configuration.rds"

if (!file.exists(graph11_backtest_path) || !file.exists(graph11_config_path)) {
  stop("Run the corrected Stage 11 (Graph 10), including blocks 28-31, before Stage 12.", call. = FALSE)
}

graph11_backtest <- readRDS(graph11_backtest_path)
graph11_config <- readRDS(graph11_config_path)

graph11_experiment_id <- "annual_backtest_2026_v1"

stopifnot(
  identical(graph11_backtest$experiment_id, graph11_experiment_id),
  identical(graph11_config$experiment_id, graph11_experiment_id),
  is.data.frame(graph11_backtest$predictions),
  is.data.frame(graph11_backtest$results),
  is.data.frame(graph11_backtest$audit),
  nrow(graph11_backtest$audit) > 0L,
  "passed" %in% names(graph11_backtest$audit),
  all(graph11_backtest$audit$passed)
)


# 3. Define the fixed forecast origin and the displayed time window

graph11_horizon <- 12L
graph11_frequency <- 12L
graph11_history_length <- 24L
graph11_n <- nrow(education_plot)
graph11_origin <- graph11_n - graph11_horizon
graph11_origin_date <- education_plot$date[graph11_origin]
graph11_targets <- seq.int(graph11_origin + 1L, graph11_n)
graph11_target_dates <- education_plot$date[graph11_targets]
graph11_history_indices <- seq.int(graph11_origin - graph11_history_length + 1L,
                                   graph11_origin)
graph11_history_dates <- education_plot$date[graph11_history_indices]

stopifnot(
  graph11_n == 155L,
  graph11_origin == 143L,
  graph11_origin_date == as.Date("2025-11-01"),
  identical(graph11_target_dates, seq.Date(as.Date("2025-12-01"),
                                           as.Date("2026-11-01"), by = "month")),
  graph11_history_length == length(graph11_history_dates),
  graph11_config$annual_origin == graph11_origin,
  graph11_config$annual_horizon == graph11_horizon,
  graph11_config$frequency == graph11_frequency,
  identical(as.integer(graph11_config$annual_targets), graph11_targets),
  identical(as.Date(graph11_config$annual_target_dates), graph11_target_dates),
  as.Date(graph11_config$annual_origin_date) == graph11_origin_date,
  as.Date(graph11_backtest$origin_date) == graph11_origin_date,
  max(graph11_config$validation_targets) == graph11_config$selection_cutoff,
  graph11_config$selection_cutoff == 119L,
  min(graph11_config$test_targets) > graph11_config$selection_cutoff,
  max(graph11_config$test_targets) == graph11_origin,
  identical(graph11_config$selection_metric, "Validation MAE"),
  identical(as.numeric(graph11_config$forecast_bounds), c(0, 100))
)


# 4. Validate the saved forecasts and selected model identities

graph11_prediction_columns <- c(
  "series", "model", "origin_index", "origin_date", "target_index", "target_date",
  "horizon", "training_observations", "actual", "raw_prediction", "prediction",
  "raw_lower80", "raw_upper80", "raw_lower95", "raw_upper95",
  "lower80", "upper80", "lower95", "upper95", "benchmark_prediction",
  "error", "absolute_error", "squared_error", "covered80", "covered95",
  "was_clipped", "fit_error", "fit_warning"
)

graph11_result_columns <- c(
  "series", "selected_model", "horizon", "validation_MAE", "test_predictions",
  "test_MAE", "test_RMSE", "test_Bias", "test_MASE", "mase_scale",
  "covered80", "covered95", "coverage80", "coverage95", "benchmark_MAE",
  "benchmark_MASE", "forecast_skill", "clipped_predictions", "beats_seasonal_naive",
  "origin_date", "test_start", "test_end"
)

stopifnot(
  all(graph11_prediction_columns %in% names(graph11_backtest$predictions)),
  all(graph11_result_columns %in% names(graph11_backtest$results))
)

graph11_forecasts <- graph11_backtest$predictions %>%
  mutate(series = as.character(series), model = as.character(model),
         origin_date = as.Date(origin_date), target_date = as.Date(target_date)) %>%
  arrange(match(series, series_names), horizon)

graph11_saved_results <- graph11_backtest$results %>%
  mutate(series = as.character(series), selected_model = as.character(selected_model)) %>%
  arrange(match(series, series_names))

graph11_selected_models <- graph11_config$selected_models %>%
  filter(horizon == graph11_horizon) %>%
  transmute(series = as.character(series), selected_model = as.character(selected_model),
            validation_MAE = validation_MAE) %>%
  arrange(match(series, series_names))

graph11_model_labels <- c(SNAIVE = "SEASONAL NAIVE", NAIVE = "NAIVE",
                          ETS = "ETS", AUTO_ARIMA = "AUTO ARIMA")

stopifnot(
  nrow(graph11_forecasts) == 60L,
  nrow(graph11_saved_results) == 5L,
  nrow(graph11_selected_models) == 5L,
  !anyDuplicated(graph11_forecasts[c("series", "horizon")]),
  !anyDuplicated(graph11_forecasts[c("series", "target_date")]),
  !anyDuplicated(graph11_saved_results$series),
  !anyDuplicated(graph11_selected_models$series),
  setequal(graph11_forecasts$series, series_names),
  identical(graph11_saved_results$series, as.character(series_names)),
  identical(graph11_selected_models$series, as.character(series_names)),
  identical(graph11_saved_results$selected_model, graph11_selected_models$selected_model),
  all(graph11_selected_models$selected_model %in% names(graph11_model_labels)),
  all(graph11_saved_results$horizon == graph11_horizon),
  all(graph11_saved_results$test_predictions == graph11_horizon),
  all(graph11_forecasts$origin_index == graph11_origin),
  all(graph11_forecasts$origin_date == graph11_origin_date),
  all(graph11_forecasts$training_observations == graph11_origin),
  all(graph11_forecasts$target_index == graph11_origin + graph11_forecasts$horizon),
  all(is.na(graph11_forecasts$fit_error)),
  all(as.Date(graph11_saved_results$origin_date) == graph11_origin_date),
  all(as.Date(graph11_saved_results$test_start) == min(graph11_target_dates)),
  all(as.Date(graph11_saved_results$test_end) == max(graph11_target_dates))
)


# 5. Check the actual values, benchmark and prediction intervals

graph11_equal <- function(x, y) {
  isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = 1e-8,
                   check.attributes = FALSE))
}

graph11_numeric_columns <- c(
  "actual", "prediction", "benchmark_prediction", "raw_prediction",
  "raw_lower80", "raw_upper80", "raw_lower95", "raw_upper95",
  "lower80", "upper80", "lower95", "upper95", "error", "absolute_error", "squared_error"
)

graph11_bounded_columns <- c("actual", "prediction", "benchmark_prediction",
                             "lower80", "upper80", "lower95", "upper95")

graph11_bound <- function(x) pmin(100, pmax(0, x))

stopifnot(
  all(vapply(graph11_forecasts[graph11_numeric_columns], function(x) {
    is.numeric(x) && all(is.finite(x))
  }, logical(1))),
  all(vapply(graph11_forecasts[graph11_bounded_columns], function(x) {
    all(x >= 0 & x <= 100)
  }, logical(1))),
  all(graph11_forecasts$raw_lower95 <= graph11_forecasts$raw_lower80 + 1e-10),
  all(graph11_forecasts$raw_lower80 <= graph11_forecasts$raw_upper80 + 1e-10),
  all(graph11_forecasts$raw_upper80 <= graph11_forecasts$raw_upper95 + 1e-10),
  all(graph11_forecasts$lower95 <= graph11_forecasts$lower80 + 1e-10),
  all(graph11_forecasts$lower80 <= graph11_forecasts$upper80 + 1e-10),
  all(graph11_forecasts$upper80 <= graph11_forecasts$upper95 + 1e-10),
  graph11_equal(graph11_forecasts$prediction, graph11_bound(graph11_forecasts$raw_prediction)),
  graph11_equal(graph11_forecasts$lower80, graph11_bound(graph11_forecasts$raw_lower80)),
  graph11_equal(graph11_forecasts$upper80, graph11_bound(graph11_forecasts$raw_upper80)),
  graph11_equal(graph11_forecasts$lower95, graph11_bound(graph11_forecasts$raw_lower95)),
  graph11_equal(graph11_forecasts$upper95, graph11_bound(graph11_forecasts$raw_upper95))
)

for (series_id in series_names) {
  fc <- graph11_forecasts %>% filter(series == series_id) %>% arrange(horizon)
  selected <- graph11_selected_models %>% filter(series == series_id)
  expected_actual <- education_plot[[series_id]][graph11_targets]
  expected_benchmark <- education_plot[[series_id]][graph11_targets - graph11_frequency]
  
  stopifnot(
    identical(as.integer(fc$horizon), seq_len(graph11_horizon)),
    identical(as.integer(fc$target_index), graph11_targets),
    identical(fc$target_date, graph11_target_dates),
    all(fc$model == selected$selected_model),
    graph11_equal(fc$actual, expected_actual),
    graph11_equal(fc$benchmark_prediction, expected_benchmark)
  )
  
  if (selected$selected_model == "SNAIVE") {
    stopifnot(graph11_equal(fc$prediction, expected_benchmark))
  }
}


# 6. Recalculate the annual MASE scaling using training observations only

graph11_scales <- bind_rows(lapply(series_names, function(series_id) {
  train <- education_plot[[series_id]][seq_len(graph11_origin)]
  
  tibble(
    series = series_id,
    mase_scale = mean(abs(diff(train, lag = graph11_frequency))),
    scaling_observations = length(train) - graph11_frequency,
    scaling_end_date = graph11_origin_date
  )
}))

graph11_saved_scales <- graph11_config$annual_mase_scaling %>%
  arrange(match(series, series_names))

stopifnot(
  identical(as.character(graph11_saved_scales$series), as.character(graph11_scales$series)),
  all(is.finite(graph11_scales$mase_scale) & graph11_scales$mase_scale > 0),
  graph11_equal(graph11_scales$mase_scale, graph11_saved_scales$mase_scale),
  all(graph11_scales$scaling_observations == 131L),
  all(as.Date(graph11_saved_scales$scaling_end_date) == graph11_origin_date)
)


# 7. Independently recalculate forecast errors and interval coverage

graph11_forecasts <- graph11_forecasts %>%
  mutate(
    series_label = unname(series_labels[series]),
    date = target_date,
    forecast = prediction,
    forecast_error = actual - prediction,
    abs_error = abs(forecast_error),
    sq_error = forecast_error^2,
    benchmark_error = actual - benchmark_prediction,
    inside80 = actual >= lower80 & actual <= upper80,
    inside95 = actual >= lower95 & actual <= upper95,
    interval_width80 = upper80 - lower80,
    interval_width95 = upper95 - lower95,
    interval_was_clipped = raw_lower80 != lower80 | raw_upper80 != upper80 |
      raw_lower95 != lower95 | raw_upper95 != upper95
  )

stopifnot(
  graph11_equal(graph11_forecasts$forecast_error, graph11_forecasts$error),
  graph11_equal(graph11_forecasts$abs_error, graph11_forecasts$absolute_error),
  graph11_equal(graph11_forecasts$sq_error, graph11_forecasts$squared_error),
  all(graph11_forecasts$inside80 == graph11_forecasts$covered80),
  all(graph11_forecasts$inside95 == graph11_forecasts$covered95),
  all(!graph11_forecasts$inside80 | graph11_forecasts$inside95),
  all(graph11_forecasts$was_clipped == (graph11_forecasts$raw_prediction != graph11_forecasts$prediction))
)

graph11_results <- graph11_forecasts %>%
  group_by(series, series_label, model) %>%
  summarise(
    test_predictions = n(),
    test_MAE = mean(abs_error),
    test_RMSE = sqrt(mean(sq_error)),
    test_Bias = mean(forecast_error),
    covered80 = sum(inside80),
    covered95 = sum(inside95),
    coverage80 = covered80 / test_predictions,
    coverage95 = covered95 / test_predictions,
    benchmark_MAE = mean(abs(benchmark_error)),
    clipped_predictions = sum(was_clipped),
    clipped_intervals = sum(interval_was_clipped),
    mean_width80 = mean(interval_width80),
    mean_width95 = mean(interval_width95),
    benchmark_coincident = all(abs(prediction - benchmark_prediction) <= 1e-10),
    .groups = "drop"
  ) %>%
  rename(selected_model = model) %>%
  left_join(graph11_scales, by = "series") %>%
  mutate(
    test_MASE = test_MAE / mase_scale,
    benchmark_MASE = benchmark_MAE / mase_scale,
    forecast_skill = if_else(benchmark_MAE > 0, 100 * (1 - test_MAE / benchmark_MAE), NA_real_),
    beats_seasonal_naive = test_MAE < benchmark_MAE - 1e-10,
    comparison = case_when(
      beats_seasonal_naive ~ "Better than Seasonal Naive",
      test_MAE > benchmark_MAE + 1e-10 ~ "Worse than Seasonal Naive",
      TRUE ~ "Equal to Seasonal Naive"
    ),
    origin_date = graph11_origin_date,
    test_start = min(graph11_target_dates),
    test_end = max(graph11_target_dates)
  ) %>%
  left_join(graph11_selected_models, by = c("series", "selected_model")) %>%
  arrange(match(series, series_names))


# 8. Confirm agreement with the corrected Stage 11 results

graph11_metrics <- c(
  "validation_MAE", "test_predictions", "test_MAE", "test_RMSE", "test_Bias",
  "test_MASE", "mase_scale", "covered80", "covered95", "coverage80", "coverage95",
  "benchmark_MAE", "benchmark_MASE", "forecast_skill", "clipped_predictions"
)

graph11_metric_agreement <- vapply(graph11_metrics, function(metric) {
  graph11_equal(graph11_results[[metric]], graph11_saved_results[[metric]])
}, logical(1))

if (!all(graph11_metric_agreement)) {
  stop("Annual metrics differ from Stage 11: ",
       paste(names(graph11_metric_agreement)[!graph11_metric_agreement], collapse = ", "),
       ". Re-run corrected Stage 11, blocks 28-31.", call. = FALSE)
}

stopifnot(
  nrow(graph11_results) == 5L,
  identical(graph11_results$selected_model, graph11_saved_results$selected_model),
  all(graph11_results$test_predictions == graph11_horizon),
  all(is.finite(graph11_results$test_MASE) & graph11_results$test_MASE >= 0),
  all(graph11_results$coverage80 >= 0 & graph11_results$coverage80 <= 1),
  all(graph11_results$coverage95 >= graph11_results$coverage80 & graph11_results$coverage95 <= 1),
  all(graph11_results$mean_width95 >= graph11_results$mean_width80),
  all(graph11_results$beats_seasonal_naive == graph11_saved_results$beats_seasonal_naive)
)

graph11_fit_diagnostics <- graph11_forecasts %>%
  distinct(series, model, origin_date, training_observations, fit_error, fit_warning)

if (any(!is.na(graph11_fit_diagnostics$fit_warning))) {
  warning("Stage 11 reported fitting warnings. Inspect 11_fit_diagnostics.csv.")
}


# 9. Prepare historical observations and plot labels

graph11_history_plot <- education_plot %>%
  filter(date %in% graph11_history_dates) %>%
  pivot_longer(cols = all_of(series_names), names_to = "series", values_to = "interest") %>%
  mutate(series_label = unname(series_labels[series])) %>%
  arrange(match(series, series_names), date)

stopifnot(
  nrow(graph11_history_plot) == graph11_history_length * length(series_names),
  all(graph11_history_plot$date <= graph11_origin_date)
)

graph11_format_date <- function(x) {
  paste(toupper(month.abb[as.integer(format(x, "%m"))]), format(x, "%Y"))
}

graph11_format_period <- function(x) {
  paste(graph11_format_date(min(x)), graph11_format_date(max(x)), sep = " - ")
}

graph11_observed_period <- graph11_format_period(graph11_history_dates)
graph11_forecast_period <- graph11_format_period(graph11_target_dates)
graph11_boundary <- min(graph11_target_dates)
graph11_xlim <- c(min(graph11_history_dates) - 12, max(graph11_target_dates) + 12)
graph11_xbreaks <- c(
  seq.Date(min(graph11_history_dates), max(graph11_target_dates), by = "6 months"),
  max(graph11_target_dates)
)
graph11_xbreaks <- sort(unique(graph11_xbreaks))
graph11_xlabels <- function(x) graph11_format_date(x)

graph11_pi_alpha_95 <- 0.15
graph11_pi_alpha_80 <- 0.30
graph11_forecast_color <- "#FFFFFF"


# 10. Create the shared editorial typography and layout helpers

graph11_text <- function(label, top, size, family = FONT$body,
                         color = COLORS[["secondary"]], face = "plain",
                         x = grid::unit(15, "pt"), hjust = 0, lineheight = 1.05) {
  if (!grid::is.unit(x)) x <- grid::unit(x, "npc")
  
  grid::textGrob(
    label, x = x, y = grid::unit(1, "npc") - grid::unit(top, "pt"),
    hjust = hjust, vjust = 1,
    gp = grid::gpar(fontfamily = family, fontsize = size, fontface = face,
                    col = color, lineheight = lineheight)
  )
}

graph11_rule <- function(top) {
  y <- grid::unit(1, "npc") - grid::unit(top, "pt")
  
  grid::segmentsGrob(
    x0 = grid::unit(15, "pt"), x1 = grid::unit(1, "npc") - grid::unit(15, "pt"),
    y0 = y, y1 = y, gp = grid::gpar(col = COLORS[["grid"]], lwd = 0.8)
  )
}

graph11_wrap <- function(grob) {
  patchwork::wrap_elements(full = grob, clip = FALSE) +
    theme_void() +
    theme(
      plot.background = element_rect(fill = COLORS[["background"]], color = NA),
      plot.margin = margin(0, 0, 0, 0)
    )
}

graph11_page_groups <- list(
  c("masters", "phd"),
  "internships",
  c("professional_development", "erasmus")
)

graph11_page_count <- length(graph11_page_groups)
graph11_width <- 297 / 25.4
graph11_height <- 210 / 25.4
graph11_dpi <- 300

stopifnot(
  graph11_page_count == 3L,
  identical(lengths(graph11_page_groups), c(2L, 1L, 2L)),
  !anyDuplicated(unlist(graph11_page_groups, use.names = FALSE)),
  setequal(unlist(graph11_page_groups, use.names = FALSE), series_names)
)

create_graph11_header <- function(page_index) {
  graph11_wrap(grid::grobTree(
    graph11_text("11 / HISTORICAL FORECAST EVALUATION", 3, 9.2, FONT$mono),
    graph11_text(
      sprintf("%02d / %02d", page_index, graph11_page_count),
      3, 9.2, FONT$mono,
      x = grid::unit(1, "npc") - grid::unit(15, "pt"), hjust = 1
    ),
    graph11_text("Forecast meets reality.", 20, 29, FONT$heading, COLORS[["text"]], "bold"),
    graph11_text(
      paste("One twelve-month forecast tested against actual data |", graph11_forecast_period),
      61, 10.2
    ),
    graph11_rule(80)
  ))
}


# 11. Construct the shared single-row forecast legend

graph11_legend_line <- function(x, y, color, lty = "solid", lwd = 1.8) {
  grid::segmentsGrob(
    x0 = x, x1 = x + 0.045, y0 = y, y1 = y,
    gp = grid::gpar(col = color, lwd = lwd, lty = lty, lineend = "round")
  )
}

graph11_legend <- graph11_wrap(grid::grobTree(
  graph11_legend_line(0.035, 0.50, COLORS[["secondary"]]),
  graph11_text("Observed index", 9, 9.0, x = 0.095),
  graph11_legend_line(0.285, 0.50, graph11_forecast_color, "dashed"),
  graph11_text("Selected forecast", 9, 9.0, x = 0.345),
  grid::rectGrob(x = 0.565, y = 0.50, width = 0.035, height = 0.33,
                 gp = grid::gpar(fill = grDevices::adjustcolor(COLORS[["secondary"]], alpha.f = 0.40), col = NA)),
  graph11_text("80% PI", 9, 9.0, x = 0.595),
  grid::rectGrob(x = 0.715, y = 0.50, width = 0.035, height = 0.33,
                 gp = grid::gpar(fill = grDevices::adjustcolor(COLORS[["secondary"]], alpha.f = graph11_pi_alpha_95), col = NA)),
  graph11_text("95% PI", 9, 9.0, x = 0.745),
  grid::rectGrob(x = 0.865, y = 0.50, width = 0.035, height = 0.33,
                 gp = grid::gpar(fill = COLORS[["panel"]], col = COLORS[["grid"]])),
  graph11_text("Holdout", 9, 9.0, x = 0.895)
))


# 12. Construct the explanatory footer for each page

graph11_right <- grid::unit(0.53, "npc")

create_graph11_footer <- function(page_index) {
  graph11_wrap(grid::grobTree(
    graph11_rule(0),
    graph11_text("DATA SOURCE", 8, 8.2, FONT$heading, COLORS[["text"]], "bold"),
    graph11_text("Google Trends | Ukraine | Training: JAN 2014 - NOV 2025 (143 months)", 20, 8.0),
    graph11_text(paste("History shown:", graph11_observed_period, "| Holdout:", graph11_forecast_period), 31, 8.0),
    graph11_text("Fixed origin | No updates using holdout values", 42, 8.0),
    graph11_text("Model selection: validation MAE through NOV 2023", 53, 8.0),
    graph11_text("HOW TO READ", 8, 8.2, FONT$heading, COLORS[["text"]], "bold", x = graph11_right),
    graph11_text("Independent y-scales | Index points | PI clipped to 0-100", 20, 8.0, x = graph11_right),
    graph11_text("MASE: annual MAE / training seasonal-naive MAE", 31, 8.0, x = graph11_right),
    graph11_text("80% / 95% PI coverage: actual values inside each interval (of 12)", 42, 8.0, x = graph11_right),
    graph11_text("Skill: improvement vs Seasonal Naive on the holdout", 53, 8.0, x = graph11_right),
    graph11_text("Forecast and PI start at the first holdout month", 64, 8.0, x = graph11_right),
    graph11_text("Coverage is descriptive, not a calibration test", 75, 8.0, x = graph11_right),
    graph11_text(
      sprintf("EDUCATION IN TIMES OF UNCERTAINTY  /  11  /  %d OF %d", page_index, graph11_page_count),
      75, 7.2, FONT$mono, COLORS[["muted"]]
    )
  ))
}


# 13. Define the individual forecast evaluation panel

create_graph11_panel <- function(series_id, panel_number, show_x_axis = TRUE) {
  history <- graph11_history_plot %>% filter(series == series_id) %>% arrange(date)
  fc <- graph11_forecasts %>% filter(series == series_id) %>% arrange(date)
  result <- graph11_results %>% filter(series == series_id)
  accent <- series_palette[[series_id]]
  
  last_observed <- history %>%
    slice_tail(n = 1L)
  
  actual_line <- bind_rows(
    last_observed %>% transmute(date, actual = interest),
    fc %>% select(date, actual)
  )
  
  forecast_line <- fc %>% select(date, prediction)
  
  stopifnot(
    nrow(last_observed) == 1L,
    last_observed$date == graph11_origin_date,
    nrow(forecast_line) == graph11_horizon,
    nrow(actual_line) == graph11_horizon + 1L,
    identical(forecast_line$date, graph11_target_dates),
    identical(actual_line$date, c(graph11_origin_date, graph11_target_dates)),
    identical(forecast_line$date, fc$date),
    min(forecast_line$date) == graph11_boundary,
    graph11_equal(actual_line$actual[1L], last_observed$interest),
    graph11_equal(forecast_line$prediction, fc$prediction),
    graph11_equal(actual_line$actual[-1L], fc$actual)
  )
  
  maximum_value <- max(history$interest, fc$actual, fc$prediction, fc$upper95)
  
  y_breaks <- pretty(c(0, maximum_value), n = 4)
  y_breaks <- y_breaks[y_breaks >= 0 & y_breaks <= 100]
  y_upper <- max(1, min(100, max(maximum_value, y_breaks)))
  
  panel_title <- sprintf("%02d / %s", panel_number, toupper(series_labels[[series_id]]))
  skill_label <- if (is.finite(result$forecast_skill)) {
    sprintf("%+.1f%%", result$forecast_skill)
  } else {
    "N/A"
  }
  
  if (is.finite(result$forecast_skill) && abs(result$forecast_skill) < 0.05) skill_label <- "0.0%"
  
  panel_subtitle <- sprintf(
    "%s   |   MAE %.2f   |   MASE %.3f   |   80%% PI: %d/12   |   95%% PI: %d/12   |   SKILL %s",
    graph11_model_labels[[result$selected_model]], result$test_MAE, result$test_MASE,
    result$covered80, result$covered95, skill_label
  )
  
  p <- ggplot() +
    annotate("rect", xmin = graph11_boundary, xmax = graph11_xlim[2],
             ymin = -Inf, ymax = Inf, fill = COLORS[["panel"]], alpha = 0.85) +
    geom_vline(xintercept = graph11_xbreaks, color = COLORS[["grid"]],
               linewidth = 0.25, alpha = 0.7) +
    geom_hline(yintercept = y_breaks, color = COLORS[["grid"]], linewidth = 0.35) +
    geom_ribbon(data = fc, aes(x = date, ymin = lower95, ymax = upper95),
                fill = accent, alpha = graph11_pi_alpha_95, color = NA) +
    geom_ribbon(data = fc, aes(x = date, ymin = lower80, ymax = upper80),
                fill = accent, alpha = graph11_pi_alpha_80, color = NA) +
    geom_line(data = history, aes(x = date, y = interest),
              color = accent, linewidth = 0.95, lineend = "round") +
    geom_line(data = actual_line, aes(x = date, y = actual),
              color = accent, linewidth = 0.95, lineend = "round") +
    geom_line(data = forecast_line, aes(x = date, y = prediction),
              color = graph11_forecast_color, linewidth = 0.92, linetype = "dashed", lineend = "round") +
    geom_vline(xintercept = graph11_boundary, color = COLORS[["secondary"]],
               linewidth = 0.42, linetype = "dotted") +
    scale_x_date(limits = graph11_xlim, breaks = graph11_xbreaks,
                 labels = graph11_xlabels, expand = expansion(mult = 0)) +
    scale_y_continuous(breaks = y_breaks, limits = c(0, y_upper),
                       expand = expansion(mult = c(0.015, 0.05))) +
    labs(title = panel_title, subtitle = panel_subtitle) +
    theme_research() +
    theme(
      panel.background = element_blank(),
      panel.border = element_blank(),
      panel.grid = element_blank(),
      plot.title = element_text(family = FONT$heading, face = "bold", size = 14.2,
                                color = accent, margin = margin(b = 2)),
      plot.subtitle = element_text(family = FONT$mono, size = 9.0,
                                   color = COLORS[["secondary"]], margin = margin(b = 5)),
      axis.text.y = element_text(family = FONT$mono, size = 8.8,
                                 color = COLORS[["secondary"]], margin = margin(r = 6)),
      axis.text.x = element_text(family = FONT$mono, size = 8.8,
                                 color = COLORS[["secondary"]], margin = margin(t = 5)),
      axis.title = element_blank(), axis.ticks = element_blank(), axis.line = element_blank(),
      legend.position = "none", plot.margin = margin(t = 6, r = 15, b = 9, l = 15)
    )
  
  if (!show_x_axis) p <- p + theme(axis.text.x = element_blank())
  p
}


# 14. Assemble three landscape A4 pages with full-width panels

graph11_panels <- setNames(
  lapply(seq_along(series_names), function(i) {
    create_graph11_panel(
      series_id = series_names[i],
      panel_number = i,
      show_x_axis = TRUE
    )
  }),
  series_names
)

create_graph11_page <- function(series_ids, page_index) {
  panel_count <- length(series_ids)
  
  stopifnot(
    panel_count %in% c(1L, 2L),
    all(series_ids %in% names(graph11_panels))
  )
  
  page_panels <- unname(graph11_panels[series_ids])
  page_parts <- c(
    list(create_graph11_header(page_index), graph11_legend),
    page_panels,
    list(create_graph11_footer(page_index))
  )
  
  patchwork::wrap_plots(
    page_parts,
    ncol = 1,
    heights = grid::unit(
      c(1.20, 0.44, rep(1, panel_count), 1.28),
      c("in", "in", rep("null", panel_count), "in")
    )
  ) + patchwork::plot_annotation(
    theme = theme(
      plot.background = element_rect(fill = COLORS[["background"]], color = NA),
      plot.margin = margin(t = 10, r = 15, b = 10, l = 15)
    )
  )
}

graph11_page_1 <- create_graph11_page(graph11_page_groups[[1]], 1L)
graph11_page_2 <- create_graph11_page(graph11_page_groups[[2]], 2L)
graph11_page_3 <- create_graph11_page(graph11_page_groups[[3]], 3L)

graph11_pages <- list(
  graph11_page_1,
  graph11_page_2,
  graph11_page_3
)

graph11_filenames <- sprintf(
  "11_forecast_meets_reality_page_%d.png",
  seq_len(graph11_page_count)
)

stopifnot(
  length(graph11_panels) == 5L,
  length(graph11_pages) == graph11_page_count,
  length(graph11_filenames) == graph11_page_count,
  !anyDuplicated(graph11_filenames)
)


# 15. Record the forecast evaluation audit

graph11_audit <- tibble(
  check = c(
    "Saved Stage 11 annual audit passed",
    "Forecast origin fixed at November 2025",
    "Training length equals 143 observations",
    "Model identities match horizon-12 validation selection",
    "All 60 forecasts match the holdout dates and observed data",
    "Seasonal Naive benchmark matches the previous calendar year",
    "Prediction intervals ordered, nested and bounded",
    "Historical MASE scaling matches the training data",
    "Independent metric calculations agree with Stage 11",
    "Empirical coverage is bounded and nested",
    "Holdout starts after all model-selection and rolling-test targets"
  ),
  passed = c(
    all(graph11_backtest$audit$passed),
    all(graph11_forecasts$origin_date == as.Date("2025-11-01")),
    all(graph11_forecasts$training_observations == 143L),
    identical(graph11_results$selected_model, graph11_selected_models$selected_model),
    nrow(graph11_forecasts) == 60L &&
      all(vapply(series_names, function(series_id) {
        fc <- graph11_forecasts %>% filter(series == series_id) %>% arrange(horizon)
        identical(fc$target_date, graph11_target_dates) &&
          graph11_equal(fc$actual, education_plot[[series_id]][graph11_targets])
      }, logical(1))),
    all(vapply(series_names, function(series_id) {
      fc <- graph11_forecasts %>% filter(series == series_id) %>% arrange(horizon)
      graph11_equal(fc$benchmark_prediction,
                    education_plot[[series_id]][graph11_targets - graph11_frequency])
    }, logical(1))),
    all(graph11_forecasts$lower95 >= 0 & graph11_forecasts$upper95 <= 100 &
          graph11_forecasts$lower95 <= graph11_forecasts$lower80 + 1e-10 &
          graph11_forecasts$lower80 <= graph11_forecasts$upper80 + 1e-10 &
          graph11_forecasts$upper80 <= graph11_forecasts$upper95 + 1e-10),
    graph11_equal(graph11_scales$mase_scale, graph11_saved_scales$mase_scale),
    all(graph11_metric_agreement),
    all(graph11_results$coverage80 >= 0 &
          graph11_results$coverage95 >= graph11_results$coverage80 &
          graph11_results$coverage95 <= 1),
    max(c(graph11_config$validation_targets, graph11_config$test_targets)) < min(graph11_targets)
  )
)

stopifnot(all(graph11_audit$passed))


# 16. Export the forecast evaluation results

write_csv(graph11_forecasts, "outputs/forecasts/11_annual_forecast_evaluation.csv")
write_csv(graph11_results, "outputs/tables/11_annual_test_results.csv")
write_csv(graph11_scales, "outputs/tables/11_annual_mase_scaling.csv")
write_csv(graph11_fit_diagnostics, "outputs/tables/11_fit_diagnostics.csv")
write_csv(graph11_audit, "outputs/tables/11_annual_audit.csv")

saveRDS(
  list(experiment_id = graph11_experiment_id,
       origin_date = graph11_origin_date,
       predictions = graph11_forecasts,
       results = graph11_results,
       audit = graph11_audit),
  "data/processed/11_annual_evaluation.rds"
)


# 17. Export and display all three landscape forecast pages

for (i in seq_along(graph11_pages)) {
  save_research_plot(
    plot = graph11_pages[[i]],
    filename = graph11_filenames[i],
    width = graph11_width,
    height = graph11_height,
    dpi = graph11_dpi
  )
}

graph11_output_paths <- file.path("outputs/figures", graph11_filenames)

stopifnot(
  all(file.exists(graph11_output_paths)),
  all(file.info(graph11_output_paths)$size > 0)
)

for (page in graph11_pages) {
  print(page)
}


# 18. Print the final analytical report

cat("\n=== GRAPH 11: INDEPENDENT ANNUAL BACKTEST ===\n")

print(
  graph11_results %>%
    select(series_label, selected_model, test_predictions, test_MAE, test_RMSE,
           test_Bias, test_MASE, benchmark_MAE, benchmark_MASE, forecast_skill,
           comparison) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3))),
  n = Inf, width = Inf
)

cat("\n=== GRAPH 11: EMPIRICAL PREDICTION INTERVAL COVERAGE ===\n")

print(
  graph11_results %>%
    transmute(series_label, covered80, covered95,
              coverage80_percent = round(100 * coverage80, 2),
              coverage95_percent = round(100 * coverage95, 2),
              mean_width80 = round(mean_width80, 3),
              mean_width95 = round(mean_width95, 3),
              clipped_predictions, clipped_intervals),
  n = Inf, width = Inf
)

cat("\n=== GRAPH 11: AUDIT ===\n")
print(graph11_audit, n = Inf, width = Inf)

cat("\n=== GRAPH 11 COMPLETED ===\n")
cat("Forecast origin:", graph11_format_date(graph11_origin_date), "\n")
cat("Training observations per series:", graph11_origin, "\n")
cat("Historical months displayed:", graph11_history_length, "\n")
cat("Independent holdout:", graph11_forecast_period, "\n")
cat("Point forecasts:", nrow(graph11_forecasts), "\n")
cat("Models beating Seasonal Naive:", sum(graph11_results$beats_seasonal_naive), "/ 5\n")
cat("Coincident selected / benchmark paths:", sum(graph11_results$benchmark_coincident), "\n")
cat("Stage 11 metric agreement:", all(graph11_metric_agreement), "\n")
cat("Audit checks:", sum(graph11_audit$passed), "/", nrow(graph11_audit), "\n")
cat("Coverage: descriptive, based on 12 realized targets per series\n")
cat("Model fitting: none; reused fixed-origin forecasts from Stage 11\n")
cat("Format: A4 landscape | 297 x 210 mm | 300 DPI\n")
cat("Pages:", graph11_page_count, "\n")
for (i in seq_along(graph11_output_paths)) {
  cat(
    sprintf("Page %d: %s\n", i, paste(unname(series_labels[graph11_page_groups[[i]]]), collapse = " | "))
  )
  cat("Output:", graph11_output_paths[i], "\n")
}




# Stage 13: Long-Term Trend Forecasting
# Graph 12: Can We Predict the Trend?

# 1. Validate the required project objects

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(patchwork)

stopifnot(
  requireNamespace("forecast", quietly = TRUE),
  exists("education_plot"),
  exists("series_names"),
  exists("series_labels"),
  exists("series_palette"),
  exists("COLORS"),
  exists("FONT"),
  exists("theme_research"),
  exists("save_research_plot"),
  
  all(series_names %in% names(education_plot)),
  !anyNA(education_plot),
  
  identical(
    education_plot$date,
    seq.Date(
      min(education_plot$date),
      max(education_plot$date),
      by = "month"
    )
  )
)

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/forecasts", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

stopifnot(
  length(series_names) == 5L,
  !anyDuplicated(series_names),
  inherits(education_plot$date, "Date"),
  !anyDuplicated(education_plot$date),
  all(format(education_plot$date, "%d") == "01"),
  all(vapply(education_plot[series_names], function(x) {
    is.numeric(x) && all(is.finite(x) & x >= 0 & x <= 100) && sd(x) > 0
  }, logical(1)))
)

# 2. Configure the trend forecasting experiment

graph12_horizon <- 12L
graph12_training_window <- 36L
graph12_history_length <- 24L

graph12_min_stl_history <- 37L

graph12_frequency <- 12L
graph12_seasonal_window <- 7L
graph12_trend_window <- 23L
graph12_low_pass_window <- 13L

graph12_models <- c("SNAIVE", "NAIVE", "ETS", "AUTO_ARIMA", "FLAT")

graph12_model_labels <- c(
  SNAIVE = "Seasonal Naive", NAIVE = "Naive", ETS = "ETS",
  AUTO_ARIMA = "Auto ARIMA", FLAT = "Flat Trend"
)
graph12_levels <- c(80, 95)

graph12_n <- nrow(education_plot)

graph12_last_date <- max(
  education_plot$date
)

graph12_ts_start <- c(
  as.integer(format(min(education_plot$date), "%Y")),
  as.integer(format(min(education_plot$date), "%m"))
)

# 3. Load the previous evaluation configuration

graph12_config_path <-
  "data/processed/10_forecast_configuration.rds"

stopifnot(
  file.exists(graph12_config_path)
)

graph12_config <- readRDS(
  graph12_config_path
)

stopifnot(
  identical(graph12_config$experiment_id, "annual_backtest_2026_v1"),
  graph12_n == 155L,
  graph12_config$annual_horizon == graph12_horizon,
  graph12_config$annual_origin == graph12_n - graph12_horizon
)

graph12_annual_origin <- as.integer(graph12_config$annual_origin)
graph12_annual_targets <- as.integer(graph12_config$annual_targets)
graph12_origin_date <- education_plot$date[graph12_annual_origin]
graph12_target_dates <- education_plot$date[graph12_annual_targets]

stopifnot(
  graph12_origin_date == as.Date("2025-11-01"),
  identical(graph12_annual_targets, seq.int(graph12_annual_origin + 1L, graph12_n)),
  identical(graph12_target_dates, seq.Date(as.Date("2025-12-01"), as.Date("2026-11-01"), by = "month")),
  identical(as.Date(graph12_config$annual_target_dates), graph12_target_dates),
  min(education_plot$date) == as.Date("2014-01-01")
)

graph12_cutoff <-
  graph12_config$selection_cutoff

graph12_validation_targets <-
  graph12_config$validation_targets

graph12_test_targets <-
  graph12_config$common_test_targets

stopifnot(
  graph12_horizon %in% graph12_config$horizons,
  
  max(graph12_validation_targets) <= graph12_cutoff,
  
  min(graph12_test_targets) -
    graph12_horizon >= graph12_cutoff,
  
  max(graph12_test_targets) == graph12_annual_origin,
  
  min(graph12_validation_targets) -
    graph12_horizon -
    graph12_training_window + 1L >=
    graph12_min_stl_history
)

graph12_experiment_periods <- tibble(
  period = c(
    "Retrospective validation diagnostic targets",
    "Pre-holdout rolling test targets"
  ),
  
  start_date = c(
    education_plot$date[min(graph12_validation_targets)],
    education_plot$date[min(graph12_test_targets)]
  ),
  
  end_date = c(
    education_plot$date[max(graph12_validation_targets)],
    education_plot$date[max(graph12_test_targets)]
  ),
  
  observations = c(
    length(graph12_validation_targets),
    length(graph12_test_targets)
  )
)

cat("\n=== GRAPH 12: EXPERIMENT PERIODS ===\n")

print(
  graph12_experiment_periods,
  width = Inf
)

graph12_validate_indices <- function(x) {
  is.numeric(x) && length(x) > 0L && all(is.finite(x)) &&
    all(x == as.integer(x)) && all(x >= 1 & x <= graph12_n) &&
    !anyDuplicated(x) && identical(as.integer(x), seq.int(as.integer(min(x)), as.integer(max(x))))
}
stopifnot(
  graph12_config$frequency == graph12_frequency,
  identical(as.integer(graph12_config$ts_start), as.integer(graph12_ts_start)),
  identical(graph12_config$selection_metric, "Validation MAE"),
  graph12_validate_indices(graph12_validation_targets),
  graph12_validate_indices(graph12_test_targets),
  max(graph12_validation_targets) == graph12_cutoff,
  min(graph12_test_targets) - graph12_horizon == graph12_cutoff,
  max(graph12_validation_targets) < min(graph12_test_targets)
)
if (!identical(as.character(packageVersion("forecast")),
               graph12_config$forecast_package_version)) {
  warning("Forecast package version differs from Graph 10; see saved settings.")
}

# 4. Define the leakage-safe STL trend estimator

graph12_estimate_trend <- function(values) {
  
  stopifnot(
    length(values) >= graph12_min_stl_history,
    all(is.finite(values))
  )
  
  current_ts <- ts(
    values,
    start = graph12_ts_start,
    frequency = graph12_frequency
  )
  
  fit <- stats::stl(
    current_ts,
    
    s.window = graph12_seasonal_window,
    t.window = graph12_trend_window,
    l.window = graph12_low_pass_window,
    
    s.degree = 1,
    t.degree = 1,
    l.degree = 1,
    
    s.jump = 1,
    t.jump = 1,
    l.jump = 1,
    
    robust = TRUE,
    
    inner = 2,
    outer = 15
  )
  
  as.numeric(
    tail(
      fit$time.series[, "trend"],
      1L
    )
  )
}

# 5. Construct the sequential endpoint trend series

graph12_trend_list <- vector(
  "list",
  length(series_names)
)

names(graph12_trend_list) <- series_names

cat("\n=== GRAPH 12: SEQUENTIAL STL ESTIMATION ===\n")

for (series_id in series_names) {
  
  message(
    "Estimating trend: ",
    series_labels[[series_id]]
  )
  
  values <- education_plot[[series_id]]
  
  stopifnot(
    all(is.finite(values)),
    all(values >= 0 & values <= 100),
    sd(values) > 0
  )
  
  trend_values <- rep(
    NA_real_,
    graph12_n
  )
  
  for (
    endpoint in seq.int(
      graph12_min_stl_history,
      graph12_n
    )
  ) {
    
    available_values <- values[
      seq_len(endpoint)
    ]
    
    trend_values[endpoint] <-
      graph12_estimate_trend(
        available_values
      )
  }
  
  graph12_trend_list[[series_id]] <-
    trend_values
}

# 6. Prepare and validate the trend dataset

graph12_trend_data <- bind_rows(
  
  lapply(
    
    series_names,
    
    function(series_id) {
      
      tibble(
        series = series_id,
        
        series_label =
          series_labels[[series_id]],
        
        date = education_plot$date,
        
        observation_index =
          seq_len(graph12_n),
        
        observed =
          education_plot[[series_id]],
        
        endpoint_trend =
          graph12_trend_list[[series_id]],
        
        available_observations =
          seq_len(graph12_n)
      )
    }
  )
  
) %>%
  
  filter(
    observation_index >=
      graph12_min_stl_history
  ) %>%
  
  arrange(
    match(series, series_names),
    date
  )

graph12_trend_audit <- graph12_trend_data %>%
  
  group_by(series, series_label) %>%
  
  summarise(
    trend_observations = n(),
    
    first_trend_date = min(date),
    
    last_trend_date = max(date),
    
    finite_values =
      all(is.finite(endpoint_trend)),
    
    nonnegative_values =
      all(endpoint_trend >= 0),
    
    temporal_consistency = all(
      available_observations ==
        observation_index
    ),
    
    .groups = "drop"
  )

stopifnot(
  all(graph12_trend_audit$finite_values),
  
  all(graph12_trend_audit$temporal_consistency),
  
  all(
    graph12_trend_audit$trend_observations ==
      graph12_n -
      graph12_min_stl_history + 1L
  )
)

cat("\n=== GRAPH 12: TREND VALIDATION ===\n")

print(
  graph12_trend_audit,
  width = Inf
)

stopifnot(
  !anyDuplicated(graph12_trend_data[c("series", "date")]),
  all(graph12_trend_data$date == education_plot$date[graph12_trend_data$observation_index])
)
graph12_prefix_checks <- tidyr::expand_grid(
  series = series_names,
  observation_index = sort(unique(c(graph12_min_stl_history,
                                    min(graph12_validation_targets) - graph12_horizon,
                                    graph12_cutoff, min(graph12_test_targets), graph12_annual_origin, graph12_n)))
)
graph12_prefix_checks$stored_trend <- mapply(function(s, i) {
  graph12_trend_list[[s]][i]
}, graph12_prefix_checks$series, graph12_prefix_checks$observation_index)
graph12_prefix_checks$recomputed_trend <- mapply(function(s, i) {
  graph12_estimate_trend(education_plot[[s]][seq_len(i)])
}, graph12_prefix_checks$series, graph12_prefix_checks$observation_index)
graph12_prefix_checks$passed <- abs(graph12_prefix_checks$stored_trend -
                                      graph12_prefix_checks$recomputed_trend) <= 1e-8
stopifnot(all(graph12_prefix_checks$passed))
write_csv(graph12_prefix_checks, "outputs/tables/12_prefix_checks.csv")
if (any(!graph12_trend_audit$nonnegative_values)) {
  warning("Some STL endpoint estimates are negative; retained as estimates.")
}

# 7. Import the fixed horizon-12 model families and define the trend forecaster

graph12_selected_models <- graph12_config$selected_models %>%
  filter(horizon == graph12_horizon) %>%
  transmute(series, series_label = unname(series_labels[series]),
            selected_model, source_validation_MAE = validation_MAE,
            model_source = "Graph 10: raw-index horizon-12 validation") %>%
  arrange(match(series, series_names))

stopifnot(
  nrow(graph12_selected_models) == length(series_names),
  !anyDuplicated(graph12_selected_models$series),
  setequal(graph12_selected_models$series, series_names),
  all(graph12_selected_models$selected_model %in% setdiff(graph12_models, "FLAT")),
  all(is.finite(graph12_selected_models$source_validation_MAE)),
  all(c("ETS", "AUTO_ARIMA") %in% names(graph12_config$model_settings))
)

graph12_predict_trend <- function(training_trend, model_id, h, training_start_date) {
  stopifnot(length(training_trend) == graph12_training_window,
            all(is.finite(training_trend)), h >= 1L,
            inherits(training_start_date, "Date"), length(training_start_date) == 1L)
  training_ts <- ts(as.numeric(training_trend),
                    start = c(as.integer(format(training_start_date, "%Y")),
                              as.integer(format(training_start_date, "%m"))),
                    frequency = graph12_frequency)
  fc <- switch(model_id,
               SNAIVE = forecast::snaive(training_ts, h = h, level = graph12_levels),
               NAIVE = forecast::naive(training_ts, h = h, level = graph12_levels),
               ETS = {
                 fit <- do.call(forecast::ets,
                                c(list(y = training_ts), graph12_config$model_settings$ETS))
                 forecast::forecast(fit, h = h, level = graph12_levels)
               },
               AUTO_ARIMA = {
                 fit <- do.call(forecast::auto.arima,
                                c(list(y = training_ts), graph12_config$model_settings$AUTO_ARIMA))
                 forecast::forecast(fit, h = h, level = graph12_levels)
               },
               FLAT = forecast::naive(training_ts, h = h, level = graph12_levels),
               stop("Unknown trend model: ", model_id)
  )
  level80 <- match(80, fc$level)
  level95 <- match(95, fc$level)
  stopifnot(!anyNA(c(level80, level95)), length(fc$mean) == h,
            nrow(fc$lower) == h, nrow(fc$upper) == h)
  out <- tibble(prediction = as.numeric(fc$mean),
                lower80 = as.numeric(fc$lower[, level80]),
                upper80 = as.numeric(fc$upper[, level80]),
                lower95 = as.numeric(fc$lower[, level95]),
                upper95 = as.numeric(fc$upper[, level95]))
  stopifnot(all(is.finite(as.matrix(out))),
            all(out$lower95 <= out$lower80 + 1e-8),
            all(out$lower80 <= out$upper80 + 1e-8),
            all(out$upper80 <= out$upper95 + 1e-8))
  if (model_id == "SNAIVE") {
    stopifnot(all(abs(out$prediction - rep(tail(training_trend, 12L), length.out = h)) <= 1e-8))
  }
  if (model_id %in% c("NAIVE", "FLAT")) {
    stopifnot(all(abs(out$prediction - tail(training_trend, 1L)) <= 1e-8))
  }
  list(prediction = out$prediction, intervals = out,
       fitted_method = if (is.null(fc$method)) model_id else as.character(fc$method)[1L])
}

# 8. Define a safe model evaluation wrapper

graph12_safe_predict <- function(training_trend, model_id, h, training_start_date) {
  warning_messages <- character()
  error_message <- NA_character_
  fit <- tryCatch(
    withCallingHandlers(
      graph12_predict_trend(training_trend, model_id, h, training_start_date),
      warning = function(w) {
        warning_messages <<- c(warning_messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
    error = function(e) {
      error_message <<- conditionMessage(e)
      NULL
    })
  list(prediction = if (is.null(fit)) rep(NA_real_, h) else fit$prediction,
       intervals = if (is.null(fit)) NULL else fit$intervals,
       fitted_method = if (is.null(fit)) NA_character_ else fit$fitted_method,
       error = error_message,
       warning = if (length(warning_messages)) paste(unique(warning_messages), collapse = " | ") else NA_character_)
}

# 9. Construct the retrospective validation diagnostic plan (no trend model selection)

graph12_validation_grid <- tidyr::expand_grid(
  series = series_names, target_index = graph12_validation_targets
) %>% mutate(origin_index = target_index - graph12_horizon)

graph12_validation_plan <- bind_rows(
  graph12_validation_grid %>%
    left_join(graph12_selected_models %>% select(series, selected_model), by = "series") %>%
    rename(model = selected_model),
  graph12_validation_grid %>% mutate(model = "FLAT")
) %>% mutate(phase = "Validation diagnostic")

stopifnot(!anyNA(graph12_validation_plan),
          all(graph12_validation_plan$target_index <= graph12_cutoff),
          all(graph12_validation_plan$origin_index < graph12_validation_plan$target_index))

# 10. Define the rolling-origin evaluation function

run_graph12_plan <- function(plan) {
  
  stopifnot(
    nrow(plan) > 0L,
    
    all(
      plan$target_index -
        plan$origin_index ==
        graph12_horizon
    )
  )
  
  results <- vector(
    "list",
    nrow(plan)
  )
  
  for (i in seq_len(nrow(plan))) {
    
    series_id <- plan$series[i]
    model_id <- plan$model[i]
    
    origin <- plan$origin_index[i]
    target <- plan$target_index[i]
    
    trend_values <-
      graph12_trend_list[[series_id]]
    
    training_indices <- seq.int(
      origin -
        graph12_training_window + 1L,
      origin
    )
    
    stopifnot(
      min(training_indices) >=
        graph12_min_stl_history,
      
      max(training_indices) == origin,
      
      origin < target,
      
      target <= graph12_n
    )
    
    training_trend <-
      trend_values[training_indices]
    
    result <- graph12_safe_predict(
      training_trend,
      model_id,
      graph12_horizon,
      education_plot$date[min(training_indices)]
    )
    
    if (!is.na(result$error)) {
      stop("Trend fit failed: ", series_id, " / ", model_id,
           " at ", education_plot$date[origin], ": ", result$error, call. = FALSE)
    }
    prediction <- result$prediction[graph12_horizon]
    
    actual <- trend_values[target]
    
    results[[i]] <- tibble(
      series = series_id,
      
      model = model_id,
      
      phase = plan$phase[i],
      
      origin_index = origin,
      
      target_index = target,
      
      origin_date =
        education_plot$date[origin],
      
      target_date =
        education_plot$date[target],
      
      training_start_date =
        education_plot$date[min(training_indices)],
      
      training_end_date =
        education_plot$date[max(training_indices)],
      
      training_observations =
        length(training_indices),
      
      horizon =
        graph12_horizon,
      
      actual_trend = actual,
      
      predicted_trend = prediction,
      
      error =
        actual - prediction,
      
      absolute_error =
        abs(actual - prediction),
      
      squared_error =
        (actual - prediction)^2,
      
      fitted_method = result$fitted_method,
      fit_error = result$error,
      
      fit_warning = result$warning
    )
    
    if (i %% 100L == 0L || i == nrow(plan)) {
      
      message(
        plan$phase[i],
        ": ",
        i,
        "/",
        nrow(plan)
      )
    }
  }
  
  bind_rows(results)
}

# 11. Run the rolling validation experiment

cat("\n=== GRAPH 12: RUNNING VALIDATION ===\n")

graph12_validation_predictions <-
  run_graph12_plan(
    graph12_validation_plan
  )

stopifnot(
  nrow(graph12_validation_predictions) ==
    nrow(graph12_validation_plan),
  
  all(
    graph12_validation_predictions$training_end_date ==
      graph12_validation_predictions$origin_date
  ),
  
  all(
    graph12_validation_predictions$origin_date <
      graph12_validation_predictions$target_date
  )
)

write_csv(
  graph12_validation_predictions,
  
  "outputs/forecasts/12_trend_validation_predictions.csv"
)

graph12_check_plan <- function(predictions, plan) {
  keys <- c("series", "model", "phase", "origin_index", "target_index")
  stopifnot(
    !anyDuplicated(predictions[keys]), !anyDuplicated(plan[keys]),
    nrow(anti_join(predictions[keys], plan[keys], by = keys)) == 0L,
    nrow(anti_join(plan[keys], predictions[keys], by = keys)) == 0L,
    all(predictions$training_observations == graph12_training_window),
    all(predictions$target_index - predictions$origin_index == graph12_horizon),
    all(predictions$origin_date == education_plot$date[predictions$origin_index]),
    all(predictions$target_date == education_plot$date[predictions$target_index]),
    all(predictions$training_end_date == predictions$origin_date),
    all(predictions$training_start_date == education_plot$date[
      predictions$origin_index - graph12_training_window + 1L]),
    all(is.finite(predictions$actual_trend))
  )
  actual_expected <- mapply(function(s, i) graph12_trend_list[[s]][i],
                            predictions$series, predictions$target_index)
  stopifnot(all(abs(predictions$actual_trend - actual_expected) <= 1e-8))
  flat <- predictions %>% filter(model == "FLAT")
  expected <- mapply(function(s, i) graph12_trend_list[[s]][i],
                     flat$series, flat$origin_index)
  stopifnot(all(abs(flat$predicted_trend - expected) <= 1e-8))
  TRUE
}
stopifnot(graph12_check_plan(graph12_validation_predictions, graph12_validation_plan))

# 12. Calculate validation scores

graph12_validation_scores <-
  graph12_validation_predictions %>%
  
  group_by(series, model) %>%
  
  summarise(
    predictions = n(),
    
    valid_predictions =
      sum(is.finite(predicted_trend)),
    
    complete =
      all(is.finite(predicted_trend)),
    
    MAE = if (complete) {
      mean(absolute_error)
    } else {
      NA_real_
    },
    
    RMSE = if (complete) {
      sqrt(mean(squared_error))
    } else {
      NA_real_
    },
    
    Bias = if (complete) {
      mean(error)
    } else {
      NA_real_
    },
    
    .groups = "drop"
  )

stopifnot(
  nrow(graph12_validation_scores) ==
    2L * length(series_names),
  
  all(
    graph12_validation_scores$predictions ==
      length(graph12_validation_targets)
  )
)

cat("\n=== GRAPH 12: RETROSPECTIVE VALIDATION DIAGNOSTICS (NOT MODEL SELECTION) ===\n")

print(
  graph12_validation_scores %>%
    
    mutate(
      across(
        c(MAE, RMSE, Bias),
        ~ round(.x, 4)
      )
    ),
  
  n = Inf,
  width = Inf
)

# 13. Report the inherited models and their trend validation diagnostics

graph12_selected_models <- graph12_selected_models %>%
  left_join(graph12_validation_scores %>%
              filter(complete) %>%
              transmute(series, selected_model = model,
                        trend_validation_MAE = MAE,
                        trend_validation_RMSE = RMSE,
                        trend_validation_Bias = Bias),
            by = c("series", "selected_model"))
stopifnot(nrow(graph12_selected_models) == length(series_names),
          !anyDuplicated(graph12_selected_models$series),
          all(is.finite(graph12_selected_models$trend_validation_MAE)))
cat("\n=== GRAPH 12: MODELS INHERITED FROM GRAPH 10 (NOT RESELECTED) ===\n")
print(graph12_selected_models, width = Inf)

# 14. Construct the pre-holdout rolling test plan

graph12_test_grid <- tidyr::expand_grid(
  series = series_names,
  
  target_index =
    graph12_test_targets
) %>%
  
  mutate(
    origin_index =
      target_index -
      graph12_horizon
  )

graph12_selected_test_plan <-
  graph12_test_grid %>%
  
  left_join(
    graph12_selected_models %>%
      select(series, selected_model),
    
    by = "series"
  ) %>%
  
  rename(model = selected_model)

graph12_flat_test_plan <-
  graph12_test_grid %>%
  
  mutate(
    model = "FLAT"
  )

graph12_test_plan <- bind_rows(
  graph12_selected_test_plan,
  graph12_flat_test_plan
) %>%
  
  distinct(
    series,
    target_index,
    origin_index,
    model
  ) %>%
  
  mutate(
    phase = "Rolling test"
  )

stopifnot(
  !anyNA(graph12_test_plan),
  
  all(
    graph12_test_plan$origin_index >=
      graph12_cutoff
  ),
  
  all(
    graph12_test_plan$target_index >
      graph12_cutoff
  )
)

# 15. Evaluate the selected models on pre-holdout rolling test data

cat("\n=== GRAPH 12: RUNNING TEST EVALUATION ===\n")

graph12_test_predictions <-
  run_graph12_plan(
    graph12_test_plan
  )

write_csv(
  graph12_test_predictions,
  
  "outputs/forecasts/12_trend_test_predictions.csv"
)

graph12_fit_diagnostics <- bind_rows(
  graph12_validation_predictions,
  graph12_test_predictions
) %>%
  
  filter(
    !is.na(fit_error) |
      !is.na(fit_warning)
  )

write_csv(
  graph12_fit_diagnostics,
  
  "outputs/tables/12_fit_diagnostics.csv"
)

stopifnot(
  nrow(graph12_test_predictions) ==
    nrow(graph12_test_plan),
  
  all(
    is.finite(
      graph12_test_predictions$predicted_trend
    )
  )
)

stopifnot(graph12_check_plan(graph12_test_predictions, graph12_test_plan))

# 16. Calculate pre-holdout rolling test metrics

graph12_test_scores <-
  graph12_test_predictions %>%
  
  group_by(series, model) %>%
  
  summarise(
    test_predictions = n(),
    
    test_MAE =
      mean(absolute_error),
    
    test_RMSE =
      sqrt(mean(squared_error)),
    
    test_Bias =
      mean(error),
    
    .groups = "drop"
  )

stopifnot(
  all(
    graph12_test_scores$test_predictions ==
      length(graph12_test_targets)
  )
)

graph12_benchmark <- graph12_test_scores %>%
  
  filter(
    model == "FLAT"
  ) %>%
  
  transmute(
    series,
    
    flat_MAE = test_MAE,
    
    flat_RMSE = test_RMSE
  )

graph12_accuracy <-
  graph12_selected_models %>%
  
  left_join(
    
    graph12_test_scores,
    
    by = c(
      "series",
      "selected_model" = "model"
    )
  ) %>%
  
  left_join(
    graph12_benchmark,
    by = "series"
  ) %>%
  
  mutate(
    forecast_skill = if_else(
      
      flat_MAE > 0,
      
      100 * (
        1 - test_MAE / flat_MAE
      ),
      
      NA_real_
    ),
    
    beats_flat =
      test_MAE <
      flat_MAE - 1e-10
  )

stopifnot(
  nrow(graph12_accuracy) ==
    length(series_names),
  
  all(is.finite(graph12_accuracy$test_MAE)),
  
  all(is.finite(graph12_accuracy$flat_MAE))
)

cat("\n=== GRAPH 12: PRE-HOLDOUT ROLLING TEST RESULTS ===\n")

print(
  graph12_accuracy %>%
    
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 4)
      )
    ),
  
  width = Inf
)

stopifnot(
  all(graph12_accuracy$test_predictions == length(graph12_test_targets)),
  all(graph12_accuracy$test_MAE >= 0),
  all(graph12_accuracy$flat_MAE >= 0),
  all(graph12_accuracy$test_RMSE + 1e-10 >= graph12_accuracy$test_MAE),
  all(abs(graph12_accuracy$test_Bias) <= graph12_accuracy$test_MAE + 1e-10)
)

# 17. Construct the fixed-origin annual trend forecasting experiment

graph12_annual_training_indices <- seq.int(
  graph12_annual_origin - graph12_training_window + 1L,
  graph12_annual_origin
)

graph12_history_indices <- seq.int(
  graph12_annual_origin - graph12_history_length + 1L,
  graph12_annual_origin
)

stopifnot(
  length(graph12_annual_training_indices) == 36L,
  length(graph12_history_indices) == 24L,
  min(graph12_annual_training_indices) >= graph12_min_stl_history,
  max(graph12_annual_training_indices) == graph12_annual_origin,
  max(graph12_validation_targets) < min(graph12_annual_targets),
  max(graph12_test_targets) < min(graph12_annual_targets),
  all(graph12_annual_targets > graph12_annual_origin)
)

graph12_experiment_periods <- bind_rows(
  graph12_experiment_periods,
  tibble(
    period = c("Final model trend window", "Displayed history", "Annual holdout"),
    start_date = education_plot$date[c(min(graph12_annual_training_indices),
                                       min(graph12_history_indices), min(graph12_annual_targets))],
    end_date = education_plot$date[c(graph12_annual_origin, graph12_annual_origin, graph12_n)],
    observations = c(graph12_training_window, graph12_history_length, graph12_horizon)
  )
)

# 18. Generate fixed-origin annual trend forecasts and model-based prediction intervals

graph12_forecasts <- bind_rows(lapply(series_names, function(series_id) {
  model_id <- graph12_selected_models %>% filter(series == series_id) %>% pull(selected_model)
  trend_values <- graph12_trend_list[[series_id]]
  training_trend <- trend_values[graph12_annual_training_indices]
  training_start <- education_plot$date[min(graph12_annual_training_indices)]
  baseline <- tail(training_trend, 1L)
  stopifnot(length(model_id) == 1L, all(is.finite(training_trend)))
  result <- graph12_safe_predict(training_trend, model_id, graph12_horizon, training_start)
  if (!is.na(result$error) || any(!is.finite(result$prediction)) || is.null(result$intervals)) {
    stop("Annual trend forecast failed for ", series_id, ": ", result$error, call. = FALSE)
  }
  pi <- result$intervals
  actual_trend <- trend_values[graph12_annual_targets]
  tibble(
    series = series_id, series_label = series_labels[[series_id]],
    origin_date = graph12_origin_date, training_start_date = training_start,
    training_end_date = graph12_origin_date, training_observations = length(training_trend),
    date = graph12_target_dates, horizon = seq_len(graph12_horizon),
    selected_model = model_id, fitted_method = result$fitted_method,
    baseline_trend = baseline, actual_trend = actual_trend,
    predicted_trend = result$prediction, flat_prediction = rep(baseline, graph12_horizon),
    lower80 = pi$lower80, upper80 = pi$upper80, lower95 = pi$lower95, upper95 = pi$upper95,
    error = actual_trend - predicted_trend, absolute_error = abs(error), squared_error = error^2,
    flat_absolute_error = abs(actual_trend - flat_prediction),
    inside80 = actual_trend >= lower80 & actual_trend <= upper80,
    inside95 = actual_trend >= lower95 & actual_trend <= upper95,
    fit_warning = result$warning
  )
}))

stopifnot(nrow(graph12_forecasts) == length(series_names) * graph12_horizon,
          !anyDuplicated(graph12_forecasts[c("series", "date")]),
          all(is.finite(as.matrix(graph12_forecasts[c("actual_trend", "predicted_trend",
                                                      "lower80", "upper80", "lower95", "upper95")]))),
          all(graph12_forecasts$date > graph12_forecasts$training_end_date),
          all(graph12_forecasts$lower95 <= graph12_forecasts$lower80 + 1e-8),
          all(graph12_forecasts$lower80 <= graph12_forecasts$upper80 + 1e-8),
          all(graph12_forecasts$upper80 <= graph12_forecasts$upper95 + 1e-8),
          all(!graph12_forecasts$inside80 | graph12_forecasts$inside95))

for (series_id in series_names) {
  fc <- graph12_forecasts %>% filter(series == series_id) %>% arrange(horizon)
  expected_model <- graph12_selected_models$selected_model[match(series_id, graph12_selected_models$series)]
  stopifnot(identical(fc$date, graph12_target_dates),
            identical(as.integer(fc$horizon), seq_len(graph12_horizon)),
            all(fc$selected_model == expected_model),
            all(abs(fc$actual_trend - graph12_trend_list[[series_id]][graph12_annual_targets]) <= 1e-8),
            all(abs(fc$flat_prediction - graph12_trend_list[[series_id]][graph12_annual_origin]) <= 1e-8))
  if (expected_model == "SNAIVE") {
    stopifnot(all(abs(fc$predicted_trend - graph12_trend_list[[series_id]][graph12_annual_targets - 12L]) <= 1e-8))
  }
}

# 19. Calculate annual trend errors and benchmark comparisons

graph12_summary <- graph12_forecasts %>%
  group_by(series, series_label, selected_model) %>%
  arrange(horizon, .by_group = TRUE) %>%
  summarise(
    test_predictions = n(),
    baseline_trend = first(baseline_trend),
    final_actual_trend = last(actual_trend),
    final_predicted_trend = last(predicted_trend),
    actual_change_index = final_actual_trend - baseline_trend,
    predicted_change_index = final_predicted_trend - baseline_trend,
    final_error = final_actual_trend - final_predicted_trend,
    test_MAE = mean(absolute_error),
    test_RMSE = sqrt(mean(squared_error)),
    test_Bias = mean(error),
    flat_MAE = mean(flat_absolute_error),
    covered80 = sum(inside80),
    covered95 = sum(inside95),
    coverage80 = mean(inside80),
    coverage95 = mean(inside95),
    mean_width80 = mean(upper80 - lower80),
    mean_width95 = mean(upper95 - lower95),
    .groups = "drop"
  ) %>%
  mutate(
    forecast_skill = if_else(flat_MAE > 0, 100 * (1 - test_MAE / flat_MAE), NA_real_),
    beats_flat = test_MAE < flat_MAE - 1e-10
  ) %>%
  arrange(match(series, series_names))

stopifnot(
  nrow(graph12_summary) == 5L,
  all(graph12_summary$test_predictions == graph12_horizon),
  all(graph12_summary$test_MAE >= 0),
  all(graph12_summary$test_RMSE + 1e-10 >= graph12_summary$test_MAE),
  all(abs(graph12_summary$test_Bias) <= graph12_summary$test_MAE + 1e-10),
  all(graph12_summary$covered80 <= graph12_summary$covered95),
  all(graph12_summary$covered95 <= graph12_horizon),
  all(graph12_summary$mean_width95 + 1e-8 >= graph12_summary$mean_width80)
)

cat("\n=== GRAPH 12: FIXED-ORIGIN ANNUAL TREND RESULTS ===\n")
print(graph12_summary %>% mutate(across(where(is.numeric), ~ round(.x, 4))), width = Inf)

# 20. Prepare absolute trend levels and holdout-only forecast trajectories

graph12_history_plot <- graph12_trend_data %>%
  filter(observation_index %in% graph12_history_indices) %>%
  transmute(series, series_label, date, trend = endpoint_trend) %>%
  arrange(match(series, series_names), date)

graph12_anchor <- graph12_history_plot %>%
  filter(date == graph12_origin_date)

graph12_actual_line <- bind_rows(
  graph12_anchor %>% transmute(series, date, trend),
  graph12_forecasts %>% transmute(series, date, trend = actual_trend)
) %>% arrange(match(series, series_names), date)

graph12_forecast_line <- graph12_forecasts %>%
  transmute(series, date, trend = predicted_trend) %>%
  arrange(match(series, series_names), date)

stopifnot(
  nrow(graph12_history_plot) == 5L * graph12_history_length,
  nrow(graph12_anchor) == 5L,
  nrow(graph12_actual_line) == 5L * (graph12_horizon + 1L),
  nrow(graph12_forecast_line) == 5L * graph12_horizon
)

for (series_id in series_names) {
  a <- graph12_actual_line %>% filter(series == series_id)
  f <- graph12_forecast_line %>% filter(series == series_id)
  h <- graph12_history_plot %>% filter(series == series_id)
  fc <- graph12_forecasts %>% filter(series == series_id) %>% arrange(horizon)
  stopifnot(
    identical(a$date, c(graph12_origin_date, graph12_target_dates)),
    identical(f$date, graph12_target_dates),
    identical(f$date, fc$date),
    abs(a$trend[1L] - tail(h$trend, 1L)) <= 1e-8,
    all(abs(a$trend[-1L] - fc$actual_trend) <= 1e-8),
    all(abs(f$trend - fc$predicted_trend) <= 1e-8)
  )
}

graph12_display_values <- c(graph12_history_plot$trend, graph12_actual_line$trend,
                            graph12_forecast_line$trend)

stopifnot(all(is.finite(graph12_display_values)))
if (any(graph12_display_values < 0)) {
  warning("Negative trend estimates or predictions detected; the affected axes will extend below zero.")
}

if (any(graph12_display_values > 100)) {
  warning("Trend estimates above 100 are retained; trend estimates are not bounded raw indices.")
}

# 21. Define the shared A4 layout and editorial typography

graph12_page_groups <- list(
  c("masters", "phd"),
  "internships",
  c("professional_development", "erasmus")
)

graph12_page_count <- length(graph12_page_groups)
graph12_width <- 297 / 25.4
graph12_height <- 210 / 25.4
graph12_dpi <- 300
graph12_forecast_color <- "#FFFFFF"
graph12_pi_alpha_80 <- 0.30
graph12_pi_alpha_95 <- 0.15
graph12_boundary <- min(graph12_target_dates)
stopifnot(min(graph12_forecast_line$date) == graph12_boundary,
          min(graph12_forecasts$date) == graph12_boundary)

graph12_xlim <- c(min(graph12_history_plot$date) - 12, max(graph12_target_dates) + 12)
graph12_xbreaks <- c(seq.Date(min(graph12_history_plot$date), max(graph12_target_dates), by = "6 months"),
                     max(graph12_target_dates))
graph12_xbreaks <- sort(unique(graph12_xbreaks))
graph12_xlabels <- paste(toupper(month.abb[as.integer(format(graph12_xbreaks, "%m"))]),
                         format(graph12_xbreaks, "%Y"))

stopifnot(
  identical(lengths(graph12_page_groups), c(2L, 1L, 2L)),
  !anyDuplicated(unlist(graph12_page_groups)),
  setequal(unlist(graph12_page_groups), series_names)
)

graph12_text <- function(label, top, size, family = FONT$body,
                         color = COLORS[["secondary"]], face = "plain",
                         x = grid::unit(15, "pt"), hjust = 0) {
  if (!grid::is.unit(x)) x <- grid::unit(x, "npc")
  
  grid::textGrob(
    label, x = x, y = grid::unit(1, "npc") - grid::unit(top, "pt"),
    hjust = hjust, vjust = 1,
    gp = grid::gpar(fontfamily = family, fontsize = size, fontface = face,
                    col = color, lineheight = 1.05)
  )
}

graph12_rule <- function(top) {
  y <- grid::unit(1, "npc") - grid::unit(top, "pt")
  grid::segmentsGrob(
    x0 = grid::unit(15, "pt"), x1 = grid::unit(1, "npc") - grid::unit(15, "pt"),
    y0 = y, y1 = y, gp = grid::gpar(col = COLORS[["grid"]], lwd = 0.8)
  )
}

graph12_wrap <- function(grob) {
  patchwork::wrap_elements(full = grob, clip = FALSE) +
    theme_void() +
    theme(plot.background = element_rect(fill = COLORS[["background"]], color = NA),
          plot.margin = margin(0, 0, 0, 0))
}

# 22. Construct the editorial header, legend and footer

create_graph12_header <- function(page_index) {
  graph12_wrap(grid::grobTree(
    graph12_text("12 / HISTORICAL TREND FORECASTING", 3, 9.2, FONT$mono),
    graph12_text(sprintf("%02d / %02d", page_index, graph12_page_count), 3, 9.2, FONT$mono,
                 x = grid::unit(1, "npc") - grid::unit(15, "pt"), hjust = 1),
    graph12_text("Can we predict the trend?", 20, 29, FONT$heading, COLORS[["text"]], "bold"),
    graph12_text("A twelve-month trend forecast tested against sequential STL estimates | DEC 2025 - NOV 2026",
                 61, 10.2),
    graph12_rule(80)
  ))
}

graph12_legend_line <- function(x, color, lty = "solid") {
  grid::segmentsGrob(x0 = x, x1 = x + 0.045, y0 = 0.5, y1 = 0.5,
                     gp = grid::gpar(col = color, lwd = 2, lty = lty, lineend = "round"))
}

graph12_legend <- graph12_wrap(grid::grobTree(
  graph12_legend_line(0.035, COLORS[["secondary"]]),
  graph12_text("Sequential STL estimate", 8, 9.0, x = 0.095),
  graph12_legend_line(0.285, graph12_forecast_color, "dashed"),
  graph12_text("Trend forecast", 8, 9.0, x = 0.345),
  grid::rectGrob(x = 0.565, y = 0.5, width = 0.035, height = 0.36,
                 gp = grid::gpar(fill = grDevices::adjustcolor(COLORS[["secondary"]], alpha.f = 0.40), col = NA)),
  graph12_text("80% PI", 8, 9.0, x = 0.595),
  grid::rectGrob(x = 0.715, y = 0.5, width = 0.035, height = 0.36,
                 gp = grid::gpar(fill = grDevices::adjustcolor(COLORS[["secondary"]], alpha.f = graph12_pi_alpha_95), col = NA)),
  graph12_text("95% PI", 8, 9.0, x = 0.745),
  grid::rectGrob(x = 0.865, y = 0.5, width = 0.035, height = 0.36,
                 gp = grid::gpar(fill = COLORS[["panel"]], col = COLORS[["grid"]])),
  graph12_text("Holdout", 8, 9.0, x = 0.895)
))

create_graph12_footer <- function(page_index) {
  right <- grid::unit(0.53, "npc")
  graph12_wrap(grid::grobTree(
    graph12_rule(0),
    graph12_text("DATA SOURCE", 8, 8.2, FONT$heading, COLORS[["text"]], "bold"),
    graph12_text("Google Trends | Ukraine | JAN 2014 - NOV 2026", 20, 8.0),
    graph12_text("History shown: DEC 2023 - NOV 2025 | Holdout: DEC 2025 - NOV 2026", 31, 8.0),
    graph12_text("Sequential robust STL | 36-month model window | Fixed origin", 42, 8.0),
    graph12_text("Models inherited from Graph 10 | Refit on STL trend", 53, 8.0),
    graph12_text("Forecast and PI start at the first holdout month", 64, 8.0),
    graph12_text("EDUCATION IN TIMES OF UNCERTAINTY  /  12", 75, 7.2, FONT$mono, COLORS[["muted"]]),
    graph12_text("HOW TO READ", 8, 8.2, FONT$heading, COLORS[["text"]], "bold", x = right),
    graph12_text("Endpoint STL estimates | Index units | Independent y-scales", 20, 8.0, x = right),
    graph12_text("Solid color: sequential STL estimates | White dash: forecast", 31, 8.0, x = right),
    graph12_text("MAE / Flat MAE: holdout errors | Skill vs Flat Trend", 42, 8.0, x = right),
    graph12_text("PI80 / PI95: coverage out of 12 | NOV FC/ACT: final levels", 53, 8.0, x = right),
    graph12_text("Model-based PI | Visual clipping only; coverage uses full PI", 64, 8.0, x = right),
    graph12_text(sprintf("PAGE %d OF %d", page_index, graph12_page_count), 75, 7.2, FONT$mono,
                 COLORS[["muted"]], x = right)
  ))
}

# 23. Create individual trend forecast evaluation panels

create_graph12_panel <- function(series_id) {
  history <- graph12_history_plot %>% filter(series == series_id)
  actual <- graph12_actual_line %>% filter(series == series_id)
  predicted <- graph12_forecast_line %>% filter(series == series_id)
  fc <- graph12_forecasts %>% filter(series == series_id)
  result <- graph12_summary %>% filter(series == series_id)
  accent <- series_palette[[series_id]]
  
  y_min <- min(0, history$trend, actual$trend, predicted$trend)
  y_max <- max(1, history$trend, actual$trend, predicted$trend, fc$upper95)
  y_breaks <- pretty(c(y_min, y_max), n = 4)
  y_breaks <- y_breaks[y_breaks >= y_min]
  y_lower <- min(y_min, y_breaks)
  y_upper <- max(y_max, y_breaks)
  fc <- fc %>% mutate(display_lower95 = pmax(y_lower, lower95),
                      display_lower80 = pmax(y_lower, lower80),
                      display_upper95 = pmax(y_lower, upper95),
                      display_upper80 = pmax(y_lower, upper80))
  
  panel_title <- sprintf("%02d / %s", match(series_id, series_names), toupper(series_labels[[series_id]]))
  skill_label <- if (!is.finite(result$forecast_skill)) {
    "N/A"
  } else if (abs(result$forecast_skill) < 0.05) {
    "0.0%"
  } else {
    sprintf("%+.1f%%", result$forecast_skill)
  }
  
  panel_subtitle <- sprintf(
    "%s  |  MAE %.2f  |  FLAT MAE %.2f  |  SKILL %s  |  PI80 %d/12  |  PI95 %d/12  |  NOV FC/ACT %.2f / %.2f",
    toupper(graph12_model_labels[[result$selected_model]]),
    result$test_MAE,
    result$flat_MAE,
    skill_label,
    result$covered80, result$covered95,
    result$final_predicted_trend,
    result$final_actual_trend
  )
  
  ggplot() +
    annotate("rect", xmin = graph12_boundary, xmax = graph12_xlim[2L],
             ymin = -Inf, ymax = Inf, fill = COLORS[["panel"]], alpha = 0.85) +
    geom_vline(xintercept = graph12_xbreaks, color = COLORS[["grid"]], linewidth = 0.28) +
    geom_hline(yintercept = y_breaks, color = COLORS[["grid"]], linewidth = 0.38) +
    geom_ribbon(data = fc, aes(date, ymin = display_lower95, ymax = display_upper95),
                fill = accent, alpha = graph12_pi_alpha_95, colour = NA) +
    geom_ribbon(data = fc, aes(date, ymin = display_lower80, ymax = display_upper80),
                fill = accent, alpha = graph12_pi_alpha_80, colour = NA) +
    geom_line(data = history, aes(date, trend), color = accent, linewidth = 0.95, lineend = "round") +
    geom_line(data = actual, aes(date, trend), color = accent, linewidth = 0.95, lineend = "round") +
    geom_line(data = predicted, aes(date, trend), color = graph12_forecast_color, linewidth = 0.92,
              linetype = "dashed", lineend = "round") +
    geom_vline(xintercept = graph12_boundary, color = COLORS[["secondary"]],
               linewidth = 0.45, linetype = "dotted") +
    scale_x_date(limits = graph12_xlim, breaks = graph12_xbreaks, labels = graph12_xlabels,
                 expand = expansion(mult = 0)) +
    scale_y_continuous(limits = c(y_lower, y_upper), breaks = y_breaks,
                       labels = scales::label_number(), expand = expansion(mult = c(0, 0.07))) +
    labs(title = panel_title, subtitle = panel_subtitle) +
    theme_research() +
    theme(
      panel.background = element_blank(), panel.border = element_blank(), panel.grid = element_blank(),
      plot.title = element_text(family = FONT$heading, face = "bold", size = 14.2,
                                color = accent, margin = margin(b = 3)),
      plot.subtitle = element_text(family = FONT$mono, size = 8.4, color = COLORS[["secondary"]],
                                   margin = margin(b = 7)),
      axis.text.y = element_text(family = FONT$mono, size = 9, color = COLORS[["secondary"]], margin = margin(r = 6)),
      axis.text.x = element_text(family = FONT$mono, size = 9, color = COLORS[["secondary"]], margin = margin(t = 5)),
      axis.title = element_blank(), axis.ticks = element_blank(), axis.line = element_blank(),
      legend.position = "none", plot.margin = margin(t = 7, r = 15, b = 10, l = 15)
    )
}

# 24. Assemble the three landscape A4 pages

graph12_panels <- setNames(lapply(series_names, create_graph12_panel), series_names)

create_graph12_page <- function(series_ids, page_index) {
  parts <- c(list(create_graph12_header(page_index), graph12_legend),
             unname(graph12_panels[series_ids]), list(create_graph12_footer(page_index)))
  
  patchwork::wrap_plots(
    parts, ncol = 1,
    heights = grid::unit(c(1.20, 0.44, rep(1, length(series_ids)), 1.27),
                         c("in", "in", rep("null", length(series_ids)), "in"))
  ) + patchwork::plot_annotation(
    theme = theme(plot.background = element_rect(fill = COLORS[["background"]], color = NA),
                  plot.margin = margin(10, 15, 10, 15))
  )
}

graph12_pages <- lapply(seq_along(graph12_page_groups), function(i) {
  create_graph12_page(graph12_page_groups[[i]], i)
})

graph12_page_1 <- graph12_pages[[1L]]
graph12_page_2 <- graph12_pages[[2L]]
graph12_page_3 <- graph12_pages[[3L]]
graph12_filenames <- sprintf("12_can_we_predict_the_trend_page_%d.png", seq_len(graph12_page_count))

# 25. Validate the final experiment and export analytical results

graph12_audit <- tibble(
  check = c("Sequential STL prefix checks", "Validation plan keys and dates",
            "Rolling test plan keys and dates", "Annual holdout excluded from inherited selection and rolling test",
            "Fixed training origin", "Complete annual forecasts", "Unique annual series-date keys",
            "Finite displayed trend levels", "Nested prediction intervals and coverage",
            "Models match Graph 10 horizon-12 configuration", "Three pages covering five pathways"),
  passed = c(all(graph12_prefix_checks$passed),
             graph12_check_plan(graph12_validation_predictions, graph12_validation_plan),
             graph12_check_plan(graph12_test_predictions, graph12_test_plan),
             max(c(graph12_validation_targets, graph12_test_targets)) < min(graph12_annual_targets),
             all(graph12_forecasts$training_end_date == graph12_origin_date),
             nrow(graph12_forecasts) == 60L && all(is.finite(graph12_forecasts$predicted_trend)),
             !anyDuplicated(graph12_forecasts[c("series", "date")]),
             all(is.finite(graph12_display_values)),
             all(graph12_forecasts$lower95 <= graph12_forecasts$lower80 + 1e-8 &
                   graph12_forecasts$upper80 <= graph12_forecasts$upper95 + 1e-8 &
                   (!graph12_forecasts$inside80 | graph12_forecasts$inside95)),
             all(graph12_forecasts$selected_model == graph12_selected_models$selected_model[
               match(graph12_forecasts$series, graph12_selected_models$series)]),
             length(graph12_pages) == 3L && length(graph12_panels) == 5L)
)

stopifnot(all(graph12_audit$passed))

graph12_final_diagnostics <- graph12_forecasts %>% distinct(series, selected_model, fitted_method, fit_warning)
if (any(!is.na(graph12_final_diagnostics$fit_warning))) {
  warning("Annual trend fit produced warnings; see the exported diagnostics.")
}

graph12_export_tables <- list(
  experiment_periods = graph12_experiment_periods,
  sequential_trend = graph12_trend_data,
  trend_validation = graph12_trend_audit,
  validation_scores = graph12_validation_scores,
  selected_models = graph12_selected_models,
  test_scores = graph12_test_scores,
  trend_accuracy = graph12_accuracy,
  annual_trend_accuracy = graph12_summary,
  experiment_validation = graph12_audit,
  fit_diagnostics = graph12_fit_diagnostics,
  annual_fit_diagnostics = graph12_final_diagnostics
)

for (table_name in names(graph12_export_tables)) {
  write_csv(graph12_export_tables[[table_name]], file.path("outputs/tables", paste0("12_", table_name, ".csv")))
}

write_csv(graph12_forecasts, "outputs/forecasts/12_annual_trend_forecasts.csv")

saveRDS(
  list(
    experiment_id = "annual_trend_backtest_2026_v2_inherited_models",
    trend_series = graph12_trend_list,
    selected_models = graph12_selected_models,
    rolling_accuracy = graph12_accuracy,
    forecast_summary = graph12_summary,
    forecasts = graph12_forecasts,
    settings = list(
      horizon = graph12_horizon,
      annual_origin = graph12_annual_origin,
      annual_targets = graph12_annual_targets,
      validation_targets = graph12_validation_targets,
      rolling_test_targets = graph12_test_targets,
      training_window = graph12_training_window,
      history_length = graph12_history_length,
      frequency = graph12_frequency,
      interval_levels = graph12_levels,
      model_source = "Graph 10 horizon-12 selection; refit on endpoint STL series",
      model_settings = graph12_config$model_settings,
      min_stl_history = graph12_min_stl_history,
      seasonal_window = graph12_seasonal_window,
      trend_window = graph12_trend_window,
      low_pass_window = graph12_low_pass_window,
      robust = TRUE,
      package_version = as.character(packageVersion("forecast"))
    )
  ),
  "data/processed/12_trend_forecast_results.rds"
)

# 26. Save all three A4 visualizations and print the final report

for (i in seq_along(graph12_pages)) {
  save_research_plot(plot = graph12_pages[[i]], filename = graph12_filenames[i],
                     width = graph12_width, height = graph12_height, dpi = graph12_dpi)
}

for (page in graph12_pages) print(page)

cat("\n=== GRAPH 12: FINAL EXPERIMENT AUDIT ===\n")
print(graph12_audit, n = Inf, width = Inf)
print(graph12_experiment_periods, n = Inf, width = Inf)
print(graph12_summary %>% mutate(across(where(is.numeric), ~ round(.x, 4))), width = Inf)
cat("\nForecast origin:", format(graph12_origin_date, "%Y-%m"), "\n")
cat("Holdout:", format(min(graph12_target_dates), "%Y-%m"), "-", format(max(graph12_target_dates), "%Y-%m"), "\n")
cat("Annual forecast values:", nrow(graph12_forecasts), "\n")
cat("Selected models outperforming Flat Trend:", sum(graph12_summary$beats_flat), "of 5\n")
cat("Visualizations:\n", paste(file.path("outputs/figures", graph12_filenames), collapse = "\n"), "\n")
