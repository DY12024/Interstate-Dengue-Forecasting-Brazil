####################################################
library(sf)
library(readxl)
library(readr)
library(dplyr)
library(ggplot2)
library(patchwork)
library(grid)

# ==================== 1.  ====================
shp_file <- "ne_10m_admin_1_states_provinces/ne_10m_admin_1_states_provinces.shp"
suit_file <- "mosquito_relative_suitability_three_models_2020_2025.csv"
case_file <- "all_cases_month_2020_2025.xlsx"
pop_file <- "Brazil_population_month.xlsx"
flow_dir <- "flow_matrices"

forecast_dir <- "Forecast_2026/Input_pressure_risk_2026"
out_dir <- "RF_maps"

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

MAP_STATE_SIZE    <- 8  #
PANEL_LABEL_SIZE  <- 36   # 
LEGEND_TICK_SIZE  <- 30   # 
LEGEND_TITLE_SIZE <- 30   #
FIG_WIDTH  <- 26          # 
FIG_HEIGHT <- 36          # 
DPI <- 400

FONT <- "Times New Roman"

state_name <- c(
  AC="Acre", AL="Alagoas", AM="Amazonas", AP="Amapá",
  BA="Bahia", CE="Ceará", DF="Distrito Federal",
  ES="Espírito Santo", GO="Goiás", MA="Maranhão",
  MG="Minas Gerais", MS="Mato Grosso do Sul",
  MT="Mato Grosso", PA="Pará", PB="Paraíba",
  PE="Pernambuco", PI="Piauí", PR="Paraná",
  RJ="Rio de Janeiro", RN="Rio Grande do Norte",
  RO="Rondônia", RR="Roraima", RS="Rio Grande do Sul",
  SC="Santa Catarina", SE="Sergipe",
  SP="São Paulo", TO="Tocantins"
)

uf <- names(state_name)
state_full <- unname(state_name)


normalize_name <- function(x) {
  gsub(
    "[^a-z]", "",
    tolower(iconv(as.character(x), to = "ASCII//TRANSLIT"))
  )
}

months <- format(
  seq(as.Date("2020-01-01"), as.Date("2025-12-01"), by = "month"),
  "%Y-%m"
)

risk_months <- months[
  substr(months, 1, 4) %in% c("2024", "2025")
]

# ==================== 2.  ====================
br <- st_read(shp_file, quiet = TRUE) |>
  filter(admin == "Brazil") |>
  st_transform(5880) |>
  st_make_valid()

br$uf <- NA_character_

if ("postal" %in% names(br)) {
  code <- toupper(trimws(as.character(br$postal)))
  br$uf[code %in% uf] <- code[code %in% uf]
}

if ("iso_3166_2" %in% names(br)) {
  code <- sub(
    "^BR-", "",
    toupper(trimws(as.character(br$iso_3166_2)))
  )
  
  use <- is.na(br$uf) & code %in% uf
  br$uf[use] <- code[use]
}

use <- is.na(br$uf)

br$uf[use] <- uf[
  match(
    normalize_name(br$name[use]),
    normalize_name(state_full)
  )
]

stopifnot(
  !anyNA(br$uf),
  setequal(br$uf, uf)
)


br <- br |>
  select(uf) |>
  group_by(uf) |>
  summarise(.groups = "drop")

label_points <- st_point_on_surface(br)

# ==================== 3.  ====================
suit <- read_csv(suit_file, show_col_types = FALSE) |>
  transmute(
    state,
    month = substr(as.character(month), 1, 7),
    value = relative_suitability_RF
  )

suit$uf <- uf[
  match(
    normalize_name(suit$state),
    normalize_name(state_full)
  )
]

use <- toupper(trimws(suit$state)) %in% uf
suit$uf[use] <- toupper(trimws(suit$state[use]))

suit <- suit |>
  filter(month %in% risk_months)

stopifnot(
  nrow(suit) == 24 * 27,
  !anyNA(suit$uf),
  !anyDuplicated(paste(suit$uf, suit$month)),
  all(is.finite(suit$value)),
  all(suit$value >= 0)
)

cases_raw <- read_excel(case_file)
pop_raw <- read_excel(pop_file)

stopifnot(
  ncol(cases_raw) == 73,
  ncol(pop_raw) == 73
)

names(cases_raw) <- c("state", months)
names(pop_raw) <- c("state", months)

case_rows <- match(
  normalize_name(state_full),
  normalize_name(cases_raw$state)
)

pop_rows <- match(
  normalize_name(state_full),
  normalize_name(pop_raw$state)
)

stopifnot(
  !anyNA(case_rows),
  !anyNA(pop_rows)
)

cases <- as.matrix(
  cases_raw[case_rows, risk_months]
)

population <- as.matrix(
  pop_raw[pop_rows, risk_months]
)

storage.mode(cases) <- "numeric"
storage.mode(population) <- "numeric"

stopifnot(
  all(is.finite(cases)),
  all(cases >= 0),
  all(is.finite(population)),
  all(population > 0)
)

monthly_risk <- matrix(
  NA_real_,
  nrow = 24,
  ncol = 27
)

suit_key <- paste(suit$uf, suit$month)

for (t in seq_along(risk_months)) {
  month <- risk_months[t]
  
  flow <- read_excel(
    file.path(
      flow_dir,
      paste0(gsub("-", "_", month), ".xlsx")
    )
  )
  
  row_index <- match(
    uf,
    toupper(trimws(as.character(flow[[1]])))
  )
  
  col_index <- match(
    uf,
    toupper(trimws(names(flow)))
  )
  
  stopifnot(
    !anyNA(row_index),
    !anyNA(col_index)
  )
  
  flow_matrix <- as.matrix(
    flow[row_index, col_index]
  )
  
  storage.mode(flow_matrix) <- "numeric"
  diag(flow_matrix) <- 0
  
  stopifnot(
    all(is.finite(flow_matrix)),
    all(flow_matrix >= 0)
  )
  
  
  source_fraction <- cases[, t] / population[, t]
  
  imported <- as.numeric(
    crossprod(source_fraction, flow_matrix)
  )
  
  suit_index <- match(
    paste(uf, month),
    suit_key
  )
  
  stopifnot(!anyNA(suit_index))
  
  monthly_risk[t, ] <- imported * suit$value[suit_index]
}

historical_monthly <- data.frame(
  uf = rep(uf, times = 24),
  state = rep(state_full, times = 24),
  month = rep(risk_months, each = 27),
  risk = as.vector(t(monthly_risk))
)


historical_annual <- historical_monthly |>
  mutate(year = substr(month, 1, 4)) |>
  group_by(uf, state, year) |>
  summarise(
    value = sum(risk),
    .groups = "drop"
  )

write_csv(
  historical_monthly,
  file.path(out_dir, "monthly_risk_2024_2025.csv")
)

write_csv(
  historical_annual,
  file.path(out_dir, "annual_risk_2024_2025.csv")
)

# ==================== 4.  ====================
modes <- c(
  "adaptive_f2",
  "adaptive_f4",
  "dynamic_f2",
  "dynamic_f4"
)

panel_data <- list(
  filter(historical_annual, year == "2024") |>
    select(uf, value),
  
  filter(historical_annual, year == "2025") |>
    select(uf, value)
)

for (mode in modes) {
  file <- file.path(
    forecast_dir,
    mode,
    "annual_risk_2026.csv"
  )
  
  dat <- read_csv(file, show_col_types = FALSE)
  
  
  value_col <- intersect(
    c("risk_mean", "value"),
    names(dat)
  )
  
  if (length(value_col) == 0) {
    stop(file, "：缺少risk_mean或value列")
  }
  
  if ("year" %in% names(dat)) {
    dat <- filter(dat, as.character(year) == "2026")
  }
  
  if ("uf" %in% names(dat)) {
    code <- toupper(trimws(as.character(dat$uf)))
  } else {
    stopifnot("state" %in% names(dat))
    
    code <- uf[
      match(
        normalize_name(dat$state),
        normalize_name(state_full)
      )
    ]
    
    use <- toupper(trimws(dat$state)) %in% uf
    code[use] <- toupper(trimws(dat$state[use]))
  }
  
  values <- data.frame(
    uf = code,
    value = dat[[value_col[1]]]
  )
  
  stopifnot(
    nrow(values) == 27,
    !anyDuplicated(values$uf),
    setequal(values$uf, uf),
    all(is.finite(values$value)),
    all(values$value >= 0)
  )
  
  panel_data[[length(panel_data) + 1]] <- values
}

# ==================== 5.  ====================
shared_max <- max(
  bind_rows(panel_data[2:6])$value
)

if (shared_max == 0) shared_max <- 1

shared_breaks <- pretty(
  c(0, shared_max),
  n = 4
)

shared_breaks <- shared_breaks[
  shared_breaks >= 0 &
    shared_breaks <= shared_max
]

# ==================== 6.  ====================
plots <- vector("list", 6)

for (i in seq_along(panel_data)) {
  map_data <- left_join(
    br,
    panel_data[[i]],
    by = "uf"
  )
  
  if (i == 1) {
    risk_max <- max(panel_data[[i]]$value)
    
    if (risk_max == 0) risk_max <- 1
    
    bar_breaks <- pretty(
      c(0, risk_max),
      n = 4
    )
    
    bar_breaks <- bar_breaks[
      bar_breaks >= 0 &
        bar_breaks <= risk_max
    ]
  } else {
    risk_max <- shared_max
    bar_breaks <- shared_breaks
  }
  
  plots[[i]] <- ggplot(map_data) +
    geom_sf(
      aes(fill = value),
      color = "grey40",
      linewidth = 0.25
    ) +
    geom_sf_text(
      data = label_points,
      aes(label = uf),
      family = FONT,
      size = MAP_STATE_SIZE,
      color = "black"
    ) +
    
      coord_sf(
      datum = NA,
      expand = FALSE
    ) +
    
    scale_fill_gradientn(
      name = "Annual relative risk index",
      colours = c(
        "#FFF7BC",
        "#FECC5C",
        "#FD8D3C",
        "#F03B20",
        "#BD0026"
      ),
      limits = c(0, risk_max),
      breaks = bar_breaks,
      guide = guide_colorbar(
        direction = "horizontal",
        barwidth = unit(130, "mm"),
        barheight = unit(8, "mm"),
        title.position = "top",
        title.hjust = 0.5
      )
    ) +
    
    labs(
      tag = paste0("(", letters[i], ")")
    ) +
    
    theme_minimal(
      base_size = 18,
      base_family = FONT
    ) +
    
    theme(
      panel.background = element_rect(
        fill = "white",
        color = NA
      ),
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      panel.grid = element_line(
        color = "grey94",
        linewidth = 0.2
      ),
      
      axis.text = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank(),
      plot.title = element_blank(),
      
      plot.tag = element_text(
        size = PANEL_LABEL_SIZE,
        face = "bold",
        family = FONT,
        color = "black"
      ),
      plot.tag.position = "topleft",
      
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box.just = "center",
      
      legend.title = element_text(
        size = LEGEND_TITLE_SIZE,
        color = "black"
      ),
      legend.text = element_text(
        size = LEGEND_TICK_SIZE,
        color = "black"
      ),
      legend.margin = margin(
        t = 5,
        b = 5
      ),
      
      plot.margin = margin(
        t = 10,
        r = 10,
        b = 15,
        l = 10
      )
    )
}

risk_figure <- wrap_plots(
  plots,
  ncol = 2,
  guides = "keep"
)

# ==================== 7.  ====================
ggsave(
  file.path(
    out_dir,
    "RF_annual_risk_2024_2025_2026_six_maps.png"
  ),
  risk_figure,
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  units = "in",
  dpi = DPI,
  bg = "white"
)

ggsave(
  file.path(
    out_dir,
    "RF_annual_risk_2024_2025_2026_six_maps.pdf"
  ),
  risk_figure,
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  units = "in",
  device = cairo_pdf,
  bg = "white"
)

print(risk_figure)
