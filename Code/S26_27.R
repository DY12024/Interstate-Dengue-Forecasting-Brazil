######################################

library(sf)
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(grid)

# ==================== 1.  ====================
root <- "Forecast_2026"
input_dir <- file.path(root, "Input_pressure_risk_2026")
suit_file <- file.path(root, "mosquito_relative_suitability_RF_2026.csv")
shp_file <- "ne_10m_admin_1_states_provinces/ne_10m_admin_1_states_provinces.shp"

modes <- c("adaptive_f2", "adaptive_f4", "dynamic_f2", "dynamic_f4")
mode_titles <- c(
  adaptive_f2 = "Adaptive - 2 features",
  adaptive_f4 = "Adaptive - 4 features",
  dynamic_f2 = "Dynamic - 2 features",
  dynamic_f4 = "Dynamic - 4 features"
)

MAP_STATE_SIZE <- 6.0
MAP_TITLE_SIZE <- 30
PANEL_LABEL_SIZE <- 30
LEGEND_TICK_SIZE <- 26
LEGEND_TITLE_SIZE <- 28

state_name <- c(
  AC="Acre", AL="Alagoas", AM="Amazonas", AP="Amapá",
  BA="Bahia", CE="Ceará", DF="Distrito Federal",
  ES="Espírito Santo", GO="Goiás", MA="Maranhão",
  MG="Minas Gerais", MS="Mato Grosso do Sul",
  MT="Mato Grosso", PA="Pará", PB="Paraíba",
  PE="Pernambuco", PI="Piauí", PR="Paraná",
  RJ="Rio de Janeiro", RN="Rio Grande do Norte",
  RO="Rondônia", RR="Roraima", RS="Rio Grande do Sul",
  SC="Santa Catarina", SE="Sergipe", SP="São Paulo", TO="Tocantins"
)
uf <- names(state_name)
state_full <- unname(state_name)

# ==================== 2.  ====================
suit <- read_csv(suit_file, show_col_types = FALSE) |>
  transmute(
    uf = if_else(trimws(state) %in% uf, trimws(state),
                 uf[match(trimws(state), state_full)]),
    month = substr(as.character(month), 1, 7),
    relative_suitability_RF
  )

# ==================== 3.  ====================
annual_list <- list()

for (mode in modes) {
  mode_dir <- file.path(input_dir, mode)

  pressure_mean <- read_csv(
    file.path(mode_dir, "input_pressure_2026_mean.csv"),
    show_col_types = FALSE
  )
  pressure_std <- read_csv(
    file.path(mode_dir, "input_pressure_2026_std.csv"),
    show_col_types = FALSE
  )
  names(pressure_mean)[1] <- "state"
  names(pressure_std)[1] <- "state"

  pressure_mean <- pressure_mean |>
    pivot_longer(-state, names_to = "month", values_to = "input_pressure_mean")
  pressure_std <- pressure_std |>
    pivot_longer(-state, names_to = "month", values_to = "input_pressure_std")

  monthly_risk <- left_join(pressure_mean, pressure_std, by = c("state", "month")) |>
    mutate(
      uf = if_else(trimws(state) %in% uf, trimws(state),
                   uf[match(trimws(state), state_full)])
    ) |>
    select(-state) |>
    left_join(suit, by = c("uf", "month")) |>
    mutate(
      state = unname(state_name[uf]),
      risk_mean = input_pressure_mean * relative_suitability_RF,
      risk_std = input_pressure_std * relative_suitability_RF
    ) |>
    select(uf, state, month, input_pressure_mean, input_pressure_std,
           relative_suitability_RF, risk_mean, risk_std) |>
    arrange(match(uf, names(state_name)), month)

  stopifnot(nrow(monthly_risk) == 27 * 12,
            all(is.finite(monthly_risk$risk_mean)),
            all(is.finite(monthly_risk$risk_std)))

  annual_risk <- monthly_risk |>
    group_by(uf, state) |>
    summarise(year = 2026, risk_mean = sum(risk_mean), .groups = "drop") |>
    arrange(match(uf, names(state_name)))

  write_csv(monthly_risk, file.path(mode_dir, "monthly_risk_2026.csv"))
  write_csv(annual_risk, file.path(mode_dir, "annual_risk_2026.csv"))
  annual_list[[mode]] <- annual_risk
}

annual_all <- bind_rows(annual_list, .id = "mode")
risk_max <- max(annual_all$risk_mean)

# ==================== 4.  ====================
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
  code <- sub("^BR-", "", toupper(as.character(br$iso_3166_2)))
  use <- is.na(br$uf) & code %in% uf
  br$uf[use] <- code[use]
}

map_names <- gsub("[^a-z]", "", tolower(iconv(br$name, to = "ASCII//TRANSLIT")))
full_names <- gsub("[^a-z]", "", tolower(iconv(state_full, to = "ASCII//TRANSLIT")))
use <- is.na(br$uf)
br$uf[use] <- uf[match(map_names[use], full_names)]
stopifnot(!anyNA(br$uf), all(uf %in% br$uf))

# ==================== 5.  ====================
plots <- list()
for (mode in modes) {
  map_data <- left_join(br, annual_list[[mode]], by = "uf")

  p <- ggplot(map_data) +
    geom_sf(aes(fill = risk_mean), color = "grey40", linewidth = 0.25) +
    geom_sf_text(
      data = st_point_on_surface(map_data), aes(label = uf),
      family = "Times New Roman", size = MAP_STATE_SIZE, color = "black"
    ) +
    coord_sf(datum = NA) +
    scale_fill_gradientn(
      name = "Annual relative\nrisk index",
      colours = c("#FFF7BC", "#FECC5C", "#FD8D3C", "#F03B20", "#BD0026"),
      limits = c(0, risk_max),
      guide = guide_colorbar(
        barwidth = unit(8, "mm"), barheight = unit(105, "mm"),
        title.position = "top"
      )
    ) +
    labs(title = unname(mode_titles[mode])) +
    theme_minimal(base_size = 18, base_family = "Times New Roman") +
    theme(
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      panel.grid = element_line(color = "grey94", linewidth = 0.2),
      axis.text = element_blank(), axis.title = element_blank(),
      axis.ticks = element_blank(),
      plot.title = element_text(size = MAP_TITLE_SIZE, hjust = 0.5),
      legend.position = "right",
      legend.title = element_text(size = LEGEND_TITLE_SIZE, color = "black"),
      legend.text = element_text(size = LEGEND_TICK_SIZE, color = "black")
    )

  plots[[mode]] <- p
  ggsave(
    file.path(input_dir, mode, "annual_risk_map_2026.png"),
    p, width = 11, height = 10, dpi = 400, bg = "white"
  )
}

# ==================== 6.  ====================
risk_figure <- wrap_plots(plots, ncol = 2, guides = "collect") +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(
    legend.position = "right",
    plot.tag = element_text(size = PANEL_LABEL_SIZE, face = "bold",
                            family = "Times New Roman"),
    plot.tag.position = c(0, 1)
  )

ggsave(
  file.path(input_dir, "annual_risk_2026_four_modes.png"),
  risk_figure, width = 22, height = 20, dpi = 400, bg = "white"
)
print(risk_figure)



########################################################
library(sf)
library(readr)
library(dplyr)
library(ggplot2)
library(patchwork)
library(grid)

# ==================== 1.  ====================
root <- "Forecast_2026"
risk_dir <- file.path(root, "Input_pressure_risk_2026")
shp_file <- "ne_10m_admin_1_states_provinces/ne_10m_admin_1_states_provinces.shp"

HEAT_TICK_SIZE <- 24
AXIS_TITLE_SIZE <- 30
MAP_STATE_SIZE <- 6
MAP_TITLE_SIZE <- 30
PANEL_LABEL_SIZE <- 30
LEGEND_TICK_SIZE <- 26
LEGEND_TITLE_SIZE <- 28

state_name <- c(
  AC="Acre", AL="Alagoas", AM="Amazonas", AP="Amapá",
  BA="Bahia", CE="Ceará", DF="Distrito Federal",
  ES="Espírito Santo", GO="Goiás", MA="Maranhão",
  MG="Minas Gerais", MS="Mato Grosso do Sul",
  MT="Mato Grosso", PA="Pará", PB="Paraíba",
  PE="Pernambuco", PI="Piauí", PR="Paraná",
  RJ="Rio de Janeiro", RN="Rio Grande do Norte",
  RO="Rondônia", RR="Roraima", RS="Rio Grande do Sul",
  SC="Santa Catarina", SE="Sergipe", SP="São Paulo", TO="Tocantins"
)
uf <- names(state_name)
state_full <- unname(state_name)

common_theme <- theme(
  plot.background = element_rect(fill = "white", color = NA),
  legend.position = "right",
  legend.title = element_text(size = LEGEND_TITLE_SIZE, color = "black"),
  legend.text = element_text(size = LEGEND_TICK_SIZE, color = "black"),
  plot.tag = element_text(size = PANEL_LABEL_SIZE, face = "bold",
                          family = "Times New Roman"),
  plot.tag.position = c(0, 1),
  plot.margin = margin(15, 15, 15, 15)
)

# ==================== 2.  ====================
dat <- read_csv(
  file.path(root, "mosquito_relative_suitability_RF_2026.csv"),
  show_col_types = FALSE
)

dat$uf <- uf[match(trimws(dat$state), state_full)]
state_order <- dat |>
  group_by(uf) |>
  summarise(value = mean(relative_suitability_RF), .groups = "drop") |>
  arrange(desc(value)) |>
  pull(uf)

dat$uf <- factor(dat$uf, levels = state_order)
dat$month <- factor(
  substr(as.character(dat$month), 6, 7),
  levels = rev(sprintf("%02d", 1:12))
)

p_heat <- ggplot(dat, aes(x = uf, y = month, fill = relative_suitability_RF)) +
  geom_tile(color = "white", linewidth = 0.3) +
  scale_fill_gradientn(
    name = "Relative\nsuitability",
    colours = c("#EDF8E9", "#C7E9C0", "#74C476", "#31A354", "#006D2C"),
    limits = c(0, max(dat$relative_suitability_RF)),
    guide = guide_colorbar(
      barwidth = unit(8, "mm"), barheight = unit(65, "mm"),
      title.position = "top"
    )
  ) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(x = "State", y = "Month", tag = "(a)") +
  theme_minimal(base_size = 18, base_family = "Times New Roman") +
  common_theme +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(size = HEAT_TICK_SIZE, color = "black"),
    axis.title = element_text(size = AXIS_TITLE_SIZE, color = "black")
  )

# ==================== 3. ====================
modes <- c("adaptive_f2", "adaptive_f4", "dynamic_f2", "dynamic_f4")
mode_titles <- c(
  "Adaptive - 2 features", "Adaptive - 4 features",
  "Dynamic - 2 features", "Dynamic - 4 features"
)
annual_list <- list()
for (mode in modes) {
  annual_list[[mode]] <- read_csv(
    file.path(risk_dir, mode, "annual_risk_2026.csv"),
    show_col_types = FALSE
  )
}
risk_max <- max(bind_rows(annual_list)$risk_mean)

# ==================== 4.  ====================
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
  code <- sub("^BR-", "", toupper(as.character(br$iso_3166_2)))
  use <- is.na(br$uf) & code %in% uf
  br$uf[use] <- code[use]
}
map_names <- gsub("[^a-z]", "", tolower(iconv(br$name, to = "ASCII//TRANSLIT")))
full_names <- gsub("[^a-z]", "", tolower(iconv(state_full, to = "ASCII//TRANSLIT")))
use <- is.na(br$uf)
br$uf[use] <- uf[match(map_names[use], full_names)]

# ==================== 5.  ====================
plots <- list()
for (k in seq_along(modes)) {
  map_data <- left_join(br, annual_list[[modes[k]]], by = "uf")
  
  plots[[k]] <- ggplot(map_data) +
    geom_sf(aes(fill = risk_mean), color = "grey40", linewidth = 0.25) +
    geom_sf_text(
      data = st_point_on_surface(map_data), aes(label = uf),
      family = "Times New Roman", size = MAP_STATE_SIZE, color = "black"
    ) +
    coord_sf(datum = NA) +
    scale_fill_gradientn(
      name = "Annual relative\nrisk index",
      colours = c("#FFF7BC", "#FECC5C", "#FD8D3C", "#F03B20", "#BD0026"),
      limits = c(0, risk_max),
      guide = guide_colorbar(
        barwidth = unit(8, "mm"), barheight = unit(105, "mm"),
        title.position = "top"
      )
    ) +
    labs(title = mode_titles[k], tag = paste0("(", letters[k + 1], ")")) +
    theme_minimal(base_size = 18, base_family = "Times New Roman") +
    common_theme +
    theme(
      panel.grid = element_blank(),
      axis.text = element_blank(), axis.title = element_blank(),
      axis.ticks = element_blank(),
      plot.title = element_text(size = MAP_TITLE_SIZE, hjust = 0.5)
    )
}

# ==================== 6.  ====================
risk_grid <- wrap_plots(plots, ncol = 2, guides = "collect") &
  theme(legend.position = "right")

figure <- (p_heat / risk_grid) +
  plot_layout(heights = c(0.85, 2), guides = "keep")

ggsave(
  file.path(root, "RF_suitability_and_annual_risk_2026.png"),
  figure, width = 22, height = 24, dpi = 400, bg = "white"
)
print(figure)



####################################################################
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(grid)

# ==================== 1.  ====================
root <- "Forecast_2026"
data_dir <- file.path(root, "Input_pressure_risk_2026")
save_dir <- file.path(data_dir, "plots")
dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)

modes <- c("adaptive_f2", "adaptive_f4", "dynamic_f2", "dynamic_f4")
seeds <- c(3, 7, 11, 13, 15)
graphs <- c("adaptive", "dynamic")  
graph_names <- c(adaptive = "Adaptive", dynamic = "Dynamic")
colors <- c(adaptive = "#377EB8", dynamic = "#756BB1")

state_name <- c(
  AC="Acre", AL="Alagoas", AM="Amazonas", AP="Amapá",
  BA="Bahia", CE="Ceará", DF="Distrito Federal",
  ES="Espírito Santo", GO="Goiás", MA="Maranhão",
  MG="Minas Gerais", MS="Mato Grosso do Sul",
  MT="Mato Grosso", PA="Pará", PB="Paraíba",
  PE="Pernambuco", PI="Piauí", PR="Paraná",
  RJ="Rio de Janeiro", RN="Rio Grande do Norte",
  RO="Rondônia", RR="Roraima", RS="Rio Grande do Sul",
  SC="Santa Catarina", SE="Sergipe", SP="São Paulo", TO="Tocantins"
)
states <- names(state_name)

STATE_SIZE <- 24       
AXIS_LABEL_SIZE <- 30  
TICK_SIZE <- 20        
MODE_SIZE <- 6.5       
FIG_WIDTH <- 32     
FIG_HEIGHT <- 40      
DPI <- 250            

# ==================== 2.  ====================
suit <- read_csv(
  file.path(root, "mosquito_relative_suitability_RF_2026.csv"),
  show_col_types = FALSE
) |>
  transmute(
    uf = if_else(trimws(state) %in% states, trimws(state),
                 states[match(trimws(state), unname(state_name))]),
    month = substr(as.character(month), 1, 7),
    relative_suitability_RF
  )

# ==================== 3.  ====================
for (mode in modes) {
  for (seed in seeds) {
    seed_dir <- file.path(data_dir, mode, paste0("seed", seed))
    pressure <- read_csv(
      file.path(seed_dir, "input_pressure_2026.csv"),
      show_col_types = FALSE
    )
    
    names(pressure)[1] <- "state"
    monthly_risk <- pressure |>
      pivot_longer(-state, names_to = "month", values_to = "input_pressure") |>
      mutate(
        uf = if_else(trimws(state) %in% states, trimws(state),
                     states[match(trimws(state), unname(state_name))])
      ) |>
      select(-state) |>
      left_join(suit, by = c("uf", "month")) |>
      mutate(
        state = unname(state_name[uf]),
        risk = input_pressure * relative_suitability_RF
      ) |>
      select(uf, state, month, input_pressure, relative_suitability_RF, risk) |>
      arrange(match(uf, states), month)
    
    stopifnot(nrow(monthly_risk) == 27 * 12,
              all(is.finite(monthly_risk$risk)))
    write_csv(monthly_risk, file.path(seed_dir, "monthly_risk_2026.csv"))
  }
}

# ==================== 4.  ====================
risk_list <- list()
for (mode in modes) {
  for (seed in seeds) {
    risk_list[[paste(mode, seed)]] <- read_csv(
      file.path(data_dir, mode, paste0("seed", seed), "monthly_risk_2026.csv"),
      show_col_types = FALSE
    ) |>
      mutate(mode = mode, seed = seed)
  }
}
all_risk <- bind_rows(risk_list) |>
  mutate(month = factor(substr(as.character(month), 6, 7),
                        levels = sprintf("%02d", 1:12)))

# ==================== 5.  ====================
for (features in c(2, 4)) {
  state_plots <- list()
  
  for (i in seq_along(states)) {
    state_code <- states[i]
    col <- (i - 1) %% 4 + 1
    row <- (i - 1) %/% 4 + 1
    last_row <- (length(states) - col) %/% 4 + 1
    pair <- list()
    
    for (graph in graphs) {
      d <- all_risk |>
        filter(uf == state_code, mode == paste0(graph, "_f", features))
      
      y_range <- range(d$risk)
      y_pad <- max(diff(y_range) * 0.15, max(abs(y_range)) * 0.03, 1e-6)
      y_limits <- c(max(0, y_range[1] - y_pad), y_range[2] + y_pad)
      
      p <- ggplot(d, aes(x = month, y = risk)) +
        geom_boxplot(
          width = 0.58, outlier.shape = NA, coef = 1.5,
          fill = unname(colors[graph]), color = unname(colors[graph]),
          alpha = 0.25, linewidth = 0.5
        ) +
        annotate(
          "text", x = Inf, y = Inf, label = unname(graph_names[graph]),
          hjust = 1.05, vjust = 1.15, size = MODE_SIZE,
          family = "Times New Roman", fontface = "bold"
        ) +
        scale_x_discrete(drop = FALSE) +
        scale_y_continuous(n.breaks = 4, expand = expansion(mult = c(0, 0))) +
        coord_cartesian(ylim = y_limits) +
        labs(x = NULL, y = NULL) +
        theme_bw(base_size = 16, base_family = "Times New Roman") +
        theme(
          panel.grid.major.x = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(color = "grey92", linewidth = 0.2),
          axis.text = element_text(size = TICK_SIZE, color = "black"),
          axis.title = element_text(size = AXIS_LABEL_SIZE),
          plot.title = element_text(size = STATE_SIZE, face = "bold", hjust = 0.5),
          plot.margin = margin(5, 7, 5, 7)
        )
      
      if (graph == "adaptive") {
        p <- p + labs(title = state_code) +
          theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
      } else if (row == last_row) {
        p <- p + labs(x = "Month")
      }
      pair[[graph]] <- p
    }
    
    state_pair <- wrap_plots(pair, ncol = 1, heights = c(1, 1))
    y_label <- wrap_elements(
      full = textGrob(
        if (col == 1) "Monthly risk index" else "", rot = 90,
        gp = gpar(fontfamily = "Times New Roman", fontsize = AXIS_LABEL_SIZE)
      ),
      clip = FALSE
    )
    state_plots[[i]] <- wrap_plots(
      list(y_label, state_pair), nrow = 1, widths = c(0.08, 1)
    )
  }
  
  state_plots[[28]] <- plot_spacer()
  figure <- wrap_plots(state_plots, ncol = 4)
  
  ggsave(
    file.path(save_dir, paste0("f", features, "_monthly_risk_boxplots_2026.png")),
    figure, width = FIG_WIDTH, height = FIG_HEIGHT, dpi = DPI, bg = "white"
  )
  
   ggsave(
    filename = file.path(
      save_dir,
      paste0("f", features, "_monthly_risk_boxplots_2026.pdf")
    ),
    plot = figure,
    device = grDevices::cairo_pdf,
    width = FIG_WIDTH,
    height = FIG_HEIGHT,
    bg = "white"
  )
  print(figure)
}

