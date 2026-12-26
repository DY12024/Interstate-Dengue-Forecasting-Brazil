###########################################################
library(readr)
library(dplyr)
library(ggplot2)
library(patchwork)
library(grid)

# ==================== 1.  ====================
suit_file <- "mosquito_relative_suitability_three_models_2020_2025.csv"
forecast_file <- "Forecast_2026/mosquito_relative_suitability_RF_2026.csv"

out_dir <- "RF_maps"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)


ENLARGE <- 1.15

CANVAS_SCALE <- 1.6 * ENLARGE
FIG_WIDTH_CM <- 112.5 * CANVAS_SCALE
FIG_HEIGHT_CM <- 76 * CANVAS_SCALE

BOX_FONT_SCALE <- 1.6 * ENLARGE
RING_FONT_SCALE <- 1.3 * ENLARGE

FONT_MULT <- 2.25 * BOX_FONT_SCALE
RING_FONT_MULT <- 2.25 * 1.5 * RING_FONT_SCALE
FONT_FAMILY <- "serif"

BASE_PT <- 19 * FONT_MULT
STATE_X_PT <- 15 * FONT_MULT * 1.3
STATE_Y_PT <- 15 * FONT_MULT * 1.5
AXIS_PT <- 19 * FONT_MULT * 1.5

TAG_PT <- 25 * RING_FONT_MULT
REGION_MM <- 4.6 * RING_FONT_MULT
UF_MM <- 4.9 * RING_FONT_MULT
TIME_MM <- 3.8 * RING_FONT_MULT
LEGEND_TITLE_PT <- 19 * RING_FONT_MULT
LEGEND_TEXT_PT <- 17 * RING_FONT_MULT

REGION_GAP <- 0.38
OPEN_GAP <- 5.2
INNER_R <- 7.0
OUTER_R <- INNER_R + 12
START_RAD <- pi / 4

RING_WIDTH <- 0.36
RING_LEFT <- c(-0.025, 0.305, 0.635)

state_name <- c(
  AC = "Acre", AL = "Alagoas", AM = "Amazonas", AP = "Amapá",
  BA = "Bahia", CE = "Ceará", DF = "Distrito Federal",
  ES = "Espírito Santo", GO = "Goiás", MA = "Maranhão",
  MG = "Minas Gerais", MS = "Mato Grosso do Sul",
  MT = "Mato Grosso", PA = "Pará", PB = "Paraíba",
  PE = "Pernambuco", PI = "Piauí", PR = "Paraná",
  RJ = "Rio de Janeiro", RN = "Rio Grande do Norte",
  RO = "Rondônia", RR = "Roraima", RS = "Rio Grande do Sul",
  SC = "Santa Catarina", SE = "Sergipe",
  SP = "São Paulo", TO = "Tocantins"
)

region_members <- list(
  North = c("AC", "AP", "AM", "PA", "RO", "RR", "TO"),
  Northeast = c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE"),
  Southeast = c("ES", "MG", "RJ", "SP"),
  South = c("PR", "RS", "SC"),
  `Central-West` = c("DF", "GO", "MT", "MS")
)

suit_colours <- c(
  "#EDF8E9", "#C7E9C0", "#74C476", "#31A354", "#006D2C"
)

# ==================== 2.  ====================
months <- format(
  seq(as.Date("2020-01-01"), as.Date("2025-12-01"), by = "month"),
  "%Y-%m"
)

suit <- read_csv(suit_file, show_col_types = FALSE) |>
  transmute(
    state = trimws(as.character(state)),
    month = substr(as.character(month), 1, 7),
    value = as.numeric(relative_suitability_RF)
  ) |>
  filter(month %in% months)

overall <- suit |>
  group_by(state) |>
  summarise(overall_mean = mean(value), .groups = "drop")

seasonal <- suit |>
  mutate(calendar_month = as.integer(substr(month, 6, 7))) |>
  group_by(state, calendar_month) |>
  summarise(value = mean(value), .groups = "drop")

annual <- suit |>
  mutate(year = as.integer(substr(month, 1, 4))) |>
  group_by(state, year) |>
  summarise(value = mean(value), .groups = "drop")

forecast <- read_csv(forecast_file, show_col_types = FALSE) |>
  transmute(
    state = trimws(as.character(state)),
    month = substr(as.character(month), 1, 7),
    value = as.numeric(relative_suitability_RF)
  ) |>
  filter(substr(month, 1, 4) == "2026") |>
  mutate(calendar_month = as.integer(substr(month, 6, 7)))

colour_max <- max(
  seasonal$value, annual$value, overall$overall_mean
)

# ==================== 3. (a) ====================
state_key <- tibble(
  uf = names(state_name),
  state = unname(state_name)
) |>
  left_join(overall, by = "state") |>
  arrange(desc(overall_mean))

box_data <- suit |>
  left_join(state_key, by = "state") |>
  mutate(uf = factor(uf, levels = state_key$uf))

p_box <- ggplot(
  box_data,
  aes(x = uf, y = value, fill = overall_mean)
) +
  geom_boxplot(
    width = 0.67,
    linewidth = 0.75,
    outlier.size = 1.5,
    outlier.alpha = 0.65
  ) +
  scale_fill_gradientn(
    colours = suit_colours,
    limits = c(0, colour_max),
    guide = "none"
  ) +
  scale_y_continuous(
    breaks = seq(0, 0.8, 0.2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  coord_cartesian(ylim = c(0, 0.9)) +
  labs(
    x = "State",
    y = "Relative suitability",
    tag = "(a)"
  ) +
  theme_minimal(
    base_family = FONT_FAMILY,
    base_size = BASE_PT
  ) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(
      colour = "grey91", linewidth = 0.4
    ),
    axis.text.x = element_text(
      angle = 45, hjust = 1, vjust = 1,
      size = STATE_X_PT, colour = "black"
    ),
    axis.text.y = element_text(
      size = STATE_Y_PT, colour = "black"
    ),
    axis.title = element_text(
      size = AXIS_PT, colour = "black"
    ),
    axis.title.y = element_text(hjust = 0.5),
    
    
    plot.tag = element_text(
      size = TAG_PT,
      face = "bold",
      hjust = 0,
      vjust = 1
    ),
    plot.tag.position = c(0.015, 0.97),
    
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(40, 15, 0, 100, unit = "mm")
  )

# ==================== 4.  ====================
region_uf <- unlist(region_members, use.names = FALSE)

region_lookup <- setNames(
  rep(names(region_members), lengths(region_members)),
  region_uf
)

state_position <- state_key |>
  mutate(
    region = unname(region_lookup[uf]),
    region = factor(region, levels = names(region_members))
  ) |>
  arrange(region, desc(uf == "RR"), desc(overall_mean)) |>
  mutate(
    region_id = as.integer(region),
    angle_pos = row_number() + (region_id - 1L) * REGION_GAP
  )

angle_limits <- c(
  min(state_position$angle_pos) - 0.5 - OPEN_GAP / 2,
  max(state_position$angle_pos) + 0.5 + OPEN_GAP / 2
)

polar_angle <- function(x) {
  (
    START_RAD * 180 / pi +
      360 * (x - angle_limits[1]) / diff(angle_limits)
  ) %% 360
}

tangent_angle <- function(x) {
  a <- ((-polar_angle(x) + 180) %% 360) - 180
  ifelse(a > 90, a - 180, ifelse(a < -90, a + 180, a))
}

theta_deg <- polar_angle(state_position$angle_pos)
left_side <- theta_deg > 180 & theta_deg < 360

state_position$text_angle <- ifelse(
  left_side, 90 - theta_deg + 180, 90 - theta_deg
)
state_position$text_hjust <- ifelse(left_side, 1, 0)

region_centers <- state_position |>
  group_by(region) |>
  summarise(angle_pos = mean(angle_pos), .groups = "drop") |>
  mutate(
    radius = OUTER_R + 7.1,
    label = as.character(region),
    text_angle = tangent_angle(angle_pos)
  )

seasonal_plot <- seasonal |>
  left_join(
    select(state_position, state, angle_pos), by = "state"
  ) |>
  mutate(radius = INNER_R + calendar_month - 0.5)

annual_plot <- annual |>
  left_join(
    select(state_position, state, angle_pos), by = "state"
  ) |>
  mutate(radius = INNER_R + 2 * (year - 2020) + 1)

forecast_plot <- forecast |>
  left_join(
    select(state_position, state, angle_pos), by = "state"
  ) |>
  mutate(radius = INNER_R + calendar_month - 0.5)

rr_pos <- state_position$angle_pos[state_position$uf == "RR"]

label_angle <- function(radius, gap_on_arc) {
  rr_pos - 0.5 -
    gap_on_arc * diff(angle_limits) / (2 * pi * radius)
}

shown_months <- c(1L, 3L, 6L, 9L, 12L)

month_labels <- tibble(
  radius = INNER_R + shown_months - 0.5,
  label = sprintf("%02d", shown_months)
) |>
  mutate(
    angle_pos = label_angle(radius, 2.3),
    text_angle = tangent_angle(angle_pos)
  )

year_labels <- tibble(
  radius = INNER_R + 2 * (0:5) + 1,
  label = as.character(2020:2025)
) |>
  mutate(
    angle_pos = label_angle(radius, 3.5),
    text_angle = tangent_angle(angle_pos)
  )

# ==================== 5.  ====================
make_ring_plot <- function(
    values, ring_height, ring_labels, tag,
    legend_title = "Mean relative suitability"
) {
  ggplot(values, aes(x = angle_pos, y = radius, fill = value)) +
    geom_tile(
      width = 1, height = ring_height,
      colour = "white", linewidth = 0.27
    ) +
    geom_text(
      data = state_position,
      aes(
        x = angle_pos, y = OUTER_R + 0.9,
        label = uf, angle = text_angle, hjust = text_hjust
      ),
      inherit.aes = FALSE,
      size = UF_MM,
      family = FONT_FAMILY,
      colour = "grey15"
    ) +
    geom_text(
      data = region_centers,
      aes(
        x = angle_pos, y = radius,
        label = label, angle = text_angle
      ),
      inherit.aes = FALSE,
      size = REGION_MM,
      fontface = "bold",
      family = FONT_FAMILY
    ) +
    geom_text(
      data = ring_labels,
      aes(
        x = angle_pos, y = radius,
        label = label, angle = text_angle
      ),
      inherit.aes = FALSE,
      hjust = 0.5,
      size = TIME_MM,
      family = FONT_FAMILY,
      colour = "grey20"
    ) +
    scale_x_continuous(
      limits = angle_limits, expand = c(0, 0)
    ) +
    scale_y_continuous(
      limits = c(0, OUTER_R + 8), expand = c(0, 0)
    ) +
    scale_fill_gradientn(
      name = legend_title,
      colours = suit_colours,
      limits = c(0, max(values$value)),
      guide = guide_colorbar(
        direction = "horizontal",
        barwidth = unit(140 * RING_FONT_SCALE, "mm"),
        barheight = unit(12 * RING_FONT_SCALE, "mm"),
        title.position = "top",
        title.hjust = 0.5
      )
    ) +
    coord_polar(
      theta = "x",
      start = START_RAD,
      direction = 1,
      clip = "off"
    ) +
    labs(tag = tag) +
    theme_void(base_family = FONT_FAMILY) +
    theme(
      plot.tag = element_text(size = TAG_PT, face = "bold"),
      plot.tag.position = c(0.14, 0.94),
      plot.background = element_rect(fill = "white", colour = NA),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_text(size = LEGEND_TITLE_PT),
      legend.text = element_text(size = LEGEND_TEXT_PT),
      legend.box.margin = margin(0, 0, 0, 0),
      legend.box.spacing = unit(0, "mm"),
      plot.margin = margin(-14, 0, 0, 0, unit = "mm")
    )
}

p_month <- make_ring_plot(
  seasonal_plot,
  ring_height = 1,
  ring_labels = month_labels,
  tag = "(b)"
)

p_year <- make_ring_plot(
  annual_plot,
  ring_height = 2,
  ring_labels = year_labels,
  tag = "(c)"
)

p_forecast <- make_ring_plot(
  forecast_plot,
  ring_height = 1,
  ring_labels = month_labels,
  tag = "(d)",
  legend_title = "Relative suitability"
)

# ==================== 6.  ====================


p_box <- p_box + labs(tag = NULL)

box_grob <- ggplotGrob(p_box)

ylabel_id <- which(box_grob$layout$name == "ylab-l")

box_grob <- ggplotGrob(p_box + labs(tag = NULL))

ylabel_id <- which(box_grob$layout$name == "ylab-l")

box_grob$grobs[[ylabel_id]] <- textGrob(
  "Relative suitability",
  rot = 90,
  x = unit(0.5, "npc") - unit(10, "mm"),
  y = unit(0.5, "npc"),
  gp = gpar(
    fontfamily = FONT_FAMILY,
    fontsize = AXIS_PT,
    col = "black"
  )
)

box_grob$layout$t[ylabel_id] <- 1
box_grob$layout$b[ylabel_id] <- length(box_grob$heights)
box_grob$layout$clip[ylabel_id] <- "off"

box_grob <- gtable::gtable_add_grob(
  box_grob,
  textGrob(
    "(a)",
    x = unit(0.2, "npc"),
    y = unit(0.99, "npc"),
    just = c("left", "top"),
    gp = gpar(
      fontfamily = FONT_FAMILY,
      fontface = "bold",
      fontsize = TAG_PT
    )
  ),
  t = 1,
  b = length(box_grob$heights),
  l = 1,
  r = 1,
  z = Inf,
  clip = "off",
  name = "panel_a_tag"
)

top_row <- wrap_elements(full = box_grob, clip = FALSE)


bottom_row <- plot_spacer() +
  inset_element(
    p_month,
    left = RING_LEFT[1],
    right = RING_LEFT[1] + RING_WIDTH,
    bottom = 0, top = 1,
    align_to = "full", clip = FALSE
  ) +
  inset_element(
    p_year,
    left = RING_LEFT[2],
    right = RING_LEFT[2] + RING_WIDTH,
    bottom = 0, top = 1,
    align_to = "full", clip = FALSE
  ) +
  inset_element(
    p_forecast,
    left = RING_LEFT[3],
    right = RING_LEFT[3] + RING_WIDTH,
    bottom = 0, top = 1,
    align_to = "full", clip = FALSE
  )

figure <- (
  top_row / wrap_elements(full = bottom_row, clip = FALSE)
) +
  plot_layout(heights = c(0.44, 1))

# ==================== 7.  ====================
ggsave(
  file.path(out_dir, "RF_boxplot_seasonal_annual_forecast_circular.png"),
  figure,
  width = FIG_WIDTH_CM,
  height = FIG_HEIGHT_CM,
  units = "cm",
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

ggsave(
  file.path(out_dir, "RF_boxplot_seasonal_annual_forecast_circular.pdf"),
  figure,
  width = FIG_WIDTH_CM,
  height = FIG_HEIGHT_CM,
  units = "cm",
  device = cairo_pdf,
  bg = "white",
  limitsize = FALSE
)

print(figure)
