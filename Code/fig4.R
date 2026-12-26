#############################################

library(readxl)
library(readr)
library(dplyr)
library(ggplot2)
library(ggrepel)

windowsFonts(
  "Times New Roman" = windowsFont("Times New Roman")
)

# ====================  ====================
AXIS_TITLE_SIZE  <- 46  # 
AXIS_TICK_SIZE   <- 38  # 
LEGEND_SIZE      <- 36  # 
YEAR_SIZE        <- 42  # 
POINT_LABEL_SIZE <- 12  # 

# ==================== 1.  ====================
case_file <- "all_cases_month_2020_2025.xlsx"
pop_file  <- "Brazil_population_month.xlsx"
suit_file <- "mosquito_relative_suitability_three_models_2020_2025.csv"
flow_dir  <- "flow_matrices"
out_dir   <- "RF_quadrants"

dir.create(out_dir, showWarnings = FALSE)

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

months <- format(
  seq(as.Date("2020-01-01"), as.Date("2025-12-01"), by = "month"),
  "%Y-%m"
)

# ==================== 2.  ====================
case_tab <- read_excel(case_file)
pop_tab <- read_excel(pop_file)


stopifnot(ncol(case_tab) == 73, all(months %in% names(pop_tab)))
names(case_tab) <- c("state", months)

read_state_matrix <- function(tab) {
  row <- match(state_full, trimws(as.character(tab$state)))
  
  if (anyNA(row)) {
    stop(
      "病例或人口表缺少州：",
      paste(state_full[is.na(row)], collapse = ", ")
    )
  }
  
  ans <- as.matrix(tab[row, months, drop = FALSE])
  storage.mode(ans) <- "numeric"
  ans
}

cases <- read_state_matrix(case_tab)
population <- read_state_matrix(pop_tab)

stopifnot(
  all(is.finite(cases)), all(cases >= 0),
  all(is.finite(population)), all(population > 0)
)

# ==================== 3. ====================
suit <- read_csv(suit_file, show_col_types = FALSE) |>
  transmute(
    state = trimws(as.character(state)),
    month = as.character(month),
    S = as.numeric(relative_suitability_RF)
  )

stopifnot(
  !anyDuplicated(suit[c("state", "month")]),
  all(is.finite(suit$S)),
  all(suit$S >= 0)
)

suit_key <- paste(suit$state, suit$month)

# ==================== 4.  ====================
target_months <- months[
  substr(months, 1, 4) %in% c("2024", "2025")
]

result <- vector("list", length(target_months))

for (k in seq_along(target_months)) {
  month <- target_months[k]
  t <- match(month, months)
  
  flow_file <- file.path(
    flow_dir,
    paste0(gsub("-", "_", month), ".xlsx")
  )
  
  if (!file.exists(flow_file)) {
    stop("缺少流动文件：", flow_file)
  }
  
  flow <- read_excel(flow_file, .name_repair = "minimal")
  
  
  row <- match(uf, trimws(as.character(flow[[1]])))
  col <- match(uf, trimws(names(flow)))
  
  if (anyNA(row) || anyNA(col)) {
    stop("流动表的州缩写不完整：", flow_file)
  }
  
  F <- as.matrix(flow[row, col, drop = FALSE])
  storage.mode(F) <- "numeric"
  
  if (any(!is.finite(F)) || any(F < 0)) {
    stop("流动表有缺失或负数：", flow_file)
  }
  
  diag(F) <- 0
  
  
   I <- as.numeric(
    crossprod(
      cases[, t] / population[, t],
      F
    )
  )
  
  idx <- match(paste(state_full, month), suit_key)
  
  if (anyNA(idx)) {
    stop("缺少 RF 适宜性：", month)
  }
  
  S <- suit$S[idx]
  
  result[[k]] <- data.frame(
    uf = uf,
    state = state_full,
    month = month,
    year = substr(month, 1, 4),
    I = I,
    S = S,
    R = I * S
  )
}

result <- bind_rows(result)

# ==================== 5.  ====================
I_cut <- median(result$I)
S_cut <- median(result$S)

result <- result |>
  mutate(
    quadrant = case_when(
      I >= I_cut & S >= S_cut ~ "High importation + high suitability",
      I >= I_cut & S <  S_cut ~ "High importation + low suitability",
      I <  I_cut & S >= S_cut ~ "Low importation + high suitability",
      TRUE                    ~ "Low importation + low suitability"
    )
  )

write_csv(
  result,
  file.path(out_dir, "RF_state_month_quadrants_2024_2025.csv")
)


labels <- result |>
  group_by(year) |>
  slice_max(R, n = 5, with_ties = FALSE) |>
  ungroup() |>
  mutate(tag = paste0(uf, " ", substr(month, 6, 7)))

# ==================== 6.  ====================
p <- ggplot(result, aes(x = I, y = S, color = quadrant)) +
  geom_vline(
    xintercept = I_cut,
    linetype = "dashed",
    linewidth = 2.0,
    color = "grey45"
  ) +
  geom_hline(
    yintercept = S_cut,
    linetype = "dashed",
    linewidth = 2.0,
    color = "grey45"
  ) +
  geom_point(
    size = 5.0,
    alpha = 0.70
  ) +
  
  
  geom_text_repel(
    data = labels,
    aes(label = tag),
    color = "black",
    family = "Times New Roman",
    size = POINT_LABEL_SIZE,
    nudge_y = 0.025,
    direction = "both",
    box.padding = 0.35,
    point.padding = 0.20,
    max.overlaps = Inf,
    max.time = 3,
    seed = 7,
    segment.color = NA,
    show.legend = FALSE
  ) +
  
  facet_wrap(~ year, nrow = 1) +
  scale_x_continuous(
    trans = "log1p",
    breaks = c(0, 10, 100, 1000, 10000, 100000, 1000000),
    labels = c(
      "0", "10", "100", "1000",
      "10000", "100000", "1000000"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.05, 0.12))
  ) +
  scale_color_manual(
    values = c(
      "High importation + high suitability" = "#C0392B",
      "High importation + low suitability"  = "#3182BD",
      "Low importation + high suitability"  = "#E69F00",
      "Low importation + low suitability"   = "#888888"
    )
  ) +
  labs(
    x = "Interstate importation pressure (log scale)",
    y = "Relative suitability",
    color = NULL
  ) +
  guides(
    color = guide_legend(
      nrow = 2,
      byrow = TRUE,
      override.aes = list(size = 6, alpha = 1)
    )
  ) +
  theme_bw(
    base_family = "Times New Roman",
    base_size = 30
  ) +
  theme(
    axis.title.x = element_text(
      size = AXIS_TITLE_SIZE,
      margin = margin(t = 12)
    ),
    axis.title.y = element_text(
      size = AXIS_TITLE_SIZE,
      margin = margin(r = 12)
    ),
    axis.text.x = element_text(size = AXIS_TICK_SIZE),
    axis.text.y = element_text(size = AXIS_TICK_SIZE),
    
    legend.position = "top",
    legend.justification = "center",
    legend.box.just = "center",
    legend.text = element_text(size = LEGEND_SIZE),
    legend.key.size = grid::unit(1.2, "cm"),
    legend.spacing.x = grid::unit(0.7, "cm"),
    
    strip.text = element_text(
      size = YEAR_SIZE,
      face = "bold"
    ),
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 2.6
    ),
    strip.background = element_rect(
      fill = "grey85",
      color = "black",
      linewidth = 2.6
    ),
    axis.ticks = element_line(linewidth = 2.0),
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path(out_dir, "RF_quadrants_2024_2025.png"),
  p,
  width = 26,
  height = 14,
  dpi = 300
)

print(p)

