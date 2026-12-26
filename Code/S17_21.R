########################################################################

library(ggplot2)
library(ggrepel)

# ==================== 1.  ====================
folder <- "Network structure"

FIG_WIDTH_CM <- 18
FIG_HEIGHT_CM <- 16

AXIS_TITLE_SIZE <- 12.5
AXIS_TICK_SIZE <- 10.5
LEGEND_SIZE <- 9.8
POINT_LABEL_SIZE <- 3.3  
POINT_SIZE <- 2.3

# ==================== 2.  ====================
x <- read.csv(
  file.path(folder, "flight_network_centrality_2020_2025.csv"),
  fileEncoding = "UTF-8-BOM"
)

x <- subset(
  x,
  Month >= "2020-01" & Month <= "2023-12"
)

d <- aggregate(
  cbind(InStrength, Betweenness) ~ State,
  data = x,
  FUN = mean
)

stopifnot(
  nrow(d) == 27,
  all(is.finite(d$InStrength)),
  all(d$InStrength > 0),
  all(is.finite(d$Betweenness))
)

# ==================== 3.  ====================
n_top <- 7

high_input <- rank(
  -d$InStrength,
  ties.method = "first"
) <= n_top

high_bridge <- rank(
  -d$Betweenness,
  ties.method = "first"
) <= n_top

groups <- c(
  "High input + high bridge",
  "High input + low bridge",
  "Low input + high bridge",
  "Low input + low bridge"
)

d$Group <- factor(
  ifelse(
    high_input & high_bridge, groups[1],
    ifelse(
      high_input, groups[2],
      ifelse(high_bridge, groups[3], groups[4])
    )
  ),
  levels = groups
)

input_cut <- mean(
  sort(d$InStrength, decreasing = TRUE)[c(7, 8)]
)

bridge_cut <- mean(
  sort(d$Betweenness, decreasing = TRUE)[c(7, 8)]
)

colors <- setNames(
  c("#C0392B", "#3182BD", "#E69F00", "#888888"),
  groups
)

# ==================== 4. ====================
p <- ggplot(
  d,
  aes(
    x = InStrength,
    y = Betweenness,
    color = Group
  )
) +
  geom_vline(
    xintercept = input_cut,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_hline(
    yintercept = bridge_cut,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_point(
    size = POINT_SIZE,
    alpha = 0.85
  ) +
  geom_text_repel(
    aes(label = State),
    size = POINT_LABEL_SIZE,
    max.overlaps = Inf,
    seed = 7,
    show.legend = FALSE
  ) +
  scale_x_log10(
    labels = scales::label_comma()
  ) +
  scale_y_continuous(
    transform = "log1p"  
  ) +
  scale_color_manual(
    values = colors,
    drop = FALSE
  ) +
  labs(
    x = "Mean monthly inbound passengers\n(log scale)",
    y = "Effective-distance betweenness",
    color = NULL
  ) +
  guides(
    color = guide_legend(
      nrow = 2,
      byrow = TRUE,
      override.aes = list(
        size = 3.8,
        alpha = 1
      )
    )
  ) +
  theme_bw(base_size = 11) +
  theme(
    axis.title = element_text(size = AXIS_TITLE_SIZE),
    axis.text = element_text(size = AXIS_TICK_SIZE),
    
    legend.position = "top",
    legend.justification = "center",
    legend.box.just = "center",
    legend.text = element_text(size = LEGEND_SIZE),
    legend.spacing.x = grid::unit(0.25, "cm"),
    
    panel.grid = element_blank()
  )

# ==================== 5.  ====================
ggsave(
  file.path(folder, "flight_network_roles_2020_2023.png"),
  p,
  width = FIG_WIDTH_CM,
  height = FIG_HEIGHT_CM,
  units = "cm",
  dpi = 600,
  bg = "white"
)

write.csv(
  d,
  file.path(folder, "flight_network_roles_2020_2023.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

print(p)
print(d[order(d$Group, -d$InStrength), ])


#####################################################################################
library(dplyr)
library(ggplot2)
library(ggrepel)


# ==================== 1.  ====================
root <- file.path("Network structure", "Suitability Benefits")
data_dir <- file.path(root, "organized_results")

root <- file.path("Network structure", "Suitability Benefits")


net_file <- file.path(
  "Network structure",
  "flight_network_centrality_2020_2025.csv"
)

dir.create(
  root,
  recursive = TRUE,
  showWarnings = FALSE
)

states <- c(
  "AC", "AL", "AM", "AP", "BA", "CE", "DF", "ES", "GO",
  "MA", "MG", "MS", "MT", "PA", "PB", "PE", "PI", "PR",
  "RJ", "RN", "RO", "RR", "RS", "SC", "SE", "SP", "TO"
)

folders <- data.frame(
  folder = c(
    "dynamic_f2",
    "adaptive_f2",
    "dynamic_f4",
    "adaptive_f4"
  ),
  Features = rep(
    c("Two node features", "Four node features"),
    each = 2
  ),
  Graph = rep(
    c("Dynamic", "Adaptive"),
    times = 2
  )
)

methods <- c("node_input", "multiplier")


# ==================== 2.  ====================
read_metrics <- function(file) {
  if (!file.exists(file)) {
    stop("找不到文件：", file)
  }
  
  x <- read.csv(
    file,
    fileEncoding = "UTF-8-BOM"
  )
  
  needed <- c(
    "split", "horizon", "state", "metric", "mean"
  )
  
  if (!all(needed %in% names(x))) {
    stop("指标文件缺少必要列：", file)
  }
  
  x$horizon <- as.character(x$horizon)
  
  x <- x[
    x$split == "test" &
      x$horizon == "all" &
      x$state %in% states &
      x$metric %in% c("MAE", "RMSE"),
    c("state", "metric", "mean")
  ]
  
  if (
    nrow(x) != 54 ||
    anyDuplicated(x[c("state", "metric")]) ||
    !setequal(x$state, states) ||
    anyNA(x) ||
    any(!is.finite(x$mean)) ||
    any(x$mean < 0)
  ) {
    stop(
      "请检查测试集总体的27州×2种指标：",
      file
    )
  }
  
  x
}

benefit <- list()

for (i in seq_len(nrow(folders))) {
  folder <- file.path(
    data_dir,
    folders$folder[i]
  )
  
  baseline <- read_metrics(
    file.path(folder, "baseline_metrics.csv")
  )
  
  for (method in methods) {
    candidate <- read_metrics(
      file.path(
        folder,
        paste0(method, "_metrics.csv")
      )
    )
    
    z <- merge(
      baseline,
      candidate,
      by = c("state", "metric"),
      suffixes = c("_without", "_with")
    )
    
    z$gain_pct <- ifelse(
      z$mean_without > 0,
      100 * (z$mean_without - z$mean_with) /
        z$mean_without,
      NA_real_
    )
    
    z$Features <- folders$Features[i]
    z$Graph <- folders$Graph[i]
    z$Method <- method
    
    benefit[[length(benefit) + 1]] <- z
  }
}

benefit <- bind_rows(benefit)


# ==================== 3.  ====================
if (!file.exists(net_file)) {
  stop("找不到网络数据：", net_file)
}

net <- read.csv(
  net_file,
  fileEncoding = "UTF-8-BOM"
)

needed <- c(
  "Month", "State", "InStrength", "Betweenness"
)

if (!all(needed %in% names(net))) {
  stop("网络文件缺少必要列：", net_file)
}

net$Month <- substr(
  as.character(net$Month),
  1, 7
)

net <- subset(
  net,
  Month >= "2020-01" & Month <= "2023-12"
)

if (
  nrow(net) != 27 * 48 ||
  anyDuplicated(net[c("Month", "State")]) ||
  !setequal(net$State, states) ||
  anyNA(net[needed]) ||
  any(
    !is.finite(
      as.matrix(net[c("InStrength", "Betweenness")])
    )
  )
) {
  stop(
    "训练期网络数据应包含27州×48个月，",
    "且不得有重复或缺失"
  )
}

role <- aggregate(
  cbind(InStrength, Betweenness) ~ State,
  net,
  mean
)

if (any(role$InStrength <= 0)) {
  stop("月均流入量须大于0，才能使用对数横轴")
}

high_input <- rank(
  -role$InStrength,
  ties.method = "first"
) <= 7

high_bridge <- rank(
  -role$Betweenness,
  ties.method = "first"
) <= 7

groups <- c(
  "High input + high bridge",
  "High input + low bridge",
  "Low input + high bridge",
  "Low input + low bridge"
)

role$Group <- ifelse(
  high_input & high_bridge,
  groups[1],
  ifelse(
    high_input,
    groups[2],
    ifelse(
      high_bridge,
      groups[3],
      groups[4]
    )
  )
)

input_cut <- mean(
  sort(
    role$InStrength,
    decreasing = TRUE
  )[c(7, 8)]
)

benefit <- left_join(
  benefit,
  role,
  by = c("state" = "State")
)

if (
  nrow(benefit) != 432 ||
  anyNA(benefit$Group)
) {
  stop("模型指标与27州网络分类未完整匹配")
}

benefit <- benefit |>
  mutate(
    Features = factor(
      Features,
      levels = c(
        "Two node features",
        "Four node features"
      )
    ),
    Graph = factor(
      Graph,
      levels = c("Dynamic", "Adaptive")
    ),
    Group = factor(
      Group,
      levels = groups
    )
  )


# ==================== 4.  ====================
colors <- setNames(
  c(
    "#C0392B",
    "#3182BD",
    "#E69F00",
    "#888888"
  ),
  groups
)

FIG_WIDTH_CM <- 18
FIG_HEIGHT_CM <- 16

AXIS_TITLE_SIZE <- 12.5
AXIS_TICK_SIZE <- 10.5
LEGEND_SIZE <- 9.8
STRIP_SIZE <- 11.5
POINT_LABEL_SIZE <- 3.3
POINT_SIZE <- 2.3


# ==================== 5.  ====================
for (metric_name in c("MAE", "RMSE")) {
  
  gains <- benefit$gain_pct[
    benefit$metric == metric_name &
      is.finite(benefit$gain_pct)
  ]
  
  if (length(gains) == 0) {
    stop(
      metric_name,
      "改善率均无定义，请检查基线误差"
    )
  }
  
  y_range <- range(c(0, gains))
  y_pad <- max(diff(y_range) * 0.08, 1)
  y_limits <- y_range + c(-y_pad, y_pad)
  
  for (method in methods) {
    z <- subset(
      benefit,
      metric == metric_name &
        Method == method &
        is.finite(gain_pct)
    )
    
    p <- ggplot(
      z,
      aes(
        x = InStrength,
        y = gain_pct,
        color = Group
      )
    ) +
      geom_hline(
        yintercept = 0,
        color = "grey40"
      ) +
      geom_vline(
        xintercept = input_cut,
        linetype = "dashed",
        color = "grey50"
      ) +
      geom_point(
        size = POINT_SIZE,
        alpha = 0.85
      ) +
      geom_text_repel(
        data = subset(
          z,
          state %in% c(
            "SP", "DF", "PE", "PA", "MG"
          )
        ),
        aes(label = state),
        color = "black",
        size = POINT_LABEL_SIZE,
        seed = 7,
        max.overlaps = Inf,
        show.legend = FALSE
      ) +
      scale_x_log10(
        labels = scales::label_comma()
      ) +
      scale_color_manual(
        values = colors,
        drop = FALSE
      ) +
      coord_cartesian(
        ylim = y_limits
      ) +
      facet_grid(
        Graph ~ Features
      ) +
      labs(
        x = paste0(
          "Mean monthly inbound passengers",
          "\n(log scale)"
        ),
        y = paste0(
          metric_name,
          " improvement after suitability (%)"
        ),
        color = NULL
      ) +
      guides(
        color = guide_legend(
          nrow = 2,
          byrow = TRUE,
          override.aes = list(
            size = 3.8,
            alpha = 1
          )
        )
      ) +
      theme_bw(
        base_size = 11
      ) +
      theme(
        axis.title = element_text(
          size = AXIS_TITLE_SIZE
        ),
        axis.text = element_text(
          size = AXIS_TICK_SIZE
        ),
        strip.text = element_text(
          size = STRIP_SIZE
        ),
        legend.position = "top",
        legend.justification = "center",
        legend.box.just = "center",
        legend.text = element_text(
          size = LEGEND_SIZE
        ),
        legend.spacing.x = grid::unit(
          0.25, "cm"
        ),
        panel.spacing = grid::unit(
          0.35, "cm"
        ),
        panel.grid = element_blank()
      )
    
    filename <- paste0(
      "network_position_",
      metric_name,
      "_gain_",
      method,
      "_2025.png"
    )
    
    ggsave(
      file.path(root, filename),
      p,
      width = FIG_WIDTH_CM,
      height = FIG_HEIGHT_CM,
      units = "cm",
      dpi = 600,
      bg = "white"
    )
  }
}

