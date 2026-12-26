
###############################################################
library(sf)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(circlize)
library(png)

# 1.  -----------------------------------------------------
shp_file <- "ne_10m_admin_1_states_provinces/ne_10m_admin_1_states_provinces.shp"
case_file <- "all_cases_month_2020_2025.xlsx"
pop_year_file <- "Brazil_population_with_Correct.xlsx"
pop_month_file <- "Brazil_population_month.xlsx"
flow_dir <- "flow_matrices"
save_dir <- "incidence_figures"
dir.create(save_dir, showWarnings=FALSE, recursive=TRUE)

state_name <- c(
  AC="Acre", AL="Alagoas", AM="Amazonas", AP="Amapá", BA="Bahia",
  CE="Ceará", DF="Distrito Federal", ES="Espírito Santo", GO="Goiás",
  MA="Maranhão", MG="Minas Gerais", MS="Mato Grosso do Sul",
  MT="Mato Grosso", PA="Pará", PB="Paraíba", PE="Pernambuco",
  PI="Piauí", PR="Paraná", RJ="Rio de Janeiro", RN="Rio Grande do Norte",
  RO="Rondônia", RR="Roraima", RS="Rio Grande do Sul",
  SC="Santa Catarina", SE="Sergipe", SP="São Paulo", TO="Tocantins"
)

uf <- names(state_name)
months <- format(
  seq(as.Date("2020-01-01"), as.Date("2025-12-01"), by="month"),
  "%Y-%m"
)

font <- "serif"
SCALE <- 1.5
STATE_FONT <- 1.10
AXIS_FONT <- 1.30
LEGEND_FONT <- 1.30

FIG_WIDTH_CM <- 115.2*SCALE
FIG_HEIGHT_CM <- 76.8*SCALE

tag_theme <- theme(
  plot.tag=element_text(
    family=font,
    face="bold",
    size=68*SCALE
  ),
  plot.tag.position="topleft",
  plot.tag.location="margin",
  plot.margin=margin(
    10*SCALE, 10*SCALE, 10*SCALE, 10*SCALE
  )
)

# 2.  -----------------------------------------------
cases <- read_excel(case_file)
pop_month <- read_excel(pop_month_file)
pop_year <- read_excel(pop_year_file)

stopifnot(
  ncol(cases) == 73,
  ncol(pop_month) == 73,
  setequal(cases[[1]], unname(state_name)),
  setequal(pop_month[[1]], unname(state_name))
)

names(cases) <- names(pop_month) <- c("state", months)

case_mat <- as.matrix(
  cases[match(unname(state_name), cases$state), -1]
)
pop_mat <- as.matrix(
  pop_year[
    match(unname(state_name), pop_year[[1]]),
    as.character(2020:2025)
  ]
)

storage.mode(case_mat) <- "numeric"
storage.mode(pop_mat) <- "numeric"

stopifnot(
  !anyNA(case_mat),
  !anyNA(pop_mat),
  all(pop_mat > 0)
)

annual_cases <- sapply(0:5, function(k) {
  rowSums(case_mat[, (12*k+1):(12*k+12), drop=FALSE])
})

mean_annual <- setNames(
  rowMeans(annual_cases / pop_mat * 1e5),
  uf
)

monthly <- cases |>
  pivot_longer(
    -state,
    names_to="month",
    values_to="cases"
  ) |>
  left_join(
    pop_month |>
      pivot_longer(
        -state,
        names_to="month",
        values_to="population"
      ),
    by=c("state", "month")
  ) |>
  mutate(
    incidence=cases / population * 1e5,
    month_id=match(month, months),
    calendar_month=as.integer(substr(month, 6, 7))
  )

stopifnot(
  nrow(monthly) == 27*72,
  !anyNA(monthly$incidence),
  all(is.finite(monthly$incidence)),
  all(monthly$population > 0)
)

# 
state_order <- monthly |>
  group_by(state) |>
  summarise(avg=mean(incidence), .groups="drop") |>
  arrange(desc(avg)) |>
  pull(state)

monthly$state <- factor(monthly$state, levels=state_order)

seasonal <- monthly |>
  group_by(state, calendar_month) |>
  summarise(incidence=mean(incidence), .groups="drop")

state_labels <- function(x) {
  names(state_name)[match(x, state_name)]
}

# 3. (a)  ------------------------------------------
br <- st_read(shp_file, quiet=TRUE)
br <- br[br$admin == "Brazil", ]
br$uf <- trimws(as.character(br$postal))

stopifnot(nrow(br) == 27, setequal(br$uf, uf))

br <- st_transform(br[match(uf, br$uf), ], 3857)
br$incidence <- mean_annual[br$uf]

p_a <- ggplot(br) +
  geom_sf(
    aes(fill=incidence),
    color="#777777",
    linewidth=0.35*SCALE
  ) +
  geom_sf_text(
    data=st_point_on_surface(br),
    aes(label=uf),
    family=font,
    size=13.5*SCALE*STATE_FONT
  ) +
  scale_fill_gradientn(
    colours=c(
      "#FFF7BC", "#FECC5C", "#FD8D3C",
      "#F03B20", "#BD0026"
    ),
    name="Mean annual\nincidence\n(per 100,000)",
    guide=guide_colorbar(
      direction="vertical",
      barwidth=grid::unit(0.85*SCALE, "cm"),
      barheight=grid::unit(12*SCALE, "cm")
    )
  ) +
  coord_sf(expand=FALSE) +
  labs(tag="(a)") +
  theme_void(
    base_family=font,
    base_size=45*SCALE
  ) +
  theme(
    legend.position="right",
    legend.title=element_text(size=43*SCALE*LEGEND_FONT),
    legend.text=element_text(size=38*SCALE*LEGEND_FONT)
  ) +
  tag_theme

# 4. (b)  ------------------------------------------
files <- file.path(
  flow_dir,
  paste0(gsub("-", "_", months), ".xlsx")
)

if (any(!file.exists(files))) {
  stop(
    "缺少客流文件：",
    paste(basename(files[!file.exists(files)]), collapse=", ")
  )
}

read_flow <- function(file) {
  x <- read_excel(file, .name_repair="minimal")
  from <- toupper(trimws(as.character(x[[1]])))
  to <- toupper(trimws(names(x)[-1]))
  
  if (
    nrow(x) != 27 || ncol(x) != 28 ||
    anyDuplicated(from) || anyDuplicated(to) ||
    !setequal(from, uf) || !setequal(to, uf)
  ) {
    stop("客流矩阵有误：", file)
  }
  
  m <- matrix(
    suppressWarnings(as.numeric(as.matrix(x[, -1]))),
    nrow=27,
    dimnames=list(from, to)
  )[uf, uf]
  
  diag(m) <- 0
  
  if (anyNA(m) || any(!is.finite(m)) || any(m < 0)) {
    stop("客流包含缺失、非数值或负数：", file)
  }
  
  m
}

flow <- matrix(0, 27, 27, dimnames=list(uf, uf))
for (f in files) {
  flow <- flow + read_flow(f)
}

links <- as.data.frame(as.table(flow), stringsAsFactors=FALSE)
names(links) <- c("from", "to", "passengers")
links <- subset(links, from != to & passengers > 0)
links <- links[order(-links$passengers), ]

stopifnot(setequal(unique(c(links$from, links$to)), uf))

regions <- list(
  North=c("AC", "AP", "AM", "PA", "RO", "RR", "TO"),
  Northeast=c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE"),
  `Central-West`=c("DF", "GO", "MS", "MT"),
  Southeast=c("ES", "MG", "RJ", "SP"),
  South=c("PR", "RS", "SC")
)

chord_order <- unlist(regions, use.names=FALSE)
region_of <- setNames(
  rep(names(regions), lengths(regions)),
  chord_order
)

region_cols <- c(
  North="#5AB4AC",
  Northeast="#E6AB02",
  `Central-West`="#7570B3",
  Southeast="#D95F02",
  South="#66A61E"
)

chord_cols <- setNames(
  unname(region_cols[region_of[chord_order]]),
  chord_order
)

gaps <- ifelse(
  !duplicated(region_of[chord_order], fromLast=TRUE),
  8, 1.3
)

# 
gaps[chord_order %in% c("AC", "RO", "RR")] <- 12

draw_chord <- function() {
  circos.clear()
  par(
    mar=c(0.3, 0.3, 0.3, 0.3)*SCALE,
    family=font,
    xpd=NA
  )
  
  circos.par(
    start.degree=90,
    gap.after=gaps,
    canvas.xlim=c(-1.09, 1.09),
    canvas.ylim=c(-1.09, 1.09)
  )
  
  chordDiagram(
    links[, c("from", "to", "passengers")],
    order=chord_order,
    grid.col=chord_cols,
    col=adjustcolor(
      chord_cols[links$from],
      alpha.f=0.55
    ),
    directional=1,
    direction.type="arrows",
    link.arr.type="big.arrow",
    link.sort=TRUE,
    link.largest.ontop=TRUE,
    annotationTrack="grid",
    preAllocateTracks=list(track.height=0.16)
  )
  
  circos.trackPlotRegion(
    track.index=1,
    bg.border=NA,
    panel.fun=function(x, y) {
      state <- CELL_META$sector.index
      
      offset <- if (
        state %in% c("AC", "RO", "TO")
      ) {
        5*SCALE
      } else {
        2*SCALE
      }
      
      label_size <- if (
        state %in% c("AC", "AP", "RO", "RR", "TO")
      ) {
        1.95*SCALE*STATE_FONT
      } else {
        2.35*SCALE*STATE_FONT
      }
      
      circos.text(
        CELL_META$xcenter,
        CELL_META$ylim[1] + mm_y(offset),
        state,
        facing="clockwise",
        niceFacing=TRUE,
        adj=c(0, 0.5),
        cex=label_size,
        font=2
      )
    }
  )
  
  circos.clear()
}

# 
chord_file <- tempfile(fileext=".png")

png(
  chord_file,
  width=6300*SCALE,
  height=4500*SCALE,
  res=400,
  bg="white"
)
layout(matrix(1:2, nrow=1), widths=c(4.6, 1.7))

draw_chord()

par(mar=c(0, 0, 0, 0), family=font)
plot.new()
legend(
  "left",
  legend=c(
    "North", "Northeast", "Central-\nWest",
    "Southeast", "South"
  ),
  fill=region_cols,
  bty="n",
  cex=2.45*SCALE*LEGEND_FONT,
  y.intersp=1.8
)
dev.off()

p_b <- wrap_elements(
  full=grid::rasterGrob(
    png::readPNG(chord_file, native=TRUE),
    interpolate=TRUE
  )
) +
  labs(tag="(b)") +
  tag_theme

unlink(chord_file)

# 5. (c) and (d)  -------------------------------
heat_colors <- c(
  "#fff7bc", "#fec44f", "#fe9929",
  "#ec7014", "#cc4c02", "#8c2d04"
)

heat_theme <- theme_minimal(
  base_family=font,
  base_size=45*SCALE
) +
  theme(
    panel.grid=element_blank(),
    axis.text.x=element_text(
      color="black",
      size=38*SCALE*AXIS_FONT
    ),
    axis.text.y=element_text(
      color="black",
      size=31*SCALE*STATE_FONT
    ),
    axis.title=element_text(size=47*SCALE*AXIS_FONT),
    legend.title=element_text(size=40*SCALE*LEGEND_FONT),
    legend.text=element_text(size=36*SCALE*LEGEND_FONT)
  ) +
  tag_theme

heat_scale <- function(title) {
  scale_fill_gradientn(
    colours=heat_colors,
    transform="sqrt",
    name=title,
    guide=guide_colorbar(
      barwidth=grid::unit(0.8*SCALE, "cm"),
      barheight=grid::unit(11*SCALE, "cm")
    )
  )
}

p_c <- ggplot(
  monthly,
  aes(month_id, state, fill=incidence)
) +
  geom_tile(width=1, height=1) +
  scale_x_continuous(
    breaks=c(seq(1, 61, 12), 72),
    labels=months[c(seq(1, 61, 12), 72)],
    limits=c(0.5, 72.5),
    expand=c(0, 0)
  ) +
  scale_y_discrete(
    labels=state_labels,
    expand=c(0, 0)
  ) +
  heat_scale("Monthly incidence\n(per 100,000)") +
  labs(tag="(c)", x="Month", y="State") +
  heat_theme +
  theme(axis.text.x=element_text(angle=45, hjust=1))

p_d <- ggplot(
  seasonal,
  aes(calendar_month, state, fill=incidence)
) +
  geom_tile(width=1, height=1) +
  scale_x_continuous(
    breaks=1:12,
    labels=sprintf("%02d", 1:12),
    limits=c(0.5, 12.5),
    expand=c(0, 0)
  ) +
  scale_y_discrete(
    labels=state_labels,
    expand=c(0, 0)
  ) +
  heat_scale("Mean monthly\nincidence\n(per 100,000)") +
  labs(tag="(d)", x="Calendar month", y="State") +
  heat_theme

# 6.  -----------------------------------------------------------
combined <- ((p_a | p_b) / (p_c | p_d)) +
  plot_layout(
    widths=c(1, 1),
    heights=c(1.12, 1)
  )

ggsave(
  file.path(save_dir, "dengue_map_chord_incidence_2x2.tif"),
  combined,
  width=FIG_WIDTH_CM,
  height=FIG_HEIGHT_CM,
  units="cm",
  dpi=300,
  device="tiff",
  compression="lzw",
  bg="white",
  limitsize=FALSE
)

ggsave(
  file.path(save_dir, "dengue_map_chord_incidence_2x2.pdf"),
  combined,
  width=FIG_WIDTH_CM,
  height=FIG_HEIGHT_CM,
  units="cm",
  device="pdf",
  bg="white",
  limitsize=FALSE
)

print(combined)