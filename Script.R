# ============================================================
# MAPA BIVARIADO 5x5: TEMPERATURA Y PRECIPITACIÓN - SUDAMÉRICA
# ============================================================

library(terra)
library(sf)
library(geodata)
library(rnaturalearth)
library(ggplot2)
library(dplyr)
library(biscale)
library(cowplot)
library(grid)
library(ggnewscale)

# ------------------------------------------------------------
# 1. Límite de Sudamérica
# ------------------------------------------------------------

sudamerica <- ne_countries(
  continent = "South America",
  returnclass = "sf",
  scale = "medium"
)

# Unir países para tener un solo polígono limpio
sudamerica_union <- sudamerica %>%
  st_make_valid() %>%
  st_union() %>%
  st_as_sf()

# ------------------------------------------------------------
# 2. Datos WorldClim
# ------------------------------------------------------------

temp <- geodata::worldclim_global(
  var = "tavg",
  res = 10,
  path = "clima"
)

prec <- geodata::worldclim_global(
  var = "prec",
  res = 10,
  path = "clima"
)

# Temperatura media anual
temp_anual <- mean(temp, na.rm = TRUE) / 10

# Precipitación anual acumulada
prec_anual <- sum(prec, na.rm = TRUE)

# ------------------------------------------------------------
# 3. Recorte limpio con Sudamérica
# ------------------------------------------------------------

sudamerica_v <- terra::vect(sudamerica_union)

temp_sa <- temp_anual %>%
  terra::crop(sudamerica_v) %>%
  terra::mask(sudamerica_v)

prec_sa <- prec_anual %>%
  terra::crop(sudamerica_v) %>%
  terra::mask(sudamerica_v)

clima <- c(temp_sa, prec_sa)
names(clima) <- c("Temperatura", "Precipitacion")

df_clima <- as.data.frame(
  clima,
  xy = TRUE,
  na.rm = TRUE
)

# ------------------------------------------------------------
# 4. Clasificación bivariada 5x5
# ------------------------------------------------------------

df_bi <- bi_class(
  df_clima,
  x = Temperatura,
  y = Precipitacion,
  style = "quantile",
  dim = 5
)

# ------------------------------------------------------------
# 5. Paleta bivariada 5x5 similar a tu imagen
# x = temperatura / y = precipitación
# ------------------------------------------------------------

pal_5x5 <- c(
  "1-1" = "#f3e9e4", "2-1" = "#e8c69d", "3-1" = "#d5a35b", "4-1" = "#b26a16", "5-1" = "#e95513",
  "1-2" = "#d9ddd2", "2-2" = "#c1b996", "3-2" = "#a49a65", "4-2" = "#89743d", "5-2" = "#9b5716",
  "1-3" = "#b9c9c3", "2-3" = "#9ba999", "3-3" = "#7e8b6f", "4-3" = "#5f6f43", "5-3" = "#344f2a",
  "1-4" = "#85aeba", "2-4" = "#6d9298", "3-4" = "#537a78", "4-4" = "#3c6254", "5-4" = "#263f22",
  "1-5" = "#5ca9c8", "2-5" = "#4d8fa9", "3-5" = "#3c7489", "4-5" = "#2f5c6e", "5-5" = "#1f3e54"
)

# ------------------------------------------------------------
# 6. Mapa principal
# ------------------------------------------------------------

mapa <- ggplot() +
  
  geom_raster(
    data = df_bi,
    aes(x = x, y = y, fill = bi_class)
  ) +
  
  scale_fill_manual(values = pal_5x5) +
  
  geom_sf(
    data = sudamerica_union,
    fill = NA,
    color = "white",
    linewidth = 0.25
  ) +
  
  geom_sf(
    data = sudamerica,
    fill = NA,
    color = "white",
    linewidth = 0.15,
    alpha = 0.8
  ) +
  
  coord_sf(
    xlim = c(-82, -34),
    ylim = c(-56, 14),
    expand = FALSE
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

# ------------------------------------------------------------
# 7. Leyenda bivariada 5x5 tipo rombo
# ------------------------------------------------------------
library(ggpubr)

# Leyenda bivariada 5x5
leyenda_base <- bi_legend(
  pal = pal_5x5,
  dim = 5,
  xlab = "Temperatura",
  ylab = "Precipitación",
  size = 8
)

# Girar leyenda 45°
leyenda_rombo <- ggpubr::rotate(
  leyenda_base,
  angle = 45
)

# Composición final
mapa_final <- ggdraw() +
  
  draw_plot(mapa, 0, 0, 1, 1) +
  
  draw_plot(
    leyenda_rombo,
    x = 0.01,
    y = 0.29,
    width = 0.24,
    height = 0.24
  ) +
  
  draw_label(
    "← Temperatura",
    x = 0.105,
    y = 0.255,
    angle = -45,
    size = 11,
    fontface = "bold"
  ) +
  
  draw_label(
    "Precipitación →",
    x = 0.205,
    y = 0.255,
    angle = 45,
    size = 11,
    fontface = "bold"
  )

mapa_final
# ------------------------------------------------------------
# 9. Exportar
# ------------------------------------------------------------

ggsave(
  "01_Mapa temperatuta y precipitacion.png",
  mapa_final,
  width = 24,
  height = 30,
  units = "cm",
  dpi = 600,
  bg = "white"
)
