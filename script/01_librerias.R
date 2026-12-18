
# =====================================================
# 01 - LIBRERÍAS
# Carga e instalación de librerías
# =====================================================

# if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  rio,
  readxl,
  here,
  janitor,
  skimr,
  naniar,
  gt,
  scales,
  ggrepel,
  sf,
  ggspatial,
  leaflet,
  htmltools,
  tidyverse,
  highcharter
)
