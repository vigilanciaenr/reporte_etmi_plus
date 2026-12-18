usethis::use_git()# =========================================================================
# 02 - ESTILOS
# Colores, tipografía y temas de las tablas, gráficos y mapas.
# Tablas, gráficos y mapas NO llevan título adentro: el título va en el
# informe (Quarto), numerado ("Tabla 1.", "Gráfico 1.", "Mapa 1.").
# Adentro quedan los datos, las notas y la fuente, con letra Arial.
# Se definen una sola vez acá: si se cambia un color, cambia en todo el informe.
# Los colores del documento (franja, títulos) están en estilo.css: usar los
# mismos códigos en los dos archivos.
# Se puede editar si se quieren otros colores; no cambia ningún resultado.
# =========================================================================


# 1. Colores del informe ---------------------------------------------------
# Los mismos que estilo.css.
color_principal  <- "#1d3557"   # azul institucional: franja, títulos
color_secundario <- "#457b9d"   # subtítulos y detalles
gris             <- "#6c757d"   # textos secundarios y notas


# 2. Colores por evento (gráficos y mapas) ---------------------------------
# Cada evento tiene SU color en todo el informe: sífilis azul, Chagas
# naranja, VIH violeta.
#   claro:  valores bajos (no es blanco, para no confundirse con el fondo)
#   oscuro: valores altos, barras de un solo color, líneas y círculos
colores_sifilis <- c(claro = "#deebf7", oscuro = "#08519c")   # azules
colores_chagas  <- c(claro = "#fee6ce", oscuro = "#a63603")   # naranjas
colores_vih     <- c(claro = "#efedf5", oscuro = "#54278f")   # violetas


# 3. Semáforo (tabla de completitud) ---------------------------------------
# Tonos suaves, para que no compitan con el resto del informe y el texto
# de las celdas se lea bien.
verde    <- "#a8d5b5"   # completo
amarillo <- "#f6dc8f"   # parcial
rojo     <- "#f1a9a0"   # crítico


# 4. Tipografía ------------------------------------------------------------
# "sans" es la letra sin serifa que trae el sistema (Arial en Windows,
# Helvetica en Mac): no hay que descargar nada. estilo.css usa la misma.
fuente <- "sans"


# 5. Meses -----------------------------------------------------------------
meses_abrev <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
                 "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")


# 6. Tema de los gráficos --------------------------------------------------
# Se suma a cualquier gráfico con  + tema_etmi
# Sin título: lo pone el informe. La fuente va abajo, a la izquierda (caption).
tema_etmi <- theme_minimal(base_size = 12, base_family = fuente) +
  theme(
    plot.caption          = element_text(color = gris, size = 8, hjust = 0,
                                         margin = margin(t = 10)),
    plot.caption.position = "plot",     # la fuente alineada con el borde izquierdo
    axis.title            = element_text(color = gris, size = 10),
    axis.text             = element_text(color = "grey20"),
    panel.grid.minor      = element_blank(),
    panel.grid.major.y    = element_blank(),   # barras horizontales: sin líneas horizontales
    plot.margin           = margin(10, 15, 10, 10)
  )


# 7. Tema de los mapas -----------------------------------------------------
# Se suma a cualquier mapa con  + tema_mapa
# Requiere ggplot2 3.5 o más nuevo (legend.title.position).
tema_mapa <- theme_void(base_size = 12, base_family = fuente) +
  theme(
    plot.caption          = element_text(color = gris, size = 8, hjust = 0,
                                         margin = margin(t = 10)),
    plot.caption.position = "plot",
    legend.position       = "bottom",
    legend.title          = element_text(color = "grey20", size = 9),
    legend.text           = element_text(color = "grey20", size = 8),
    legend.title.position = "top",
    legend.key.width      = unit(1.2, "cm"),
    legend.key.height     = unit(0.3, "cm"),
    plot.margin           = margin(10, 15, 10, 15)
  )


# 8. Tema de las tablas ----------------------------------------------------
# gt no tiene un tema que se sume con "+" como ggplot. Su equivalente es esta
# función: se agrega al final de cada tabla con  |> tema_tabla()
#   opt_table_font()   la letra de toda la tabla
#   tab_options()      el aspecto general:
#     table.width          la tabla ocupa todo el ancho, alineada con el título
#     ...border...         línea de color_principal arriba, bajo los encabezados
#                          y al final de los datos (estilo de boletín)
#     column_labels...     encabezados de columna con fondo suave y en negrita
#     row_group...         filas de título de grupo (tabla resumen)
#     source_notes...      notas y fuente, más chicas
tema_tabla <- function(tabla) {
  tabla |>
    opt_table_font(font = "Arial") |>
    tab_options(
      table.width                       = pct(100),
      table.font.size                   = px(14),
      table.border.top.color            = color_principal,
      table.border.top.width            = px(2),
      column_labels.background.color    = "#eef3f7",
      column_labels.font.weight         = "bold",
      column_labels.border.bottom.color = color_principal,
      column_labels.border.bottom.width = px(1.5),
      table_body.border.bottom.color    = color_principal,
      table_body.border.bottom.width    = px(1.5),
      data_row.padding                  = px(5),
      row_group.font.weight             = "bold",
      row_group.background.color        = "#f7f9fb",
      source_notes.font.size            = px(12)
    )
}