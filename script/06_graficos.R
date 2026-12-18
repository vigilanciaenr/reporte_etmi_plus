# =========================================================================
# 06 - GRÁFICOS DE INDICADORES
# Gráficos de los indicadores ETMI Plus por departamento y casos congénitos
# acumulados en el año (interactivo).
# Usa la tabla "indicadores" y las fuentes (fuente_snvs...) de 05_tablas.R,
# las bases del año del 04 (sf_cg, ch_cg, vih_cg) y los colores y el tema
# de 02_estilos.R.
# TÍTULOS: los gráficos NO llevan título adentro. El título va en el informe
# (Quarto), numerado: "Gráfico 1. S1. Tasa de casos...".
# NO EDITAR.
# =========================================================================
#
# OBJETOS PARA EL QUARTO (en el script, cada uno marcado con 📊)
#
#   Indicadores por departamento
#     graf_s6     S6. Prevalencia materna de la sífilis
#     graf_c2     C2. Prevalencia materna de infección por T. cruzi
#     graf_s1     S1. Tasa de casos de sífilis congénita
#
#   Casos congénitos (interactivo: solo se ve en informes HTML)
#     graf_cg_casos_acum_interactivo
#
# Por qué solo estos indicadores por departamento:
#   - VIH: sus indicadores son provinciales (un solo valor, ya está en la tabla).
#   - C5: muy pocos niños por departamento para un gráfico.
# =========================================================================



# =========================================================================
# 1. INDICADORES POR DEPARTAMENTO
# =========================================================================
# Los tres gráficos tienen el mismo diseño:
#   - barras horizontales, ordenadas de mayor a menor (fct_reorder)
#   - el color repite el valor: más oscuro = más alto (scale_fill_gradient),
#     con el color de cada evento (02_estilos.R): sífilis azul, Chagas naranja
#   - sin la fila "Total provincial": no es un departamento
# Cada gráfico tiene su propio eje: no se comparan largos entre gráficos.
#   expansion(mult = c(0, 0.05))  las barras arrancan en el eje, con un poco de aire a la derecha


# S6. Prevalencia materna de la sífilis ------------------------------------

graf_s6 <- indicadores |>
  filter(codigo == "S6", departamento_residencia != "Total provincial") |>
  ggplot(aes(x = valor, y = fct_reorder(departamento_residencia, valor),
             fill = valor)) +
  geom_col(width = 0.7) +
  scale_x_continuous(n.breaks = 8, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_gradient(low = colores_sifilis["claro"], high = colores_sifilis["oscuro"],
                      guide = "none") +
  labs(
    x = "Embarazadas con sífilis / nacidos vivos (%)", y = NULL,
    caption = paste0("Denominador aproximado: nacidos vivos.\n", fuente_snvs_nv)
  ) +
  tema_etmi

# 📊 PARA EL QUARTO ▶ graf_s6


# C2. Prevalencia materna de infección por T. cruzi ------------------------

graf_c2 <- indicadores |>
  filter(codigo == "C2", departamento_residencia != "Total provincial") |>
  ggplot(aes(x = valor, y = fct_reorder(departamento_residencia, valor),
             fill = valor)) +
  geom_col(width = 0.7) +
  scale_x_continuous(n.breaks = 8, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_gradient(low = colores_chagas["claro"], high = colores_chagas["oscuro"],
                      guide = "none") +
  labs(
    x = "Embarazadas con serología reactiva / nacidos vivos (%)", y = NULL,
    caption = paste0("Denominador aproximado: nacidos vivos.\n", fuente_snvs_nv)
  ) +
  tema_etmi

# 📊 PARA EL QUARTO ▶ graf_c2


# S1. Tasa de casos de sífilis congénita -----------------------------------
# geom_vline(): línea punteada vertical en la meta (0,5 por 1.000 NV).

graf_s1 <- indicadores |>
  filter(codigo == "S1", departamento_residencia != "Total provincial") |>
  ggplot(aes(x = valor, y = fct_reorder(departamento_residencia, valor),
             fill = valor)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0.5, linetype = "dashed", color = gris) +
  scale_x_continuous(n.breaks = 8, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_gradient(low = colores_sifilis["claro"], high = colores_sifilis["oscuro"],
                      guide = "none") +
  labs(
    x = "Casos por 1.000 nacidos vivos", y = NULL,
    caption = paste0("Línea punteada: meta (< 0,5 por 1.000 NV; la guía la expresa como < 50 por 100.000 NV).\n",
                     fuente_snvs_nv)
  ) +
  tema_etmi

# 📊 PARA EL QUARTO ▶ graf_s1



# =========================================================================
# 2. CASOS CONGÉNITOS ACUMULADOS EN EL AÑO (interactivo)
# =========================================================================
# Los casos confirmados de los tres eventos congénitos, sumados mes a mes.
# Con pocos casos por mes, la curva acumulada se lee mejor que los casos de
# cada mes, y al final muestra el total del año.
#   - Casos: los mismos criterios que los indicadores (clasificacion_final).
#   - Mes: el de fecha_ref (fecha de apertura): cuándo se notificó el caso.
# ⚠️ Es interactivo (highcharter): solo se ve en informes HTML, no en Word ni PDF.


# 2.1 Contar los casos por mes ---------------------------------------------
# contar_por_mes(): para una base del año, cuántos casos hubo en cada mes.
#   month()              el número de mes de la fecha (1 a 12)
#   sum(caso)            cuenta los TRUE
#   complete(mes = 1:12) agrega con 0 los meses sin casos

contar_por_mes <- function(tabla) {
  tabla |>
    mutate(mes = month(fecha_ref)) |>
    group_by(mes) |>
    summarise(casos = sum(caso), .groups = "drop") |>
    complete(mes = 1:12, fill = list(casos = 0))
}

# Se marca qué niño es caso, se cuenta por mes y se suma acumulado por evento.
#   cumsum()  suma acumulada: enero, enero + febrero, ...
acumulado_cg <- bind_rows(
  sf_cg  |> mutate(caso = clasificacion_final %in% "Confirmado") |>
    contar_por_mes() |> mutate(evento = "Sífilis"),
  ch_cg  |> mutate(caso = clasificacion_final %in% "Confirmado") |>
    contar_por_mes() |> mutate(evento = "Chagas"),
  vih_cg |> mutate(caso = clasificacion_final %in% "Positivo") |>
    contar_por_mes() |> mutate(evento = "VIH")
) |>
  group_by(evento) |>
  mutate(acumulados = cumsum(casos)) |>
  ungroup()


# 2.2 El gráfico -----------------------------------------------------------
# highcharter recibe cada línea como un vector de números, uno por mes:
# pull() saca la columna acumulados como vector.
# Las capas se encadenan con |> (no con +).
#   hc_add_series(step = "center")  línea en escalera
#   hc_chart(style = ...)           la misma letra que el resto del informe
#   hc_plotOptions(series = ...)    opciones para TODAS las líneas juntas:
#                                   marker enabled = FALSE saca los puntos
#   (sin hc_title: el título va en el informe, numerado)
#   hc_tooltip(shared = TRUE)       al pasar el mouse, los tres eventos juntos
#   hc_exporting()                  menú para descargar la imagen o los datos
#   unname(colores_...["oscuro"])   highcharter necesita el color sin nombre

graf_cg_casos_acum_interactivo <- highchart() |>
  hc_chart(type = "line", style = list(fontFamily = "Arial")) |>
  hc_xAxis(categories = meses_abrev) |>
  hc_plotOptions(series = list(marker = list(enabled = FALSE))) |>   # sin puntos en las líneas
  hc_add_series(name = "Sífilis",
                data = acumulado_cg |> filter(evento == "Sífilis") |> pull(acumulados),
                color = unname(colores_sifilis["oscuro"]), step = "center") |>
  hc_add_series(name = "Chagas",
                data = acumulado_cg |> filter(evento == "Chagas") |> pull(acumulados),
                color = unname(colores_chagas["oscuro"]), step = "center") |>
  hc_add_series(name = "VIH",
                data = acumulado_cg |> filter(evento == "VIH") |> pull(acumulados),
                color = unname(colores_vih["oscuro"]), step = "center") |>
  hc_yAxis(title = list(text = "Casos acumulados"), min = 0, allowDecimals = FALSE) |>
  hc_tooltip(shared = TRUE) |>
  hc_credits(enabled = TRUE, text = fuente_snvs) |>   # la fuente, abajo a la derecha
  hc_exporting(enabled = TRUE)

# 📊 PARA EL QUARTO ▶ graf_cg_casos_acum_interactivo