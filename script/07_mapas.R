# =========================================================================
# 07 - MAPAS DE INDICADORES
# Mapas de los indicadores ETMI Plus por departamento y por región sanitaria.
# Usa la tabla "indicadores" y las fuentes (fuente_snvs...) de 05_tablas.R,
# la capa de departamentos del IGN, los parámetros del mapa de
# 00_EDITAR_parametros.R y los colores y el tema de 02_estilos.R.
# TÍTULOS: los mapas NO llevan título adentro. El título va en el informe
# (Quarto), numerado: "Mapa 1. S1. Tasa de casos...".
# Los textos largos llevan "\n" (salto de línea) para que no se corten.
# NO EDITAR.
# =========================================================================
#
# OBJETOS PARA EL QUARTO (en el script, cada uno marcado con 🌎)
#
#   Por departamento
#     mapa_s6     S6. Prevalencia materna de la sífilis
#     mapa_c2     C2. Prevalencia materna de infección por T. cruzi
#
#   Por región sanitaria (pocos casos por departamento)
#     mapa_s1_region   S1. Tasa de casos de sífilis congénita
#     mapa_c5_region   C5. Tasa de Chagas congénito
#
#   Casos (círculos)
#     mapa_vih_emb_casos   Embarazadas con VIH por departamento
#
#   Interactivo (solo se ve en informes HTML)
#     mapa_interactivo_prevalencias   S6 y C2, con capas
#
# Qué se mapea y cómo:
#   - S6 y C2 por departamento: el denominador (nacidos vivos) es grande.
#   - S1 y C5 por región: por departamento hay muy pocos casos o pocos niños,
#     y un caso más o menos cambia todo el color.
#   - VIH: sus indicadores son provinciales; se mapean los CASOS de
#     embarazadas con círculos (dónde están los casos, no el riesgo).
# =========================================================================



# =========================================================================
# 1. LA CAPA DE DEPARTAMENTOS
# =========================================================================

# 1.1 Leer la capa y quedarse con la provincia ------------------------------
# archivo_mapa (config): el GeoJSON de la provincia, en mapas/data_ign/.
# En el código INDEC (columna in1), los dos primeros dígitos son la provincia.

departamentos <- read_sf(here("data", archivo_mapa))

mapa_provincia <- departamentos |>
  filter(substr(in1, 1, 2) == codigo_indec_provincia)


# 1.2 Regiones sanitarias ----------------------------------------------------
# A cada departamento se le asigna su región con el diccionario de la config
# (regiones_sanitarias: departamento -> región).
# summarise() sobre un objeto sf agrupado UNE los polígonos de cada región.

mapa_provincia <- mapa_provincia |>
  mutate(region = unname(regiones_sanitarias[nam]))

regiones <- mapa_provincia |>
  group_by(region) |>
  summarise(n_departamentos = n())


# 1.3 Clave para unir el mapa con los indicadores ---------------------------
# El IGN y el SNVS pueden escribir distinto los nombres ("Guaymallén" /
# "GUAYMALLEN"). normalizar() los lleva a mayúsculas, sin tildes y sin
# espacios al principio ni al final, para que coincidan.

normalizar <- function(x) {
  x <- str_to_upper(x)
  x <- chartr("ÁÉÍÓÚÜ", "AEIOUU", x)
  str_trim(x)
}

mapa_provincia <- mapa_provincia |>
  mutate(depto_clave = normalizar(nam))



# =========================================================================
# 2. UNIR EL MAPA CON LOS INDICADORES
# =========================================================================
# Para cada indicador: quedarse con ese código, sacar "Total provincial",
# armar la clave y unir. Se PARTE DEL MAPA (left_join desde el mapa): así
# quedan todos los departamentos aunque alguno no tenga dato (sale en gris),
# y el resultado sigue siendo un mapa (objeto sf).

datos_s6 <- indicadores |>
  filter(codigo == "S6", departamento_residencia != "Total provincial") |>
  mutate(depto_clave = normalizar(departamento_residencia))
mapa_datos_s6 <- mapa_provincia |> left_join(datos_s6, by = "depto_clave")

datos_c2 <- indicadores |>
  filter(codigo == "C2", departamento_residencia != "Total provincial") |>
  mutate(depto_clave = normalizar(departamento_residencia))
mapa_datos_c2 <- mapa_provincia |> left_join(datos_c2, by = "depto_clave")

datos_s1 <- indicadores |>
  filter(codigo == "S1", departamento_residencia != "Total provincial") |>
  mutate(depto_clave = normalizar(departamento_residencia))
mapa_datos_s1 <- mapa_provincia |> left_join(datos_s1, by = "depto_clave")

datos_c5 <- indicadores |>
  filter(codigo == "C5", departamento_residencia != "Total provincial") |>
  mutate(depto_clave = normalizar(departamento_residencia))
mapa_datos_c5 <- mapa_provincia |> left_join(datos_c5, by = "depto_clave")



# =========================================================================
# 3. MAPAS POR DEPARTAMENTO (S6 y C2)
# =========================================================================
# Polígonos pintados de claro (valores bajos) a oscuro (altos), con el borde
# de las regiones encima. Sífilis en azules, Chagas en naranjas.
# scale_fill_steps(): en vez de un degradé continuo, agrupa los valores en
# rangos (n.breaks = cantidad aproximada de cortes), como los mapas de los
# boletines: cada color es un rango que se lee en la referencia.


# S6. Prevalencia materna de la sífilis ------------------------------------

mapa_s6 <- ggplot(mapa_datos_s6) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 0.4) +
  geom_sf(data = regiones, fill = NA, color = "grey25", linewidth = 0.6) +
  scale_fill_steps(low = colores_sifilis["claro"], high = colores_sifilis["oscuro"],
                   n.breaks = 5, na.value = "grey70",
                   labels = label_number(decimal.mark = ",")) +
  labs(
    fill     = "Prevalencia (%)",
    caption  = paste0("Denominador aproximado: nacidos vivos. Líneas oscuras: regiones sanitarias. En gris: sin dato.\n",
                      fuente_snvs_nv)
  ) +
  tema_mapa

# 🌎 PARA EL QUARTO ▶ mapa_s6


# C2. Prevalencia materna de infección por T. cruzi ------------------------

mapa_c2 <- ggplot(mapa_datos_c2) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 0.4) +
  geom_sf(data = regiones, fill = NA, color = "grey25", linewidth = 0.6) +
  scale_fill_steps(low = colores_chagas["claro"], high = colores_chagas["oscuro"],
                   n.breaks = 5, na.value = "grey70",
                   labels = label_number(decimal.mark = ",")) +
  labs(
    fill     = "Prevalencia (%)",
    caption  = paste0("Denominador aproximado: nacidos vivos. Líneas oscuras: regiones sanitarias. En gris: sin dato.\n",
                      fuente_snvs_nv)
  ) +
  tema_mapa

# 🌎 PARA EL QUARTO ▶ mapa_c2



# =========================================================================
# 4. MAPAS POR REGIÓN SANITARIA (S1 y C5)
# =========================================================================
# Para cada región se SUMAN los n y los N de sus departamentos y se calcula
# el valor de nuevo. No se promedian los valores de los departamentos.
#   st_drop_geometry()  saca los polígonos: se suman números, no formas
# Cada región lleva escrito su valor y, entre paréntesis, n / N.
# geom_sf_label(): como geom_sf_text(), pero con un recuadro blanco detrás
# para que el texto se lea sobre cualquier color y sobre los bordes.
#   fill = alpha("white", 0.85)  blanco apenas transparente
#   label.size = 0               el recuadro sin borde


# S1. Tasa de casos de sífilis congénita (por 1.000 NV) ---------------------
# ⚠️ La guía la expresa por 100.000 NV: 1 por 1.000 = 100 por 100.000.

s1_region <- mapa_datos_s1 |>
  st_drop_geometry() |>
  group_by(region) |>
  summarise(n = sum(n, na.rm = TRUE),      # casos de la región
            N = sum(N, na.rm = TRUE)) |>   # nacidos vivos de la región
  mutate(valor = n / N * 1000)

regiones_s1 <- regiones |> left_join(s1_region, by = "region")

mapa_s1_region <- ggplot(regiones_s1) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 1) +
  geom_sf_label(aes(label = paste0(region, "\n",
                                   number(valor, accuracy = 0.01, decimal.mark = ","),
                                   "  (", n, " / ", number(N, big.mark = "."), ")")),
                size = 2.8, color = "grey10", lineheight = 0.9,
                fill = alpha("white", 0.85), label.size = 0) +
  scale_fill_steps(low = colores_sifilis["claro"], high = colores_sifilis["oscuro"],
                   n.breaks = 5, labels = label_number(decimal.mark = ",")) +
  labs(
    fill     = "Casos por 1.000 nacidos vivos",
    caption  = paste0("Entre paréntesis: casos / nacidos vivos. Meta: < 0,5 por 1.000 NV ",
                      "(la guía la expresa como < 50 por 100.000 NV).\n", fuente_snvs_nv)
  ) +
  tema_mapa

# 🌎 PARA EL QUARTO ▶ mapa_s1_region


# C5. Tasa de Chagas congénito (%) -----------------------------------------

c5_region <- mapa_datos_c5 |>
  st_drop_geometry() |>
  group_by(region) |>
  summarise(n = sum(n, na.rm = TRUE),      # niños con Chagas congénito
            N = sum(N, na.rm = TRUE)) |>   # niños de madre T. cruzi+ con diagnóstico cerrado
  mutate(valor = n / N * 100)

regiones_c5 <- regiones |> left_join(c5_region, by = "region")

mapa_c5_region <- ggplot(regiones_c5) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 1) +
  geom_sf_label(aes(label = paste0(region, "\n",
                                   number(valor, accuracy = 0.1, decimal.mark = ","),
                                   " %  (", n, " / ", N, ")")),
                size = 2.8, color = "grey10", lineheight = 0.9,
                fill = alpha("white", 0.85), label.size = 0) +
  scale_fill_steps(low = colores_chagas["claro"], high = colores_chagas["oscuro"],
                   n.breaks = 5, na.value = "grey70",
                   labels = label_number(decimal.mark = ",")) +
  labs(
    fill     = "Tasa (%)",
    caption  = paste0("Entre paréntesis: casos / niños con diagnóstico cerrado (confirmado o descartado).\n",
                      fuente_snvs)
  ) +
  tema_mapa

# 🌎 PARA EL QUARTO ▶ mapa_c5_region



# =========================================================================
# 5. CASOS DE VIH EN EMBARAZADAS (círculos)
# =========================================================================
# No muestra el riesgo sino DÓNDE ESTÁN los casos: un círculo en cada
# departamento con al menos un caso, con el área proporcional a los casos.
# Los departamentos van de fondo en gris.
#   - Caso: embarazada con clasificacion_final "Positivo" (el mismo criterio de V19).
#   - st_point_on_surface(): un punto DENTRO de cada departamento
#     (puede dar un aviso sobre coordenadas: no importa).

casos_vih_emb_depto <- vih_emb |>
  group_by(departamento_residencia) |>
  summarise(casos = sum(clasificacion_final %in% "Positivo"), .groups = "drop") |>
  mutate(depto_clave = normalizar(departamento_residencia))

puntos_vih_emb <- mapa_provincia |>
  left_join(casos_vih_emb_depto, by = "depto_clave") |>
  filter(casos > 0) |>                 # los departamentos sin casos no llevan círculo
  st_point_on_surface()

mapa_vih_emb_casos <- ggplot() +
  geom_sf(data = mapa_provincia, fill = "grey88", color = "white", linewidth = 0.4) +
  geom_sf(data = regiones, fill = NA, color = "grey45", linewidth = 0.6) +
  geom_sf(data = puntos_vih_emb, aes(size = casos),
          color = colores_vih["oscuro"], alpha = 0.6) +
  scale_size_area(max_size = 8,                 # tamaño del círculo más grande
                  breaks   = c(1, 5, 10, 20),   # círculos de muestra en la referencia
                  name     = "Casos") +
  labs(
    caption  = paste0("El área del círculo es proporcional a los casos. Sin círculo: sin casos.\n",
                      "Caso: positivo por laboratorio o por clasificación manual.\n", fuente_snvs)
  ) +
  tema_mapa +
  theme(legend.position        = "inside",        # la referencia dentro del mapa
        legend.position.inside = c(0.85, 0.15))   # abajo a la derecha

# 🌎 PARA EL QUARTO ▶ mapa_vih_emb_casos



# =========================================================================
# 6. MAPA INTERACTIVO (S6 y C2)
# =========================================================================
# leaflet: mapa con fondo, zoom y etiquetas al pasar el mouse. Cada
# indicador es una capa (group) que se prende y apaga desde un menú.
# Las capas se encadenan con |> (no con +) y cada función empieza con add...().
# ⚠️ Solo se ve en informes HTML, no en Word ni PDF.


# 6.1 Preparar: coordenadas, paletas y etiquetas -----------------------------
#   st_transform(4326)  leaflet trabaja siempre en coordenadas WGS84 (4326)
#   colorNumeric()      crea una función que recibe un valor y devuelve un color
#   etiquetas en HTML   <strong> es negrita, <br> es salto de línea

web_s6       <- st_transform(mapa_datos_s6, 4326)
web_c2       <- st_transform(mapa_datos_c2, 4326)
web_regiones <- st_transform(regiones, 4326)

paleta_s6 <- colorNumeric(unname(colores_sifilis), domain = web_s6$valor, na.color = "#b3b3b3")
paleta_c2 <- colorNumeric(unname(colores_chagas),  domain = web_c2$valor, na.color = "#b3b3b3")

etiquetas_s6 <- paste0(
  "<strong>", web_s6$nam, "</strong> (", web_s6$region, ")<br>",
  "S6. Prevalencia de sífilis: ",
  number(web_s6$valor, accuracy = 0.01, decimal.mark = ","), " %<br>",
  "Casos / nacidos vivos: ", web_s6$n, " / ", web_s6$N
)

etiquetas_c2 <- paste0(
  "<strong>", web_c2$nam, "</strong> (", web_c2$region, ")<br>",
  "C2. Prevalencia de T. cruzi: ",
  number(web_c2$valor, accuracy = 0.01, decimal.mark = ","), " %<br>",
  "Casos / nacidos vivos: ", web_c2$n, " / ", web_c2$N
)


# 6.2 El mapa ---------------------------------------------------------------

mapa_interactivo_prevalencias <- leaflet() |>
  addProviderTiles(providers$Esri.WorldGrayCanvas) |>
  # Capa 1: S6
  addPolygons(data = web_s6, group = "S6. Prevalencia de sífilis",
              fillColor = paleta_s6(web_s6$valor), fillOpacity = 0.7,
              color = "white", weight = 1,
              label = lapply(etiquetas_s6, HTML),
              highlightOptions = highlightOptions(weight = 3, color = "black",
                                                  bringToFront = TRUE)) |>
  addLegend(pal = paleta_s6, values = web_s6$valor,
            group = "S6. Prevalencia de sífilis",
            title = "Sífilis (%)", position = "bottomright", na.label = "Sin dato") |>
  # Capa 2: C2
  addPolygons(data = web_c2, group = "C2. Prevalencia de T. cruzi",
              fillColor = paleta_c2(web_c2$valor), fillOpacity = 0.7,
              color = "white", weight = 1,
              label = lapply(etiquetas_c2, HTML),
              highlightOptions = highlightOptions(weight = 3, color = "black",
                                                  bringToFront = TRUE)) |>
  addLegend(pal = paleta_c2, values = web_c2$valor,
            group = "C2. Prevalencia de T. cruzi",
            title = "T. cruzi (%)", position = "bottomright", na.label = "Sin dato") |>
  # Bordes de las regiones
  addPolygons(data = web_regiones, fill = FALSE, color = "grey20", weight = 2) |>
  # Menú de capas: arranca mostrando solo S6
  addLayersControl(overlayGroups = c("S6. Prevalencia de sífilis",
                                     "C2. Prevalencia de T. cruzi"),
                   options = layersControlOptions(collapsed = FALSE)) |>
  hideGroup("C2. Prevalencia de T. cruzi") |>
  addScaleBar(position = "bottomleft", options = scaleBarOptions(imperial = FALSE))

# 🌎 PARA EL QUARTO ▶ mapa_interactivo_prevalencias