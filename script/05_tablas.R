# =========================================================================
# 05 - TABLAS DE INDICADORES
# Calcula los indicadores ETMI Plus y arma sus tablas.
# Códigos, nombres y metas: Guía de indicadores ETMI Plus, Parte B.
# Usa las bases del 04 (vih_cg, sf_emb, ch_cg...), nv_depto del 03,
# fecha_extraccion del 00 y el tema de las tablas (tema_tabla) de 02_estilos.R.
# NO EDITAR.
# =========================================================================
#
# OBJETOS PARA EL QUARTO (en el script, cada uno marcado con 📋)
#
#   Resumen
#     tabla_resumen   los 9 indicadores a nivel provincial
#
#   Tablas de indicadores
#     tabla_v1    V1.  TMI del VIH
#     tabla_v3    V3.  Prueba del VIH en la APN
#     tabla_v19   V19. Prevalencia materna del VIH
#     tabla_s1    S1.  Tasa de sífilis congénita
#     tabla_s2    S2.  Prueba de sífilis en la APN
#     tabla_s6    S6.  Prevalencia materna de la sífilis
#     tabla_c1    C1.  Tamizaje de Chagas en embarazadas
#     tabla_c2    C2.  Prevalencia materna de T. cruzi
#     tabla_c5    C5.  Tasa de Chagas congénito
#
#   Calidad del registro
#     tabla_completitud_semaforo
#
#   Datos (no son tablas para mostrar)
#     ind_v1 ... ind_c5   los números de cada indicador, para citarlos en
#                         el texto del informe
#     indicadores         todos los indicadores juntos: la usan gráficos y mapas
#
# TÍTULOS: las tablas NO llevan título adentro. El título va en el informe
# (Quarto), numerado: "Tabla 1. S1. Tasa de casos...". Adentro de la tabla
# quedan los datos, las notas y la fuente.
# =========================================================================



# 0. Fuentes -----------------------------------------------------------------
# La última nota de cada tabla, gráfico y mapa. Se arman una sola vez acá y
# las usan también 06_graficos.R y 07_mapas.R.
#   fuente_snvs:     indicadores que salen solo del SNVS (V1, C5)
#   fuente_snvs_nv:  indicadores con nacidos vivos en el denominador
# paste0() une los textos sin espacio entre ellos.

fuente_snvs    <- paste0("Fuente: SNVS 2.0, datos provisorios al ", fecha_extraccion,
                         ". Elaboración propia.")
fuente_snvs_nv <- paste0("Fuente: SNVS 2.0, datos provisorios al ", fecha_extraccion,
                         "; nacidos vivos. Elaboración propia.")



# =========================================================================
# 1. VIH
# =========================================================================

# V1. TMI del VIH (provincial) ---------------------------------------------
#   Num: niños con VIH por TMI
#   Den: nacidos de mujeres con VIH con diagnóstico cerrado
ind_v1 <- vih_cg |>
  filter(clasificacion_final %in% c("Positivo", "Negativo")) |>   # diagnóstico cerrado
  summarise(casos                  = sum(clasificacion_final == "Positivo"),
            nacidos_madre_positiva = n(),
            tmi_pct                = round(casos / nacidos_madre_positiva * 100, 1))

tabla_v1 <- ind_v1 |>
  gt(locale = "es") |>
  cols_label(casos                  = "Niños con VIH",
             nacidos_madre_positiva = "Nacidos de madres con VIH",
             tmi_pct                = "TMI (%)") |>
  fmt_number(columns = tmi_pct, decimals = 1) |>
  tab_source_note("Solo niños con diagnóstico cerrado (positivo o negativo).") |>
  tab_source_note("Meta: < 2 % (no amamantados).") |>
  tab_source_note(fuente_snvs) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_v1


# V3. Prueba del VIH en la APN (provincial) --------------------------------
#   Num: embarazadas con prueba del VIH realizada
#   Den: nacidos vivos (aproxima a las embarazadas que dieron a luz)
# ⚠️ La base solo tiene casos notificados: el numerador no incluye a todas las testeadas
ind_v3 <- vih_emb |>
  summarise(testeadas     = sum(n_pruebas > 0),
            nacidos_vivos = sum(nv_depto$nacidos_vivos),
            cobertura_pct = round(testeadas / nacidos_vivos * 100, 1))

tabla_v3 <- ind_v3 |>
  gt(locale = "es") |>
  cols_label(testeadas     = "Embarazadas con prueba",
             nacidos_vivos = "Nacidos vivos",
             cobertura_pct = "Cobertura (%)") |>
  fmt_integer(columns = c(testeadas, nacidos_vivos)) |>
  fmt_number(columns = cobertura_pct, decimals = 1) |>
  tab_source_note("Denominador: nacidos vivos, como aproximación de las embarazadas que dieron a luz. Numerador: solo embarazadas notificadas.") |>
  tab_source_note("Meta: > 95 %.") |>
  tab_source_note(fuente_snvs_nv) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_v3


# V19. Prevalencia materna del VIH (provincial) ----------------------------
#   Num: embarazadas con VIH (laboratorio o clasificación manual: clasificacion_final)
#   Den: nacidos vivos
# ⚠️ El indicador pide embarazadas con prueba realizada
ind_v19 <- vih_emb |>
  summarise(casos           = sum(clasificacion_final %in% "Positivo"),
            nacidos_vivos   = sum(nv_depto$nacidos_vivos),
            prevalencia_pct = round(casos / nacidos_vivos * 100, 2))

tabla_v19 <- ind_v19 |>
  gt(locale = "es") |>
  cols_label(casos           = "Embarazadas con VIH",
             nacidos_vivos   = "Nacidos vivos",
             prevalencia_pct = "Prevalencia (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = prevalencia_pct, decimals = 2) |>
  tab_source_note("Caso: positivo por laboratorio o por clasificación manual. Denominador aproximado: nacidos vivos en lugar de embarazadas con prueba.") |>
  tab_source_note("Sin meta: insumo del análisis.") |>
  tab_source_note(fuente_snvs_nv) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_v19



# =========================================================================
# 2. SÍFILIS
# =========================================================================

# S1. Tasa de sífilis congénita (por departamento) -------------------------
#   Num: casos de sífilis congénita, incluidos los mortinatos asociados
#   Den: nacidos vivos
#   Unidad: por 1.000 nacidos vivos.
#   ⚠️ La guía lo expresa por 100.000 NV (nota C.3): 1 por 1.000 = 100 por 100.000.
#      Meta: < 50 / 100.000 NV, que equivale a < 0,5 / 1.000 NV.
casos_sf_cg_depto <- sf_cg |>
  group_by(departamento_residencia) |>
  summarise(casos = sum(clasificacion_final %in% "Confirmado"))

ind_s1 <- nv_depto |>
  left_join(casos_sf_cg_depto, by = "departamento_residencia") |>
  mutate(casos        = replace_na(casos, 0),
         tasa_x1000 = round(casos / nacidos_vivos * 1000, 2)) |>
  select(departamento_residencia, casos, nacidos_vivos, tasa_x1000) |>
  arrange(desc(tasa_x1000), departamento_residencia)   # de mayor a menor valor

# Fila de total provincial: la tasa se recalcula con los totales
ind_s1 <- ind_s1 |>
  bind_rows(ind_s1 |>
              summarise(departamento_residencia = "Total provincial",
                        casos        = sum(casos),
                        nacidos_vivos = sum(nacidos_vivos),
                        tasa_x1000 = round(casos / nacidos_vivos * 1000, 2)))

tabla_s1 <- ind_s1 |>
  gt(locale = "es") |>
  cols_label(departamento_residencia = "Departamento",
             casos                   = "Casos",
             nacidos_vivos           = "Nacidos vivos",
             tasa_x1000            = "Tasa (por 1.000 NV)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = tasa_x1000, decimals = 2) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Se expresa por 1.000 NV; la guía lo expresa por 100.000 NV (multiplicar por 100 para comparar).") |>
  tab_source_note(fuente_snvs_nv) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_s1


# S2. Prueba de sífilis en la APN (por departamento) -----------------------
#   Num: embarazadas con prueba de sífilis realizada
#   Den: nacidos vivos
# ⚠️ El indicador pide embarazadas que acuden a la APN
testeadas_sf_depto <- sf_emb |>
  group_by(departamento_residencia) |>
  summarise(testeadas = sum(n_pruebas > 0))

ind_s2 <- nv_depto |>
  left_join(testeadas_sf_depto, by = "departamento_residencia") |>
  mutate(testeadas     = replace_na(testeadas, 0),
         cobertura_pct = round(testeadas / nacidos_vivos * 100, 1)) |>
  select(departamento_residencia, testeadas, nacidos_vivos, cobertura_pct) |>
  arrange(desc(cobertura_pct), departamento_residencia)   # de mayor a menor valor

ind_s2 <- ind_s2 |>
  bind_rows(ind_s2 |>
              summarise(departamento_residencia = "Total provincial",
                        testeadas     = sum(testeadas),
                        nacidos_vivos = sum(nacidos_vivos),
                        cobertura_pct = round(testeadas / nacidos_vivos * 100, 1)))

tabla_s2 <- ind_s2 |>
  gt(locale = "es") |>
  cols_label(departamento_residencia = "Departamento",
             testeadas               = "Embarazadas con prueba",
             nacidos_vivos           = "Nacidos vivos",
             cobertura_pct           = "Cobertura (%)") |>
  fmt_integer(columns = c(testeadas, nacidos_vivos)) |>
  fmt_number(columns = cobertura_pct, decimals = 1) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Denominador aproximado: nacidos vivos en lugar de embarazadas en APN. Numerador: solo embarazadas notificadas.") |>
  tab_source_note(fuente_snvs_nv) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_s2


# S6. Prevalencia materna de la sífilis (por departamento) ------------------
#   Num: embarazadas con sífilis detectada (categorias_sf_emb, sobre clasificacion_final)
#   Den: nacidos vivos
# ⚠️ El indicador pide embarazadas con prueba realizada
casos_sf_emb_depto <- sf_emb |>
  group_by(departamento_residencia) |>
  summarise(casos = sum(clasificacion_final %in% categorias_sf_emb))

ind_s6 <- nv_depto |>
  left_join(casos_sf_emb_depto, by = "departamento_residencia") |>
  mutate(casos           = replace_na(casos, 0),
         prevalencia_pct = round(casos / nacidos_vivos * 100, 2)) |>
  select(departamento_residencia, casos, nacidos_vivos, prevalencia_pct) |>
  arrange(desc(prevalencia_pct), departamento_residencia)   # de mayor a menor valor

ind_s6 <- ind_s6 |>
  bind_rows(ind_s6 |>
              summarise(departamento_residencia = "Total provincial",
                        casos           = sum(casos),
                        nacidos_vivos   = sum(nacidos_vivos),
                        prevalencia_pct = round(casos / nacidos_vivos * 100, 2)))

tabla_s6 <- ind_s6 |>
  gt(locale = "es") |>
  cols_label(departamento_residencia = "Departamento",
             casos                   = "Embarazadas con sífilis",
             nacidos_vivos           = "Nacidos vivos",
             prevalencia_pct         = "Prevalencia (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = prevalencia_pct, decimals = 2) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Caso: confirmado o probable, por laboratorio o clasificación manual. Denominador aproximado: nacidos vivos en lugar de embarazadas con prueba.") |>
  tab_source_note("Sin meta: insumo del análisis.") |>
  tab_source_note(fuente_snvs_nv) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_s6



# =========================================================================
# 3. CHAGAS
# =========================================================================

# C1. Tamizaje de Chagas en embarazadas (por departamento) -----------------
#   Num: embarazadas con serología para T. cruzi realizada
#   Den: nacidos vivos
# ⚠️ El indicador pide embarazadas en APN
testeadas_ch_depto <- ch_emb |>
  group_by(departamento_residencia) |>
  summarise(testeadas = sum(!is.na(sero1) | !is.na(sero2) | !is.na(sero3)))

ind_c1 <- nv_depto |>
  left_join(testeadas_ch_depto, by = "departamento_residencia") |>
  mutate(testeadas     = replace_na(testeadas, 0),
         cobertura_pct = round(testeadas / nacidos_vivos * 100, 1)) |>
  select(departamento_residencia, testeadas, nacidos_vivos, cobertura_pct) |>
  arrange(desc(cobertura_pct), departamento_residencia)   # de mayor a menor valor

ind_c1 <- ind_c1 |>
  bind_rows(ind_c1 |>
              summarise(departamento_residencia = "Total provincial",
                        testeadas     = sum(testeadas),
                        nacidos_vivos = sum(nacidos_vivos),
                        cobertura_pct = round(testeadas / nacidos_vivos * 100, 1)))

tabla_c1 <- ind_c1 |>
  gt(locale = "es") |>
  cols_label(departamento_residencia = "Departamento",
             testeadas               = "Embarazadas con serología",
             nacidos_vivos           = "Nacidos vivos",
             cobertura_pct           = "Cobertura (%)") |>
  fmt_integer(columns = c(testeadas, nacidos_vivos)) |>
  fmt_number(columns = cobertura_pct, decimals = 1) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Denominador aproximado: nacidos vivos en lugar de embarazadas en APN. Numerador: solo embarazadas notificadas.") |>
  tab_source_note("Meta: ≥ 95 %.") |>
  tab_source_note(fuente_snvs_nv) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_c1


# C2. Prevalencia materna de T. cruzi (por departamento) -------------------
#   Num: embarazadas con serología reactiva (categorias_ch_emb)
#   Den: nacidos vivos
# ⚠️ El indicador pide embarazadas con serología realizada
casos_ch_emb_depto <- ch_emb |>
  group_by(departamento_residencia) |>
  summarise(casos = sum(clasificacion_final %in% categorias_ch_emb))

ind_c2 <- nv_depto |>
  left_join(casos_ch_emb_depto, by = "departamento_residencia") |>
  mutate(casos           = replace_na(casos, 0),
         prevalencia_pct = round(casos / nacidos_vivos * 100, 2)) |>
  select(departamento_residencia, casos, nacidos_vivos, prevalencia_pct) |>
  arrange(desc(prevalencia_pct), departamento_residencia)   # de mayor a menor valor

ind_c2 <- ind_c2 |>
  bind_rows(ind_c2 |>
              summarise(departamento_residencia = "Total provincial",
                        casos           = sum(casos),
                        nacidos_vivos   = sum(nacidos_vivos),
                        prevalencia_pct = round(casos / nacidos_vivos * 100, 2)))

tabla_c2 <- ind_c2 |>
  gt(locale = "es") |>
  cols_label(departamento_residencia = "Departamento",
             casos                   = "Embarazadas con serología reactiva",
             nacidos_vivos           = "Nacidos vivos",
             prevalencia_pct         = "Prevalencia (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = prevalencia_pct, decimals = 2) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Denominador aproximado: nacidos vivos en lugar de embarazadas con serología.") |>
  tab_source_note("Sin meta: insumo del análisis.") |>
  tab_source_note(fuente_snvs_nv) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_c2


# C5. Tasa de Chagas congénito (por departamento) --------------------------
#   Num: casos de Chagas congénito confirmados
#   Den: nacidos de madres T. cruzi+ con diagnóstico cerrado (confirmados + descartados)
# ⚠️ Los sospechosos y los sin laboratorio quedan afuera: no tienen diagnóstico cerrado.
casos_ch_cg_depto <- ch_cg |>
  filter(clasificacion_final %in% c("Confirmado", "Descartado")) |>   # diagnóstico cerrado
  group_by(departamento_residencia) |>
  summarise(casos                  = sum(clasificacion_final == "Confirmado"),
            nacidos_madre_positiva = n())

# Si un departamento no tiene niños con diagnóstico cerrado, la tasa queda NA (no 0/0)
ind_c5 <- nv_depto |>
  select(departamento_residencia) |>
  left_join(casos_ch_cg_depto, by = "departamento_residencia") |>
  mutate(casos                  = replace_na(casos, 0),
         nacidos_madre_positiva = replace_na(nacidos_madre_positiva, 0),
         tasa_pct               = if_else(nacidos_madre_positiva > 0,
                                          round(casos / nacidos_madre_positiva * 100, 1),
                                          NA_real_)) |>
  arrange(desc(tasa_pct), departamento_residencia)   # de mayor a menor valor (sin dato al final)

ind_c5 <- ind_c5 |>
  bind_rows(ind_c5 |>
              summarise(departamento_residencia = "Total provincial",
                        casos                  = sum(casos),
                        nacidos_madre_positiva = sum(nacidos_madre_positiva),
                        tasa_pct               = round(casos / nacidos_madre_positiva * 100, 1)))

tabla_c5 <- ind_c5 |>
  gt(locale = "es") |>
  cols_label(departamento_residencia = "Departamento",
             casos                   = "Casos confirmados",
             nacidos_madre_positiva  = "Nacidos de madres T. cruzi+",
             tasa_pct                = "Tasa (%)") |>
  fmt_number(columns = tasa_pct, decimals = 1) |>
  sub_missing(missing_text = "—") |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Solo niños con diagnóstico cerrado (confirmado o descartado). —: sin niños con diagnóstico cerrado.") |>
  tab_source_note("Meta: reducir (valor de referencia).") |>
  tab_source_note(fuente_snvs) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_c5



# =========================================================================
# 4. TABLA LARGA DE INDICADORES
# =========================================================================
# Todos los indicadores en una sola tabla, con las mismas columnas:
#   codigo, evento, indicador, departamento_residencia, n, N, valor
# Acá quedan los códigos y nombres de los indicadores para los gráficos
# y los mapas: no se vuelven a escribir en esos scripts.
# transmute(): como mutate(), pero se queda SOLO con las columnas que se nombran.

indicadores <- bind_rows(
  ind_v1 |> transmute(codigo = "V1", evento = "VIH",
                      indicador = "Tasa de transmisión maternoinfantil (TMI) del VIH",
                      departamento_residencia = "Total provincial",
                      n = casos, N = nacidos_madre_positiva, valor = tmi_pct),
  
  ind_v3 |> transmute(codigo = "V3", evento = "VIH",
                      indicador = "Realización de la prueba del VIH en la APN en embarazadas",
                      departamento_residencia = "Total provincial",
                      n = testeadas, N = nacidos_vivos, valor = cobertura_pct),
  
  ind_v19 |> transmute(codigo = "V19", evento = "VIH",
                       indicador = "Prevalencia materna del VIH",
                       departamento_residencia = "Total provincial",
                       n = casos, N = nacidos_vivos, valor = prevalencia_pct),
  
  ind_s1 |> transmute(codigo = "S1", evento = "Sífilis",
                      indicador = "Tasa de casos de sífilis congénita",
                      departamento_residencia,
                      n = casos, N = nacidos_vivos, valor = tasa_x1000),
  
  ind_s2 |> transmute(codigo = "S2", evento = "Sífilis",
                      indicador = "Realización de la prueba de sífilis en la APN",
                      departamento_residencia,
                      n = testeadas, N = nacidos_vivos, valor = cobertura_pct),
  
  ind_s6 |> transmute(codigo = "S6", evento = "Sífilis",
                      indicador = "Prevalencia materna de la sífilis",
                      departamento_residencia,
                      n = casos, N = nacidos_vivos, valor = prevalencia_pct),
  
  ind_c1 |> transmute(codigo = "C1", evento = "Chagas",
                      indicador = "Cobertura de tamizaje de Chagas en embarazadas",
                      departamento_residencia,
                      n = testeadas, N = nacidos_vivos, valor = cobertura_pct),
  
  ind_c2 |> transmute(codigo = "C2", evento = "Chagas",
                      indicador = "Prevalencia materna de infección por T. cruzi",
                      departamento_residencia,
                      n = casos, N = nacidos_vivos, valor = prevalencia_pct),
  
  ind_c5 |> transmute(codigo = "C5", evento = "Chagas",
                      indicador = "Tasa de Chagas congénito (transmisión vertical)",
                      departamento_residencia,
                      n = casos, N = nacidos_madre_positiva, valor = tasa_pct)
)

# 📊 PARA GRÁFICOS Y MAPAS ▶ indicadores



# 4.1 Tabla resumen ---------------------------------------------------------
# Los 9 indicadores a nivel provincial, agrupados por evento, con su unidad.
# tribble(): arma una tabla chica escribiendo fila por fila.

unidades <- tribble(
  ~codigo, ~unidad,
  "V1",    "%",
  "V3",    "%",
  "V19",   "%",
  "S1",    "por 1.000 NV",
  "S2",    "%",
  "S6",    "%",
  "C1",    "%",
  "C2",    "%",
  "C5",    "%"
)

#   groupname_col = "evento"  una fila de título por evento (VIH, Sífilis, Chagas)
#   cols_merge()              junta código e indicador en una sola columna
tabla_resumen <- indicadores |>
  filter(departamento_residencia == "Total provincial") |>
  left_join(unidades, by = "codigo") |>
  select(evento, codigo, indicador, n, N, valor, unidad) |>
  gt(groupname_col = "evento", locale = "es") |>
  cols_merge(columns = c(codigo, indicador), pattern = "{1}. {2}") |>
  cols_label(codigo = "Indicador",
             n      = "n",
             N      = "N",
             valor  = "Valor",
             unidad = "Unidad") |>
  fmt_integer(columns = c(n, N)) |>
  fmt_number(columns = valor, decimals = 2) |>
  sub_missing(missing_text = "—") |>
  cols_align(align = "center", columns = c(n, N, valor, unidad)) |>
  tab_source_note("n: numerador. N: denominador. Valores provinciales. S1 se expresa por 1.000 nacidos vivos (la guía usa 100.000).") |>
  tab_source_note(fuente_snvs_nv) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_resumen

tabla_resumen


# =========================================================================
# 5. CALIDAD DEL REGISTRO: tabla semáforo de completitud
# =========================================================================
# Para cada variable, el % de registros con dato en cada base.
#   - Se calcula sobre las bases del 03 (una fila por prueba, ya limpias),
#     sin filtrar por año ni provincia: muestra cómo viene el registro.
#   - Cuenta como faltante: NA, celda vacía o celda con solo espacios.
#   - En las fechas, una fecha que no se pudo leer en la limpieza también
#     cuenta como faltante.
# Los colores (verde, amarillo, rojo) están en 02_estilos.R.


# 5.1 Bases, variables y umbrales ------------------------------------------
# Los nombres de la lista van a ser las columnas de la tabla: el "_" separa
# evento ("Chagas") y población ("Embarazadas").

tablas <- list(
  "Chagas_Embarazadas"  = ChEmbarazadas_curso,
  "Chagas_Niños"        = ChCongenito_curso,
  "Sífilis_Embarazadas" = SifilisEmbarazadas_curso,
  "Sífilis_Niños"       = SifilisCongenito_curso,
  "VIH_Embarazadas"     = VIHEmbarazadas_curso,
  "VIH_Niños"           = VIHCongenito_curso
)

# Variables que importan para los indicadores (nombres después de clean_names())
vars_clave <- c("sexo_legal", "grupo_etario_diagnostico", "departamento_residencia",
                "fecha_apertura", "fecha_consulta", "fecha_de_toma_de_muestra",
                "establecimiento_de_carga", "tecnica", "resultado",
                "clasificacion_manual_del_caso", "tratamiento")

umbral_verde    <- 0.95   # desde 95 %: verde
umbral_amarillo <- 0.80   # de 80 % a 95 %: amarillo; menos de 80 %: rojo


# 5.2 Calcular la completitud ----------------------------------------------
# completitud_tabla(): para una base, el % de celdas con dato por variable.
#   select(any_of(...))  toma las variables de vars_clave que existan en la base
#   pivot_longer()       pasa a formato largo: una fila por celda
#   summarise()          por variable, celdas con dato / total de celdas

completitud_tabla <- function(base) {
  base |>
    select(any_of(vars_clave)) |>
    mutate(across(everything(), as.character)) |>
    pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
    mutate(valor = str_trim(valor)) |>
    group_by(variable) |>
    summarise(pct = sum(!is.na(valor) & valor != "") / n(), .groups = "drop")
}

# map() aplica la función a cada base de la lista.
# bind_rows(.id = "tabla") las junta y guarda el nombre de cada base en la columna tabla.
completitud <- map(tablas, completitud_tabla) |>
  bind_rows(.id = "tabla")


# 5.3 La tabla semáforo ----------------------------------------------------
# Formato ancho (una columna por base), ordenada por el promedio de cada
# variable: las más incompletas quedan arriba.

semaforo_ancho <- completitud |>
  pivot_wider(names_from = tabla, values_from = pct) |>
  mutate(promedio = rowMeans(across(-variable), na.rm = TRUE)) |>
  arrange(promedio) |>
  select(-promedio)

#   tab_spanner_delim(delim = "_")  encabezado en dos niveles: evento arriba, población abajo
#   data_color(method = "bin")      pinta cada celda según el tramo de los umbrales
#   sub_missing()                   "—" donde la variable no existe en esa base

tabla_completitud_semaforo <- semaforo_ancho |>
  gt(locale = "es") |>
  tab_spanner_delim(delim = "_") |>
  cols_label(variable = "Variable") |>
  fmt_percent(columns = -variable, decimals = 0) |>
  data_color(
    columns  = -variable,
    method   = "bin",
    bins     = c(0, umbral_amarillo, umbral_verde, 1.0001),
    palette  = c(rojo, amarillo, verde),
    na_color = "grey90"
  ) |>
  sub_missing(missing_text = "—") |>
  tab_source_note(paste0(
    "Verde ≥ ", umbral_verde * 100, " %; amarillo ", umbral_amarillo * 100, "-",
    umbral_verde * 100, " %; rojo < ", umbral_amarillo * 100, " %. ",
    "Registros: una fila por prueba, sin filtrar por año ni provincia. ",
    "Faltantes: NA, celdas vacías, celdas con espacios y fechas que no se pudieron leer. ",
    "—: la variable no está en esa base.")) |>
  tab_source_note(fuente_snvs) |>
  tema_tabla()   # estilo común de las tablas (02_estilos.R)

# 📋 PARA EL QUARTO ▶ tabla_completitud_semaforo