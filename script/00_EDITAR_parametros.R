# =========================================================================
# 00 - EDICIÓN DE PARÁMETROS
# Único script que se edita. Cada evento tiene la misma estructura:
#   a. Diccionarios   b. Columnas   c. Criterios de clasificación
# ⚠️ = decisión pendiente o valor que hay que revisar
# =========================================================================



# =========================================================================
# 0. GENERALES
# =========================================================================

# Año y provincia del análisis ---------------------------------------------
anio_analisis      <- 2025
provincia_analisis <- "Mendoza"
fecha_extraccion   <- "09/12/2026"


# Nacidos vivos (DEIS) -----------------------------------------------------
archivo_nv   <- "Estadistica Na_vivo institucionalizados-2023-2025.xlsx"
hoja_nv      <- "Análisis completo"
rango_nv     <- "A119:G141"                # ⚠️ Cambia con el año: revisar en el Excel

col_depto_nv <- "Residencia de la madre"   # columna con el departamento
col_total_nv <- "Total"                    # columna con los nacidos vivos

# Filas que no son departamentos
filas_excluir_nv <- c("Mendoza (depto. ignorado)", "Otras provincias",
                      "Otros países", "Total")


# Mapa ---------------------------------------------------------------------
# Capa de departamentos de la provincia, en mapas/data_ign/
archivo_mapa           <- "departamentos_mendoza.geojson"
codigo_indec_provincia <- "50"   # dos primeros dígitos del código INDEC (Mendoza = 50)

# Regiones sanitarias: departamento -> región
# Los nombres, tal como vienen en la capa del IGN (columna nam)
regiones_sanitarias <- c(
  "Capital"        = "Metropolitana Norte",
  "Guaymallén"     = "Metropolitana Norte",
  "Las Heras"      = "Metropolitana Norte",
  "Lavalle"        = "Metropolitana Norte",
  "Godoy Cruz"     = "Metropolitana Sur",
  "Luján de Cuyo"  = "Metropolitana Sur",
  "Maipú"          = "Metropolitana Sur",
  "San Martín"     = "Este",
  "Rivadavia"      = "Este",
  "Junín"          = "Este",
  "Santa Rosa"     = "Este",
  "La Paz"         = "Este",
  "Tunuyán"        = "Valle de Uco",
  "Tupungato"      = "Valle de Uco",
  "San Carlos"     = "Valle de Uco",
  "San Rafael"     = "Sur",
  "General Alvear" = "Sur",
  "Malargüe"       = "Sur"
)



# =========================================================================
# 1. CHAGAS (_ch)
# =========================================================================

# 1a. Diccionarios ---------------------------------------------------------

# Técnica -> nombre corto
tecnicas_ch <- c(
  "PCR"                                 = "PCR",
  "ELISA"                               = "ELISA",
  "Quimioluminiscencia"                 = "QL",
  "Hemoaglutinación Indirecta (HAI)"    = "HAI",
  "Microhematocrito"                    = "MH",
  "Microstrout"                         = "Microstrout",
  "Micrométodo"                         = "Micrometodo",
  "Gota fresca"                         = "GotaFresca",
  "InmunoFluorescencia Indirecta (IFI)" = "IFI",
  "Electroquimioluminiscencia"          = "ECLIA"
)

# Resultado -> resultado_simple
patrones_resultado_ch <- c(
  "Negativo"      = "^(Negativo|No detectable|No reactivo|Ausencia)",  # ⚠️ Ausencia: a confirmar
  "Positivo"      = "^(Positivo|Detectable|Reactivo)",
  "Indeterminado" = "^(Indeterminado|En estudio)",                     # ⚠️ En estudio: a decidir
  "No procesada"  = "^No procesada"
)


# 1b. Columnas -------------------------------------------------------------

col_prueba_ch     <- "tecnica"             # qué prueba es
cols_muestra_ch   <- c("muestra")          # junto con la fecha, definen una muestra
cols_resultado_ch <- c("resultado_simple") # qué se guarda de cada prueba
col_fecha_ref_ch  <- "fecha_apertura"      # fecha para los indicadores

# Fecha de nacimiento (solo congénito): completar si se usa, si no dejar c()
col_fecha_nacimiento_ch <- c()

# Congénito: fecha para aproximar la edad cuando falta el nacimiento
# (tiene que estar en cols_caso_ch_cg)
col_fecha_edad_ch <- "fecha_apertura"

# Variables del caso (un valor por caso)
cols_caso_ch_cg <- c(
  "nro_doc", "sexo_legal", "edad_diagnostico", "grupo_etario_diagnostico",
  "departamento_residencia",
  "evento", "fecha_apertura", "fecha_consulta", "establecimiento_de_carga",
  "clasificacion_manual_del_caso", "estadio_clinico", "tratamiento",
  "dni_del_responsable_a_cargo",
  col_fecha_nacimiento_ch                  # no tocar
)

cols_caso_ch_emb <- c(
  "nro_doc", "sexo_legal", "edad_diagnostico", "grupo_etario_diagnostico",
  "departamento_residencia",
  "evento", "fecha_apertura", "fecha_consulta", "establecimiento_de_carga",
  "clasificacion_manual_del_caso", "estadio_clinico", "tratamiento",
  "dni_del_responsable_a_cargo"
)

# Columnas que pasan a la tabla de clasificación
cols_salida_ch <- c("fecha_ref", "departamento_residencia",
                    "clasificacion_manual_del_caso", "nro_doc",
                    "dni_del_responsable_a_cargo")


# 1c. Criterios de clasificación -------------------------------------------

# Grupos de técnicas (con los nombres cortos de tecnicas_ch)
grupos_ch <- list(
  directo = c("PCR", "MH", "Microstrout", "Micrometodo", "GotaFresca"),
  sero1   = c("HAI"),
  sero2   = c("ELISA", "QL", "ECLIA"),
  sero3   = c("IFI")
)

# Congénito: textos de estadio_clinico que ya definen el caso
estadio_confirmado_ch <- c("Diagnóstico positivo por parasitología constatado",
                           "Diagnóstico positivo por 2 técnicas serológicas")
estadio_descartado_ch <- c("Serología negativa por 2 técnicas a partir de 10 m")

# Congénito: edad de corte en meses
meses_corte_ch <- 10

# Embarazadas: clasificaciones que cuentan como serología reactiva
categorias_ch_emb <- c("Confirmado")



# =========================================================================
# 2. SÍFILIS (_sf)
# =========================================================================

# 2a. Diccionarios ---------------------------------------------------------

# Técnica -> tipo de prueba
tipo_por_tecnica_sf <- c(
  "VDRL"                       = "NoTreponemica",
  "USR"                        = "NoTreponemica",
  "RPR"                        = "NoTreponemica",
  "EIA"                        = "Treponemica",
  "EIA-IgG"                    = "Treponemica",
  "Electroquimioluminiscencia" = "Treponemica",
  "FTA - Abs"                  = "Treponemica",
  "Inmunocromatografía"        = "Treponemica",
  "Métodos Rápidos"            = "Treponemica",
  "Quimioluminiscencia"        = "Treponemica",
  "TP-HA"                      = "Treponemica",
  "TP-PA"                      = "Treponemica"
)

# Resultado -> resultado_simple
patrones_resultado_sf <- c(
  "Negativo"      = "^(No reactivo|Negativo|No detectable)",
  "Positivo"      = "^(Reactivo|Detectable|Positivo)",
  "Indeterminado" = "^(Indeterminado|En estudio)",
  "No procesada"  = "^No procesada"        # ⚠️ a decidir
)


# 2b. Columnas -------------------------------------------------------------

col_prueba_sf     <- "tecnica"
cols_muestra_sf   <- c()                   # sin tipo de muestra: una muestra = una fecha
cols_resultado_sf <- c("tecnica", "resultado", "resultado_simple")
col_fecha_ref_sf  <- "fecha_apertura"

# Variables del caso (un valor por caso)
cols_caso_sf_cg <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

cols_caso_sf_emb <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

# Columnas que pasan a la tabla de clasificación
cols_salida_sf <- c("fecha_ref", "departamento_residencia", "provincia_residencia",
                    "clasificacion_manual_del_caso", "nro_doc")


# 2c. Criterios de clasificación -------------------------------------------

# Tipos de prueba (con los valores de tipo_por_tecnica_sf)
tipos_sf <- list(
  trep   = "Treponemica",
  notrep = "NoTreponemica"
)

# Embarazadas: clasificaciones que cuentan como sífilis detectada
categorias_sf_emb <- c("Confirmado", "Probable")

# Clasificaciones manuales que confirman un caso
confirmados_manual_sf <- c("Caso confirmado por criterio epidemiológico",
                           "Caso confirmado por criterio clínico",
                           "Caso de Sífilis congénita confirmada por laboratorio")



# =========================================================================
# 3. VIH (_vih)
# =========================================================================

# 3a. Diccionarios ---------------------------------------------------------

# Técnica -> nombre corto
tecnicas_vih <- c(
  "ELISA"               = "ELISA",
  "Quimioluminiscencia" = "QL",
  "Test rápido"         = "TR",
  "RT-PCR"              = "RTPCR"
)

# Resultado -> resultado_simple
patrones_resultado_vih <- c(
  "Negativo"      = "^(No reactivo|No detectable|Negativo)",
  "Positivo"      = "^(Reactivo|Detectable|Positivo)",     # incluye "Reactivo 1/8"
  "Indeterminado" = "^(Indeterminado|En estudio)",         # ⚠️ a decidir
  "No procesada"  = "^No procesada"                        # ⚠️ a decidir
)


# 3b. Columnas -------------------------------------------------------------

col_prueba_vih     <- "tecnica"
cols_muestra_vih   <- c()                  # sin tipo de muestra: una muestra = una fecha
cols_resultado_vih <- c("determinacion", "resultado_simple")  # anticuerpos ≠ carga viral
col_fecha_ref_vih  <- "fecha_apertura"

# Variables del caso (un valor por caso)
cols_caso_vih_cg <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

cols_caso_vih_emb <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

# Columnas que pasan a la tabla de clasificación
cols_salida_vih <- c("fecha_ref", "departamento_residencia", "provincia_residencia",
                     "clasificacion_manual_del_caso", "nro_doc")


# 3c. Criterios de clasificación -------------------------------------------

# Clasificaciones manuales que confirman un caso
positivos_manual_vih <- c("Caso confirmado de VIH")

# Clasificaciones manuales que se excluyen
excluir_manual_vih   <- c("Caso invalidado por epidemiología")