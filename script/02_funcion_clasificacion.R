# =========================================================================
# FUNCIONES DE CLASIFICACIÓN
# Una por evento (en Chagas, una por base). Este archivo NO se edita:
# los criterios que se pueden cambiar están en 00_EDITAR_parametros.R.
#
# Todas reciben la tabla de una fila por caso (salida de reordenar_por_caso())
# y siguen tres pasos:
#   PASO 1. RESUMEN        -> qué dieron las pruebas de cada caso
#   PASO 2. CLASIFICACIÓN  -> case_when(): cada caso se queda con la PRIMERA
#                             condición que cumple. El orden es la prioridad.
#   PASO 3. SALIDA         -> id_evento_caso + cols_salida (config) +
#                             las columnas que arma la función + clasificacion
# =========================================================================



# =========================================================================
# AYUDANTES
# =========================================================================

# hay_valor() -------------------------------------------------------------
# Para cada caso: ¿alguna de estas celdas contiene `valor`? -> TRUE / FALSE
# Usa str_detect() y no == porque hay celdas unidas con ";" ("Negativo;Positivo").
# rowSums() cuenta los TRUE de cada fila; > 0 = "al menos uno".

hay_valor <- function(celdas, valor) {
  
  # Sin columnas para mirar -> FALSE para todos
  if (ncol(celdas) == 0) return(rep(FALSE, nrow(celdas)))
  
  rowSums(mutate(celdas, across(everything(), ~ str_detect(.x, valor))),
          na.rm = TRUE) > 0
}


# resultado_grupo() -------------------------------------------------------
# Resultado de un GRUPO de pruebas en todas las muestras del caso:
#   "Positivo" si alguna dio positivo (un positivo gana)
#   "Negativo" si ninguna dio positivo y alguna dio negativo
#   NA         si el caso no tiene pruebas del grupo
# Busca las columnas que terminan en "_<prueba>_resultado_simple".

resultado_grupo <- function(base_caso, pruebas) {
  
  celdas <- base_caso |>
    select(ends_with(paste0("_", pruebas, "_resultado_simple"), ignore.case = FALSE))
  
  case_when(
    hay_valor(celdas, "Positivo") ~ "Positivo",
    hay_valor(celdas, "Negativo") ~ "Negativo",
    TRUE                          ~ NA_character_
  )
}



# =========================================================================
# CHAGAS
# =========================================================================
# Grupos (grupos_ch en la config): directo, sero1, sero2, sero3.
# Dos técnicas positivas del mismo grupo cuentan como UNA serología positiva.
# Para contar grupos: (sero1 %in% "Positivo") da TRUE/FALSE y al sumar TRUE = 1.
# Se usa %in% y no == porque con NA, == da NA y la suma daría NA.


# clasificar_ch_emb() -----------------------------------------------------
# Chagas en embarazadas.

clasificar_ch_emb <- function(base_caso, grupos, cols_salida) {
  
  base_caso |>
    mutate(
      
      # PASO 1. RESUMEN
      directo = resultado_grupo(base_caso, grupos$directo),
      sero1   = resultado_grupo(base_caso, grupos$sero1),
      sero2   = resultado_grupo(base_caso, grupos$sero2),
      sero3   = resultado_grupo(base_caso, grupos$sero3),
      
      n_sero_pos = (sero1 %in% "Positivo") + (sero2 %in% "Positivo") + (sero3 %in% "Positivo"),
      n_sero_neg = (sero1 %in% "Negativo") + (sero2 %in% "Negativo") + (sero3 %in% "Negativo"),
      
      # PASO 2. CLASIFICACIÓN
      clasificacion = case_when(
        directo %in% "Positivo" ~ "Confirmado",       # se vio el parásito
        n_sero_pos >= 2         ~ "Confirmado",       # va antes que descartado
        n_sero_neg >= 2         ~ "Descartado",
        n_pruebas == 0          ~ "Sin laboratorio",
        TRUE                    ~ "A revisar"         # una sola serología, etc.
      )
    ) |>
    
    # PASO 3. SALIDA
    select(id_evento_caso, all_of(cols_salida), n_pruebas,
           directo, sero1, sero2, sero3, n_sero_pos, n_sero_neg,
           clasificacion)
}


# clasificar_ch_cg() ------------------------------------------------------
# Chagas congénito. Igual que embarazadas, más la EDAD del bebé:
# la serología solo cuenta desde `meses_corte` meses (antes puede detectar
# anticuerpos de la madre). El método directo cuenta a cualquier edad.
#
# La edad se mide desde la fecha de nacimiento; si no hay, desde la fecha
# de col_fecha_edad (config). ⚠️ Es una aproximación: en bebés más grandes
# subestima la edad y pueden quedar "Sospechoso" casos cuya serología cuenta.
#
# Las serologías de muestras tomadas ANTES del corte no se cuentan: se
# borran en una copia de la tabla (base_sero) antes de resumir los grupos.

clasificar_ch_cg <- function(base_caso, grupos,
                             estadio_confirmado, estadio_descartado,
                             meses_corte, col_nacimiento = c(),
                             col_fecha_edad, cols_salida) {
  
  # PASO 1a. FECHAS
  
  # Fecha de la última muestra: la más reciente de m1_fecha, m2_fecha...
  # do.call(pmax, ...) le pasa a pmax() todas esas columnas juntas.
  fechas <- base_caso |> select(matches("^m\\d+_fecha$"))
  if (ncol(fechas) == 0) {
    fecha_ultima_muestra <- as.Date(rep(NA, nrow(base_caso)))
  } else {
    fecha_ultima_muestra <- do.call(pmax, c(fechas, na.rm = TRUE))
  }
  
  # Fecha de nacimiento: si la config no la indica, queda vacía (NA)
  if (length(col_nacimiento) == 0) {
    nacimiento <- as.Date(rep(NA, nrow(base_caso)))
  } else {
    nacimiento <- base_caso[[col_nacimiento]]
  }
  
  # Referencia (nacimiento o, si falta, col_fecha_edad) y fecha de corte.
  # %m+% suma meses sin pasarse de mes (31/01 + 1 mes = 28/02).
  fecha_referencia <- coalesce(nacimiento, base_caso[[col_fecha_edad]])
  fecha_corte      <- fecha_referencia %m+% months(meses_corte)
  
  # PASO 1b. SEROLOGÍA SOLO DESDE EL CORTE
  # Copia de la tabla donde se borran (NA) los resultados de las muestras
  # tomadas antes del corte. La serología se calcula con esta copia; el
  # método directo, con la tabla completa.
  #   str_remove(..., "fecha$")      "m1_fecha" -> "m1_"
  #   startsWith() / endsWith()      columnas de resultado de esa muestra
  #   (fecha >= corte) %in% TRUE     TRUE solo si la muestra es del corte en adelante
  base_sero <- base_caso
  for (col_fecha in names(fechas)) {
    m <- str_remove(col_fecha, "fecha$")
    cols_res <- names(base_caso)[startsWith(names(base_caso), m) &
                                   endsWith(names(base_caso), "_resultado_simple")]
    cuenta <- (base_caso[[col_fecha]] >= fecha_corte) %in% TRUE
    base_sero[!cuenta, cols_res] <- NA
  }
  
  base_caso |>
    mutate(
      
      # PASO 1c. EDAD
      fecha_ultima_muestra = fecha_ultima_muestra,
      fecha_referencia     = fecha_referencia,
      fecha_corte          = fecha_corte,
      
      # ¿La última muestra es posterior al corte?
      mayor_corte = case_when(
        fecha_ultima_muestra >= fecha_corte ~ "Sí",
        fecha_ultima_muestra <  fecha_corte ~ "No",
        TRUE                                ~ "No se sabe"   # sin fecha de muestra
      ),
      
      # PASO 1d. RESUMEN DE PRUEBAS
      directo = resultado_grupo(base_caso, grupos$directo),   # todas las muestras
      sero1   = resultado_grupo(base_sero, grupos$sero1),     # solo desde el corte
      sero2   = resultado_grupo(base_sero, grupos$sero2),
      sero3   = resultado_grupo(base_sero, grupos$sero3),
      n_sero_pos = (sero1 %in% "Positivo") + (sero2 %in% "Positivo") + (sero3 %in% "Positivo"),
      n_sero_neg = (sero1 %in% "Negativo") + (sero2 %in% "Negativo") + (sero3 %in% "Negativo"),
      
      # PASO 2. CLASIFICACIÓN
      clasificacion = case_when(
        estadio_clinico %in% estadio_confirmado ~ "Confirmado",   # el estadio clínico manda
        estadio_clinico %in% estadio_descartado ~ "Descartado",
        directo %in% "Positivo"                 ~ "Confirmado",   # a cualquier edad
        mayor_corte == "Sí" & n_sero_pos >= 2   ~ "Confirmado",
        mayor_corte == "Sí" & n_sero_neg >= 2   ~ "Descartado",
        n_pruebas == 0                          ~ "Sin laboratorio",
        mayor_corte == "No"                     ~ "Sospechoso",   # antes del corte
        TRUE                                    ~ "A revisar"
      )
    ) |>
    
    # PASO 3. SALIDA
    select(id_evento_caso, all_of(cols_salida), n_pruebas,
           estadio_clinico,
           fecha_referencia, fecha_corte, fecha_ultima_muestra, mayor_corte,
           directo, sero1, sero2, sero3, n_sero_pos, n_sero_neg,
           clasificacion)
}



# =========================================================================
# SÍFILIS
# =========================================================================

# clasificar_sf() ---------------------------------------------------------
# Congénita y embarazadas. Tipos de prueba (tipos_sf en la config):
#   trep: treponémicas   notrep: no treponémicas
# ⚠️ Congénita: criterio provisorio, igual al de embarazadas.

clasificar_sf <- function(base_caso, tipos, cols_salida) {
  
  base_caso |>
    mutate(
      
      # PASO 1. RESUMEN
      trep   = resultado_grupo(base_caso, tipos$trep),
      notrep = resultado_grupo(base_caso, tipos$notrep),
      
      n_tipos_positivos = (trep %in% "Positivo") + (notrep %in% "Positivo"),
      
      # PASO 2. CLASIFICACIÓN
      clasificacion = case_when(
        n_tipos_positivos == 2                        ~ "Confirmado",
        n_tipos_positivos == 1                        ~ "Probable",
        n_pruebas == 0                                ~ "Sin laboratorio",
        trep %in% "Negativo" | notrep %in% "Negativo" ~ "Sin pruebas reactivas",
        TRUE                                          ~ "A revisar"   # sin resultado legible
      )
    ) |>
    
    # PASO 3. SALIDA
    select(id_evento_caso, all_of(cols_salida), n_pruebas,
           trep, notrep, n_tipos_positivos,
           clasificacion)
}



# =========================================================================
# VIH
# =========================================================================

# clasificar_vih() --------------------------------------------------------
# Congénito y embarazadas. Mira TODAS las pruebas del caso juntas.
# ⚠️ Criterio simplificado: no distingue tamizaje de confirmación ni excluye
# la serología en menores de 18 meses (anticuerpos maternos).

clasificar_vih <- function(base_caso, cols_salida) {
  
  celdas <- base_caso |> select(ends_with("_resultado_simple"))
  
  base_caso |>
    mutate(
      
      # PASO 1. RESUMEN
      hay_positivo      = hay_valor(celdas, "Positivo"),
      hay_indeterminado = hay_valor(celdas, "Indeterminado"),
      hay_negativo      = hay_valor(celdas, "Negativo"),
      
      # PASO 2. CLASIFICACIÓN
      clasificacion = case_when(
        hay_positivo      ~ "Positivo",
        n_pruebas == 0    ~ "Sin laboratorio",
        hay_indeterminado ~ "Indeterminado",
        hay_negativo      ~ "Negativo",
        TRUE              ~ "Sin resultado"
      )
    ) |>
    
    # PASO 3. SALIDA
    select(id_evento_caso, all_of(cols_salida), n_pruebas,
           hay_positivo, hay_indeterminado, hay_negativo,
           clasificacion)
}