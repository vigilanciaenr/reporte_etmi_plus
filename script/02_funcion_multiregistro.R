# =========================================================================
# FUNCIÓN: DE MULTIRREGISTRO A UNA FILA POR CASO
# Entra: base con una fila por prueba.
# Sale:  base con una fila por caso y las muestras/pruebas a lo ancho
#        (m1_fecha, m1_ELISA_resultado_simple, m2_fecha...).
# Los argumentos se definen en 00_EDITAR_parametros.R.
# =========================================================================

reordenar_por_caso <- function(base, cols_caso, col_prueba, diccionario_prueba,
                               patrones_resultado, cols_resultado, col_fecha_ref,
                               cols_muestra = c()) {
  
  # 0. Control de columnas ---------------------------------------------------
  # Si falta alguna columna en la base, frena y dice cuál.
  necesarias <- c("id_evento_caso", "fecha_de_toma_de_muestra", "resultado",
                  col_prueba, cols_caso, cols_muestra,
                  setdiff(cols_resultado, "resultado_simple"))
  
  faltan <- setdiff(necesarias, names(base))
  if (length(faltan) > 0) {
    stop("Faltan estas columnas en la base: ", paste(faltan, collapse = ", "),
         "\nRevisá 00_EDITAR_parametros.R.")
  }
  
  
  # 1. Preparar la base (sigue siendo una fila por prueba) -------------------
  
  # Saca filas idénticas
  base <- base |> distinct()
  
  # Nombre corto de la prueba según el diccionario.
  # coalesce(): si la prueba no está en el diccionario, queda el nombre original.
  base <- base |>
    mutate(prueba = as.character(.data[[col_prueba]]),
           prueba = coalesce(unname(diccionario_prueba[prueba]), prueba))
  
  # Resultado simplificado: recorre los patrones en orden y asigna la
  # primera categoría que coincide. Lo que no coincide con ninguno -> "REVISAR".
  base$resultado_simple <- NA_character_
  for (categoria in names(patrones_resultado)) {
    cumple <- is.na(base$resultado_simple) &
      str_detect(base$resultado, patrones_resultado[[categoria]])
    base$resultado_simple[cumple %in% TRUE] <- categoria
  }
  base$resultado_simple[!is.na(base$resultado) & is.na(base$resultado_simple)] <- "REVISAR"
  
  
  # 2. Tabla de casos (una fila por caso) -----------------------------------
  casos <- base |>
    select(id_evento_caso, all_of(cols_caso)) |>
    distinct()
  
  # Si hay más filas que casos, alguna variable de cols_caso cambia dentro
  # de un mismo caso: frena y dice cuál.
  if (nrow(casos) != n_distinct(base$id_evento_caso)) {
    cambian <- base |>
      group_by(id_evento_caso) |>
      summarise(across(all_of(cols_caso), n_distinct)) |>
      select(-id_evento_caso) |>
      select(where(~ any(.x > 1))) |>
      names()
    stop("Estas variables de cols_caso cambian dentro de un mismo caso: ",
         paste(cambian, collapse = ", "), ". Sacalas de cols_caso en la config.")
  }
  
  # Fecha de referencia: la más temprana de la columna elegida en la config
  fechas_caso <- base |>
    group_by(id_evento_caso) |>
    summarise(fecha_ref = first(sort(.data[[col_fecha_ref]])))
  
  
  # 3. Filas con laboratorio y número de muestra ----------------------------
  # Una muestra = fecha de toma + columnas de cols_muestra.
  # consecutive_id() numera 1, 2, 3... cada combinación distinta dentro del caso.
  con_prueba <- base |>
    filter(if_any(all_of(c("prueba", cols_resultado)), ~ !is.na(.x))) |>
    mutate(prueba = coalesce(prueba, "SinPrueba")) |>
    arrange(id_evento_caso, fecha_de_toma_de_muestra, pick(all_of(cols_muestra))) |>
    group_by(id_evento_caso) |>
    mutate(n_muestra = consecutive_id(
      pick(all_of(c("fecha_de_toma_de_muestra", cols_muestra))))) |>
    ungroup()
  
  
  # 4. Muestras y pruebas a lo ancho ----------------------------------------
  
  # Une valores distintos con ";" para no perder ninguno
  juntar <- function(x) {
    x <- unique(na.omit(as.character(x)))
    if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
  }
  
  # Muestras -> m1_fecha, m1_muestra, m2_fecha...
  muestras <- con_prueba |>
    distinct(id_evento_caso, n_muestra, fecha = fecha_de_toma_de_muestra,
             pick(all_of(cols_muestra)))
  
  ancho_muestras <- muestras |>
    pivot_wider(id_cols     = id_evento_caso,
                names_from  = n_muestra,
                values_from = c(fecha, all_of(cols_muestra)),
                names_glue  = "m{n_muestra}_{.value}",
                names_vary  = "slowest")
  
  # Pruebas -> m1_ELISA_resultado_simple, m1_HAI_...
  # n_filas > 1: la prueba se repitió en la misma muestra (se avisa al final).
  pruebas <- con_prueba |>
    group_by(id_evento_caso, n_muestra, prueba) |>
    summarise(n_filas = n(),
              across(all_of(cols_resultado), juntar),
              .groups = "drop") |>
    mutate(across(all_of(cols_resultado), ~ replace_na(.x, "Sin dato")))
  
  ancho_pruebas <- pruebas |>
    arrange(n_muestra, prueba) |>
    select(-n_filas) |>
    pivot_wider(id_cols     = id_evento_caso,
                names_from  = c(n_muestra, prueba),
                values_from = all_of(cols_resultado),
                names_glue  = "m{n_muestra}_{prueba}_{.value}",
                names_vary  = "slowest")
  
  # Cantidad de muestras y pruebas por caso
  conteos <- con_prueba |>
    group_by(id_evento_caso) |>
    summarise(n_muestras = n_distinct(n_muestra), n_pruebas = n())
  
  
  # 5. Unir todo por caso ---------------------------------------------------
  # Se parte de la tabla de casos: los casos sin laboratorio no se pierden
  # (quedan con 0 muestras y 0 pruebas).
  final <- casos |>
    left_join(conteos, by = "id_evento_caso") |>
    mutate(across(c(n_muestras, n_pruebas), ~ replace_na(.x, 0L))) |>
    left_join(ancho_muestras, by = "id_evento_caso") |>
    left_join(ancho_pruebas,  by = "id_evento_caso") |>
    left_join(fechas_caso,    by = "id_evento_caso")
  
  # Ordena las columnas muestra por muestra: m1_fecha, m1_..., m2_fecha...
  orden <- c()
  for (k in sort(unique(muestras$n_muestra))) {
    m <- paste0("m", k, "_")
    orden <- c(orden,
               paste0(m, c("fecha", cols_muestra)),
               grep(paste0("^", m), names(ancho_pruebas), value = TRUE))
  }
  
  final <- final |>
    select(id_evento_caso, all_of(cols_caso), fecha_ref, n_muestras, n_pruebas,
           any_of(orden), everything())
  
  
  # 6. Avisos (no frenan, solo informan) ------------------------------------
  
  # Resultados sin categoría -> sumarlos a patrones_resultado en la config
  revisar <- unique(base$resultado[base$resultado_simple %in% "REVISAR"])
  if (length(revisar) > 0) {
    message("⚠️ Resultados sin categoría (quedaron 'REVISAR'): ",
            paste(revisar, collapse = ", "))
  }
  
  # Pruebas que no están en el diccionario -> sumarlas en la config
  fuera <- setdiff(unique(na.omit(as.character(base[[col_prueba]]))),
                   names(diccionario_prueba))
  if (length(fuera) > 0) {
    message("⚠️ No están en el diccionario (quedan con su nombre original): ",
            paste(fuera, collapse = ", "))
  }
  
  # Pruebas repetidas en una misma muestra
  repetidas <- sum(pruebas$n_filas > 1)
  if (repetidas > 0) {
    message("⚠️ Pruebas repetidas en una misma muestra: ", repetidas,
            " (sus valores quedaron unidos con ';')")
  }
  
  message("Listo: ", nrow(final), " casos (", nrow(base), " filas de entrada).")
  
  final
}