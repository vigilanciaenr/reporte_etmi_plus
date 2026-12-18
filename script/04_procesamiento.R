# =========================================================================
# 04 - PROCESAMIENTO
# De las bases limpias a los casos del año listos para tablas, gráficos y mapas.
# NO EDITAR. Los parámetros están en 00_EDITAR_parametros.R.
# =========================================================================



# 1. De multirregistro a una fila por caso ---------------------------------

# 1.1 Chagas
ChCongenito_caso <- reordenar_por_caso(ChCongenito_curso,
                                       cols_caso          = cols_caso_ch_cg,
                                       col_prueba         = col_prueba_ch,
                                       diccionario_prueba = tecnicas_ch,
                                       patrones_resultado = patrones_resultado_ch,
                                       cols_resultado     = cols_resultado_ch,
                                       col_fecha_ref      = col_fecha_ref_ch,
                                       cols_muestra       = cols_muestra_ch)

ChEmbarazadas_caso <- reordenar_por_caso(ChEmbarazadas_curso,
                                         cols_caso          = cols_caso_ch_emb,
                                         col_prueba         = col_prueba_ch,
                                         diccionario_prueba = tecnicas_ch,
                                         patrones_resultado = patrones_resultado_ch,
                                         cols_resultado     = cols_resultado_ch,
                                         col_fecha_ref      = col_fecha_ref_ch,
                                         cols_muestra       = cols_muestra_ch)

# 1.2 Sífilis
SifilisCongenito_caso <- reordenar_por_caso(SifilisCongenito_curso,
                                            cols_caso          = cols_caso_sf_cg,
                                            col_prueba         = col_prueba_sf,
                                            diccionario_prueba = tipo_por_tecnica_sf,
                                            patrones_resultado = patrones_resultado_sf,
                                            cols_resultado     = cols_resultado_sf,
                                            col_fecha_ref      = col_fecha_ref_sf,
                                            cols_muestra       = cols_muestra_sf)

SifilisEmbarazadas_caso <- reordenar_por_caso(SifilisEmbarazadas_curso,
                                              cols_caso          = cols_caso_sf_emb,
                                              col_prueba         = col_prueba_sf,
                                              diccionario_prueba = tipo_por_tecnica_sf,
                                              patrones_resultado = patrones_resultado_sf,
                                              cols_resultado     = cols_resultado_sf,
                                              col_fecha_ref      = col_fecha_ref_sf,
                                              cols_muestra       = cols_muestra_sf)

# 1.3 VIH
VIHCongenito_caso <- reordenar_por_caso(VIHCongenito_curso,
                                        cols_caso          = cols_caso_vih_cg,
                                        col_prueba         = col_prueba_vih,
                                        diccionario_prueba = tecnicas_vih,
                                        patrones_resultado = patrones_resultado_vih,
                                        cols_resultado     = cols_resultado_vih,
                                        col_fecha_ref      = col_fecha_ref_vih,
                                        cols_muestra       = cols_muestra_vih)

VIHEmbarazadas_caso <- reordenar_por_caso(VIHEmbarazadas_curso,
                                          cols_caso          = cols_caso_vih_emb,
                                          col_prueba         = col_prueba_vih,
                                          diccionario_prueba = tecnicas_vih,
                                          patrones_resultado = patrones_resultado_vih,
                                          cols_resultado     = cols_resultado_vih,
                                          col_fecha_ref      = col_fecha_ref_vih,
                                          cols_muestra       = cols_muestra_vih)



# 2. Clasificación ---------------------------------------------------------

# 2.1 Chagas
clas_ch_cg <- clasificar_ch_cg(ChCongenito_caso,
                               grupos             = grupos_ch,
                               estadio_confirmado = estadio_confirmado_ch,
                               estadio_descartado = estadio_descartado_ch,
                               meses_corte        = meses_corte_ch,
                               col_nacimiento     = col_fecha_nacimiento_ch,
                               col_fecha_edad     = col_fecha_edad_ch,
                               cols_salida        = cols_salida_ch)

clas_ch_emb <- clasificar_ch_emb(ChEmbarazadas_caso,
                                 grupos      = grupos_ch,
                                 cols_salida = cols_salida_ch)

# 2.2 Sífilis
clas_sf_cg  <- clasificar_sf(SifilisCongenito_caso,
                             tipos       = tipos_sf,
                             cols_salida = cols_salida_sf)

clas_sf_emb <- clasificar_sf(SifilisEmbarazadas_caso,
                             tipos       = tipos_sf,
                             cols_salida = cols_salida_sf)

# 2.3 VIH
clas_vih_cg  <- clasificar_vih(VIHCongenito_caso,   cols_salida = cols_salida_vih)
clas_vih_emb <- clasificar_vih(VIHEmbarazadas_caso, cols_salida = cols_salida_vih)



# 3. Casos del año y clasificación final -----------------------------------
# Deja las bases que usan las tablas, los gráficos y los mapas. Hace dos cosas:
#   - Se queda con los casos del año y la provincia del análisis.
#   - Arma clasificacion_final: combina la clasificación por laboratorio
#     (la de las funciones) con la clasificación manual que carga el equipo
#     de salud en el SNVS. Los indicadores usan SIEMPRE clasificacion_final.
# Los criterios de la clasificación manual están en 00_EDITAR_parametros.R.

# 3.1 VIH
# Congénito: se excluyen los casos invalidados. La clasificación manual no
# cambia la clasificación del laboratorio.
vih_cg <- clas_vih_cg |>
  filter(year(fecha_ref) == anio_analisis,
         provincia_residencia == provincia_analisis,
         !clasificacion_manual_del_caso %in% excluir_manual_vih) |>
  mutate(clasificacion_final = clasificacion)

# Embarazadas: pasa a "Positivo" si la clasificación manual la confirma.
vih_emb <- clas_vih_emb |>
  filter(year(fecha_ref) == anio_analisis,
         provincia_residencia == provincia_analisis) |>
  mutate(clasificacion_final = case_when(
    clasificacion_manual_del_caso %in% positivos_manual_vih ~ "Positivo",
    .default = clasificacion
  ))

# 3.2 Sífilis
# Probables y "sin pruebas reactivas" pasan a "Confirmado" si la
# clasificación manual los confirma.
sf_cg <- clas_sf_cg |>
  filter(year(fecha_ref) == anio_analisis,
         provincia_residencia == provincia_analisis) |>
  mutate(clasificacion_final = case_when(
    clasificacion %in% c("Probable", "Sin pruebas reactivas") &
      clasificacion_manual_del_caso %in% confirmados_manual_sf ~ "Confirmado",
    .default = clasificacion
  ))

sf_emb <- clas_sf_emb |>
  filter(year(fecha_ref) == anio_analisis,
         provincia_residencia == provincia_analisis) |>
  mutate(clasificacion_final = case_when(
    clasificacion %in% c("Probable", "Sin pruebas reactivas") &
      clasificacion_manual_del_caso %in% confirmados_manual_sf ~ "Confirmado",
    .default = clasificacion
  ))

# 3.3 Chagas
# La clasificación manual no cambia la del laboratorio (en congénito, el
# estadio clínico ya se usa dentro de la función).
# ⚠️ Sin filtro por provincia: las tablas de Chagas no tienen provincia_residencia.
ch_cg <- clas_ch_cg |>
  filter(year(fecha_ref) == anio_analisis) |>
  mutate(clasificacion_final = clasificacion)

ch_emb <- clas_ch_emb |>
  filter(year(fecha_ref) == anio_analisis) |>
  mutate(clasificacion_final = clasificacion)