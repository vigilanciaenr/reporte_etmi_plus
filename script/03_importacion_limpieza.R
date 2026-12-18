

# =========================================================================
# 03 - Importación y limpieza
# =========================================================================


# 1. Importación ------------------------------------------------------------
# Importa todos los archivos de data/ (un objeto por archivo)

list.files(here("data"), pattern = "\\.csv$", ignore.case = TRUE, full.names = TRUE) |>
  import_list(na.strings = c("", "NA")) |>
  list2env(envir = .GlobalEnv)

# 3. Limpieza -----------------------------------------------------------------
# Nombres de columnas, fechas y tildes rotas

limpiar_base <- function(base) {
  
  arreglos_tildes <- c("d¿as" = "días",
                       "a¿os" = "años")
  
  base |>
    clean_names() |>
    mutate(across(starts_with("fecha") & where(is.character), dmy)) |>
    mutate(grupo_etario_diagnostico =
             str_replace_all(grupo_etario_diagnostico, arreglos_tildes))
}

ChCongenito_curso        <- limpiar_base(ChCongenito_curso)
ChEmbarazadas_curso      <- limpiar_base(ChEmbarazadas_curso)
SifilisCongenito_curso   <- limpiar_base(SifilisCongenito_curso)
SifilisEmbarazadas_curso <- limpiar_base(SifilisEmbarazadas_curso)
VIHCongenito_curso       <- limpiar_base(VIHCongenito_curso)
VIHEmbarazadas_curso     <- limpiar_base(VIHEmbarazadas_curso)



# 2. Importación de nacidos vivos ---------------------------------------------
# Nacidos vivos por departamento (DEIS). Archivo, hoja y rango en la config.

nv_depto <- read_excel(here("data", archivo_nv),
                       sheet = hoja_nv,
                       range = rango_nv) |>
  select(departamento_residencia = all_of(col_depto_nv),
         nacidos_vivos           = all_of(col_total_nv)) |>
  filter(!departamento_residencia %in% filas_excluir_nv)



