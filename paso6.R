# PASO 6: PROCESAR mmsi_2016 (MÓDULO DE MOVILIDAD SOCIAL) - ROBUSTO
# ===============================================

library(janitor)  # Para limpiar nombres de variables

mmsi_2016_vars <- NULL
if (!is.null(mmsi_2016)) {

  cat("🔄 PROCESANDO mmsi_2016 (Movilidad Social)\n")
  cat("Variables originales (primeras 10):\n")
  print(names(mmsi_2016)[1:10])

  # Limpiar nombres de variables para hacerlos consistentes
  mmsi_2016_clean <- mmsi_2016 %>%
    clean_names() %>%           # Convierte a snake_case
    rename_with(tolower)        # Todo a minúsculas

  cat("\nVariables después de limpiar (primeras 10):\n")
  print(names(mmsi_2016_clean)[1:10])

  # Buscar las variables que necesitamos de forma flexible
  # Buscar folioviv (puede ser folioviv, foliovi, etc.)
  folio_viv_var <- names(mmsi_2016_clean)[grepl("foliovi", names(mmsi_2016_clean))]
  folio_hog_var <- names(mmsi_2016_clean)[grepl("foliohog", names(mmsi_2016_clean))]
  id_persona_var <- names(mmsi_2016_clean)[grepl("id_pobla|numren", names(mmsi_2016_clean))]
  educ_padre_var <- names(mmsi_2016_clean)[grepl("p3_5n", names(mmsi_2016_clean))]

  cat("\n🔍 Variables encontradas:\n")
  cat("Folio vivienda:", folio_viv_var, "\n")
  cat("Folio hogar:", folio_hog_var, "\n")
  cat("ID persona:", id_persona_var, "\n")
  cat("Educación padre:", educ_padre_var, "\n")

  # Verificar que encontramos las variables necesarias
  if(length(folio_viv_var) == 0 || length(folio_hog_var) == 0 ||
     length(id_persona_var) == 0 || length(educ_padre_var) == 0) {
    cat("❌ Error: No se encontraron todas las variables necesarias\n")
    cat("Variables disponibles en mmsi_2016:\n")
    print(names(mmsi_2016_clean))
    return(NULL)
  }

  # Seleccionar y renombrar variables
  mmsi_2016_vars <- mmsi_2016_clean %>%
    select(
      folioviv = all_of(folio_viv_var[1]),      # Tomar la primera coincidencia
      foliohog = all_of(folio_hog_var[1]),
      numren = all_of(id_persona_var[1]),       # Renombrar a numren
      p3_5n = all_of(educ_padre_var[1])
    ) %>%

    mutate(
      # Asegurar que las llaves sean del mismo tipo que en otras tablas
      folioviv = as.character(folioviv),
      foliohog = as.character(foliohog),
      numren = as.character(numren),

      # Limpiar y convertir P3_5N (escolaridad del padre)
      p3_5n_clean = case_when(
        as.character(p3_5n) == "99" ~ NA_character_,  # No sabe
        as.character(p3_5n) == "b" ~ NA_character_,   # Blanco por pase
        TRUE ~ as.character(p3_5n)
      ),

      # Convertir a numérico
      p3_5n_num = as.numeric(p3_5n_clean),

      # Convertir códigos de educación del padre a años de educación
      anos_educ_padre = case_when(
        p3_5n_num == 0 ~ 0,      # Ninguno
        p3_5n_num == 1 ~ 3,      # Preescolar
        p3_5n_num == 2 ~ 6,      # Primaria
        p3_5n_num == 3 ~ 9,      # Secundaria
        p3_5n_num == 4 ~ 12,     # Preparatoria
        p3_5n_num == 5 ~ 12,     # Normal básica
        p3_5n_num == 6 ~ 9,      # Técnico con primaria
        p3_5n_num == 7 ~ 12,     # Técnico con secundaria
        p3_5n_num == 8 ~ 15,     # Técnico con preparatoria
        p3_5n_num == 9 ~ 16,     # Normal licenciatura
        p3_5n_num == 10 ~ 16,    # Licenciatura
        p3_5n_num == 11 ~ 18,    # Maestría
        p3_5n_num == 12 ~ 21,    # Doctorado
        TRUE ~ NA_real_
      )
    ) %>%

    # Seleccionar variables finales
    select(folioviv, foliohog, numren, anos_educ_padre) %>%

    # Filtrar casos válidos
    filter(!is.na(anos_educ_padre))

  cat("\n✅ mmsi_2016 procesado:\n")
  cat("Registros con educación del padre válida:", nrow(mmsi_2016_vars), "\n")
  cat("Distribución de años de educación del padre:\n")
  print(table(mmsi_2016_vars$anos_educ_padre))

} else {
  cat("⚠️  mmsi_2016 no disponible\n")
}

# Verificar las llaves para unión
if (!is.null(mmsi_2016_vars)) {
  cat("\n🔍 VERIFICACIÓN DE LLAVES:\n")
  cat("Primeros registros de mmsi_2016:\n")
  print(head(mmsi_2016_vars))

  # Verificar tipos de variables de las llaves
  cat("\nTipos de variables de llaves en mmsi_2016:\n")
  cat("folioviv:", class(mmsi_2016_vars$folioviv), "\n")
  cat("foliohog:", class(mmsi_2016_vars$foliohog), "\n")
  cat("numren:", class(mmsi_2016_vars$numren), "\n")

  # Verificar algunos valores para debug
  cat("\nEjemplos de valores de llaves:\n")
  cat("folioviv:", head(mmsi_2016_vars$folioviv, 3), "\n")
  cat("foliohog:", head(mmsi_2016_vars$foliohog, 3), "\n")
  cat("numren:", head(mmsi_2016_vars$numren, 3), "\n")
}
