# PASO 5: CARACTERÍSTICAS DEL HOGAR Y DISEÑO MUESTRAL
# ===============================================

cat("🏠 PROCESANDO concentrado_2016HOGAR...\n")

# Verificar variables disponibles
cat("Variables disponibles en concentrado_2016hogar (primeras 20):\n")
print(names(concentrado_2016)[1:20])

hogar_vars <- concentrado_2016 %>%
  select(
    # Llaves de identificación
    folioviv, foliohog,

    # Variables del diseño muestral (ESENCIALES)
    est_dis,        # Estrato de diseño
    upm,           # Unidad primaria de muestreo
    factor,        # Factor de expansión

    # Variables geográficas
    ubica_geo,     # Ubicación geográfica
    tam_loc,       # Tamaño de localidad

    # Variables socioeconómicas del hogar
    ing_cor,       # Ingreso corriente del hogar
    tot_integ,     # Total de integrantes

    # Características del jefe del hogar
    sexo_jefe,     # Sexo del jefe
    edad_jefe,     # Edad del jefe
    educa_jefe,    # Educación del jefe

    # Variables de ingreso laboral del hogar
    trabajo,       # Ingreso por trabajo subordinado del hogar
    sueldos        # Sueldos del hogar
  ) %>%
  mutate(
    # Variables geográficas procesadas
    entidad = substr(ubica_geo, 1, 2),

    # Área urbana/rural
    area = case_when(
      tam_loc %in% c("1", "2") ~ "Urbana",
      tam_loc %in% c("3", "4") ~ "Rural",
      TRUE ~ "No especificado"
    ),

    # Variables socioeconómicas
    ing_percapita = ing_cor / tot_integ,
    log_ing_percapita = log(pmax(ing_percapita, 1)),  # Evitar log(0)

    # Características del jefe procesadas
    jefe_hombre = ifelse(sexo_jefe == 1, 1, 0),
    jefe_mujer = ifelse(sexo_jefe == 2, 1, 0),

    # Categorías de educación del jefe
    educa_jefe_cat = case_when(
      educa_jefe %in% c("01", "02", "03", "04") ~ "Básica o menos",
      educa_jefe %in% c("05", "06") ~ "Secundaria",
      educa_jefe %in% c("07", "08") ~ "Preparatoria",
      educa_jefe %in% c("09", "10") ~ "Universidad",
      educa_jefe == "11" ~ "Posgrado",
      TRUE ~ "No especificado"
    ),

    # Variables de contexto laboral del hogar
    trabajo_hogar_pc = trabajo / tot_integ,
    sueldos_hogar_pc = sueldos / tot_integ,

    # Asegurar que las variables del diseño muestral sean del tipo correcto
    est_dis = as.character(est_dis),
    upm = as.character(upm),
    factor = as.numeric(factor),

    # Convertir llaves a character para consistencia
    folioviv = as.character(folioviv),
    foliohog = as.character(foliohog)
  )

# Verificar resultado
cat("\n✅ RESULTADO PASO 5:\n")
cat("Filas procesadas:", nrow(hogar_vars), "\n")

# Verificar variables del diseño muestral
cat("\nVariables del diseño muestral:\n")
cat("est_dis - Valores únicos:", length(unique(hogar_vars$est_dis)), "\n")
cat("upm - Valores únicos:", length(unique(hogar_vars$upm)), "\n")
cat("factor - Rango:", range(hogar_vars$factor, na.rm = TRUE), "\n")

# Verificar variables geográficas
cat("\nDistribución por área:\n")
print(table(hogar_vars$area))

# Verificar educación del jefe
cat("\nDistribución por educación del jefe:\n")
print(table(hogar_vars$educa_jefe_cat))

# Verificar variables socioeconómicas
cat("\nResumen de ingresos del hogar:\n")
cat("Ingreso corriente - Media:", round(mean(hogar_vars$ing_cor, na.rm = TRUE), 0), "\n")
cat("Ingreso per cápita - Media:", round(mean(hogar_vars$ing_percapita, na.rm = TRUE), 0), "\n")

# Mostrar primeros registros para verificar
cat("\nPrimeros registros:\n")
print(head(hogar_vars[, c("folioviv", "foliohog", "factor", "entidad", "area", "educa_jefe_cat")]))

cat("\n📊 Variables disponibles para el análisis:\n")
cat("✓ Diseño muestral: est_dis, upm, factor\n")
cat("✓ Geográficas: entidad, area\n")
cat("✓ Socioeconómicas: ing_percapita, educa_jefe_cat\n")
cat("✓ Contexto laboral: trabajo_hogar_pc, sueldos_hogar_pc\n")

