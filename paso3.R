# PASO 3: PROCESAR INFORMACIÓN LABORAL (CORREGIDO)
# ===============================================

# Primero, explorar la estructura de la tabla trabajos
cat("📋 ESTRUCTURA DE LA TABLA TRABAJOS:\n")
cat("Nombres de variables:\n")
print(names(trabajos_2016))
cat("\nPrimeras filas para revisar:\n")
print(head(trabajos_2016[, 1:10]))  # Mostrar primeras 10 columnas

trabajos_2016 |>
  filter(id_trabajo == 1) |>
  select(folioviv, foliohog, numren, htrab, p



trabajos_clean <- trabajos_2016 %>%
  # Solo trabajo principal
  filter(id_trabajo == 1) %>%
  # Seleccionar variables que realmente existen
  select(folioviv, foliohog, numren,
         htrab,        # Horas trabajadas por semana (nombre correcto)
         #pos.to.env(),      # Posición en la ocupación
         scian,        # Sector económico
         emp_ppal     # Tamaño del establecimiento
         # pres_8      # Comentado hasta verificar nombre correcto
  ) #%>%
  mutate(
    # Usar la variable correcta de horas
    horas_semana = htrab,

    # Clasificar sector económico (SCIAN)
    sector = case_when(
      scian >= 11 & scian <= 22 ~ "Primario",
      scian >= 23 & scian <= 33 ~ "Secundario",
      scian >= 43 & scian <= 93 ~ "Terciario",
      TRUE ~ "No especificado"
    ),

    # Tamaño de empresa (verificar codificación)
    tamano_empresa = case_when(
      emp_ppal == 1 ~ "1-5 empleados",
      emp_ppal == 2 ~ "6-10 empleados",
      emp_ppal == 3 ~ "11-50 empleados",
      emp_ppal == 4 ~ "51+ empleados",
      TRUE ~ "No especificado"
    ),

    # Posición laboral (verificar codificación)
    empleado_subordinado = ifelse(pos_ocu %in% c(1, 2), 1, 0),

    # Validar horas trabajadas
    horas_validas = horas_semana >= 5 & horas_semana <= 84 & !is.na(horas_semana)
  ) %>%
  # Filtrar solo registros con horas válidas
  filter(horas_validas) %>%
  select(folioviv, foliohog, numren, horas_semana, sector,
         tamano_empresa, empleado_subordinado)

# Verificar resultado
cat("\n✅ RESULTADO PASO 3:\n")
cat("Filas procesadas:", nrow(trabajos_clean), "\n")
cat("Distribución de horas trabajadas:\n")
print(summary(trabajos_clean$horas_semana))

# PASO 4: PROCESAR VARIABLES EDUCATIVAS Y DEMOGRÁFICAS (VERIFICADO)
# ===============================================

# Primero, explorar estructura de población
cat("\n📋 ESTRUCTURA DE LA TABLA POBLACIÓN:\n")
cat("Nombres de variables educativas:\n")
education_vars <- names(poblacion)[grepl("nivel|grado|educ|escola", names(poblacion), ignore.case = TRUE)]
print(education_vars)

poblacion_clean <- poblacion %>%
  # Filtrar solo integrantes del hogar (excluir empleados domésticos y huéspedes)
  filter(parentesco >= 100 & parentesco < 700) %>%
  # Filtrar edad laboral
  filter(edad >= 14 & edad <= 65) %>%
  # Seleccionar variables base
  select(folioviv, foliohog, numren, edad, sexo, edo_conyug,
         nivelaprob, gradoaprob,
         # Ubicación geográfica si está en esta tabla
         any_of(c("ubica_geo", "ent", "entidad"))) %>%
  mutate(
    # Calcular años de educación
    anos_educacion = case_when(
      nivelaprob == 0 ~ 0,                              # Sin instrucción
      nivelaprob == 1 ~ pmin(gradoaprob, 3, na.rm = TRUE),        # Preescolar
      nivelaprob == 2 ~ 3 + pmin(gradoaprob, 6, na.rm = TRUE),    # Primaria
      nivelaprob == 3 ~ 9 + pmin(gradoaprob, 3, na.rm = TRUE),    # Secundaria
      nivelaprob == 4 ~ 12 + pmin(gradoaprob, 3, na.rm = TRUE),   # Preparatoria
      nivelaprob == 7 ~ 15 + pmin(gradoaprob, 5, na.rm = TRUE),   # Universidad
      nivelaprob == 8 ~ 20 + pmin(gradoaprob, 4, na.rm = TRUE),   # Maestría
      nivelaprob == 9 ~ 24 + pmin(gradoaprob, 4, na.rm = TRUE),   # Doctorado
      TRUE ~ NA_real_
    ),

    # Experiencia potencial (Mincer)
    experiencia = pmax(edad - anos_educacion - 6, 0, na.rm = TRUE),
    experiencia_cuadrada = experiencia^2,

    # Variables demográficas
    hombre = ifelse(sexo == 1, 1, 0),
    mujer = ifelse(sexo == 2, 1, 0),

    # Estado civil (verificar codificación)
    casado = ifelse(edo_conyug %in% c(1, 2), 1, 0),

    # Categorías de edad
    grupo_edad = case_when(
      edad >= 14 & edad <= 25 ~ "14-25",
      edad >= 26 & edad <= 35 ~ "26-35",
      edad >= 36 & edad <= 45 ~ "36-45",
      edad >= 46 & edad <= 55 ~ "46-55",
      edad >= 56 ~ "56+"
    )
  ) %>%
  # Filtrar personas con información educativa válida
  filter(!is.na(anos_educacion))

# Verificar resultado
cat("\n✅ RESULTADO PASO 4:\n")
cat("Filas procesadas:", nrow(poblacion_clean), "\n")
cat("Distribución de años de educación:\n")
print(table(poblacion_clean$anos_educacion))
cat("\nDistribución por sexo:\n")
print(table(poblacion_clean$sexo))

# VERIFICACIONES ADICIONALES
# ===============================================

cat("\n🔍 VERIFICACIONES DE CALIDAD:\n")

# Verificar si las claves coinciden entre tablas
cat("Personas en trabajos_clean:", nrow(trabajos_clean), "\n")
cat("Personas en poblacion_clean:", nrow(poblacion_clean), "\n")

# Ver cuántas personas aparecen en ambas tablas
keys_trabajos <- paste(trabajos_clean$folioviv, trabajos_clean$foliohog, trabajos_clean$numren)
keys_poblacion <- paste(poblacion_clean$folioviv, poblacion_clean$foliohog, poblacion_clean$numren)

coincidencias <- sum(keys_trabajos %in% keys_poblacion)
cat("Personas que aparecen en ambas tablas:", coincidencias, "\n")

# Si hay problemas de unión, mostrar algunos ejemplos
if(coincidencias < min(nrow(trabajos_clean), nrow(poblacion_clean)) * 0.8) {
  cat("⚠️  Posible problema de unión entre tablas\n")
  cat("Revisando primeros registros de cada tabla...\n")
  print("Trabajos:")
  print(head(trabajos_clean[, 1:3]))
  print("Población:")
  print(head(poblacion_clean[, 1:3]))
}
