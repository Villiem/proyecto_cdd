# PASO 3: PROCESAR INFORMACIÓN LABORAL (SIMPLIFICADO)
# ===============================================

trabajos_clean <- trabajos_2016 %>%
  # Solo trabajo principal
  filter(id_trabajo == 1) %>%
  # Seleccionar solo variables que sabemos que existen
  select(folioviv, foliohog, numren,
         htrab,        # Horas trabajadas por semana
         scian         # Sector económico
  ) %>%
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

    # Validar horas trabajadas
    horas_validas = horas_semana >= 5 & horas_semana <= 84 & !is.na(horas_semana)
  ) %>%
  # Filtrar solo registros con horas válidas
  filter(horas_validas) %>%
  select(folioviv, foliohog, numren, horas_semana, sector)

# Verificar resultado
cat("✅ RESULTADO PASO 3:\n")
cat("Filas procesadas:", nrow(trabajos_clean), "\n")
cat("Distribución de horas trabajadas:\n")
print(summary(trabajos_clean$horas_semana))
cat("\nDistribución por sector:\n")
print(table(trabajos_clean$sector))
