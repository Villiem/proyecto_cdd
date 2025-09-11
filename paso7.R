# PASO 7: MERGE COMPLETO DE TODAS LAS BASES
# ===============================================

cat("🔗 PASO 7: UNIENDO TODAS LAS BASES DE DATOS\n")
cat("=" %>% rep(50) %>% paste(collapse=""), "\n")

# Verificar que todas las bases estén disponibles
cat("📋 VERIFICANDO BASES DISPONIBLES:\n")
bases_disponibles <- list(
  "poblacion_clean" = exists("poblacion_clean"),
  "ingresos_laborales" = exists("ingresos_laborales"),
  "trabajos_clean" = exists("trabajos_clean"),
  "hogar_vars" = exists("hogar_vars"),
  "mmsi_2016_vars" = exists("mmsi_2016_vars") && !is.null(mmsi_2016_vars)
)

for(base in names(bases_disponibles)) {
  status <- ifelse(bases_disponibles[[base]], "✅", "❌")
  cat(status, base, "\n")
}

if(!all(bases_disponibles[1:4])) {
  stop("❌ Error: Faltan bases esenciales para el merge")
}

# ESTRATEGIA DE MERGE
cat("\n🎯 ESTRATEGIA DE MERGE:\n")
cat("1. Base principal: POBLACIÓN (nivel persona)\n")
cat("2. Inner join: INGRESOS LABORALES (solo personas con ingresos)\n")
cat("3. Inner join: TRABAJOS (solo personas con info laboral)\n")
cat("4. Left join: CONCENTRADOHOGAR (características del hogar)\n")
if(bases_disponibles[["mmsi_2016_vars"]]) {
  cat("5. Left join: MMSI (educación de padres como instrumento)\n")
}

# PASO 7.1: MERGE PRINCIPAL (POBLACIÓN + INGRESOS + TRABAJOS)
# ===============================================

cat("\n🔗 MERGE PRINCIPAL (Nivel Persona):\n")

# Empezar con población como base
base_retornos <- poblacion_clean %>%
  # Inner join con ingresos laborales (solo personas con ingresos laborales)
  inner_join(ingresos_laborales,
             by = c("folioviv", "foliohog", "numren"),
             suffix = c("", "_ing")) %>%
  # Inner join con trabajos (solo personas con información laboral)
  inner_join(trabajos_clean,
             by = c("folioviv", "foliohog", "numren"),
             suffix = c("", "_trab"))

cat("Después del merge principal:\n")
cat("  Registros:", nrow(base_retornos), "\n")
cat("  Variables:", ncol(base_retornos), "\n")

# Verificar distribución por tipo de trabajador
cat("\nDistribución por tipo de trabajador:\n")
print(table(base_retornos$tipo_trabajador))

# PASO 7.2: AGREGAR CARACTERÍSTICAS DEL HOGAR
# ===============================================

cat("\n🏠 AGREGANDO CARACTERÍSTICAS DEL HOGAR:\n")

base_retornos <- base_retornos %>%
  # Left join con características del hogar (todas las personas deben tener hogar)
  left_join(hogar_vars,
            by = c("folioviv", "foliohog"),
            suffix = c("", "_hogar"))

cat("Después de agregar hogar:\n")
cat("  Registros:", nrow(base_retornos), "\n")
cat("  Variables:", ncol(base_retornos), "\n")

# Verificar si todas las personas tienen información del hogar
personas_sin_hogar <- sum(is.na(base_retornos$factor))
if(personas_sin_hogar > 0) {
  cat("⚠️  ADVERTENCIA:", personas_sin_hogar, "personas sin información del hogar\n")
} else {
  cat("✅ Todas las personas tienen información del hogar\n")
}

# PASO 7.3: AGREGAR MMSI (SI ESTÁ DISPONIBLE)
# ===============================================

if(bases_disponibles[["mmsi_2016_vars"]]) {
  cat("\n🔄 AGREGANDO MMSI (Movilidad Social):\n")

  base_retornos <- base_retornos %>%
    # Left join con MMSI (no todas las personas tienen MMSI)
    left_join(mmsi_2016_vars,
              by = c("folioviv", "foliohog", "numren"),
              suffix = c("", "_mmsi"))

  cat("Después de agregar MMSI:\n")
  cat("  Registros:", nrow(base_retornos), "\n")
  cat("  Variables:", ncol(base_retornos), "\n")

  # Verificar cuántas personas tienen información MMSI
  personas_con_mmsi <- sum(!is.na(base_retornos$anos_educ_padre))
  cat("  Personas con educación del padre:", personas_con_mmsi,
      sprintf("(%.1f%%)\n", 100 * personas_con_mmsi / nrow(base_retornos)))

} else {
  cat("\n⚠️  MMSI no disponible - continuando sin variables instrumentales\n")
}

# PASO 7.4: CREAR VARIABLES FINALES
# ===============================================

cat("\n⚙️  CREANDO VARIABLES FINALES:\n")

base_retornos <- base_retornos %>%
  mutate(
    # Variable dependiente principal: salario por hora
    salario_hora = ingreso_laboral_mensual / (horas_semana * 4.33),
    log_salario_hora = log(salario_hora),
    log_salario_mensual = log(ingreso_laboral_mensual),

    # Variables educativas adicionales
    anos_educacion_cuadrada = anos_educacion^2,

    # Categorías educativas
    nivel_educativo = case_when(
      anos_educacion <= 6 ~ "Primaria o menos",
      anos_educacion <= 9 ~ "Secundaria",
      anos_educacion <= 12 ~ "Preparatoria",
      anos_educacion <= 16 ~ "Universidad",
      anos_educacion > 16 ~ "Posgrado",
      TRUE ~ "No especificado"
    ),

    # Variables de experiencia categóricas
    experiencia_categoria = case_when(
      experiencia <= 5 ~ "0-5 años",
      experiencia <= 10 ~ "6-10 años",
      experiencia <= 20 ~ "11-20 años",
      experiencia > 20 ~ "20+ años",
      TRUE ~ "No especificado"
    ),

    # Deciles de ingreso per cápita del hogar (DESPUÉS del merge)
    decil_ingreso_hogar = ntile(ing_percapita, 10),
    quintil_ingreso_hogar = ntile(ing_percapita, 5),

    # Variables dummy para análisis
    universidad = ifelse(anos_educacion >= 15, 1, 0),
    preparatoria_mas = ifelse(anos_educacion >= 12, 1, 0)
  )

# PASO 7.5: FILTROS FINALES DE CALIDAD
# ===============================================

cat("\n🔍 APLICANDO FILTROS FINALES:\n")

# Mostrar distribución antes de filtros
cat("Antes de filtros:", nrow(base_retornos), "registros\n")

# Estadísticas de salario por hora para determinar outliers
q01_salario <- quantile(base_retornos$salario_hora, 0.01, na.rm = TRUE)
q99_salario <- quantile(base_retornos$salario_hora, 0.99, na.rm = TRUE)

cat("Salario por hora - Percentil 1:", round(q01_salario, 2), "\n")
cat("Salario por hora - Percentil 99:", round(q99_salario, 2), "\n")

# Aplicar filtros
base_retornos_final <- base_retornos %>%
  filter(
    # Filtros básicos de validez
    !is.na(log_salario_hora),
    !is.na(anos_educacion),
    !is.na(experiencia),
    !is.na(horas_semana),

    # Filtros de outliers
    salario_hora >= q01_salario,
    salario_hora <= q99_salario,

    # Filtros de rangos razonables
    experiencia >= 0 & experiencia <= 50,
    horas_semana >= 5 & horas_semana <= 84,
    anos_educacion >= 0 & anos_educacion <= 25,

    # Filtro de factor de expansión válido
    !is.na(factor) & factor > 0
  )

cat("Después de filtros:", nrow(base_retornos_final), "registros\n")
cat("Registros eliminados:", nrow(base_retornos) - nrow(base_retornos_final), "\n")

# PASO 7.6: VERIFICACIÓN FINAL
# ===============================================

cat("\n📊 VERIFICACIÓN FINAL DE LA BASE:\n")

# Estadísticas básicas
variables_clave <- c("edad", "anos_educacion", "experiencia",
                     "ingreso_laboral_mensual", "salario_hora", "horas_semana")

for(var in variables_clave) {
  if(var %in% names(base_retornos_final)) {
    media <- mean(base_retornos_final[[var]], na.rm = TRUE)
    mediana <- median(base_retornos_final[[var]], na.rm = TRUE)
    cat(sprintf("%-25s: Media = %8.2f, Mediana = %8.2f\n", var, media, mediana))
  }
}

# Distribuciones categóricas
cat("\n📚 DISTRIBUCIÓN POR NIVEL EDUCATIVO:\n")
print(table(base_retornos_final$nivel_educativo))

cat("\n🏭 DISTRIBUCIÓN POR SECTOR:\n")
print(table(base_retornos_final$sector))

cat("\n👔 DISTRIBUCIÓN POR TIPO DE TRABAJADOR:\n")
print(table(base_retornos_final$tipo_trabajador))

if("anos_educ_padre" %in% names(base_retornos_final)) {
  personas_con_instrumento <- sum(!is.na(base_retornos_final$anos_educ_padre))
  cat("\n🔧 VARIABLES INSTRUMENTALES:\n")
  cat("Personas con educación del padre:", personas_con_instrumento,
      sprintf("(%.1f%%)\n", 100 * personas_con_instrumento / nrow(base_retornos_final)))
}

# Asignar resultado final
cat("\n💾 ASIGNANDO RESULTADO FINAL...\n")
assign("base_retornos_educacion", base_retornos_final, envir = .GlobalEnv)

cat("\n🎉 ¡MERGE COMPLETADO EXITOSAMENTE!\n")
cat("Base final disponible como: base_retornos_educacion\n")
cat("Registros finales:", nrow(base_retornos_final), "\n")
cat("Variables finales:", ncol(base_retornos_final), "\n")
