# PASO 8: ESTADÍSTICAS DESCRIPTIVAS FINALES
# ===============================================

library(survey)  # Para muestreo complejo
library(knitr)   # Para tablas bonitas

cat("📊 PASO 8: ESTADÍSTICAS DESCRIPTIVAS FINALES\n")
cat("=" %>% rep(60) %>% paste(collapse=""), "\n")

# Verificar que la base final existe
if(!exists("base_retornos_educacion")) {
  stop("❌ Error: base_retornos_educacion no existe. Ejecutar PASO 7 primero.")
}

datos <- base_retornos_educacion

cat("📋 INFORMACIÓN GENERAL DE LA BASE:\n")
cat("Número de observaciones:", nrow(datos), "\n")
cat("Número de variables:", ncol(datos), "\n")
cat("Período:", "ENIGH 2016", "\n")

# PASO 8.1: CONFIGURAR DISEÑO MUESTRAL COMPLEJO
# ===============================================

cat("\n🎯 CONFIGURANDO DISEÑO MUESTRAL COMPLEJO:\n")

# Crear objeto de diseño muestral
diseño_muestral <- svydesign(
  id = ~upm,                    # Unidad primaria de muestreo
  strata = ~est_dis,           # Estratos
  weights = ~factor,           # Factor de expansión
  data = datos,
  nest = TRUE                  # Estratos anidados en UPMs
)

cat("✅ Diseño muestral configurado\n")
cat("Número de estratos:", length(unique(datos$est_dis)), "\n")
cat("Número de UPMs:", length(unique(datos$upm)), "\n")
cat("Rango de factores de expansión:", range(datos$factor), "\n")

# PASO 8.2: ESTADÍSTICAS DESCRIPTIVAS BÁSICAS (CON MUESTREO COMPLEJO)
# ===============================================

cat("\n📊 ESTADÍSTICAS DESCRIPTIVAS (MUESTREO COMPLEJO):\n")

# Variables continuas clave
variables_continuas <- c("edad", "anos_educacion", "experiencia",
                         "horas_semana", "ingreso_laboral_mensual",
                         "salario_hora", "ing_percapita")

# Función para estadísticas con muestreo complejo
calc_stats_survey <- function(var_name, diseño) {
  formula_var <- as.formula(paste("~", var_name))

  media <- svymean(formula_var, diseño, na.rm = TRUE)
  total <- svytotal(formula_var, diseño, na.rm = TRUE)
  quantiles <- svyquantile(formula_var, diseño,
                           quantiles = c(0.25, 0.5, 0.75), na.rm = TRUE)

  return(list(
    media = coef(media)[1],
    se_media = SE(media)[1],
    mediana = coef(quantiles)[2],
    q25 = coef(quantiles)[1],
    q75 = coef(quantiles)[3],
    total = coef(total)[1]
  ))
}

# Calcular estadísticas para variables continuas
stats_continuas <- data.frame(
  Variable = character(),
  Media = numeric(),
  SE_Media = numeric(),
  Q25 = numeric(),
  Mediana = numeric(),
  Q75 = numeric(),
  Total_Poblacional = numeric(),
  stringsAsFactors = FALSE
)

for(var in variables_continuas) {
  if(var %in% names(datos)) {
    stats <- calc_stats_survey(var, diseño_muestral)
    stats_continuas <- rbind(stats_continuas, data.frame(
      Variable = var,
      Media = round(stats$media, 2),
      SE_Media = round(stats$se_media, 3),
      Q25 = round(stats$q25, 2),
      Mediana = round(stats$mediana, 2),
      Q75 = round(stats$q75, 2),
      Total_Poblacional = round(stats$total, 0),
      stringsAsFactors = FALSE
    ))
  }
}

cat("\n📈 VARIABLES CONTINUAS (Con diseño muestral):\n")
print(kable(stats_continuas, format = "simple"))

# PASO 8.3: DISTRIBUCIONES CATEGÓRICAS (CON MUESTREO COMPLEJO)
# ===============================================

cat("\n📊 DISTRIBUCIONES CATEGÓRICAS (MUESTREO COMPLEJO):\n")

# Función para tablas de frecuencia con muestreo complejo
tabla_freq_survey <- function(var_name, diseño) {
  formula_var <- as.formula(paste("~", var_name))
  freq_tabla <- svytable(formula_var, diseño)
  prop_tabla <- prop.table(freq_tabla) * 100

  resultado <- data.frame(
    Categoria = names(freq_tabla),
    Frecuencia = as.numeric(freq_tabla),
    Porcentaje = round(as.numeric(prop_tabla), 1),
    stringsAsFactors = FALSE
  )
  return(resultado)
}

# Variables categóricas clave
variables_categoricas <- c("nivel_educativo", "sector", "area",
                           "educa_jefe_cat", "tipo_trabajador")

for(var in variables_categoricas) {
  if(var %in% names(datos)) {
    cat("\n🔸", toupper(gsub("_", " ", var)), ":\n")
    tabla <- tabla_freq_survey(var, diseño_muestral)
    print(kable(tabla, format = "simple"))
  }
}

# PASO 8.4: ESTADÍSTICAS POR NIVEL EDUCATIVO
# ===============================================

cat("\n🎓 ESTADÍSTICAS POR NIVEL EDUCATIVO:\n")

# Salario promedio por nivel educativo
salario_por_educacion <- svyby(~salario_hora, ~nivel_educativo,
                               diseño_muestral, svymean, na.rm = TRUE)

# Experiencia promedio por nivel educativo
experiencia_por_educacion <- svyby(~experiencia, ~nivel_educativo,
                                   diseño_muestral, svymean, na.rm = TRUE)

# Combinar resultados
stats_educacion <- data.frame(
  Nivel_Educativo = rownames(salario_por_educacion),
  Salario_Hora_Promedio = round(coef(salario_por_educacion), 2),
  SE_Salario = round(SE(salario_por_educacion), 3),
  Experiencia_Promedio = round(coef(experiencia_por_educacion), 1),
  SE_Experiencia = round(SE(experiencia_por_educacion), 2),
  stringsAsFactors = FALSE
)

print(kable(stats_educacion, format = "simple"))

# PASO 8.5: ESTADÍSTICAS POR GÉNERO
# ===============================================

cat("\n👫 ESTADÍSTICAS POR GÉNERO:\n")

# Crear variable de género más clara
datos$genero <- ifelse(datos$hombre == 1, "Hombre", "Mujer")

# Actualizar diseño muestral
diseño_muestral <- update(diseño_muestral, genero = datos$genero)

# Salario por género
salario_por_genero <- svyby(~salario_hora, ~genero, diseño_muestral, svymean, na.rm = TRUE)
educacion_por_genero <- svyby(~anos_educacion, ~genero, diseño_muestral, svymean, na.rm = TRUE)
experiencia_por_genero <- svyby(~experiencia, ~genero, diseño_muestral, svymean, na.rm = TRUE)

stats_genero <- data.frame(
  Genero = rownames(salario_por_genero),
  Salario_Hora = round(coef(salario_por_genero), 2),
  SE_Salario = round(SE(salario_por_genero), 3),
  Anos_Educacion = round(coef(educacion_por_genero), 1),
  SE_Educacion = round(SE(educacion_por_genero), 2),
  Experiencia = round(coef(experiencia_por_genero), 1),
  SE_Experiencia = round(SE(experiencia_por_genero), 2),
  stringsAsFactors = FALSE
)

print(kable(stats_genero, format = "simple"))

# PASO 8.6: CORRELACIONES BÁSICAS
# ===============================================

cat("\n🔗 CORRELACIONES ENTRE VARIABLES CLAVE:\n")

# Variables para matriz de correlación
vars_correlacion <- c("log_salario_hora", "anos_educacion", "experiencia",
                      "experiencia_cuadrada", "horas_semana", "log_ing_percapita")

# Filtrar variables que existen
vars_existentes <- vars_correlacion[vars_correlacion %in% names(datos)]

# Matriz de correlación (sin pesos por simplicidad)
matriz_corr <- cor(datos[vars_existentes], use = "pairwise.complete.obs")
matriz_corr_round <- round(matriz_corr, 3)

cat("Matriz de correlaciones:\n")
print(kable(matriz_corr_round, format = "simple"))

# PASO 8.7: VERIFICACIÓN DE VARIABLES INSTRUMENTALES
# ===============================================

if("anos_educ_padre" %in% names(datos) && sum(!is.na(datos$anos_educ_padre)) > 0) {
  cat("\n🔧 ESTADÍSTICAS DE VARIABLES INSTRUMENTALES:\n")

  # Actualizar diseño para incluir solo observaciones con MMSI
  datos_mmsi <- datos[!is.na(datos$anos_educ_padre), ]
  diseño_mmsi <- svydesign(
    id = ~upm, strata = ~est_dis, weights = ~factor,
    data = datos_mmsi, nest = TRUE
  )

  # Estadísticas de educación del padre
  stats_padre <- calc_stats_survey("anos_educ_padre", diseño_mmsi)

  cat("Educación del padre:\n")
  cat("  Media:", round(stats_padre$media, 2), "años\n")
  cat("  Mediana:", round(stats_padre$mediana, 1), "años\n")
  cat("  Observaciones:", nrow(datos_mmsi), "\n")

  # Correlación educación padre-hijo
  corr_padre_hijo <- cor(datos_mmsi$anos_educacion, datos_mmsi$anos_educ_padre,
                         use = "pairwise.complete.obs")
  cat("  Correlación educación padre-hijo:", round(corr_padre_hijo, 3), "\n")

} else {
  cat("\n⚠️  Variables instrumentales no disponibles\n")
}

# PASO 8.8: RESUMEN EJECUTIVO
# ===============================================

cat("\n📋 RESUMEN EJECUTIVO:\n")
cat("=" %>% rep(40) %>% paste(collapse=""), "\n")

# Estadísticas clave
media_salario <- round(mean(datos$salario_hora, na.rm = TRUE), 2)
media_educacion <- round(mean(datos$anos_educacion, na.rm = TRUE), 1)
media_experiencia <- round(mean(datos$experiencia, na.rm = TRUE), 1)

cat("🎯 MUESTRA FINAL:\n")
cat("  • Observaciones:", nrow(datos), "\n")
cat("  • Población representada:", round(sum(datos$factor)/1000000, 1), "millones\n")
cat("  • Período: ENIGH 2016\n")

cat("\n💰 VARIABLES DEPENDIENTES:\n")
cat("  • Salario por hora promedio: $", media_salario, "\n")
cat("  • Rango salario hora (P10-P90): $",
    round(quantile(datos$salario_hora, 0.1, na.rm = TRUE), 2), " - $",
    round(quantile(datos$salario_hora, 0.9, na.rm = TRUE), 2), "\n")

cat("\n🎓 VARIABLE INDEPENDIENTE PRINCIPAL:\n")
cat("  • Años de educación promedio:", media_educacion, "\n")
cat("  • Rango educación (P10-P90):",
    round(quantile(datos$anos_educacion, 0.1, na.rm = TRUE), 1), "-",
    round(quantile(datos$anos_educacion, 0.9, na.rm = TRUE), 1), "años\n")

cat("\n⚒️  CONTROLES:\n")
cat("  • Experiencia promedio:", media_experiencia, "años\n")
cat("  • % Hombres:", round(mean(datos$hombre, na.rm = TRUE) * 100, 1), "%\n")
cat("  • % Área urbana:", round(mean(datos$area == "Urbana", na.rm = TRUE) * 100, 1), "%\n")

instrumentos_disponibles <- sum(!is.na(datos$anos_educ_padre))
if(instrumentos_disponibles > 0) {
  cat("\n🔧 VARIABLES INSTRUMENTALES:\n")
  cat("  • Observaciones con educación del padre:", instrumentos_disponibles,
      sprintf("(%.1f%%)\n", 100 * instrumentos_disponibles / nrow(datos)))
}

cat("\n🚀 ¡LISTO PARA ESTIMAR RETORNOS A LA EDUCACIÓN!\n")
