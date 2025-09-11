# PASO 9: MODELOS ECONOMÉTRICOS DE RETORNOS A LA EDUCACIÓN
# ===============================================

library(survey)    # Para muestreo complejo
library(stargazer) # Para tablas de regresión
library(AER)       # Para variables instrumentales

cat("📈 PASO 9: ESTIMACIÓN DE RETORNOS A LA EDUCACIÓN\n")
cat("=" %>% rep(60) %>% paste(collapse=""), "\n")

# Verificar que la base y diseño muestral existen
if(!exists("base_retornos_educacion") || !exists("diseño_muestral")) {
  stop("❌ Error: Ejecutar PASOS 7 y 8 primero")
}

datos <- base_retornos_educacion

# Reconfigurar diseño muestral con datos actualizados
diseño <- svydesign(
  id = ~upm,
  strata = ~est_dis,
  weights = ~factor,
  data = datos,
  nest = TRUE
)

cat("🎯 OBJETIVO: Estimar β₁ en la ecuación de Mincer\n")
cat("   log(salario) = β₀ + β₁×educación + β₂×experiencia + β₃×experiencia² + controles + ε\n")
cat("   donde β₁ = retorno a la educación (% aumento salarial por año adicional)\n\n")

# MODELO 1: ECUACIÓN BÁSICA DE MINCER
# ===============================================

cat("📊 MODELO 1: ECUACIÓN BÁSICA DE MINCER\n")
cat("-" %>% rep(50) %>% paste(collapse=""), "\n")

modelo1 <- svyglm(
  log_salario_hora ~ anos_educacion + experiencia + experiencia_cuadrada,
  design = diseño
)

cat("✅ Modelo 1 estimado\n")
print(summary(modelo1))

# Extraer coeficiente de educación
retorno_basico <- coef(modelo1)["anos_educacion"]
se_retorno_basico <- SE(modelo1)["anos_educacion"]

cat("\n🎓 RETORNO BÁSICO A LA EDUCACIÓN:\n")
cat(sprintf("  • Coeficiente: %.4f (SE: %.4f)\n", retorno_basico, se_retorno_basico))
cat(sprintf("  • Interpretación: Un año adicional de educación aumenta el salario en %.2f%%\n",
            retorno_basico * 100))

# MODELO 2: CON CONTROLES DEMOGRÁFICOS
# ===============================================

cat("\n📊 MODELO 2: CON CONTROLES DEMOGRÁFICOS\n")
cat("-" %>% rep(50) %>% paste(collapse=""), "\n")

modelo2 <- svyglm(
  log_salario_hora ~ anos_educacion + experiencia + experiencia_cuadrada +
    hombre + casado,
  design = diseño
)

cat("✅ Modelo 2 estimado\n")
print(summary(modelo2))

retorno_demografico <- coef(modelo2)["anos_educacion"]
se_retorno_demografico <- SE(modelo2)["anos_educacion"]

cat("\n🎓 RETORNO CON CONTROLES DEMOGRÁFICOS:\n")
cat(sprintf("  • Coeficiente: %.4f (SE: %.4f)\n", retorno_demografico, se_retorno_demografico))
cat(sprintf("  • Interpretación: %.2f%% de aumento salarial por año adicional\n",
            retorno_demografico * 100))

# MODELO 3: CON CONTROLES SECTORIALES Y GEOGRÁFICOS
# ===============================================

cat("\n📊 MODELO 3: CON CONTROLES SECTORIALES Y GEOGRÁFICOS\n")
cat("-" %>% rep(50) %>% paste(collapse=""), "\n")

modelo3 <- svyglm(
  log_salario_hora ~ anos_educacion + experiencia + experiencia_cuadrada +
    hombre + casado + sector + area,
  design = diseño
)

cat("✅ Modelo 3 estimado\n")
print(summary(modelo3))

retorno_completo <- coef(modelo3)["anos_educacion"]
se_retorno_completo <- SE(modelo3)["anos_educacion"]

cat("\n🎓 RETORNO CON CONTROLES COMPLETOS:\n")
cat(sprintf("  • Coeficiente: %.4f (SE: %.4f)\n", retorno_completo, se_retorno_completo))
cat(sprintf("  • Interpretación: %.2f%% de aumento salarial por año adicional\n",
            retorno_completo * 100))

# MODELO 4: CON CARACTERÍSTICAS DEL HOGAR
# ===============================================

cat("\n📊 MODELO 4: CON CARACTERÍSTICAS DEL HOGAR\n")
cat("-" %>% rep(50) %>% paste(collapse=""), "\n")

modelo4 <- svyglm(
  log_salario_hora ~ anos_educacion + experiencia + experiencia_cuadrada +
    hombre + casado + sector + area +
    log_ing_percapita + educa_jefe_cat,
  design = diseño
)

cat("✅ Modelo 4 estimado\n")
print(summary(modelo4))

retorno_hogar <- coef(modelo4)["anos_educacion"]
se_retorno_hogar <- SE(modelo4)["anos_educacion"]

cat("\n🎓 RETORNO CON CONTROLES DEL HOGAR:\n")
cat(sprintf("  • Coeficiente: %.4f (SE: %.4f)\n", retorno_hogar, se_retorno_hogar))
cat(sprintf("  • Interpretación: %.2f%% de aumento salarial por año adicional\n",
            retorno_hogar * 100))

# MODELO 5: VARIABLES INSTRUMENTALES (SI MMSI DISPONIBLE)
# ===============================================

instrumentos_disponibles <- sum(!is.na(datos$anos_educ_padre))

if(instrumentos_disponibles > 100) {  # Mínimo 100 observaciones para IV

  cat("\n📊 MODELO 5: VARIABLES INSTRUMENTALES (2SLS)\n")
  cat("-" %>% rep(50) %>% paste(collapse=""), "\n")

  # Filtrar datos con instrumento disponible
  datos_iv <- datos[!is.na(datos$anos_educ_padre), ]

  # Crear nuevo diseño muestral para IV
  diseño_iv <- svydesign(
    id = ~upm,
    strata = ~est_dis,
    weights = ~factor,
    data = datos_iv,
    nest = TRUE
  )

  cat("Observaciones con instrumento:", nrow(datos_iv), "\n")

  # Primera etapa: educación ~ educación_padre + controles
  primera_etapa <- svyglm(
    anos_educacion ~ anos_educ_padre + experiencia + experiencia_cuadrada +
      hombre + casado + sector + area,
    design = diseño_iv
  )

  cat("\n🔧 PRIMERA ETAPA (Relevancia del instrumento):\n")
  coef_instrumento <- coef(primera_etapa)["anos_educ_padre"]
  se_instrumento <- SE(primera_etapa)["anos_educ_padre"]
  f_stat <- (coef_instrumento / se_instrumento)^2

  cat(sprintf("  • Coeficiente educación padre: %.4f (SE: %.4f)\n",
              coef_instrumento, se_instrumento))
  cat(sprintf("  • Estadístico F: %.2f\n", f_stat))

  if(f_stat > 10) {
    cat("  ✅ Instrumento relevante (F > 10)\n")

    # Segunda etapa usando predicciones
    datos_iv$anos_educacion_pred <- predict(primera_etapa)

    # Actualizar diseño con variable predicha
    diseño_iv <- update(diseño_iv, anos_educacion_pred = datos_iv$anos_educacion_pred)

    # Segunda etapa
    modelo_iv <- svyglm(
      log_salario_hora ~ anos_educacion_pred + experiencia + experiencia_cuadrada +
        hombre + casado + sector + area,
      design = diseño_iv
    )

    cat("\n🎓 SEGUNDA ETAPA (Variables Instrumentales):\n")
    retorno_iv <- coef(modelo_iv)["anos_educacion_pred"]
    se_retorno_iv <- SE(modelo_iv)["anos_educacion_pred"]

    cat(sprintf("  • Coeficiente IV: %.4f (SE: %.4f)\n", retorno_iv, se_retorno_iv))
    cat(sprintf("  • Interpretación: %.2f%% (efecto causal)\n", retorno_iv * 100))

  } else {
    cat("  ⚠️  Instrumento débil (F < 10)\n")
    retorno_iv <- NA
    se_retorno_iv <- NA
  }

} else {
  cat("\n⚠️  Variables instrumentales no disponibles (MMSI insuficiente)\n")
  retorno_iv <- NA
  se_retorno_iv <- NA
}

# ANÁLISIS POR SUBGRUPOS
# ===============================================

cat("\n📊 ANÁLISIS POR SUBGRUPOS:\n")
cat("-" %>% rep(50) %>% paste(collapse=""), "\n")

# Retornos por género
cat("\n👫 RETORNOS POR GÉNERO:\n")

# Hombres
diseño_hombres <- subset(diseño, hombre == 1)
modelo_hombres <- svyglm(
  log_salario_hora ~ anos_educacion + experiencia + experiencia_cuadrada +
    casado + sector + area,
  design = diseño_hombres
)
retorno_hombres <- coef(modelo_hombres)["anos_educacion"]

# Mujeres
diseño_mujeres <- subset(diseño, hombre == 0)
modelo_mujeres <- svyglm(
  log_salario_hora ~ anos_educacion + experiencia + experiencia_cuadrada +
    casado + sector + area,
  design = diseño_mujeres
)
retorno_mujeres <- coef(modelo_mujeres)["anos_educacion"]

cat(sprintf("  • Hombres: %.4f (%.2f%%)\n", retorno_hombres, retorno_hombres * 100))
cat(sprintf("  • Mujeres: %.4f (%.2f%%)\n", retorno_mujeres, retorno_mujeres * 100))
cat(sprintf("  • Diferencia: %.4f puntos porcentuales\n",
            (retorno_mujeres - retorno_hombres) * 100))

# Retornos por área geográfica
cat("\n🏙️  RETORNOS POR ÁREA:\n")

# Urbana
diseño_urbana <- subset(diseño, area == "Urbana")
modelo_urbana <- svyglm(
  log_salario_hora ~ anos_educacion + experiencia + experiencia_cuadrada +
    hombre + casado + sector,
  design = diseño_urbana
)
retorno_urbana <- coef(modelo_urbana)["anos_educacion"]

# Rural
diseño_rural <- subset(diseño, area == "Rural")
modelo_rural <- svyglm(
  log_salario_hora ~ anos_educacion + experiencia + experiencia_cuadrada +
    hombre + casado + sector,
  design = diseño_rural
)
retorno_rural <- coef(modelo_rural)["anos_educacion"]

cat(sprintf("  • Área urbana: %.4f (%.2f%%)\n", retorno_urbana, retorno_urbana * 100))
cat(sprintf("  • Área rural: %.4f (%.2f%%)\n", retorno_rural, retorno_rural * 100))
cat(sprintf("  • Diferencia: %.4f puntos porcentuales\n",
            (retorno_urbana - retorno_rural) * 100))

# RESUMEN DE RESULTADOS
# ===============================================

cat("\n📋 RESUMEN DE RETORNOS A LA EDUCACIÓN:\n")
cat("=" %>% rep(60) %>% paste(collapse=""), "\n")

resultados <- data.frame(
  Modelo = c("1. Básico (Mincer)",
             "2. + Demográficos",
             "3. + Sector/Geografía",
             "4. + Características hogar",
             ifelse(!is.na(retorno_iv), "5. Variables Instrumentales", "5. IV (no disponible)")),
  Coeficiente = c(retorno_basico, retorno_demografico, retorno_completo,
                  retorno_hogar, ifelse(!is.na(retorno_iv), retorno_iv, NA)),
  Porcentaje = c(retorno_basico * 100, retorno_demografico * 100,
                 retorno_completo * 100, retorno_hogar * 100,
                 ifelse(!is.na(retorno_iv), retorno_iv * 100, NA)),
  Error_Estandar = c(se_retorno_basico, se_retorno_demografico,
                     se_retorno_completo, se_retorno_hogar,
                     ifelse(!is.na(se_retorno_iv), se_retorno_iv, NA))
)

resultados$Coeficiente <- round(resultados$Coeficiente, 4)
resultados$Porcentaje <- round(resultados$Porcentaje, 2)
resultados$Error_Estandar <- round(resultados$Error_Estandar, 4)

print(kable(resultados, format = "simple"))

cat("\n🎯 INTERPRETACIÓN PRINCIPAL:\n")
retorno_principal <- retorno_completo * 100
cat(sprintf("Un año adicional de educación aumenta el salario por hora en %.2f%%\n",
            retorno_principal))
cat(sprintf("Para alguien con salario de $30/hora, esto significa $%.2f adicionales por hora\n",
            30 * retorno_completo))

cat("\n📊 COMPARACIÓN INTERNACIONAL:\n")
cat("• México (este estudio): ", sprintf("%.1f%%", retorno_principal), "\n")
cat("• Rango típico países en desarrollo: 8-15%\n")
cat("• Rango típico países desarrollados: 6-10%\n")

if(!is.na(retorno_iv)) {
  cat(sprintf("\n🔬 EFECTO CAUSAL (Variables Instrumentales): %.2f%%\n", retorno_iv * 100))
  if(abs(retorno_iv - retorno_completo) > 0.02) {
    cat("⚠️  Diferencia significativa entre OLS e IV sugiere sesgo de habilidad\n")
  } else {
    cat("✅ OLS e IV similares - sesgo de habilidad limitado\n")
  }
}

cat("\n🚀 ¡ESTIMACIÓN DE RETORNOS COMPLETADA!\n")
