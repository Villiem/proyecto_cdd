# PASO 6.5: VERIFICACIÓN Y ARMONIZACIÓN DE LLAVES (COMPLETO)
# ===============================================

cat("🔍 PASO 6.5: VERIFICANDO COMPATIBILIDAD DE LLAVES\n")
cat("=" %>% rep(50) %>% paste(collapse=""), "\n")

# Verificar estructura de llaves en cada tabla
verificar_llaves <- function(datos, nombre_tabla) {
  cat("\n📊", toupper(nombre_tabla), ":\n")
  cat("Filas:", nrow(datos), "\n")

  if("folioviv" %in% names(datos)) {
    cat("folioviv - Ejemplos:", head(datos$folioviv, 5), "\n")
    cat("folioviv - Longitudes:", unique(nchar(datos$folioviv))[1:5], "\n")
  }

  if("foliohog" %in% names(datos)) {
    cat("foliohog - Ejemplos:", head(datos$foliohog, 5), "\n")
    cat("foliohog - Longitudes:", unique(nchar(datos$foliohog))[1:5], "\n")
  }

  if("numren" %in% names(datos)) {
    cat("numren - Ejemplos:", head(datos$numren, 5), "\n")
    cat("numren - Longitudes:", unique(nchar(datos$numren))[1:5], "\n")
  }
}

# Verificar cada tabla
verificar_llaves(poblacion_clean, "POBLACIÓN")
verificar_llaves(ingresos_laborales, "INGRESOS LABORALES")
verificar_llaves(trabajos_clean, "TRABAJOS")
verificar_llaves(hogar_vars, "CONCENTRADOHOGAR")  # ← AGREGADO

if(!is.null(mmsi_vars)) {
  verificar_llaves(mmsi_vars, "MMSI")
}

# ARMONIZAR LLAVES
# ===============================================

cat("\n🔧 ARMONIZANDO LLAVES...\n")

# Función para armonizar una tabla
armonizar_llaves <- function(datos, nombre_tabla) {
  cat("\nProcesando", nombre_tabla, "...\n")

  datos_arm <- datos %>%
    mutate(
      # Armonizar folioviv
      folioviv = case_when(
        # Si tiene 11 caracteres y empieza con 0, quitar el 0 inicial
        nchar(folioviv) == 11 & str_starts(folioviv, "0") ~ str_sub(folioviv, 2),
        TRUE ~ folioviv
      ),

      # Armonizar foliohog (asegurar que sea character sin ceros a la izquierda)
      foliohog = as.character(as.numeric(foliohog)),

      # Armonizar numren si existe (asegurar que sea character sin ceros a la izquierda)
      across(any_of("numren"), ~ as.character(as.numeric(.x)))
    )

  return(datos_arm)
}

# Armonizar todas las tablas
cat("Armonizando POBLACIÓN...")
poblacion_clean <- armonizar_llaves(poblacion_clean, "POBLACIÓN")

cat("Armonizando INGRESOS...")
ingresos_laborales <- armonizar_llaves(ingresos_laborales, "INGRESOS")

cat("Armonizando TRABAJOS...")
trabajos_clean <- armonizar_llaves(trabajos_clean, "TRABAJOS")

cat("Armonizando CONCENTRADOHOGAR...")  # ← AGREGADO
hogar_vars <- armonizar_llaves(hogar_vars, "CONCENTRADOHOGAR")

if(!is.null(mmsi_vars)) {
  cat("Armonizando MMSI...")
  mmsi_vars <- armonizar_llaves(mmsi_vars, "MMSI")
}

# VERIFICAR DESPUÉS DE ARMONIZACIÓN
# ===============================================

cat("\n✅ VERIFICACIÓN DESPUÉS DE ARMONIZACIÓN:\n")

verificar_llaves(poblacion_clean, "POBLACIÓN (armonizada)")
verificar_llaves(ingresos_laborales, "INGRESOS (armonizados)")
verificar_llaves(trabajos_clean, "TRABAJOS (armonizados)")
verificar_llaves(hogar_vars, "CONCENTRADOHOGAR (armonizado)")  # ← AGREGADO

if(!is.null(mmsi_vars)) {
  verificar_llaves(mmsi_vars, "MMSI (armonizada)")
}

# PRUEBAS DE UNIÓN
# ===============================================

cat("\n🧪 PRUEBAS DE UNIÓN:\n")

# Crear llaves compuestas para verificar coincidencias (nivel persona)
crear_llave_persona <- function(datos) {
  paste(datos$folioviv, datos$foliohog, datos$numren, sep = "_")
}

# Crear llaves compuestas para hogar
crear_llave_hogar <- function(datos) {
  paste(datos$folioviv, datos$foliohog, sep = "_")
}

# Llaves nivel persona
llaves_poblacion <- crear_llave_persona(poblacion_clean)
llaves_ingresos <- crear_llave_persona(ingresos_laborales)
llaves_trabajos <- crear_llave_persona(trabajos_clean)

# Llaves nivel hogar
llaves_hogar <- crear_llave_hogar(hogar_vars)

cat("Llaves únicas en POBLACIÓN:", length(unique(llaves_poblacion)), "\n")
cat("Llaves únicas en INGRESOS:", length(unique(llaves_ingresos)), "\n")
cat("Llaves únicas en TRABAJOS:", length(unique(llaves_trabajos)), "\n")
cat("Llaves únicas en CONCENTRADOHOGAR:", length(unique(llaves_hogar)), "\n")  # ← AGREGADO

# Verificar coincidencias entre tablas principales (nivel persona)
coincidencias_pob_ing <- sum(llaves_poblacion %in% llaves_ingresos)
coincidencias_pob_trab <- sum(llaves_poblacion %in% llaves_trabajos)
coincidencias_ing_trab <- sum(llaves_ingresos %in% llaves_trabajos)

cat("\nCOINCIDENCIAS ENTRE TABLAS (NIVEL PERSONA):\n")
cat("POBLACIÓN ∩ INGRESOS:", coincidencias_pob_ing, "/", length(llaves_poblacion),
    sprintf("(%.1f%%)\n", 100 * coincidencias_pob_ing / length(llaves_poblacion)))
cat("POBLACIÓN ∩ TRABAJOS:", coincidencias_pob_trab, "/", length(llaves_poblacion),
    sprintf("(%.1f%%)\n", 100 * coincidencias_pob_trab / length(llaves_poblacion)))
cat("INGRESOS ∩ TRABAJOS:", coincidencias_ing_trab, "/", length(llaves_ingresos),
    sprintf("(%.1f%%)\n", 100 * coincidencias_ing_trab / length(llaves_ingresos)))

# Verificar compatibilidad hogar-persona (extraer llaves de hogar de las tablas persona)
llaves_hogar_from_poblacion <- unique(paste(poblacion_clean$folioviv, poblacion_clean$foliohog, sep = "_"))
coincidencias_hogar <- sum(llaves_hogar_from_poblacion %in% llaves_hogar)

cat("\nCOINCIDENCIAS HOGAR-PERSONA:\n")
cat("HOGARES en POBLACIÓN que están en CONCENTRADOHOGAR:", coincidencias_hogar, "/",
    length(llaves_hogar_from_poblacion),
    sprintf("(%.1f%%)\n", 100 * coincidencias_hogar / length(llaves_hogar_from_poblacion)))

# Verificar MMSI si está disponible
if(!is.null(mmsi_vars)) {
  llaves_mmsi <- crear_llave_persona(mmsi_vars)
  cat("Llaves únicas en MMSI:", length(unique(llaves_mmsi)), "\n")

  coincidencias_pob_mmsi <- sum(llaves_poblacion %in% llaves_mmsi)
  cat("POBLACIÓN ∩ MMSI:", coincidencias_pob_mmsi, "/", length(llaves_poblacion),
      sprintf("(%.1f%%)\n", 100 * coincidencias_pob_mmsi / length(llaves_poblacion)))
}

# DIAGNÓSTICO Y RECOMENDACIONES
# ===============================================

cat("\n📋 DIAGNÓSTICO:\n")

# Verificar si las coincidencias son suficientes para el análisis
if(coincidencias_pob_ing < length(llaves_poblacion) * 0.5) {
  cat("⚠️  ADVERTENCIA: Baja coincidencia entre POBLACIÓN e INGRESOS\n")
  cat("   Esto puede indicar un problema en las llaves\n")
}

if(coincidencias_ing_trab < length(llaves_ingresos) * 0.8) {
  cat("⚠️  ADVERTENCIA: Baja coincidencia entre INGRESOS y TRABAJOS\n")
  cat("   Muchas personas con ingresos no tienen info laboral\n")
}

if(coincidencias_hogar < length(llaves_hogar_from_poblacion) * 0.95) {
  cat("⚠️  ADVERTENCIA: Algunos hogares en POBLACIÓN no están en CONCENTRADOHOGAR\n")
}

# Mostrar algunos ejemplos de llaves que no coinciden para debug
cat("\n🔍 EJEMPLOS DE LLAVES PARA DEBUG:\n")
cat("Primeras 5 llaves POBLACIÓN:", head(llaves_poblacion, 5), "\n")
cat("Primeras 5 llaves INGRESOS:", head(llaves_ingresos, 5), "\n")
cat("Primeras 5 llaves TRABAJOS:", head(llaves_trabajos, 5), "\n")
cat("Primeras 5 llaves CONCENTRADOHOGAR:", head(llaves_hogar, 5), "\n")  # ← AGREGADO

if(!is.null(mmsi_vars)) {
  cat("Primeras 5 llaves MMSI:", head(llaves_mmsi, 5), "\n")
}

cat("\n🚀 ¿LISTO PARA EL MERGE? ")
if(coincidencias_ing_trab >= length(llaves_ingresos) * 0.7 &&
   coincidencias_hogar >= length(llaves_hogar_from_poblacion) * 0.9) {
  cat("✅ SÍ - Las tablas se pueden unir satisfactoriamente\n")
} else {
  cat("❌ NO - Revisar problemas en las llaves antes de continuar\n")
}
