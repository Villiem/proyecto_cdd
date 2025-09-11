# ===============================================
# DESCARGA Y GESTIÓN LOCAL DE TABLAS ENIGH Y MMSI
# ===============================================

library(purrr)
library(rio)  # Para import/export
library(fs)   # Para manejo de archivos y directorios
library(importinegi)
# Crear directorio de datos si no existe
if (!dir.exists("./data")) {
  dir.create("./data", recursive = TRUE)
  cat("📁 Directorio './data' creado\n")
}

# FUNCIÓN PARA DESCARGAR MMSI (Módulo de Movilidad Social)
# ===============================================

descargar_mmsi <- function(year, extdir = "") {
  # URLs base para MMSI
  link.base <- "https://www.inegi.org.mx/contenidos/programas/mmsi/"
  link <- paste0(link.base, year, "/microdatos/mmsi", year, "_bases_sav.zip")

  cat("🔗 Descargando MMSI desde:", link, "\n")

  temp.mmsi <- base::tempfile()
  utils::download.file(link, temp.mmsi)

  if (extdir == "") {
    extdir <- tempfile()
  }

  unzipped_files <- utils::unzip(temp.mmsi, junkpaths = TRUE, exdir = extdir)

  if (length(unzipped_files) == 0) {
    stop("No se encontraron archivos en el ZIP de MMSI")
  }

  # La MMSI típicamente viene en formato .sav (SPSS)
  # Buscar archivos .sav o .dbf
  archivos_datos <- unzipped_files[grepl("\\.(sav|dbf|dta)$", unzipped_files, ignore.case = TRUE)]

  if (length(archivos_datos) == 0) {
    stop("No se encontraron archivos de datos reconocidos (.sav, .dbf, .dta)")
  }

  # Si hay múltiples archivos, intentar identificar el principal
  if (length(archivos_datos) > 1) {
    cat("📂 Archivos encontrados:\n")
    for(i in seq_along(archivos_datos)) {
      cat("  ", i, ":", basename(archivos_datos[i]), "\n")
    }

    # Buscar el archivo principal (usualmente el más grande o con nombre específico)
    archivo_principal <- archivos_datos[which.max(file.size(archivos_datos))]
    cat("📊 Seleccionando archivo principal:", basename(archivo_principal), "\n")
  } else {
    archivo_principal <- archivos_datos[1]
  }

  # Importar los datos
  data <- rio::import(archivo_principal)
  return(data)
}

# FUNCIÓN PRINCIPAL UNIFICADA: ENIGH + MMSI
# ===============================================

obtener_datos_completos <- function(year, tablas_enigh = NULL, incluir_mmsi = TRUE,
                                    formato = "dbf", forzar_descarga = FALSE) {

  # Crear subdirectorio por año
  data_dir <- file.path("./data", paste0("datos_", year))
  if (!dir.exists(data_dir)) {
    dir.create(data_dir, recursive = TRUE)
    cat("📁 Directorio", data_dir, "creado\n")
  }

  resultado <- list()

  # 1. DESCARGAR/IMPORTAR TABLAS ENIGH
  # ===================================
  if (!is.null(tablas_enigh) && length(tablas_enigh) > 0) {

    cat("🏠 PROCESANDO TABLAS ENIGH\n")
    cat("=======================================\n")

    # Función para manejar cada tabla ENIGH
    obtener_tabla_enigh <- function(tabla) {
      archivo_local <- file.path(data_dir, paste0("enigh_", tabla, ".rds"))

      if (file.exists(archivo_local) && !forzar_descarga) {
        cat("📂 Importando ENIGH desde archivo local:", tabla, "\n")
        return(readRDS(archivo_local))
      } else {
        cat("⬇️  Descargando ENIGH desde INEGI:", tabla, "\n")

        # Usar la función enigh original
        datos <- enigh(year = year, datos = tabla, formato = formato)

        # Guardar localmente
        saveRDS(datos, archivo_local)
        cat("💾 ENIGH guardado:", basename(archivo_local), "\n")

        return(datos)
      }
    }

    # Procesar todas las tablas ENIGH
    enigh_datos <- tablas_enigh %>%
      set_names() %>%
      map(obtener_tabla_enigh)

    # Agregar a resultado con prefijo
    resultado <- c(resultado, enigh_datos)

    cat("\n✅ ENIGH completado:", length(tablas_enigh), "tablas\n\n")
  }

  # 2. DESCARGAR/IMPORTAR MMSI
  # ==========================
  if (incluir_mmsi) {

    cat("🔄 PROCESANDO MMSI (Movilidad Social)\n")
    cat("=======================================\n")

    archivo_mmsi <- file.path(data_dir, "mmsi.rds")

    if (file.exists(archivo_mmsi) && !forzar_descarga) {
      cat("📂 Importando MMSI desde archivo local\n")
      mmsi_datos <- readRDS(archivo_mmsi)
    } else {
      cat("⬇️  Descargando MMSI desde INEGI\n")

      tryCatch({
        mmsi_datos <- descargar_mmsi(year = year)

        # Guardar localmente
        saveRDS(mmsi_datos, archivo_mmsi)
        cat("💾 MMSI guardado:", basename(archivo_mmsi), "\n")

      }, error = function(e) {
        cat("❌ Error descargando MMSI:", e$message, "\n")
        cat("⚠️  Continuando sin MMSI...\n")
        mmsi_datos <<- NULL
      })
    }

    if (!is.null(mmsi_datos)) {
      resultado$mmsi <- mmsi_datos
      cat("✅ MMSI completado\n\n")
    }
  }

  # 3. RESUMEN FINAL
  # ================
  cat("📊 RESUMEN FINAL:\n")
  cat("=================\n")
  iwalk(resultado, ~ {
    if (!is.null(.x)) {
      cat("  ✓", .y, ":", nrow(.x), "filas x", ncol(.x), "columnas\n")
    }
  })
  cat("\n📍 Archivos guardados en:", data_dir, "\n")

  return(resultado)
}

# FUNCIONES DE UTILIDAD
# ===============================================

# Verificar archivos locales (ENIGH + MMSI)
verificar_archivos_completos <- function(year, tablas_enigh = NULL, incluir_mmsi = TRUE) {
  data_dir <- file.path("./data", paste0("datos_", year))

  cat("📋 ESTADO DE ARCHIVOS LOCALES:\n")
  cat("Directorio:", data_dir, "\n")
  cat("=======================================\n")

  if (!dir.exists(data_dir)) {
    cat("❌ Directorio no existe - se descargarán todos los archivos\n")
    return(FALSE)
  }

  archivos_existentes <- character(0)
  archivos_faltantes <- character(0)

  # Verificar tablas ENIGH
  if (!is.null(tablas_enigh)) {
    cat("\n🏠 TABLAS ENIGH:\n")
    for (tabla in tablas_enigh) {
      archivo <- file.path(data_dir, paste0("enigh_", tabla, ".rds"))
      if (file.exists(archivo)) {
        info <- file.info(archivo)
        archivos_existentes <- c(archivos_existentes, paste0("enigh_", tabla))
        cat("  ✅", tabla, "- Tamaño:", round(info$size/1024/1024, 2), "MB",
            "- Modificado:", format(info$mtime, "%Y-%m-%d %H:%M"), "\n")
      } else {
        archivos_faltantes <- c(archivos_faltantes, paste0("enigh_", tabla))
        cat("  ❌", tabla, "- No encontrado\n")
      }
    }
  }

  # Verificar MMSI
  if (incluir_mmsi) {
    cat("\n🔄 MÓDULO MMSI:\n")
    archivo_mmsi <- file.path(data_dir, "mmsi.rds")
    if (file.exists(archivo_mmsi)) {
      info <- file.info(archivo_mmsi)
      archivos_existentes <- c(archivos_existentes, "mmsi")
      cat("  ✅ MMSI - Tamaño:", round(info$size/1024/1024, 2), "MB",
          "- Modificado:", format(info$mtime, "%Y-%m-%d %H:%M"), "\n")
    } else {
      archivos_faltantes <- c(archivos_faltantes, "mmsi")
      cat("  ❌ MMSI - No encontrado\n")
    }
  }

  cat("\n📊 RESUMEN:", length(archivos_existentes), "existentes,",
      length(archivos_faltantes), "faltantes\n")

  return(list(
    existentes = archivos_existentes,
    faltantes = archivos_faltantes,
    todos_existen = length(archivos_faltantes) == 0
  ))
}

# Limpiar archivos (actualizado)
limpiar_archivos <- function(year = NULL, solo_enigh = FALSE, solo_mmsi = FALSE) {
  if (is.null(year)) {
    # Limpiar todo
    if (dir.exists("./data")) {
      unlink("./data", recursive = TRUE)
      cat("🗑️  Todos los archivos eliminados\n")
    }
  } else {
    data_dir <- file.path("./data", paste0("datos_", year))

    if (solo_enigh) {
      # Limpiar solo archivos ENIGH
      archivos_enigh <- list.files(data_dir, pattern = "^enigh_.*\\.rds$", full.names = TRUE)
      file.remove(archivos_enigh)
      cat("🗑️  Archivos ENIGH", year, "eliminados\n")
    } else if (solo_mmsi) {
      # Limpiar solo MMSI
      archivo_mmsi <- file.path(data_dir, "mmsi.rds")
      if (file.exists(archivo_mmsi)) {
        file.remove(archivo_mmsi)
        cat("🗑️  Archivo MMSI", year, "eliminado\n")
      }
    } else {
      # Limpiar todo el año
      if (dir.exists(data_dir)) {
        unlink(data_dir, recursive = TRUE)
        cat("🗑️  Todos los archivos", year, "eliminados\n")
      }
    }
  }
}

# USO PRÁCTICO COMPLETO
# ===============================================

# Ejemplo de uso principal:

# Definir las tablas ENIGH que necesitas
tablas_necesarias <- c("poblacion", "ingresos", "trabajos", "concentradohogar")

# 1. Verificar estado actual
verificar_archivos_completos(2016, tablas_necesarias, incluir_mmsi = TRUE)

# 2. Obtener todos los datos (ENIGH + MMSI)
datos_completos_2016 <- obtener_datos_completos(
  year = 2016,
  tablas_enigh = tablas_necesarias,
  incluir_mmsi = TRUE
)

# 3. Acceder a los datos
poblacion_2016 <- datos_completos_2016$poblacion
ingresos_2016 <- datos_completos_2016$ingresos
trabajos_2016 <- datos_completos_2016$trabajos
concentrado_2016 <- datos_completos_2016$concentradohogar
mmsi_2016 <- datos_completos_2016$mmsi  # Datos de movilidad social

# EJEMPLOS DE USO ESPECÍFICO
# ===============================================

# Solo descargar ENIGH (sin MMSI)
# datos_solo_enigh <- obtener_datos_completos(
#   year = 2016,
#   tablas_enigh = c("poblacion", "ingresos"),
#   incluir_mmsi = FALSE
# )

# Solo descargar MMSI (sin ENIGH)
# datos_solo_mmsi <- obtener_datos_completos(
#   year = 2016,
#   tablas_enigh = NULL,
#   incluir_mmsi = TRUE
# )

# Forzar nueva descarga de todo
# datos_fresh <- obtener_datos_completos(
#   year = 2016,
#   tablas_enigh = tablas_necesarias,
#   incluir_mmsi = TRUE,
#   forzar_descarga = TRUE
# )
