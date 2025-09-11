# ===============================================
# CONSTRUCCIÓN DE BASE PARA RETORNOS A LA EDUCACIÓN
# ENIGH 2016 + MMSI
# ===============================================

library(dplyr)
library(purrr)

# PASO 1: CARGAR DATOS (usando las funciones anteriores)
# ===============================================

# Obtener todos los datos
tablas_necesarias <- c("poblacion", "ingresos", "trabajos", "concentradohogar")

datos_2016 <- obtener_datos_completos(
  year = 2016,
  tablas_enigh = tablas_necesarias,
  incluir_mmsi = TRUE
)

# Extraer tablas
poblacion <- datos_2016$poblacion
ingresos <- datos_2016$ingresos
trabajos <- datos_2016$trabajos
concentrado <- datos_2016$concentradohogar
mmsi <- datos_2016$mmsi

# PASO 2: PROCESAR INGRESOS LABORALES
# ===============================================

# Definir claves de ingresos laborales según catálogo ENIGH 2016
claves_laborales <- c(
  # Trabajo subordinado
  "P001", "P002",  # Sueldos y salarios
  "P003",          # Comisiones y propinas
  "P004",          # Horas extras
  "P005", "P006", "P007",  # Otras remuneraciones
  "P008", "P009",  # Aguinaldo y reparto de utilidades
  "P011", "P013",  # Indemnizaciones laborales
  "P014", "P015", "P016"  # Otras prestaciones laborales

  # Trabajo independiente (solo si queremos incluirlo)
  #"P018", "P019", "P020", "P021", "P022"  # Negocios propios
)

# Procesar ingresos laborales
ingresos_laborales <- ingresos_2016 %>%
  # Filtrar solo ingresos laborales
# ingresos_2016 |>
  filter(clave %in% claves_laborales) %>%
  # Agrupar por persona
  group_by(folioviv, foliohog, numren) %>%
  summarise(
    # Ingreso laboral mensual (ENIGH es trimestral, dividir entre 3)
    ingreso_laboral_mensual = sum(ing_tri, na.rm = TRUE) / 3,
    ingreso_laboral_trimestral = sum(ing_tri, na.rm = TRUE),

    # Contar tipos de ingresos
    num_tipos_ingreso = n_distinct(clave),

    # Identificar si tiene ingresos subordinados vs independientes
    tiene_subordinado = any(clave %in% c("P001", "P002", "P003", "P004",
                                         "P005", "P006", "P007", "P008", "P009")),
    tiene_independiente = any(clave %in% c("P018", "P019", "P020", "P021", "P022")),

    .groups = 'drop'
  ) %>%
  # Crear variable de tipo de trabajador
  mutate(
    tipo_trabajador = case_when(
      tiene_subordinado & !tiene_independiente ~ "subordinado",
      !tiene_subordinado & tiene_independiente ~ "independiente",
      tiene_subordinado & tiene_independiente ~ "mixto",
      TRUE ~ "otro"
    ),

    # Filtro inicial: solo personas con ingresos laborales positivos
    tiene_ingreso_laboral = ingreso_laboral_mensual > 0
  ) %>%
  # Filtrar solo personas con ingresos laborales
  filter(tiene_ingreso_laboral)

# PASO 3: PROCESAR INFORMACIÓN LABORAL
# ===============================================

trabajos_2016 %>%
  # Solo trabajo principal
  filter(id_trabajo == 1) %>%
  # Seleccionar y limpiar variables
  select(folioviv, foliohog, numren, , hrs_2, hrs_3, hrs_4, hrs_5, hrs_6, hrs_7,  # Horas por día
         pos_ocu,      # Posición en la ocupación
         scian,        # Sector económico
         emp_ppal,     # Tamaño del establecimiento
         pres_8) #%>%   # Prestaciones (ajustar nombre según ENIGH 2016)
  mutate(
    # Calcular horas trabajadas por semana
    horas_semana = rowSums(select(., hrs_1:hrs_7), na.rm = TRUE),

    # Clasificar sector económico (SCIAN)
    sector = case_when(
      scian >= 11 & scian <= 22 ~ "Primario",
      scian >= 23 & scian <= 33 ~ "Secundario",
      scian >= 43 & scian <= 93 ~ "Terciario",
      TRUE ~ "No especificado"
    ),

    # Tamaño de empresa
    tamano_empresa = case_when(
      emp_ppal == 1 ~ "1-5 empleados",
      emp_ppal == 2 ~ "6-10 empleados",
      emp_ppal == 3 ~ "11-50 empleados",
      emp_ppal == 4 ~ "51+ empleados",
      TRUE ~ "No especificado"
    ),

    # Posición laboral
    empleado_subordinado = ifelse(pos_ocu %in% c(1, 2), 1, 0),

    # Validar horas trabajadas
    horas_validas = horas_semana >= 5 & horas_semana <= 84
  ) %>%
  # Filtrar solo registros con horas válidas
  filter(horas_validas) %>%
  select(folioviv, foliohog, numren, horas_semana, sector,
         tamano_empresa, empleado_subordinado)

# PASO 4: PROCESAR VARIABLES EDUCATIVAS Y DEMOGRÁFICAS
# ===============================================

poblacion_clean <- poblacion %>%
  # Filtrar solo integrantes del hogar (excluir empleados domésticos y huéspedes)
  filter(parentesco >= 100 & parentesco < 700) %>%
  # Filtrar edad laboral
  filter(edad >= 14 & edad <= 65) %>%
  select(folioviv, foliohog, numren, edad, sexo, edo_conyug,
         nivelaprob, gradoaprob, entidad = substr(ubica_geo, 1, 2)) %>%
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

    # Estado civil (casado/unión libre = 1, otros = 0)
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

# PASO 5: PROCESAR CARACTERÍSTICAS DEL HOGAR
# ===============================================

hogar_vars <- concentrado_2016 %>%
  select(folioviv, foliohog,
         # Ubicación geográfica
         ubica_geo, tam_loc,
         # Características socioeconómicas
         ing_cor, tot_integ,
         # Variables del jefe del hogar
         sexo_jefe, edad_jefe, educa_jefe) %>%
  mutate(
    # Entidad federativa
    entidad = substr(ubica_geo, 1, 2),

    # Área urbana/rural
    area = case_when(
      tam_loc %in% c("1", "2") ~ "Urbana",
      tam_loc %in% c("3", "4") ~ "Rural",
      TRUE ~ "No especificado"
    ),

    # Deciles de ingreso del hogar
    decil_ingreso_hogar = ntile(ing_cor, 10),

    # Quintiles de ingreso
    quintil_ingreso_hogar = ntile(ing_cor, 5),

    # Logaritmo del ingreso del hogar per cápita
    ing_percapita = ing_cor / tot_integ,
    log_ing_percapita = log(ing_percapita)
  )

# PASO 6: PROCESAR MMSI (MOVILIDAD SOCIAL)
# ===============================================

mmsi_vars <- NULL
if (!is.null(mmsi)) {

  # Nota: Ajustar nombres de variables según estructura real de MMSI 2016
  # Aquí uso nombres genéricos que debes verificar

  mmsi_vars <- mmsi %>%
    select(folioviv, foliohog, numren,
           # Variables de educación de los padres (ajustar nombres)
           any_of(c("educ_padre", "edu_padre", "esc_padre",
                    "educ_madre", "edu_madre", "esc_madre"))) %>%
    mutate(
      # Convertir educación de padres a años (ajustar según codificación real)
      anos_educ_padre = case_when(
        get(names(.)[4]) == 1 ~ 0,      # Sin educación
        get(names(.)[4]) == 2 ~ 6,      # Primaria
        get(names(.)[4]) == 3 ~ 9,      # Secundaria
        get(names(.)[4]) == 4 ~ 12,     # Preparatoria
        get(names(.)[4]) == 5 ~ 16,     # Universidad
        TRUE ~ NA_real_
      ),

      anos_educ_madre = case_when(
        get(names(.)[5]) == 1 ~ 0,
        get(names(.)[5]) == 2 ~ 6,
        get(names(.)[5]) == 3 ~ 9,
        get(names(.)[5]) == 4 ~ 12,
        get(names(.)[5]) == 5 ~ 16,
        TRUE ~ NA_real_
      ),

      # Educación promedio de los padres
      educ_padres_promedio = (anos_educ_padre + anos_educ_madre) / 2,

      # Máxima educación de los padres
      educ_padres_max = pmax(anos_educ_padre, anos_educ_madre, na.rm = TRUE)
    ) %>%
    select(folioviv, foliohog, numren, anos_educ_padre, anos_educ_madre,
           educ_padres_promedio, educ_padres_max)
}

# PASO 7: UNIR TODAS LAS BASES
# ===============================================

base_retornos <- poblacion_clean %>%
  # Unir con ingresos laborales
  inner_join(ingresos_laborales, by = c("folioviv", "foliohog", "numren")) %>%
  # Unir con información laboral
  inner_join(trabajos_clean, by = c("folioviv", "foliohog", "numren")) %>%
  # Unir con características del hogar
  left_join(hogar_vars, by = c("folioviv", "foliohog")) %>%
  # Unir con MMSI si está disponible
  {if (!is.null(mmsi_vars)) left_join(., mmsi_vars, by = c("folioviv", "foliohog", "numren")) else .} %>%

  # PASO 8: CREAR VARIABLES FINALES
  mutate(
    # Variables dependientes principales
    salario_hora = ingreso_laboral_mensual / (horas_semana * 4.33),
    log_salario_mensual = log(ingreso_laboral_mensual),
    log_salario_hora = log(salario_hora),

    # Variables educativas adicionales
    anos_educacion_cuadrada = anos_educacion^2,

    # Categorías educativas
    nivel_educativo = case_when(
      anos_educacion <= 6 ~ "Primaria o menos",
      anos_educacion <= 9 ~ "Secundaria",
      anos_educacion <= 12 ~ "Preparatoria",
      anos_educacion <= 16 ~ "Universidad",
      anos_educacion > 16 ~ "Posgrado"
    ),

    # Variables de experiencia
    experiencia_categoria = case_when(
      experiencia <= 5 ~ "0-5 años",
      experiencia <= 10 ~ "6-10 años",
      experiencia <= 20 ~ "11-20 años",
      experiencia > 20 ~ "20+ años"
    )
  ) %>%

  # PASO 9: FILTROS FINALES DE CALIDAD
  filter(
    # Filtros básicos
    !is.na(log_salario_hora),
    !is.na(anos_educacion),
    !is.na(experiencia),

    # Filtros de outliers para salario por hora
    salario_hora >= quantile(salario_hora, 0.01, na.rm = TRUE),
    salario_hora <= quantile(salario_hora, 0.99, na.rm = TRUE),

    # Filtros de experiencia razonable
    experiencia >= 0 & experiencia <= 50
  )

# PASO 10: ESTADÍSTICAS DESCRIPTIVAS
# ===============================================

cat("📊 ESTADÍSTICAS DESCRIPTIVAS DE LA BASE FINAL\n")
cat("==============================================\n")
cat("Número de observaciones:", nrow(base_retornos), "\n")
cat("Número de variables:", ncol(base_retornos), "\n\n")

# Estadísticas de variables clave
variables_clave <- c("edad", "anos_educacion", "experiencia",
                     "ingreso_laboral_mensual", "salario_hora", "horas_semana")

for(var in variables_clave) {
  if(var %in% names(base_retornos)) {
    cat(sprintf("%-25s: Media = %8.2f, SD = %8.2f, Min = %8.2f, Max = %8.2f\n",
                var,
                mean(base_retornos[[var]], na.rm = TRUE),
                sd(base_retornos[[var]], na.rm = TRUE),
                min(base_retornos[[var]], na.rm = TRUE),
                max(base_retornos[[var]], na.rm = TRUE)))
  }
}

# Distribución por nivel educativo
cat("\n📚 DISTRIBUCIÓN POR NIVEL EDUCATIVO:\n")
print(table(base_retornos$nivel_educativo))

# Distribución por sector
cat("\n🏭 DISTRIBUCIÓN POR SECTOR:\n")
print(table(base_retornos$sector))

# Distribución por tipo de trabajador
cat("\n👔 DISTRIBUCIÓN POR TIPO DE TRABAJADOR:\n")
print(table(base_retornos$tipo_trabajador))

# PASO 11: GUARDAR LA BASE FINAL
# ===============================================

# Guardar en formato R
saveRDS(base_retornos, "./data/base_retornos_educacion_2016.rds")

# Guardar en CSV para otros software
write.csv(base_retornos, "./data/base_retornos_educacion_2016.csv", row.names = FALSE)

cat("\n💾 Base de datos guardada como:\n")
cat("  - ./data/base_retornos_educacion_2016.rds\n")
cat("  - ./data/base_retornos_educacion_2016.csv\n")

cat("\n🎓 ¡Base lista para estimar retornos a la educación!\n")

# Variables principales disponibles:
cat("\n📋 VARIABLES PRINCIPALES DISPONIBLES:\n")
cat("Variable dependiente: log_salario_hora, log_salario_mensual\n")
cat("Variable independiente: anos_educacion\n")
cat("Controles: experiencia, experiencia_cuadrada, hombre, casado\n")
cat("Sector y ubicación: sector, area, entidad\n")
cat("Instrumentos (si MMSI disponible): educ_padres_promedio\n")
