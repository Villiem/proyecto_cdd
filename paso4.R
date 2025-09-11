# PASO 4: PROCESAR VARIABLES EDUCATIVAS Y DEMOGRÁFICAS (CORREGIDO)
# ===============================================

poblacion_clean <- poblacion_2016 %>%
  # Filtrar solo integrantes del hogar (excluir empleados domésticos y huéspedes)
  filter(parentesco >= 100 & parentesco < 700) %>%
  # Filtrar edad laboral
  filter(edad >= 14 & edad <= 65) %>%
  # Seleccionar variables base
  select(folioviv, foliohog, numren, edad, sexo, edo_conyug,
         nivelaprob, gradoaprob) %>%
  mutate(
    # Convertir variables a numéricas si es necesario
    nivelaprob = as.numeric(nivelaprob),
    gradoaprob = as.numeric(gradoaprob),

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

# Verificar resultado
cat("✅ RESULTADO PASO 4:\n")
cat("Filas procesadas:", nrow(poblacion_clean), "\n")
cat("Distribución de años de educación:\n")
print(table(poblacion_clean$anos_educacion))
cat("\nDistribución por sexo:\n")
print(table(poblacion_clean$sexo))
