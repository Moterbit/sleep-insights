# ==========================================
# SLEEP INSIGHTS
# Análisis de hábitos y calidad del sueño
# ==========================================

# 1. LIBRERÍAS

library(ggplot2)
library(dplyr)


# 2. IMPORTAR DATOS

datos <- read.csv(file.choose(), check.names = FALSE)


# 3. REVISAR LOS DATOS

head(datos)

names(datos)

summary(datos)

colSums(is.na(datos))

sum(duplicated(datos))


# 4. PREPARAR LOS DATOS

datos <- datos %>%
  mutate(
    Gender = as.factor(Gender),
    Occupation = as.factor(Occupation),
    `BMI Category` = as.factor(`BMI Category`),
    Systolic = as.numeric(sub("/.*", "", `Blood Pressure`)),
    Diastolic = as.numeric(sub(".*/", "", `Blood Pressure`))
  )


# 5. ANÁLISIS GENERAL

datos %>%
  summarise(
    Edad_promedio = mean(Age, na.rm = TRUE),
    Sueno_promedio = mean(`Sleep Duration`, na.rm = TRUE),
    Calidad_promedio = mean(`Quality of Sleep`, na.rm = TRUE),
    Estres_promedio = mean(`Stress Level`, na.rm = TRUE),
    Actividad_promedio = mean(`Physical Activity Level`, na.rm = TRUE)
  )


# 6. ANÁLISIS POR OCUPACIÓN

datos %>%
  group_by(Occupation) %>%
  summarise(
    Calidad_promedio = mean(`Quality of Sleep`, na.rm = TRUE),
    Sueno_promedio = mean(`Sleep Duration`, na.rm = TRUE)
  )


# 7. GRÁFICO: ESTRÉS Y CALIDAD DEL SUEÑO

ggplot(datos, aes(x = `Stress Level`, y = `Quality of Sleep`)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(
    title = "Relación entre estrés y calidad del sueño",
    x = "Nivel de estrés",
    y = "Calidad del sueño"
  ) +
  theme_minimal()


# 8. GRÁFICO: CALIDAD DEL SUEÑO POR OCUPACIÓN

ggplot(datos, aes(x = Occupation, y = `Quality of Sleep`)) +
  geom_boxplot() +
  coord_flip() +
  labs(
    title = "Calidad del sueño según ocupación",
    x = "Ocupación",
    y = "Calidad del sueño"
  ) +
  theme_minimal()


# 9. GRÁFICO: DURACIÓN DEL SUEÑO SEGÚN IMC

ggplot(datos, aes(x = `BMI Category`, y = `Sleep Duration`)) +
  geom_boxplot() +
  labs(
    title = "Duración del sueño según categoría de IMC",
    x = "Categoría de IMC",
    y = "Horas de sueño"
  ) +
  theme_minimal()


# 10. MATRIZ DE CORRELACIÓN

cor(
  datos %>%
    select(
      Age,
      `Sleep Duration`,
      `Quality of Sleep`,
      `Physical Activity Level`,
      `Stress Level`,
      Systolic,
      Diastolic
    ),
  use = "complete.obs"
)


# 11. EXPORTAR DATOS LIMPIOS

write.csv(datos, "datos_limpios.csv", row.names = FALSE)

# ==========================================
# FIN DEL ANÁLISIS
# ==========================================