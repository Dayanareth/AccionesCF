library(fpp3)
library(readxl)

# 1. Importación y limpieza

# Ruta relativa para GitHub (usar desde la carpeta del proyecto):
# datos_acciones <- read_excel("data/acciones.xls", sheet = 2, range = cell_limits(c(9, 2), c(NA, 9)))

datos_acciones <- read_excel(
  "/Users/hopeestevez/Documents/Github/AccionesCF/data/acciones.xls",
  sheet = 2, range = cell_limits(c(9, 2), c(NA, 9)))

datos_df <- as.data.frame(datos_acciones)
datos_tbl <- as_tibble(datos_df)

head(datos_tbl)

# Como tenemos varios precios registrados el mismo día, se calcula
# un precio promedio diario ponderado por el número de acciones negociadas.
# Se construye un índice consecutivo considerando únicamente los días
# con negociaciones registradas de Corporación Favorita.

datos_acciones2 <- datos_tbl |>
  rename(NUMERO_ACCIONES = `NUMERO ACCIONES`) |>
  dplyr::mutate(FECHA = as.Date(FECHA)) |>
  dplyr::filter(!is.na(FECHA),
                EMISOR == "CORPORACION FAVORITA C.A.",
                VALOR == "ACCIONES") |>
  group_by(FECHA, EMISOR) |>
  summarise(PRECIO_PROMEDIO = weighted.mean(PRECIO, NUMERO_ACCIONES),
            .groups = "drop") |>
  arrange(FECHA) |>
  mutate(TIEMPO = row_number()) |>
  as_tsibble(index = TIEMPO, key = EMISOR)

datos_acciones2

# Training y test: primer 80% para ajustar y último 20% para evaluar.

n <- nrow(datos_acciones2)
n_train <- floor(0.8*n)
training <- datos_acciones2 |> dplyr::filter(TIEMPO <= n_train)
test <- datos_acciones2 |> dplyr::filter(TIEMPO > n_train)

training
test


# 2.Serie original

# Graficamos la serie original de entrenamiento.
autoplot(training, PRECIO_PROMEDIO) +
  labs(title = "Serie original",
       x = "Días de negociación", y = "Precio promedio (USD)")

# Calculamos la autocorrelación de la serie original.
training |> ACF(PRECIO_PROMEDIO) |> autoplot() +
  labs(title = "ACF de la serie original")

# Descomposición STL de la serie original.
# Se explora un periodo de cinco observaciones como aproximación
# a una semana bursátil.

dcmp <- training |> model(stl = STL(PRECIO_PROMEDIO ~ trend() +
                                      season(period = 5, window = "periodic")))

dcmp |> components() |> autoplot() +
  labs(title = "Descomposición STL de la serie original")


# 3.Seis modelos iniciales

# Ajustamos los seis modelos utilizando únicamente training.

modelos <- training |>
  model(
    Media = MEAN(PRECIO_PROMEDIO),
    Tendencia = TSLM(PRECIO_PROMEDIO ~ trend()),
    Naive = NAIVE(PRECIO_PROMEDIO),
    SNaive = SNAIVE(PRECIO_PROMEDIO ~ lag(5)),
    Deriva = RW(PRECIO_PROMEDIO ~ drift()),
    TSLM = TSLM(PRECIO_PROMEDIO ~ trend() + season(5)))

modelos


# 4.Comparación inicial de los seis modelos

# Pronosticamos todo el conjunto de test desde el final de training.
# Los valores reales de test se usan para comparar, no para ajustar.

predicciones_originales <- modelos |> forecast(new_data = test)

# Gráficos de training, test y pronóstico de cada modelo.


predicciones_originales |> autoplot(datos_acciones2, level = NULL) +
  geom_vline(xintercept = n_train + 0.5, linetype = "dashed") +
  facet_wrap(~ .model, ncol = 2) +
  labs(title = "Pronósticos de los seis modelos sin Box-Cox",
       x = "Días de negociación", y = "Precio promedio (USD)") +
  theme_minimal()


resultados_originales <- predicciones_originales |> accuracy(datos_acciones2) |>
  select(.model, RMSE, MAE, MAPE) |> arrange(RMSE)

resultados_originales

# Preseleccionamos Deriva, Tendencia y TSLM por su comportamiento
# visual y sus menores errores de pronóstico en el test del reporte anterior.
# Verificar la tabla anterior si cambia la base de datos.

mejores_modelos <- modelos |> select(EMISOR, Deriva, Tendencia, TSLM)
mejores_modelos


# 5. Diagnóstico de los tres modelos preseleccionados

aug <- mejores_modelos |> augment()
aug


box_pierce_original <- aug |> features(.innov, box_pierce, lag = 10)
box_pierce_original

# Gráficos temporales de residuos, ACF e histogramas.
# Evaluamos visualmente la media cercana a cero, la estabilidad
# de la varianza, la autocorrelación y la normalidad aproximada.

mejores_modelos |> select(EMISOR, Deriva) |> gg_tsresiduals()
mejores_modelos |> select(EMISOR, Tendencia) |> gg_tsresiduals()
mejores_modelos |> select(EMISOR, TSLM) |> gg_tsresiduals()

# Pronósticos de los tres modelos originales.
predicciones <- mejores_modelos |> forecast(new_data = test)

predicciones |> autoplot(datos_acciones2, level = NULL) +
  geom_vline(xintercept = n_train + 0.5, linetype = "dashed") +
  facet_wrap(~ .model, ncol = 1) +
  labs(title = "Tres modelos preseleccionados sin Box-Cox",
       x = "Días de negociación", y = "Precio promedio (USD)") +
  theme_minimal()


# 6.Transformación Box-Cox

# Volvemos a visualizar la serie para explorar si Box-Cox permite
# estabilizar la varianza y mejorar el desempeño de los candidatos.
# Estimamos lambda mediante Guerrero utilizando solo training.

lambda <- training |>
  features(PRECIO_PROMEDIO, features = guerrero, .period = 5) |>
  pull(lambda_guerrero)
lambda

training_box <- training |>
  mutate(PRECIO_NEW = box_cox(PRECIO_PROMEDIO, lambda))

# Gráfico de la serie transformada.
autoplot(training_box, PRECIO_NEW) +
  labs(title = "Serie con transformación Box-Cox",
       x = "Días de negociación", y = "Precio transformado")

# ACF de la serie transformada.
training_box |> ACF(PRECIO_NEW) |> autoplot() +
  labs(title = "ACF de la serie transformada")


# 7. Tres modelos con Box-Cox

# Se incorpora Box-Cox dentro de cada modelo para que forecast()
# aplique automáticamente la transformación inversa y devuelva
# los pronósticos en la escala original (USD).

modelos_box <- training |>
  model(Deriva_BOX = RW(box_cox(PRECIO_PROMEDIO, lambda) ~ drift()),
    Tendencia_BOX = TSLM(box_cox(PRECIO_PROMEDIO, lambda) ~ trend()),
    TSLM_BOX = TSLM(box_cox(PRECIO_PROMEDIO, lambda) ~ trend() + season(5)))

modelos_box


# 8. Tres modelos con Box-Cox

# Diagnóstico de residuos de innovación en la escala transformada.
aug_box <- modelos_box |> augment()
aug_box

box_pierce_box <- aug_box |> features(.innov, box_pierce, lag = 10)
box_pierce_box

modelos_box |> select(EMISOR, Deriva_BOX) |> gg_tsresiduals()
modelos_box |> select(EMISOR, Tendencia_BOX) |> gg_tsresiduals()
modelos_box |> select(EMISOR, TSLM_BOX) |> gg_tsresiduals()

# Comparación de los estadísticos de Box-Pierce con y sin Box-Cox.

bind_rows(box_pierce_original, box_pierce_box) |>
  select(.model, bp_stat, bp_pvalue) |>
  arrange(bp_stat)

# Pronósticos de los tres modelos transformados sobre el mismo test.

predicciones_box <- modelos_box |> forecast(new_data = test)

predicciones_box |> autoplot(datos_acciones2, level = NULL) +
  geom_vline(xintercept = n_train + 0.5, linetype = "dashed") +
  facet_wrap(~ .model, ncol = 1) +
  labs(title = "Tres modelos preseleccionados con Box-Cox",
       x = "Días de negociación", y = "Precio promedio (USD)") +
  theme_minimal()


# 9. Comparación de los tres candidatos

# Comparamos las seis versiones de los tres métodos preseleccionados.
# Todos los errores se calculan en la escala original del precio.

resultados <- bind_rows(
  predicciones |> accuracy(datos_acciones2),
  predicciones_box |> accuracy(datos_acciones2)) |>
  select(.model, RMSE, MAE, MAPE) |> arrange(RMSE)

resultados

# Comparación gráfica ampliada de cada candidato con y sin Box-Cox.
# Usamos las medias predictivas (.mean) directamente de fable.
# Las dos versiones se dibujan sobre los mismos valores observados.

comparacion <- bind_rows(
  predicciones |> as_tibble() |> mutate(Modelo = .model, Transformacion = "Sin Box-Cox"),
  predicciones_box |> as_tibble() |> mutate(Modelo = sub("_BOX$", "", .model),
           Transformacion = "Con Box-Cox")) |> select(TIEMPO, Modelo, Transformacion, .mean)

# Mostramos el tramo final de training y todo test para apreciar
# diferencias pequeñas sin modificar las predicciones.

ggplot() +
  geom_line(data = datos_acciones2 |> as_tibble(),
            aes(x = TIEMPO, y = PRECIO_PROMEDIO), color = "black") +
  geom_line(data = comparacion,
            aes(x = TIEMPO, y = .mean, color = Transformacion,
                linetype = Transformacion), linewidth = 0.8) +
  geom_vline(xintercept = n_train + 0.5, linetype = "dashed") +
  facet_wrap(~ Modelo, ncol = 1) +
  coord_cartesian(xlim = c(n_train - 25, n)) +
  scale_color_manual(values = c("Sin Box-Cox" = "#087F83",
                                "Con Box-Cox" = "#BC7923")) +
  labs(title = "Comparación de los tres candidatos con y sin Box-Cox",
       x = "Días de negociación", y = "Precio promedio (USD)",
       color = NULL, linetype = NULL) +
  theme_minimal()

# Según los resultados anteriores, Deriva sin Box-Cox presenta
# los menores errores. Sus residuos aún presentan autocorrelación.


# 10.Modelo definitivo y pronóstico final

# Ajustamos Deriva sin Box-Cox con todos los datos disponibles.

modelo_final <- datos_acciones2 |>
  model(Deriva = RW(PRECIO_PROMEDIO ~ drift()))
modelo_final

# Pronosticamos las siguientes cinco observaciones con negociación.
pronostico_final <- modelo_final |> forecast(h = 5)
pronostico_final

# Mostramos los cinco precios pronosticados.
pronostico_final |> as_tibble() |> select(TIEMPO, .mean)

# Pronóstico final con intervalos de predicción del 80% y 95%.
pronostico_final |> autoplot(datos_acciones2, level = c(80, 95)) +
  labs(title = "Pronóstico de las acciones de Corporación Favorita",
       subtitle = "Modelo de deriva sin Box-Cox",
       x = "Días de negociación", y = "Precio promedio (USD)") + theme_minimal()

# Vista ampliada del pronóstico final.
pronostico_final |>
  autoplot(datos_acciones2 |> dplyr::filter(TIEMPO >= n - 35), level = c(80, 95)) +
  labs(title = "Pronóstico final - Vista ampliada",
       subtitle = "Modelo de deriva sin Box-Cox",
       x = "Días de negociación", y = "Precio promedio (USD)") + theme_minimal()

