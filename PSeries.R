library(fpp3)
library(readxl)

# 1.Importación y Limpieza
# datos_acciones <- read_excel(
#  "data/acciones.xls", sheet = 2,
#  range = cell_limits(c(9, 2), c(NA, 9)))

datos_acciones <- read_excel("/Users/hopeestevez/Documents/Github/AccionesCF/data/acciones.xls",
  sheet = 2, range = cell_limits(c(9, 2), c(NA, 9)))

datos_df <- as.data.frame(datos_acciones)
datos_tbl <- as_tibble(datos_df)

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
  arrange(FECHA) |> mutate(TIEMPO = row_number()) |>
  as_tsibble(index = TIEMPO, key = EMISOR)

# 2.Training y test
# Primer 80% para ajustar y último 20% para evaluar pronósticos.
n <- nrow(datos_acciones2)
n_train <- floor(0.8*n)
training <- datos_acciones2 |> dplyr::filter(TIEMPO <= n_train)
test <- datos_acciones2 |> dplyr::filter(TIEMPO > n_train)

# 3.Exploración y transformación de box-cox

# Graficamos la serie originl
autoplot(training, PRECIO_PROMEDIO) + labs(title = "Serie original")

# Calculamos la autocorrelación de la serie original.
training |> ACF(PRECIO_PROMEDIO) |> autoplot()

# Estimamos el parámetro lambda mediante Guerrero.
lambda <- training |> features(PRECIO_PROMEDIO, features = guerrero, .period = 5) |>
  pull(lambda_guerrero)
lambda

# Transformación de Box-Cox.
training_box <- training |>
  mutate(PRECIO_NEW = box_cox(PRECIO_PROMEDIO, lambda))

# Gráfico de la serie transformada.
autoplot(training_box, PRECIO_NEW) + labs(title = "Serie con transformación Box-Cox")

# Calculamos la autocorrelación de la serie transformada.
training_box |> ACF(PRECIO_NEW) |> autoplot()

# Se decide trabajar con la serie original porque no se observa
# mejora en la varianza y tampoco en la autocorrelación.


# Descomposición STL de la serie original.

dcmp <- training |> model(stl = STL(PRECIO_PROMEDIO ~ trend() +
                    season(period = 5, window = "periodic")))
dcmp |> components() |> autoplot() + labs(title = "Descomposición STL de la serie original")

# Se observa una tendencia generalmente creciente en la serie.
# La componente estacional de periodo 5 presenta una magnitud
# pequeña en comparación con la tendencia y el componente residual.
# Por ello, no se evidencia una estacionalidad relevante.

# 4.Ajuste de los seis modelos
# Periodicidad 5: hipótesis exploratoria, no estacionalidad demostrada.
modelos <- training |>
  model(
    Media = MEAN(PRECIO_PROMEDIO),
    Tendencia = TSLM(PRECIO_PROMEDIO ~ trend()),
    Naive = NAIVE(PRECIO_PROMEDIO),
    SNaive = SNAIVE(PRECIO_PROMEDIO ~ lag(5)),
    Deriva = RW(PRECIO_PROMEDIO ~ drift()),
    TSLM = TSLM(PRECIO_PROMEDIO ~ trend() + season(5)))
modelos

# 5.Residuos
aug <- modelos |> augment()
aug


# Box-Pierce: H0: Los residuos no presentan autocorrelación
# p <= 0.05: rechazar H0. 
aug |> features(.innov, box_pierce, lag = 10)

# Gráficos de dispersión temporal, ACF e histograma.
# Evaluamos varianza constante, autocorrelación y normalidad visual.
modelos |> select(EMISOR, Media) |> gg_tsresiduals()
modelos |> select(EMISOR, Tendencia) |> gg_tsresiduals()
modelos |> select(EMISOR, Naive) |> gg_tsresiduals()
modelos |> select(EMISOR, SNaive) |> gg_tsresiduals()
modelos |> select(EMISOR, Deriva) |> gg_tsresiduals()
modelos |> select(EMISOR, TSLM) |> gg_tsresiduals()


# 6.Selección de los tres mejores modelos
# Según el análisis gráfico de los residuos y la prueba de Box-Pierce, se 
# seleccionan Deriva, Naive y SNaive pues presentan menor autocorrelación residual.

mejores_modelos <- modelos |> select(EMISOR, Deriva, Naive, SNaive)
mejores_modelos


# 7.Pronóstico sobre los datos de test
predicciones <- mejores_modelos |> forecast(new_data = test)
predicciones

# Comparamos los pronósticos con los valores observados.
predicciones |> autoplot(datos_acciones2, level = NULL) +
  labs(title = "Comparación de los tres mejores modelos",
    x = "Días de negociación",
    y = "Precio promedio (USD)")

# Evaluamos la precisión de los pronósticos.
predicciones |> accuracy(datos_acciones2)


# 8.Seleccionamos y ajustamos el modelo definitivo

# Al comparar gráficamente los pronósticos con los valores observados
# y evaluar las medidas de precisión RMSE(raiz de error cuadrático medio), 
# MAE (eroor absoluto medio) y MAPE(error porcentual absoluto medio),
# se selecciona el modelo de deriva porque presenta los menores errores.
# Sin embargo, sus residuos todavía presentan autocorrelación.

# Ajustamos el modelo con todos los datos disponibles.
modelo_final <- datos_acciones2 |>
  model(Deriva = RW(PRECIO_PROMEDIO ~ drift()))
modelo_final


# 9.Pronóstico final
# Pronosticamos los siguientes cinco días con negociación.
pronostico_final <- modelo_final |> forecast(h = 5)
pronostico_final

# Graficamos el pronóstico.
pronostico_final |> autoplot(datos_acciones2) +
  labs(title = "Pronóstico de las acciones de Corporación Favorita",
    subtitle = "Modelo de deriva",
    x = "Días de negociación", 
    y = "Precio promedio (USD)")



