# =============================================================
# DEPOSITOS A LA VISTA DE LA BANCA PRIVADA DEL ECUADOR
# Proyecto de Series Temporales
# Fuente: Superintendencia de Bancos, cuenta 2101.
# Unidad: miles de USD, según la base Data.csv.
# Objetivo: pronosticar los seis meses posteriores a agosto de 2026.
# Metodología: FPP3, capítulos 1 a 5.4 y TSLM estacional visto en clase.
# =============================================================

library(fpp3)
library(here)

dir.create(here("Presentacion1", "GRAFICAS"),
           showWarnings = FALSE,
           recursive = TRUE)

# 1. ORGANIZAR (TIDY) ==========================================

depositos <- read.csv(here("DATA", "Data.csv")) |>
  mutate(mes = yearmonth(mes)) |>
  arrange(mes) |>
  as_tsibble(index = mes)


nrow(depositos)
range(depositos$mes)
is_regular(depositos)
has_gaps(depositos)
colSums(is.na(depositos))
summary(depositos$deposito)


# Se fija el mismo final de entrenamiento para comparar los periodos.
# El corte corresponde a la división aproximada 80/20 desde 2017.
train_2003 <- depositos |> filter_index(. ~ "2024 Aug")
train_2010 <- train_2003 |> filter_index("2010 Jan" ~ .)
train_2017 <- train_2003 |> filter_index("2017 Jan" ~ .)
train_2020 <- train_2003 |> filter_index("2020 Jan" ~ .)
train_2022 <- train_2003 |> filter_index("2022 Jan" ~ .)
test_final <- depositos |> filter_index("2024 Sep" ~ .)

nrow(train_2003)
nrow(train_2010)
nrow(train_2017)
nrow(train_2020)
nrow(train_2022)
nrow(test_final)


# 2. VISUALIZAR (VISUALISE) ====================================

# Comparación descriptiva de los periodos históricos.
print(train_2003 |> autoplot(deposito) + labs(title = "Entrenamiento desde 2003", y = "Miles de USD"))
print(train_2010 |> autoplot(deposito) + labs(title = "Entrenamiento desde 2010", y = "Miles de USD"))
print(train_2017 |> autoplot(deposito) + labs(title = "Entrenamiento desde 2017", y = "Miles de USD"))
print(train_2020 |> autoplot(deposito) + labs(title = "Entrenamiento desde 2020", y = "Miles de USD"))
print(train_2022 |> autoplot(deposito) + labs(title = "Entrenamiento desde 2022", y = "Miles de USD"))

caracteristicas_periodos <- bind_rows(
  train_2003 |> features(deposito, feat_stl) |> mutate(Inicio = 2003),
  train_2010 |> features(deposito, feat_stl) |> mutate(Inicio = 2010),
  train_2017 |> features(deposito, feat_stl) |> mutate(Inicio = 2017),
  train_2020 |> features(deposito, feat_stl) |> mutate(Inicio = 2020),
  train_2022 |> features(deposito, feat_stl) |> mutate(Inicio = 2022)
) |>
  select(Inicio, trend_strength, seasonal_strength_year,
         stl_e_acf1, stl_e_acf10)
caracteristicas_periodos

# Desde 2017 se observa mayor fuerza estacional que desde 2003 y
# menor dependencia del remanente STL. Desde 2022 hay pocos ciclos
# y menor fuerza de tendencia. Se comparan 2003 y 2017 al modelar.

# Análisis exploratorio del periodo seleccionado.
g_serie_2017 <- train_2017 |> autoplot(deposito) +
  labs(title = "Entrenamiento desde 2017", x = "Tiempo",
       y = "Depósitos (miles de USD)")
print(g_serie_2017)
g_estacional <- train_2017 |>
  gg_season(deposito) +
  labs(title = "Comportamiento estacional de los depósitos", y = "Miles de USD")
print(g_estacional)

g_subseries <- train_2017 |>
  gg_subseries(deposito) +
  labs(title = "Subseries mensuales de los depósitos", y = "Miles de USD")
print(g_subseries)

g_acf <- train_2017 |>
  ACF(deposito, lag_max = 36) |>
  autoplot() + labs(title = "ACF de los depósitos")
print(g_acf)

# Las primeras diferencias permiten examinar mejor el patrón anual.
# Se usan solo con fines descriptivos, no como variable a pronosticar.
g_acf_diff <- train_2017 |>
  ACF(difference(deposito), lag_max = 36) |>
  autoplot() + labs(title = "ACF de las variaciones mensuales")
print(g_acf_diff)



# Los picos de los rezagos 12, 24 y 36 sugieren estacionalidad anual.
# La STL robusta ayuda a distinguir tendencia, estacionalidad y remanente.
stl_2003 <- train_2003 |> model(STL(deposito, robust = TRUE))
stl_2017 <- train_2017 |> model(STL(deposito, robust = TRUE))

g_stl_2003 <- stl_2003 |> components() |> autoplot() +
  labs(title = "Descomposición STL robusta desde 2003")
g_stl_2017 <- stl_2017 |> components() |> autoplot() +
  labs(title = "Descomposición STL robusta desde 2017")
print(g_stl_2003)
print(g_stl_2017)

# Transformaciones: se estiman únicamente con los datos de entrenamiento.
lambda_periodos <- bind_rows(
  train_2003 |> features(deposito, guerrero) |> mutate(Inicio = 2003),
  train_2010 |> features(deposito, guerrero) |> mutate(Inicio = 2010),
  train_2017 |> features(deposito, guerrero) |> mutate(Inicio = 2017),
  train_2020 |> features(deposito, guerrero) |> mutate(Inicio = 2020),
  train_2022 |> features(deposito, guerrero) |> mutate(Inicio = 2022)
)
lambda_periodos
lambda_2003 <- train_2003 |> features(deposito, guerrero) |> pull(lambda_guerrero)
lambda_2017 <- train_2017 |> features(deposito, guerrero) |> pull(lambda_guerrero)

print(train_2003 |> autoplot(log(deposito)) +
  labs(title = "Transformación logarítmica desde 2003", y = "log(Depósitos)"))
print(train_2003 |> autoplot(box_cox(deposito, lambda_2003)) +
  labs(title = "Transformación Box-Cox desde 2003", y = "Depósitos transformados"))
g_log_2017 <- train_2017 |> autoplot(log(deposito)) +
  labs(title = "Transformación logarítmica desde 2017", y = "log(Depósitos)")
print(g_log_2017)

g_stl_log <- train_2017 |>
  model(STL(log(deposito), robust = TRUE)) |>
  components() |> autoplot() +
  labs(title = "Descomposición STL logarítmica robusta",
       subtitle = "Entrenamiento desde 2017")
print(g_stl_log)

# En 2017 lambda es cercano a cero. En 2003 no lo es tanto;
# el logaritmo se considera para representar crecimiento proporcional,
# no porque Guerrero demuestre que sea la transformación óptima.

# 3. ESPECIFICAR Y AJUSTAR: COMPARACION PRELIMINAR ===============

# Naive: nivel reciente, referencia sin tendencia.
# SNaive_log: patrón anual, referencia sin tendencia explícita.
# Drift: crecimiento absoluto medio.
# Drift_log: crecimiento proporcional desde el último nivel.
# Tendencia_log: crecimiento según una tendencia determinista.
# Tendencia_estacional_log: tendencia y efectos mensuales.

modelos_2017 <- train_2017 |>
  model(
    Naive = NAIVE(deposito),
    SNaive_log = SNAIVE(log(deposito)),
    Drift = RW(deposito ~ drift()),
    Drift_log = RW(log(deposito) ~ drift()),
    Tendencia_log = TSLM(log(deposito) ~ trend()),
    Tendencia_estacional_log = TSLM(log(deposito) ~ trend() + season())
  )

# Primera evaluación: innovaciones de los modelos ajustados con train 2017.
ljung_2017 <- modelos_2017 |> augment() |> features(.innov, ljung_box, lag = 16)
print(ljung_2017)
g_residuos_drift <- modelos_2017 |> select(Drift_log) |> gg_tsresiduals(lag_max = 36)
print(g_residuos_drift)
g_residuos_tendencia <- modelos_2017 |> select(Tendencia_log) |> gg_tsresiduals(lag_max = 36)
print(g_residuos_tendencia)
g_residuos_estacional <- modelos_2017 |> select(Tendencia_estacional_log) |> gg_tsresiduals(lag_max = 36)
print(g_residuos_estacional)

# Revisión iterativa: la persistencia residual motiva examinar una historia
# más larga. Se mantienen las especificaciones y el corte de entrenamiento.
modelos_2003 <- train_2003 |>
  model(
    Naive = NAIVE(deposito),
    SNaive_log = SNAIVE(log(deposito)),
    Drift = RW(deposito ~ drift()),
    Drift_log = RW(log(deposito) ~ drift()),
    Tendencia_log = TSLM(log(deposito) ~ trend()),
    Tendencia_estacional_log = TSLM(log(deposito) ~ trend() + season())
  )

modelos_2017
modelos_2003

# Diagnóstico preliminar. Los rezagos se adaptan al tamaño de muestra.
# Ljung-Box se utiliza como diagnóstico aproximado, no para ordenar modelos.

ljung_2003 <- modelos_2003 |> augment() |> features(.innov, ljung_box, lag = 24)
print(ljung_2003)
modelos_2003 |> select(Drift_log) |> gg_tsresiduals(lag_max = 36) |> print()
modelos_2003 |> select(Tendencia_log) |> gg_tsresiduals(lag_max = 36) |> print()
modelos_2003 |> select(Tendencia_estacional_log) |> gg_tsresiduals(lag_max = 36) |> print()

# Se mantiene 2017 por la menor dependencia del remanente STL,
# la fuerza estacional y el lambda cercano a cero.
# La revisión residual no demuestra que una ventana sea óptima.
# Se conserva 2017 como decisión exploratoria, no como óptimo predictivo.

depositos_final <- depositos |> filter_index("2017 Jan" ~ .)
train_final <- train_2017
modelos_final <- modelos_2017

# 4. EVALUAR LOS TRES FINALISTAS ======================

# Se mantienen tres estructuras que representan la tendencia.
# Naive y SNaive quedan como referencias preliminares.
# Drift original se conserva en esa comparación para valorar el logaritmo.
modelos_finalistas <- modelos_final |>
  select(Drift_log, Tendencia_log, Tendencia_estacional_log)
modelos_finalistas
modelos_finalistas |> tidy() |> print(n = Inf)

ajustes_finalistas <- modelos_finalistas |> augment()

# Valores ajustados de los tres candidatos (escala original).
g_ajustes <- ajustes_finalistas |>
  ggplot(aes(x = mes)) +
  geom_line(aes(y = deposito), colour = "black") +
  geom_line(aes(y = .fitted), colour = "blue", na.rm = TRUE) +
  facet_wrap(vars(.model), ncol = 1) +
  labs(title = "Valores observados y ajustados: tres finalistas",
       x = "Tiempo", y = "Depósitos (miles de USD)")
print(g_ajustes)

# Diagnósticos gráficos del entrenamiento ya generados en la sección 3.

# La dispersión se compara en escala logarítmica y sobre fechas comunes.
# Drift no tiene innovación disponible en el primer mes.
resumen_finalistas <- ajustes_finalistas |>
  filter_index("2017 Feb" ~ .) |>
  as_tibble() |>
  group_by(.model) |>
  summarise(n = sum(!is.na(.innov)),
            Media = mean(.innov, na.rm = TRUE),
            Desviacion = sd(.innov, na.rm = TRUE))
resumen_finalistas

ljung_finalistas <- ljung_2017 |>
  filter(.model %in% c("Drift_log", "Tendencia_log", "Tendencia_estacional_log"))
ljung_finalistas

# Se rechaza la ausencia de autocorrelación conjunta en los tres modelos.
# Drift_log presenta innovaciones centradas por construcción y menor
# persistencia residual, aunque quedan picos estacionales importantes.
# Las regresiones mantienen patrones de largo plazo en sus innovaciones.

# 5. EVALUAR: CONTRASTE VISUAL SOBRE EL PERIODO DE PRUEBA ========

# Los candidatos y el diagnóstico se establecen antes de mostrar test.


# Panorama histórico completo, solo para contexto de la presentación.
g_historica <- depositos |>
  autoplot(deposito) +
  labs(title = "Evolución histórica de los depósitos a la vista",
       x = "Tiempo", y = "Depósitos (miles de USD)")
print(g_historica)

g_division <- autoplot(train_2017, deposito) +
  autolayer(test_final, deposito, colour = "red") +
  labs(title = "Entrenamiento y prueba desde 2017",
       x = "Tiempo", y = "Depósitos (miles de USD)")
print(g_division)

pronosticos_2017 <- modelos_2017 |> forecast(h = nrow(test_final))
pronosticos_2003 <- modelos_2003 |> forecast(h = nrow(test_final))

g_comparacion_2017 <- pronosticos_2017 |>
  autoplot(train_2017, level = NULL) +
  autolayer(test_final, deposito, colour = "black") +
  labs(title = "Pronósticos con entrenamiento desde 2017",
       x = "Tiempo", y = "Depósitos (miles de USD)", colour = "Modelo")
print(g_comparacion_2017)

g_comparacion_2003 <- pronosticos_2003 |>
  autoplot(train_2017, level = NULL) +
  autolayer(test_final, deposito, colour = "black") +
  labs(title = "Pronósticos con entrenamiento desde 2003",
       subtitle = "Se muestra la historia desde 2017 para facilitar la comparación",
       x = "Tiempo", y = "Depósitos (miles de USD)", colour = "Modelo")
print(g_comparacion_2003)

pronosticos_finalistas <- pronosticos_2017 |>
  filter(.model %in% c("Drift_log", "Tendencia_log", "Tendencia_estacional_log"))

g_finalistas_24 <- pronosticos_finalistas |>
  autoplot(train_2017, level = NULL) +
  autolayer(test_final, deposito, colour = "black") +
  labs(title = "Comparación de los tres finalistas a 24 meses",
       subtitle = "Entrenamiento: enero 2017 - agosto 2024",
       x = "Tiempo", y = "Depósitos (miles de USD)", colour = "Modelo")
print(g_finalistas_24)

g_finalistas_6 <- pronosticos_finalistas |>
  filter_index(. ~ "2025 Feb") |>
  autoplot(train_final |> filter_index("2024 Jan" ~ .), level = NULL) +
  autolayer(test_final |> filter_index(. ~ "2025 Feb"),
            deposito, colour = "black") +
  labs(title = "Comparación de los tres finalistas a seis meses",
       x = "Tiempo", y = "Depósitos (miles de USD)", colour = "Modelo")
print(g_finalistas_6)

# Las regresiones se acercan más a los datos de prueba en varios meses.
# Se adopta Drift_log como alternativa de trabajo por su sencillez,
# crecimiento proporcional y anclaje al último nivel observado.
# El diagnóstico residual orienta la revisión, pero no determina el ganador.
# No se demuestra superioridad predictiva frente a las regresiones.
# Ninguno de los tres modelos elimina la autocorrelación residual.
# La selección es exploratoria y no constituye validación independiente.

# 6. REAJUSTAR Y PREDECIR (FORECAST) ============================

# Se reajusta el modelo con los 116 meses del periodo seleccionado.
modelo_ganador <- depositos_final |>
  model(Drift_log = RW(log(deposito) ~ drift()))
modelo_ganador
modelo_ganador |> tidy()

ajustes_definitivos <- modelo_ganador |> augment()

g_ajuste_definitivo <- depositos_final |>
  autoplot(deposito) +
  autolayer(ajustes_definitivos, .fitted, colour = "blue") +
  labs(title = "Valores ajustados del modelo definitivo",
       x = "Tiempo", y = "Depósitos (miles de USD)")
print(g_ajuste_definitivo)

g_diagnostico_definitivo <- modelo_ganador |> gg_tsresiduals(lag_max = 36)
print(g_diagnostico_definitivo)

ajustes_definitivos |>
  as_tibble() |>
  summarise(Media = mean(.innov, na.rm = TRUE),
            Desviacion = sd(.innov, na.rm = TRUE))

ajustes_definitivos |> features(.innov, ljung_box, lag = 23)

# La dependencia estacional persiste también después del reajuste.
# Este diagnóstico es dentro de muestra

pronostico_definitivo <- modelo_ganador |> forecast(h = 6)
pronostico_definitivo

tabla_pronostico <- pronostico_definitivo |>
  as_tibble() |>
  select(mes, .mean) |>
  mutate(Depositos_millones_USD = .mean / 1000)
print(tabla_pronostico, n = Inf) #n = Inf indica que se deben mostrar todas las filas de la tabla, sin limitar la cantidad de observaciones impresas en la consola.

g_pronostico <- pronostico_definitivo |>
  autoplot(depositos_final, level = NULL) +
  labs(title = "Pronóstico de los depósitos a la vista",
       subtitle = "Método Drift con transformación logarítmica",
       x = "Tiempo", y = "Depósitos (miles de USD)")
print(g_pronostico)

g_pronostico_6 <- pronostico_definitivo |>
  autoplot(depositos_final |> filter_index("2024 Jan" ~ .), level = NULL) +
  labs(title = "Pronóstico de los depósitos a seis meses",
       subtitle = "Septiembre 2026 - febrero 2027 | Corte: agosto 2026",
       x = "Tiempo", y = "Depósitos (miles de USD)")
print(g_pronostico_6)




# Comparacion de los tres modelos sobre el conjunto de prueba

g_comparacion_test <- pronosticos_finalistas |>
  autoplot(level = NULL) +
  autolayer(
    test_final, deposito,
    colour = "black",
    linewidth = 0.9
  ) +
  labs(
    title = "Comparación de los modelos finalistas",
    subtitle = "Septiembre 2024 - agosto 2026",
    x = "Tiempo",
    y = "Depósitos (miles de USD)",
    colour = "Modelo"
  ) +
  theme(legend.position = "bottom")

g_comparacion_test

ggsave(
  here("Presentacion1", "GRAFICAS", "18_comparacion_test.png"),
  plot = g_comparacion_test,
  width = 12,
  height = 6,
  dpi = 150
)
# 7. CONCLUSIONES ==============================================

# Los depósitos muestran crecimiento de largo plazo y un patrón anual.
# El ritmo de crecimiento varía entre periodos históricos.
# Drift logarítmico es una alternativa sencilla para proyectar el saldo
# reciente con una tasa media de crecimiento de largo plazo.
# Los pronósticos son puntuales y no anticipan variaciones estacionales.
# Ninguno de los finalistas elimina la dependencia residual; por ello
# los resultados deben interpretarse como una aproximación condicionada
# a la continuidad del crecimiento histórico, no como valores garantizados.

# 8. EXPORTAR GRAFICAS PARA BEAMER ==============================

ggsave(here("Presentacion1", "GRAFICAS", "01_serie_historica.png"),
       plot = g_historica, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "02_serie_2017.png"),
       plot = g_serie_2017, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "03_estacionalidad.png"),
       plot = g_estacional, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "04_acf_diferencias.png"),
       plot = g_acf_diff, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "05_transformacion_log.png"),
       plot = g_log_2017, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "06_stl_log.png"),
       plot = g_stl_log, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "07_train_test.png"),
       plot = g_division, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "08_seis_modelos_2017.png"),
       plot = g_comparacion_2017, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "09_residuos_drift_log.png"),
       plot = g_residuos_drift, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "10_residuos_tendencia.png"),
       plot = g_residuos_tendencia, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "11_residuos_estacional.png"),
       plot = g_residuos_estacional, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "12_pronosticos_finalistas.png"),
       plot = g_finalistas_24, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "13_pronostico_definitivo.png"),
       plot = g_pronostico_6, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "14_comparacion_2003.png"),
       plot = g_comparacion_2003, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "15_finalistas_seis_meses.png"),
       plot = g_finalistas_6, width = 10, height = 6, dpi = 150)
ggsave(here("Presentacion1", "GRAFICAS", "16_diagnostico_definitivo.png"),
       plot = g_diagnostico_definitivo, width = 10, height = 6, dpi = 150)

# Valores observados y ajustados de los tres modelos
ggsave(
  here("Presentacion1", "GRAFICAS", "17_ajustes_finalistas.png"),
  plot = g_ajustes,
  width = 10,
  height = 7,
  dpi = 150
)
