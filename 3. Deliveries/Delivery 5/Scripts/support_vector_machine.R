# Cargamos las librerías necesarias.
list.of.packages <- c(
	"caret", "kernlab", "e1071", "dplyr", "ggplot2", "pROC",
  	"yardstick", "tibble", "tidyr", "purrr"
)

new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[, "Package"])]
if (length(new.packages) > 0) {
  install.packages(new.packages)
}

invisible(lapply(list.of.packages, require, character.only = TRUE))
rm(list.of.packages, new.packages)

library(caret)
library(kernlab)
library(e1071)
library(dplyr)
library(ggplot2)
library(pROC)
library(yardstick)
library(tibble)
library(tidyr)
library(purrr)

set.seed(618033988)

##############################################################

#READ BD
setwd("C:/Users/User/Downloads");
data <- read.csv("spotify_songs_preprocessed.csv",header=T,sep=",");

# Creamos una copia de trabajo
dades <- data
attach(dades)

# glimpse(dades)

##############################################################
##############################################################

# VARIABLE OBJETIVO

dades$track_popularity <- factor(dades$track_popularity,
					levels = c("Non-popular", "Popular"),
  					labels = c("Non_popular", "Popular"))
objetivo <- "track_popularity"

##############################################################

# EXPLORACIÓN INICIAL DE LA VARIABLE OBJETIVO

cat("Filas:", nrow(dades), "\n")
cat("Columnas:", ncol(dades), "\n\n")
print(table(dades[[objetivo]]))
print(round(prop.table(table(dades[[objetivo]])), 3))

# Visualización
dades %>%
  count(track_popularity) %>%
  ggplot(aes(x = track_popularity, y = n)) +
  geom_col() +
  labs(
    title = "Distribución de la variable objetivo",
    x = "Popularidad",
    y = "Número de observaciones"
  ) +
  theme_minimal()

##############################################################

# SEPARACIÓN ENTRE ENTRENAMIENTO Y TEST

idx_train <- createDataPartition(dades[[objetivo]], p = 0.8, list = FALSE)
train <- dades[idx_train, ]
test <- dades[-idx_train, ]

train[[objetivo]] <- factor(train[[objetivo]], levels = c("Non_popular", "Popular"))
test[[objetivo]] <- factor(test[[objetivo]], levels = c("Non_popular", "Popular"))

clase_positiva <- "Non_popular"
clase_negativa <- "Popular"

cat("Train:", nrow(train), "filas\n")

cat("Test:", nrow(test), "filas\n\n")

print(round(prop.table(table(train[[objetivo]])), 3))

print(round(prop.table(table(test[[objetivo]])), 3))


##############################################################

# CONTROL DEL ENTRENAMIENTO Y PREPROCESADO

formula_modelo <- as.formula(paste(objetivo, "~ ."))

ctrl <- trainControl(
  method = "cv",
  number = 5,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final",
  verboseIter = FALSE
)

formula_modelo


##############################################################

# SVM LINEAL

grid_svm_lineal <- expand.grid(C = c(0.01, 0.1, 1, 10, 100))

modelo_svm_lineal <- train(
  formula_modelo,
  data = train,
  method = "svmLinear",
  metric = "ROC",
  trControl = ctrl,
  preProcess = c("medianImpute", "center", "scale"),
  tuneGrid = grid_svm_lineal
)

modelo_svm_lineal

# Visualización
if (nrow(modelo_svm_lineal$results) > 1) {
  plot(modelo_svm_lineal)
} else {
  print(modelo_svm_lineal$results)
}

best_lineal_r <- modelo_svm_lineal$bestTune$C
best_roc_lineal_r <- max(modelo_svm_lineal$results$ROC, na.rm = TRUE)
cat("Mejor C del SVM lineal:", best_lineal_r, "\n")

cat("Mejor ROC medio en validación cruzada:", round(best_roc_lineal_r, 4), "\n")


##############################################################

# SVM RADIAL

grid_svm_radial <- expand.grid(
  sigma = c(0.001, 0.005, 0.01, 0.05, 0.1),
  C = c(0.25, 0.5, 1, 2, 4)
)

modelo_svm_radial <- train(
  formula_modelo,
  data = train,
  method = "svmRadial",
  metric = "ROC",
  trControl = ctrl,
  preProcess = c("medianImpute", "center", "scale"),
  tuneGrid = grid_svm_radial
)

modelo_svm_radial

# Visualización
if (nrow(modelo_svm_radial$results) > 1) {
  plot(modelo_svm_radial)
} else {
  print(modelo_svm_radial$results)
}

cat("Mejor sigma:", modelo_svm_radial$bestTune$sigma, "\n")

cat("Mejor C:", modelo_svm_radial$bestTune$C, "\n")

cat("Mejor ROC medio CV:", round(max(modelo_svm_radial$results$ROC, na.rm = TRUE), 4), "\n")


##############################################################

# SVM POLINOMIAL

grid_svm_poly <- expand.grid(
  degree = c(2, 3),
  scale = c(0.001, 0.01, 0.1),
  C = c(0.25, 1, 4)
)

modelo_svm_poly <- train(
  formula_modelo,
  data = train,
  method = "svmPoly",
  metric = "ROC",
  trControl = ctrl,
  preProcess = c("medianImpute", "center", "scale"),
  tuneGrid = grid_svm_poly
)

modelo_svm_poly

# Visualización
if (nrow(modelo_svm_poly$results) > 1) {
  plot(modelo_svm_poly)
} else {
  print(modelo_svm_poly$results)
}

print(modelo_svm_poly$bestTune)

cat("Mejor ROC medio CV:", round(max(modelo_svm_poly$results$ROC, na.rm = TRUE), 4), "\n")


##############################################################

# COMPARACIÓN DE MODELOS

roc_lineal <- max(modelo_svm_lineal$results$ROC, na.rm = TRUE)
roc_radial <- max(modelo_svm_radial$results$ROC, na.rm = TRUE)
roc_poly <- max(modelo_svm_poly$results$ROC, na.rm = TRUE)

comparacion_r <- tibble(
  modelo = c("SVM lineal", "SVM radial", "SVM polinomial"),
  ROC_CV = c(roc_lineal, roc_radial, roc_poly)
) %>% arrange(desc(ROC_CV))

comparacion_r

# Visualización
ggplot(comparacion_r, aes(x = reorder(modelo, ROC_CV), y = ROC_CV)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Comparación de modelos SVM",
    x = "Modelo",
    y = "ROC AUC medio en CV"
  ) +
  theme_minimal()


mejor_nombre <- comparacion_r$modelo[1]

if (mejor_nombre == "SVM radial") {
  mejor_modelo <- modelo_svm_radial
} else if (mejor_nombre == "SVM polinomial") {
  mejor_modelo <- modelo_svm_poly
} else {
  mejor_modelo <- modelo_svm_lineal
}

cat("Mejor modelo en R:", mejor_nombre, "\n")

##############################################################

# EVALUACIÓN EN TEST

pred_clase <- predict(mejor_modelo, newdata = test)
pred_prob <- predict(mejor_modelo, newdata = test, type = "prob")

head(pred_prob)


cm_r <- confusionMatrix(
  data = pred_clase,
  reference = test[[objetivo]],
  positive = clase_positiva
)
cm_r


metricas_df <- tibble(
  truth = test[[objetivo]],
  estimate = pred_clase,
  prob_bad = pred_prob[[clase_positiva]]
)

metricas_r <- bind_rows(
  accuracy(metricas_df, truth = truth, estimate = estimate),
  precision(metricas_df, truth = truth, estimate = estimate, event_level = "first"),
  recall(metricas_df, truth = truth, estimate = estimate, event_level = "first"),
  f_meas(metricas_df, truth = truth, estimate = estimate, event_level = "first"),
  roc_auc(metricas_df, truth = truth, prob_bad, event_level = "first")
)

metricas_r

##############################################################

# CURVA ROC

roc_obj <- roc(
  response = test[[objetivo]],
  predictor = pred_prob[[clase_positiva]],
  levels = c("Popular", "Non_popular")
)

plot(roc_obj, main = paste("Curva ROC -", mejor_nombre))


auc(roc_obj)

##############################################################

# VISUALIZACIÓN DE FRONTERAS: LINEAL, RADIAL Y POLINOMIAL

n_vis <- 400
x1 <- rnorm(n_vis)
x2 <- rnorm(n_vis)
ruido <- rnorm(n_vis, sd = 0.30)

clase <- ifelse(x1^2 + x2^2 + ruido > 1.25, "Exterior", "Interior")

datos_vis <- tibble(
  x1 = x1,
  x2 = x2,
  clase = factor(clase, levels = c("Interior", "Exterior"))
)

ggplot(datos_vis, aes(x = x1, y = x2, color = clase)) +
  geom_point(alpha = 0.8) +
  labs(
    title = "Datos sintéticos 2D",
    x = "x1",
    y = "x2"
  ) +
  theme_minimal()


modelo_vis_lineal <- e1071::svm(clase ~ x1 + x2, data = datos_vis, kernel = "linear", cost = 1, scale = TRUE)
modelo_vis_radial <- e1071::svm(clase ~ x1 + x2, data = datos_vis, kernel = "radial", cost = 1, gamma = 1, scale = TRUE)
modelo_vis_poly <- e1071::svm(clase ~ x1 + x2, data = datos_vis, kernel = "polynomial", cost = 1, gamma = 1, degree = 3, coef0 = 1, scale = TRUE)

graficar_frontera_svm <- function(modelo, datos, titulo) {
  x1_seq <- seq(min(datos$x1) - 0.5, max(datos$x1) + 0.5, length.out = 250)
  x2_seq <- seq(min(datos$x2) - 0.5, max(datos$x2) + 0.5, length.out = 250)

  grid <- expand.grid(x1 = x1_seq, x2 = x2_seq)
  grid$pred <- predict(modelo, newdata = grid)

  ggplot() +
    geom_tile(data = grid, aes(x = x1, y = x2, fill = pred), alpha = 0.25) +
    geom_contour(
      data = grid %>% mutate(pred_num = as.numeric(pred)),
      aes(x = x1, y = x2, z = pred_num),
      breaks = 1.5,
      linewidth = 0.8
    ) +
    geom_point(data = datos, aes(x = x1, y = x2, color = clase), alpha = 0.85) +
    labs(
      title = titulo,
      x = "x1",
      y = "x2",
      fill = "Región predicha",
      color = "Clase real"
    ) +
    theme_minimal()
}

graficar_frontera_svm(modelo_vis_lineal, datos_vis, "Frontera de decisión - SVM lineal")

graficar_frontera_svm(modelo_vis_radial, datos_vis, "Frontera de decisión - SVM radial")

graficar_frontera_svm(modelo_vis_poly, datos_vis, "Frontera de decisión - SVM polinomial")


##############################################################

# PREDICCIÓN DE UN NUEVO REGISTRO

nuevo_registro <- test[1, , drop = FALSE]
clase_real <- nuevo_registro[[objetivo]]
nuevo_registro[[objetivo]] <- NULL

pred_nuevo_clase <- predict(mejor_modelo, newdata = nuevo_registro)
pred_nuevo_prob <- predict(mejor_modelo, newdata = nuevo_registro, type = "prob")

cat("Clase real:", as.character(clase_real), "\n")

cat("Clase predicha:", as.character(pred_nuevo_clase), "\n")

print(pred_nuevo_prob)

##############################################################










































