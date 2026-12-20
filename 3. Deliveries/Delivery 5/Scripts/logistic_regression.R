# Cargamos las librerías necesarias.
# Se incluyen paquetes para:
# - manipulación y visualización
# - clustering particional y jerárquico
# - métricas de validación
# - representación gráfica de dendrogramas
list.of.packages <- c(
	"tidyverse", "ggplot2", "broom", "pROC", "caret", 
	"haven", "mice", "ResourceSelection", "Epi", "GGally"
)

new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[, "Package"])]
if (length(new.packages) > 0) {
  install.packages(new.packages)
}

invisible(lapply(list.of.packages, require, character.only = TRUE))
rm(list.of.packages, new.packages)

##############################################################

#READ BD
setwd("C:/Users/User/Downloads");
data <- read.csv("spotify_songs_preprocessed.csv",header=T,sep=",");

# Creamos una copia de trabajo
dades <- data
attach(dades)

##############################################################
##############################################################

# VARIABLE RESPUESTA

dades$track_popularity <- as.factor(dades$track_popularity)

##############################################################

# EXPLORACIÓN INICIAL

# Proporción de popularidad
dades %>%
  count(track_popularity) %>%
  mutate(prop = n / sum(n))

# Gráfico propoción popularidad
ggplot(dades, aes(x = track_popularity)) +
  geom_bar() +
  labs(
    title = "Distribution of the response variable",
    x = "Popularity",
    y = "Frecuency"
  ) +
  theme_minimal()

# Exploración datos
# GGally::ggpairs(dades)

##############################################################

# AJUSTE DEL MODELO

modelo_log <- glm(track_popularity ~ ., data = dades, family = binomial)
summary(modelo_log)

##############################################################

# INTERPRETACIÓN

##############################################################

# ADECUACIÓN DEL MODELO

hoslem.test(modelo_log$y, modelo_log$fitted.values)

anova(modelo_log, test = "Chisq")

null <- glm(track_popularity ~ 1, data = dades, family = binomial)
1 - logLik(modelo_log) / logLik(null)

##############################################################

# ODDS

exp(coef(modelo_log))

exp(confint(modelo_log))

tabla_or <- tidy(modelo_log) %>%
  mutate(
    odds_ratio = exp(estimate),
    OR_inf = exp(estimate - 1.96 * std.error),
    OR_sup = exp(estimate + 1.96 * std.error)
  )

# tabla_or
print(tabla_or, n = 27)

##############################################################

# PROBABILIDADES

dades <- dades %>%
  mutate(
    prob_pred = predict(modelo_log, type = "response")
  )

head(dades)

# Visualizar
ggplot(dades, aes(x = prob_pred)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of predicted probabilities",
    x = "Predicted probability",
    y = "Frequency"
  ) +
  theme_minimal()

##############################################################

# CLASIFICACIÓN
	
dades <- dades %>%
  mutate(
    pred_clase = ifelse(prob_pred >= 0.5, 1, 0),
    pred_factor = factor(pred_clase, levels = c(0,1), labels = c("No", "Sí"))
  )

##############################################################

# MATRIZ DE CONFUSIÓN

# levels(dades$pred_factor)
# levels(dades$track_popularity)
# table(dades$pred_factor)
# table(data$track_popularity)

dades$track_popularity <- as.factor(ifelse(dades$track_popularity == "Non-popular", "No", "Sí"))
confusionMatrix(dades$pred_factor, dades$track_popularity, positive = "Sí")

##############################################################

# CURVA ROC Y AUC

roc_obj <- roc(dades$track_popularity, dades$prob_pred)
auc(roc_obj)

# Visualizar
plot(roc_obj, main = "Curva ROC")
abline(a = 0, b = 1, lty = 2, col = "gray")

ROC(form = modelo_log$formula, data = dades, plot = "sp")

ROC(
  form = modelo_log$formula, data = dades,
  plot = "ROC", las = 1
)

##############################################################

# AJUSTE CASO SIMPLE

modelo_simple <- glm(track_popularity  ~ 1, data = dades, family = binomial)
summary(modelo_simple)

# Visualizar
ggplot(dades, aes(x = danceability, y = track_popularity)) +
  geom_jitter(height = 0.05, width = 0, alpha = 0.35) +
  stat_smooth(
    method = "glm",
    method.args = list(family = "binomial"),
    se = TRUE
  ) +
  labs(
    title = "Curva logística ajustada",
    x = "Danceability",
    y = "Probability of being popular"
  ) +
  theme_minimal()

##############################################################

# DIAGNÓSTICO

res_dev <- residuals(modelo_log, type = "deviance")

ggplot(data.frame(
  fitted = fitted(modelo_log),
  resid = res_dev
), aes(x = fitted, y = resid)) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = 2, color = "red") +
  labs(
    title = "Residuos de deviance vs valores ajustados",
    x = "Valores ajustados",
    y = "Residuos de deviance"
  ) +
  theme_minimal()

# Distancia de Cook
cooks <- cooks.distance(modelo_log)

df_cooks <- data.frame(
  index = 1:length(cooks),
  cooks = cooks
)

threshold <- 4 / nrow(dades)

ggplot(df_cooks, aes(x = index, y = cooks)) +
  geom_segment(aes(xend = index, yend = 0), alpha = 0.6) +
  geom_point(
    data = subset(df_cooks, cooks > threshold),
    size = 2
  ) +
  geom_hline(yintercept = threshold, color = "red", linetype = "dashed") +
  labs(
    title = "Distancia de Cook",
    subtitle = "Las observaciones por encima de la línea roja son potencialmente influyentes",
    x = "Observación",
    y = "Cook's distance"
  ) +
  theme_minimal()

##############################################################

