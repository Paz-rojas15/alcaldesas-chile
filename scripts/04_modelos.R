# =============================================================
# 04_modelos.R
# Modelos para poner a prueba las hipótesis del artículo:
#   H1 (demanda):     (1) MCO del % de votos y (2) logit de ganar,
#                     con el sexo de la candidatura como variable
#                     independiente principal
#   H2 (experiencia): (3) logit de ganar entre desafiantes, con la
#                     interacción mujer x comuna que ya tuvo alcaldesa
#   H3 (reelección):  (4) logit de ser reelecto/a entre incumbentes y
#                     (5) logit ordenado del n° de reelecciones
#   Modelo comunal:   (6) logit de que la comuna elija una alcaldesa
# Muestra: elecciones 2008-2024 (en 2004 no se puede saber quién era
# incumbente). Errores estándar agrupados por comuna, porque las
# candidaturas de una misma comuna no son independientes.
# Resultados: tablas (tab_*.csv) y gráficos (fig_*.png) en output/
# =============================================================

paquetes <- c("dplyr", "tidyr", "readr", "ggplot2", "sandwich", "lmtest",
              "MASS", "marginaleffects")
for (p in paquetes) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(sandwich)
library(lmtest)
library(marginaleffects)

comunales <- read_csv("data/clean/datos_comunales.csv", show_col_types = FALSE)
base <- read_csv("data/clean/base_alcaldes.csv", show_col_types = FALSE) %>%
  left_join(comunales, by = c("comuna", "anio")) %>%
  filter(!is.na(incumbente)) %>%                      # elecciones 2008-2024
  mutate(anio = factor(anio),
         sector = relevel(factor(sector), ref = "Izquierda"))
dir.create("output", showWarnings = FALSE)

col_sexo <- c("Mujer" = "#7B2D8E", "Hombre" = "#8C96A3")
tema <- theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 13),
        panel.grid.minor = element_blank(),
        plot.caption = element_text(color = "grey30", size = 9, hjust = 0))
guardar <- function(g, archivo, ancho = 8, alto = 5) {
  ggsave(file.path("output", archivo), g, width = ancho, height = alto,
         dpi = 300, bg = "white")
}
sexo_lbl <- function(x) factor(ifelse(x == 1, "Mujer", "Hombre"), levels = c("Hombre", "Mujer"))

controles <- "sector + anio + n_candidatos + log_poblacion + escolaridad + pobreza"

# =============================================================
# H1. DEMANDA: ¿obtienen menos votos y ganan menos las mujeres?
# =============================================================
m1 <- lm(as.formula(paste("pct_votos ~ mujer + incumbente +", controles)), data = base)
m2 <- glm(as.formula(paste("gano ~ mujer + incumbente +", controles)),
          data = base, family = binomial)

# =============================================================
# H2. EXPERIENCIA: ¿la brecha es menor donde ya hubo una alcaldesa?
# Se pone a prueba con la interacción mujer x alcaldesa previa: si el
# coeficiente de la interacción es positivo, la desventaja de las
# mujeres es menor en esas comunas. Solo desafiantes (no incumbentes),
# porque si se incluyera a las alcaldesas en ejercicio, "la comuna ya
# tuvo alcaldesa" se cumpliría por definición.
# =============================================================
base_desaf <- base %>% filter(incumbente == 0) %>% droplevels()
m3 <- glm(as.formula(paste("gano ~ mujer * alcaldesa_previa +", controles)),
          data = base_desaf, family = binomial)

# =============================================================
# H3. REELECCIÓN
# (4) Entre quienes buscaron la reelección: ¿ganaron? (1/0)
# (5) Entre quienes ganaron la alcaldía: n° de reelecciones consecutivas
#     que acumulaban (0 = primer período ... 3 = tercera reelección).
#     Se excluye el sector "Otro" (solo 1 persona electa).
# =============================================================
base_inc <- base %>% filter(incumbente == 1) %>% droplevels()
m4 <- glm(as.formula(paste("gano ~ mujer + periodos_previos +", controles)),
          data = base_inc, family = binomial)

base_gan <- base %>%
  filter(gano == 1, sector != "Otro") %>%
  mutate(n_reelecciones = factor(pmin(periodos_previos, 3), levels = 0:3, ordered = TRUE)) %>%
  droplevels()
m5 <- MASS::polr(n_reelecciones ~ mujer + sector + anio + log_poblacion + escolaridad + pobreza,
                 data = base_gan, Hess = TRUE)

# =============================================================
# (6) MODELO COMUNAL: ¿en qué comunas se elige a una alcaldesa?
# Unidad: comuna en cada elección. Se controla por cuántas mujeres
# compitieron (oferta) para ver el efecto del contexto comunal.
# =============================================================
base_com <- base %>%
  group_by(comuna, anio) %>%
  summarise(alcaldesa_electa = as.integer(any(gano == 1 & mujer == 1)),
            n_candidatas = sum(mujer), n_candidatos = n(),
            alcaldesa_en_ejercicio = as.integer(any(incumbente == 1 & mujer == 1)),
            alcaldesa_previa = first(alcaldesa_previa), log_poblacion = first(log_poblacion),
            escolaridad = first(escolaridad), pobreza = first(pobreza), .groups = "drop")
m6 <- glm(alcaldesa_electa ~ n_candidatas + n_candidatos + alcaldesa_en_ejercicio +
            alcaldesa_previa + log_poblacion + escolaridad + pobreza + anio,
          data = base_com, family = binomial)

modelos <- list(m1, m2, m3, m4, m5, m6)
datos_m <- list(base, base, base_desaf, base_inc, base_gan, base_com)
vcovs   <- mapply(function(m, d) vcovCL(m, cluster = d$comuna), modelos, datos_m, SIMPLIFY = FALSE)

# -------------------------------------------------------------
# Tabla de coeficientes: una fila por variable y modelo
# -------------------------------------------------------------
coefs <- bind_rows(lapply(1:6, function(i) {
  ct <- coeftest(modelos[[i]], vcov. = vcovs[[i]])
  tibble(modelo = i, variable = rownames(ct), coef = ct[, 1], ee = ct[, 2], p = ct[, 4])
}))
ajuste <- tibble(
  modelo = 1:6,
  n = sapply(modelos, nobs),
  r2 = c(summary(m1)$r.squared,
         sapply(list(m2, m3, m4), function(m) 1 - m$deviance / m$null.deviance),
         1 - m5$deviance / update(m5, . ~ 1)$deviance,
         1 - m6$deviance / m6$null.deviance),
  aic = sapply(modelos, AIC)
)
write_csv(coefs, "output/tab_modelos_coeficientes.csv")
write_csv(ajuste, "output/tab_modelos_ajuste.csv")
print(coefs %>% filter(grepl("mujer|alcaldesa|candidatas|escolaridad|pobreza|poblacion|periodos",
                             variable)) %>% mutate(across(c(coef, ee, p), ~ round(.x, 3))),
      n = 60)

# =============================================================
# VALORES PREDICHOS
# Se calculan para toda la muestra cambiando solo las variables de
# interés y dejando el resto como se observan (predicciones promedio)
# =============================================================

# --- H1: % de votos y probabilidad de ganar, según sexo e incumbencia
p1 <- avg_predictions(m1, variables = list(mujer = 0:1, incumbente = 0:1),
                      vcov = vcovs[[1]]) %>% as.data.frame() %>%
  mutate(Indicador = "% de votos predicho")
p2 <- avg_predictions(m2, variables = list(mujer = 0:1, incumbente = 0:1),
                      vcov = vcovs[[2]]) %>% as.data.frame() %>%
  mutate(Indicador = "Probabilidad predicha de ganar",
         across(c(estimate, conf.low, conf.high), ~ 100 * .x))
pred_h1 <- bind_rows(p1, p2) %>%
  mutate(Sexo = sexo_lbl(mujer),
         Condición = factor(ifelse(incumbente == 1, "Buscaba la reelección", "Desafiante"),
                            levels = c("Desafiante", "Buscaba la reelección")))
write_csv(pred_h1 %>% select(Indicador, Condición, Sexo, estimate, conf.low, conf.high),
          "output/tab_pred_h1.csv")

g_h1 <- ggplot(pred_h1, aes(Condición, estimate, color = Sexo)) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high),
                  position = position_dodge(0.45), size = 0.6, linewidth = 0.9) +
  geom_text(aes(label = paste0(format(round(estimate, 1), decimal.mark = ","), "%")),
            position = position_dodge(0.45), hjust = -0.45, size = 3.2, show.legend = FALSE) +
  facet_wrap(~ Indicador, scales = "free_y") +
  scale_color_manual(values = col_sexo) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA)) +
  labs(title = "Votos y probabilidad de ganar predichos, según sexo e incumbencia",
       subtitle = "Modelos 1 (MCO) y 2 (logit), con intervalos de confianza al 95%",
       x = NULL, y = NULL, color = NULL,
       caption = "Controles: sector, año, n° de candidaturas, población, escolaridad y pobreza comunal.") +
  tema
guardar(g_h1, "fig7_pred_h1_demanda.png", 9, 5)

# --- H2: probabilidad de ganar de desafiantes, según sexo y alcaldesa previa
pred_h2 <- avg_predictions(m3, variables = list(mujer = 0:1, alcaldesa_previa = 0:1),
                           vcov = vcovs[[3]]) %>% as.data.frame() %>%
  mutate(Sexo = sexo_lbl(mujer),
         Comuna = factor(ifelse(alcaldesa_previa == 1, "Ya tuvo una alcaldesa",
                                "Nunca tuvo una alcaldesa"),
                         levels = c("Nunca tuvo una alcaldesa", "Ya tuvo una alcaldesa")),
         across(c(estimate, conf.low, conf.high), ~ 100 * .x))
write_csv(pred_h2 %>% select(Comuna, Sexo, estimate, conf.low, conf.high), "output/tab_pred_h2.csv")

g_h2 <- ggplot(pred_h2, aes(Comuna, estimate, color = Sexo)) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high),
                  position = position_dodge(0.45), size = 0.6, linewidth = 0.9) +
  geom_text(aes(label = paste0(format(round(estimate, 1), decimal.mark = ","), "%")),
            position = position_dodge(0.45), hjust = -0.35, size = 3.3, show.legend = FALSE) +
  scale_color_manual(values = col_sexo) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 32)) +
  labs(title = "Probabilidad predicha de ganar de las candidaturas desafiantes",
       subtitle = "Según sexo y si la comuna ya había tenido una alcaldesa (modelo 3)",
       x = NULL, y = NULL, color = NULL,
       caption = "Intervalos de confianza al 95%. Controles: sector, año, n° de candidaturas,\npoblación, escolaridad y pobreza comunal.") +
  tema
guardar(g_h2, "fig8_pred_h2_experiencia.png", 8, 5)

# --- H3a: probabilidad de reelección según sexo y períodos previos
pred_h3a <- avg_predictions(m4, variables = list(mujer = 0:1, periodos_previos = 1:3),
                            vcov = vcovs[[4]]) %>% as.data.frame() %>%
  mutate(Sexo = sexo_lbl(mujer),
         Periodo = factor(periodos_previos, labels = c("Buscaba 1.ª reelección",
                                                       "Buscaba 2.ª reelección",
                                                       "Buscaba 3.ª reelección")),
         across(c(estimate, conf.low, conf.high), ~ 100 * .x))
write_csv(pred_h3a %>% select(Periodo, Sexo, estimate, conf.low, conf.high), "output/tab_pred_h3a.csv")

# --- H3b: logit ordenado, probabilidad de cada n° de reelecciones
pred_h3b <- avg_predictions(m5, variables = list(mujer = 0:1), vcov = vcovs[[5]]) %>%
  as.data.frame() %>%
  mutate(Sexo = sexo_lbl(mujer),
         Categoria = factor(group, levels = 0:3,
                            labels = c("Primer período", "1.ª reelección",
                                       "2.ª reelección", "3.ª reelección")),
         across(c(estimate, conf.low, conf.high), ~ 100 * .x))
write_csv(pred_h3b %>% select(Categoria, Sexo, estimate, conf.low, conf.high), "output/tab_pred_h3b.csv")

g_h3 <- bind_rows(
  pred_h3a %>% transmute(Panel = "A. Probabilidad de ser reelecto/a (modelo 4)",
                         x = Periodo, Sexo, estimate, conf.low, conf.high),
  pred_h3b %>% transmute(Panel = "B. Período en que está quien gana (modelo 5)",
                         x = Categoria, Sexo, estimate, conf.low, conf.high)
) %>%
  ggplot(aes(x, estimate, color = Sexo)) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high),
                  position = position_dodge(0.5), size = 0.5, linewidth = 0.9) +
  facet_wrap(~ Panel, scales = "free") +
  scale_color_manual(values = col_sexo) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA)) +
  labs(title = "Reelección de alcaldes y alcaldesas: probabilidades predichas",
       x = NULL, y = NULL, color = NULL,
       caption = "Intervalos de confianza al 95%. Controles: sector, año y características de la comuna.") +
  tema +
  theme(axis.text.x = element_text(size = 9, angle = 20, hjust = 1))
guardar(g_h3, "fig9_pred_h3_reeleccion.png", 10, 5.2)

# --- Modelo comunal: probabilidad de elegir alcaldesa según escolaridad y pobreza
rango <- function(v, x) {
  q <- quantile(base_com[[v]], c(0.05, 0.95), na.rm = TRUE)
  grilla <- setNames(list(seq(q[1], q[2], length.out = 25)), v)
  avg_predictions(m6, variables = grilla, vcov = vcovs[[6]]) %>% as.data.frame() %>%
    transmute(Variable = x, valor = .data[[v]], estimate = 100 * estimate,
              conf.low = 100 * conf.low, conf.high = 100 * conf.high)
}
pred_com <- bind_rows(rango("escolaridad", "Escolaridad promedio (años)"),
                      rango("pobreza", "Pobreza por ingresos (%)"))
write_csv(pred_com, "output/tab_pred_comunal.csv")

g_com <- ggplot(pred_com, aes(valor, estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#7B2D8E", alpha = 0.15) +
  geom_line(color = "#7B2D8E", linewidth = 1.1) +
  facet_wrap(~ Variable, scales = "free_x") +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA)) +
  labs(title = "Probabilidad predicha de que la comuna elija una alcaldesa",
       subtitle = "Según características de la comuna (modelo 6)",
       x = NULL, y = NULL,
       caption = "Banda: intervalo de confianza al 95%. Controles: n° de candidatas y candidaturas, alcaldesa\nen ejercicio, alcaldesa previa, población y año.") +
  tema
guardar(g_com, "fig10_pred_comunal.png", 9, 4.8)

# Efectos marginales promedio de ser mujer (puntos porcentuales)
ame <- bind_rows(
  as.data.frame(avg_slopes(m2, variables = "mujer", vcov = vcovs[[2]])) %>% mutate(modelo = "2: ganar"),
  as.data.frame(avg_slopes(m4, variables = "mujer", vcov = vcovs[[4]])) %>% mutate(modelo = "4: reelección")
) %>% transmute(modelo, efecto_pp = 100 * estimate, ic_inf = 100 * conf.low,
                ic_sup = 100 * conf.high, p = p.value)
write_csv(ame, "output/tab_efectos_marginales.csv")

print(pred_h1 %>% select(Indicador, Condición, Sexo, estimate))
print(pred_h2 %>% select(Comuna, Sexo, estimate, conf.low, conf.high))
print(pred_h3a %>% select(Periodo, Sexo, estimate))
print(pred_h3b %>% select(Categoria, Sexo, estimate, conf.low, conf.high))
print(ame)
print(ajuste)
message("Listo: resultados de los modelos guardados en output/")
