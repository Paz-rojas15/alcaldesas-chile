# =============================================================
# 03_descriptivos.R
# Análisis descriptivo: la situación de candidatas y alcaldesas en
# Chile, 2004-2024 (sección "El caso chileno" del artículo).
# Usa la base creada por 02_construir_base.R
# Resultados: gráficos (fig_*.png) y tablas (tab_*.csv) en output/
# =============================================================

paquetes <- c("dplyr", "tidyr", "ggplot2", "readr", "scales")
for (p in paquetes) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)
library(scales)

base <- read_csv("data/clean/base_alcaldes.csv", show_col_types = FALSE)
dir.create("output", showWarnings = FALSE)
anios <- c(2004, 2008, 2012, 2016, 2021, 2024)

# -------------------------------------------------------------
# Estilo común. Colores: morado para las mujeres (color asociado
# al movimiento feminista en Chile) y gris para los hombres.
# Sectores: derecha azul, izquierda rojo, centro amarillo e
# independientes gris, como suele usarse en la prensa chilena.
# -------------------------------------------------------------
col_sexo   <- c("Mujer" = "#7B2D8E", "Hombre" = "#8C96A3")
col_sector <- c("Izquierda" = "#C62828", "Centro" = "#E0A100",
                "Derecha" = "#1F4E9C", "Independiente" = "#7F7F7F")
tema <- theme_minimal(base_size = 12, base_family = "sans") +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 13),
        panel.grid.minor = element_blank(),
        plot.caption = element_text(color = "grey30", size = 9, hjust = 0))
fuente <- "Fuente: elaboración propia con datos del Servel."
guardar <- function(g, archivo, ancho = 8, alto = 5) {
  ggsave(file.path("output", archivo), g, width = ancho, height = alto,
         dpi = 300, bg = "white")
}

# =============================================================
# Figura 1. Candidaturas y personas electas por elección, según sexo
# (cuántas mujeres compiten y ganan, comparado con los hombres)
# =============================================================
f1_datos <- base %>%
  group_by(anio, sexo) %>%
  summarise(Candidaturas = n(), Electos = sum(gano), .groups = "drop") %>%
  pivot_longer(c(Candidaturas, Electos), names_to = "tipo", values_to = "n") %>%
  mutate(tipo = recode(tipo, "Candidaturas" = "Candidaturas",
                       "Electos" = "Alcaldías ganadas"),
         tipo = factor(tipo, levels = c("Candidaturas", "Alcaldías ganadas")),
         anio = factor(anio))

f1 <- ggplot(f1_datos, aes(anio, n, fill = sexo)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_text(aes(label = n), position = position_dodge(0.8), vjust = -0.4, size = 3) +
  facet_wrap(~ tipo, scales = "free_y") +
  scale_fill_manual(values = col_sexo) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Candidaturas y alcaldías ganadas por hombres y mujeres, 2004-2024",
       x = NULL, y = "Número", fill = NULL, caption = fuente) +
  tema
guardar(f1, "fig1_candidaturas_electos_sexo.png", 9, 4.8)

# =============================================================
# Figura 2. Porcentaje de mujeres entre candidaturas y alcaldías,
# con hitos que pueden explicar los cambios
# =============================================================
tab1 <- base %>%
  group_by(Año = anio) %>%
  summarise(Candidaturas = n(),
            `Candidatas` = sum(mujer),
            `% candidatas` = round(100 * mean(mujer), 1),
            `Alcaldesas electas` = sum(gano * mujer),
            `% alcaldesas` = round(100 * sum(gano * mujer) / sum(gano), 1),
            `% de candidatas que ganó` = round(100 * sum(gano * mujer) / sum(mujer), 1),
            `% de candidatos que ganó` = round(100 * sum(gano * (1 - mujer)) / sum(1 - mujer), 1))
write_csv(tab1, "output/tab1_resumen_por_eleccion.csv")

f2_datos <- tab1 %>%
  select(Año, `% candidatas`, `% alcaldesas`) %>%
  pivot_longer(-Año, names_to = "Indicador", values_to = "pct") %>%
  mutate(Indicador = recode(Indicador,
                            "% candidatas" = "Mujeres entre las candidaturas",
                            "% alcaldesas" = "Mujeres entre quienes ganaron"))
hitos <- tibble(
  x = c(2015, 2018, 2020, 2023),
  y = c(34.5, 31.5, 34.5, 31.5),
  texto = c("2015: ley de cuotas\n(parlamentarias)", "2018: mayo\nfeminista",
            "2020: paridad en la Convención\ny límite a la reelección",
            "2023: voto\nobligatorio")
)
f2 <- ggplot(f2_datos, aes(Año, pct, color = Indicador)) +
  geom_vline(data = hitos, aes(xintercept = x), linetype = "dashed",
             color = "grey65", linewidth = 0.4) +
  geom_label(data = hitos, aes(x = x, y = y, label = texto), inherit.aes = FALSE,
             size = 2.7, color = "grey30", lineheight = 0.9, fill = "white",
             label.size = 0) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  geom_text(aes(label = paste0(format(pct, decimal.mark = ","), "%")),
            vjust = -1, size = 3.1, show.legend = FALSE) +
  scale_x_continuous(breaks = anios) +
  scale_y_continuous(limits = c(0, 37), breaks = seq(0, 30, 10), labels = function(x) paste0(x, "%")) +
  scale_color_manual(values = c("#B88AC4", "#7B2D8E")) +
  labs(title = "Mujeres entre las candidaturas y entre quienes ganaron, 2004-2024",
       x = NULL, y = NULL, color = NULL, caption = fuente) +
  tema
guardar(f2, "fig2_porcentaje_mujeres_hitos.png", 9, 5.2)

# =============================================================
# Figura 3. Tasa de éxito: de quienes compiten, ¿qué porcentaje gana?
# =============================================================
f3_datos <- base %>%
  mutate(Condición = case_when(is.na(incumbente) ~ NA_character_,
                               incumbente == 1 ~ "Buscaba la reelección",
                               TRUE ~ "Desafiante (no era alcalde/sa)")) %>%
  filter(!is.na(Condición)) %>%
  group_by(Condición, sexo) %>%
  summarise(n = n(), exito = 100 * mean(gano), .groups = "drop")
write_csv(f3_datos, "output/tab2_exito_sexo_condicion.csv")

f3 <- ggplot(f3_datos, aes(Condición, exito, fill = sexo)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_text(aes(label = paste0(format(round(exito, 1), decimal.mark = ","), "%\n(n = ",
                               format(n, big.mark = ".", decimal.mark = ","), ")")),
            position = position_dodge(0.8), vjust = -0.25, size = 3, lineheight = 0.9) +
  scale_fill_manual(values = col_sexo) +
  scale_y_continuous(limits = c(0, 85), labels = function(x) paste0(x, "%")) +
  labs(title = "Porcentaje de candidaturas que ganaron, según sexo y condición",
       subtitle = "Elecciones 2008-2024",
       x = NULL, y = NULL, fill = NULL, caption = fuente) +
  tema
guardar(f3, "fig3_exito_sexo_condicion.png", 8, 5)

# =============================================================
# Figura 4. Candidatas y alcaldesas por sector político
# (barras superpuestas: total de candidatas y cuántas ganaron)
# =============================================================
f4_datos <- base %>%
  filter(sector != "Otro") %>%
  group_by(anio, sector) %>%
  summarise(Candidatas = sum(mujer), Electas = sum(mujer * gano), .groups = "drop") %>%
  mutate(sector = factor(sector, levels = names(col_sector)))
write_csv(f4_datos, "output/tab3_candidatas_electas_sector.csv")

f4 <- ggplot(f4_datos, aes(factor(anio))) +
  geom_col(aes(y = Candidatas, fill = sector), alpha = 0.35, width = 0.75) +
  geom_col(aes(y = Electas, fill = sector), width = 0.75) +
  geom_text(aes(y = Candidatas, label = Candidatas), vjust = -0.3, size = 2.8) +
  facet_wrap(~ sector, nrow = 1) +
  scale_fill_manual(values = col_sector, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Candidatas y alcaldesas electas según sector político",
       subtitle = "Barra clara: total de candidatas. Barra oscura: candidatas que ganaron",
       x = NULL, y = "Número de mujeres", caption = fuente) +
  tema +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, size = 8))
guardar(f4, "fig4_candidatas_electas_sector.png", 9, 4.8)

# =============================================================
# Figura 5. ¿Qué pasa con quienes ganan? Repostulación y reelección
# en la elección siguiente, según sexo
# =============================================================
siguiente <- base %>%
  filter(incumbente == 1) %>%
  transmute(anio_prev = anios[match(anio, anios) - 1], comuna, sexo, reelecto = gano)
f5_datos <- base %>%
  filter(gano == 1, anio < 2024) %>%
  select(anio, comuna, sexo) %>%
  left_join(siguiente, by = c("anio" = "anio_prev", "comuna", "sexo")) %>%
  group_by(sexo) %>%
  summarise(Electos = n(),
            `Volvió a competir` = 100 * mean(!is.na(reelecto)),
            `Fue reelecto/a` = 100 * mean(reelecto %in% 1),
            .groups = "drop")
write_csv(f5_datos, "output/tab4_repostulacion_reeleccion.csv")

f5 <- f5_datos %>%
  pivot_longer(c(`Volvió a competir`, `Fue reelecto/a`), names_to = "Indicador",
               values_to = "pct") %>%
  mutate(Indicador = factor(Indicador, levels = c("Volvió a competir", "Fue reelecto/a"))) %>%
  ggplot(aes(Indicador, pct, fill = sexo)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_text(aes(label = paste0(format(round(pct, 1), decimal.mark = ","), "%")),
            position = position_dodge(0.8), vjust = -0.4, size = 3.3) +
  scale_fill_manual(values = col_sexo) +
  scale_y_continuous(limits = c(0, 90), labels = function(x) paste0(x, "%")) +
  labs(title = "¿Volvieron a competir y ganaron en la elección siguiente?",
       subtitle = "Alcaldes y alcaldesas electos entre 2004 y 2021",
       x = NULL, y = NULL, fill = NULL, caption = fuente) +
  tema
guardar(f5, "fig5_repostulacion_reeleccion.png", 8, 5)

# =============================================================
# Figura 6. ¿Cuántas veces se repite el cargo? Períodos consecutivos
# que llevaban quienes ganaron, según sexo (2008-2024)
# =============================================================
f6_datos <- base %>%
  filter(gano == 1, !is.na(periodos_previos)) %>%
  mutate(veces = factor(pmin(periodos_previos, 3), levels = 0:3,
                        labels = c("Primer período", "1.ª reelección",
                                   "2.ª reelección", "3.ª reelección"))) %>%
  count(sexo, veces) %>%
  group_by(sexo) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  ungroup()
write_csv(f6_datos, "output/tab5_periodos_ganadores.csv")

f6 <- ggplot(f6_datos, aes(veces, pct, fill = sexo)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_text(aes(label = paste0(format(round(pct, 1), decimal.mark = ","), "%")),
            position = position_dodge(0.8), vjust = -0.4, size = 3.2) +
  scale_fill_manual(values = col_sexo) +
  scale_y_continuous(limits = c(0, 75), labels = function(x) paste0(x, "%")) +
  labs(title = "Período en que se encontraban quienes ganaron la alcaldía",
       subtitle = "Elecciones 2008-2024. Porcentaje dentro de cada sexo",
       x = NULL, y = NULL, fill = NULL, caption = fuente) +
  tema
guardar(f6, "fig6_periodos_ganadores.png", 8, 5)

# =============================================================
# Tabla de estadísticos descriptivos (para el anexo)
# =============================================================
resumen <- function(x, nombre) {
  tibble(Variable = nombre, N = sum(!is.na(x)), Media = mean(x, na.rm = TRUE),
         `Desv. estándar` = sd(x, na.rm = TRUE), Mínimo = min(x, na.rm = TRUE),
         Máximo = max(x, na.rm = TRUE))
}
comunales <- read_csv("data/clean/datos_comunales.csv", show_col_types = FALSE)
bc <- base %>% left_join(comunales, by = c("comuna", "anio"))
tab_desc <- bind_rows(
  resumen(bc$mujer, "Mujer (1 = sí)"),
  resumen(bc$gano, "Ganó (1 = sí)"),
  resumen(bc$pct_votos, "% de votos"),
  resumen(bc$incumbente, "Incumbente (1 = sí)"),
  resumen(bc$periodos_previos, "Períodos previos en el cargo"),
  resumen(bc$n_candidatos, "N° de candidaturas en la comuna"),
  resumen(bc$alcaldesa_previa, "Alcaldesa previa (1 = sí)"),
  resumen(bc$poblacion / 1000, "Población (miles)"),
  resumen(bc$escolaridad, "Escolaridad (años)"),
  resumen(bc$pobreza, "Pobreza por ingresos (%)")
) %>% mutate(across(where(is.double), ~ round(.x, 2)))
write_csv(tab_desc, "output/tab_anexo_descriptivos.csv")

print(tab1)
print(f3_datos)
print(f5_datos)
message("Listo: gráficos y tablas descriptivas guardados en output/")
