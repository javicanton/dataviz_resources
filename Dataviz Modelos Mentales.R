# Ejemplo de uso de un mismo dataset para hacer distintas visualizaciones
# adaptadas a diferentes audiencias y objetivos comunicativos.

# Paquetes
library(tidyverse)
library(scales)
library(patchwork)

# Dataset ficticio: Ventas trimestrales de una empresa en 2025 (en millones €)
ventas <- tibble(
  Trimestre = factor(c("Q1","Q2","Q3","Q4"), levels = c("Q1","Q2","Q3","Q4")),
  Ventas_Millones = c(3.2, 3.8, 4.5, 4.2)
)

# Etiquetador con coma decimal y nuevas variables
fmt <- label_number(decimal.mark = ",", big.mark = ".")
total_anual <- sum(ventas$Ventas_Millones)
delta_q1_q4 <- (ventas$Ventas_Millones[4] - ventas$Ventas_Millones[1]) / ventas$Ventas_Millones[1] * 100
prom_trimestre <- mean(ventas$Ventas_Millones)
max_q <- ventas$Trimestre[which.max(ventas$Ventas_Millones)]
max_val <- max(ventas$Ventas_Millones)

# Gráfico 1 Dirección general (síntesis ejecutiva)
# Tarjeta KPI + sparkline (2 en 1)
# Tarjeta KPI (izquierda)
bg <- "#0B1220"       # fondo oscuro sobrio
fg <- "white"         # texto principal
fg_muted <- "#B9C0CC" # texto secundario
pos_x <- 0.08         # padding izquierdo

p_kpi_refined <- ggplot() +
  # Fondo
  geom_rect(aes(xmin = 0, xmax = 1, ymin = 0, ymax = 1), fill = bg) +
  # Título pequeño
  annotate("text", x = pos_x, y = 0.86, label = "Total ventas 2025", 
           colour = fg_muted, hjust = 0, size = 5.0) +
  # Cifra grande
  annotate("text", x = pos_x, y = 0.68, 
           label = paste0(fmt(total_anual), " M€"),
           colour = fg, fontface = "bold", hjust = 0, size = 12) +
  # Divisor fino
  geom_segment(aes(x = pos_x, xend = 0.92, y = 0.56, yend = 0.56),
               colour = "#253046", linewidth = 0.6) +
  # Delta Q1→Q4 con flecha y color semántico
  annotate("text", x = pos_x, y = 0.46,
           label = paste0(ifelse(delta_q1_q4 >= 0, "▲", "▼"),
                          " Q1→Q4: ", format(round(delta_q1_q4, 1), decimal.mark = ","), " %"),
           colour = ifelse(delta_q1_q4 >= 0, "#22C55E", "#EF4444"),
           fontface = "bold", hjust = 0, size = 5.2) +
  # Métricas auxiliares (tono discreto)
  annotate("text", x = pos_x, y = 0.34,
           label = paste0("Promedio trimestral: ", fmt(prom_trimestre), " M€"),
           colour = fg_muted, hjust = 0, size = 4.4) +
  annotate("text", x = pos_x, y = 0.25,
           label = paste0("Máximo: ", fmt(max_val), " M€ (", as.character(max_q), ")"),
           colour = fg_muted, hjust = 0, size = 4.4) +
  coord_cartesian(xlim = c(0,1), ylim = c(0,1), expand = FALSE) +
  theme_void()

p_spark <- ventas %>% 
  mutate(max_q = Ventas_Millones == max(Ventas_Millones),
         min_q = Ventas_Millones == min(Ventas_Millones)) %>%
  ggplot(aes(Trimestre, Ventas_Millones, group = 1)) +
  geom_area(alpha = 0.15, fill = "#1D4ED8") +
  geom_line(linewidth = 1.2, colour = "#1D4ED8") +
  geom_point(size = 3, colour = "#1D4ED8") +
  geom_hline(yintercept = mean(ventas$Ventas_Millones), linetype = "dashed", colour = "grey60") +
  scale_y_continuous(labels = function(x) fmt(x)) +
  labs(title = "Tendencia trimestral", x = NULL, y = "M€") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())


p_final <- p_kpi_refined + p_spark + plot_layout(widths = c(0.4, 0.6))
p_final
# ggsave("01_kpi_refinado.png", p_final, width = 11, height = 5, dpi = 150)

# Gráfico 2 Equipo de ventas (diagnóstico)
# Gráfico cascada (waterfall) por variación trimestral
# Preparar datos de cascada (Δ respecto al trimestre anterior)
wf <- ventas %>%
  mutate(Delta = Ventas_Millones - lag(Ventas_Millones),
         Tipo = case_when(
           is.na(Delta) ~ "Inicio",
           Delta >= 0 ~ "Aumento",
           TRUE ~ "Caída"
         )) %>%
  # Construimos acumulado para dibujar barras apiladas "floating"
  mutate(start = lag(cumsum(replace_na(Delta, Ventas_Millones[1]))),
         start = ifelse(is.na(start), 0, start),
         end = case_when(
           Trimestre == "Q1" ~ Ventas_Millones[1],
           TRUE ~ start + Delta
         ))
# Colores
col_inc <- "#16A34A"; col_dec <- "#DC2626"; col_base <- "#334155"
p_wf <- ggplot() +
  # Barra inicial (nivel de Q1)
  geom_rect(data = wf %>% filter(Trimestre=="Q1"),
            aes(xmin = 0.7, xmax = 1.3, ymin = 0, ymax = end),
            fill = col_base, alpha = 0.9) +
  # Barras de variación
  geom_rect(data = wf %>% filter(Trimestre!="Q1"),
            aes(xmin = as.numeric(Trimestre)-0.3,
                xmax = as.numeric(Trimestre)+0.3,
                ymin = start,
                ymax = end,
                fill = Tipo), alpha = 0.9) +
  scale_fill_manual(values = c("Aumento" = col_inc, "Caída" = col_dec, "Inicio" = col_base)) +
  # Línea del acumulado para guiar la vista
  geom_line(data = wf, aes(x = as.numeric(Trimestre), y = end, group = 1), colour = "#64748B", linewidth = 1) +
  geom_point(data = wf, aes(x = as.numeric(Trimestre), y = end), colour = "#64748B", size = 2) +
  scale_x_continuous(breaks = 1:4, labels = levels(ventas$Trimestre)) +
  scale_y_continuous(labels = fmt) +
  labs(title = "Ventas 2025 – Cascada de variación trimestral",
       subtitle = "¿Dónde ganamos o perdimos respecto al trimestre anterior?",
       x = "Trimestre", y = "M€", fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "top")
p_wf
# ggsave("02_equipo_ventas_cascada.png", p_wf, width = 10, height = 6)

# Gráfico 3 Comunicación externa / inversores (narrativa)
# Acumulado anual
ventas_acum <- ventas %>%
  mutate(Acumulado = cumsum(Ventas_Millones))
p_area <- ggplot(ventas_acum, aes(Trimestre, Acumulado, group = 1)) +
  geom_area(alpha = 0.2, fill = "#9333EA") +
  geom_line(linewidth = 1.3, colour = "#9333EA") +
  geom_point(size = 3.2, colour = "#9333EA") +
  # Anotaciones narrativas
  geom_label(aes(x = "Q3", y = Acumulado[Trimestre=="Q3"],
                 label = paste0("Impulso Q3\nAcum: ", fmt(Acumulado[Trimestre=="Q3"]), " M€")),
             vjust = -0.7, label.size = 0, fill = "white") +
  geom_label(aes(x = "Q4", y = Acumulado[Trimestre=="Q4"],
                 label = paste0("Cierre del año\n", fmt(Acumulado[Trimestre=="Q4"]), " M€")),
             vjust = -0.7, label.size = 0, fill = "white") +
  scale_y_continuous(labels = fmt) +
  labs(title = "Progreso anual de ventas (acumulado)",
       subtitle = "Crecimiento sostenido y cierre en " %+% fmt(total_anual) %+% " M€",
       x = "Trimestre", y = "Millones € acumulados") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())
p_area
# ggsave("03_comunicacion_externa_acumulado.png", p_area, width = 10, height = 6)
