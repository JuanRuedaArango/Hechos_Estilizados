# =============================================================================
# FIGURAS PARA LA INVESTIGACIÓN
# Selección curada de gráficas para el documento de hechos estilizados
#
# Figura 1: VA total vs Densidad (log-log)             — n=53, r=0.72  ✦ fuerte
# Figura 2: VA per cápita vs Densidad (log-log)        — n=53, r=0.06  ✦ paradoja central
# Figura 3: VA/Empleo vs Densidad (log-log)            — n=23, r=0.25  ✦ productividad
# Figura 4: Densidad empresarial vs Densidad (log-log) — n=25, r=0.76  ✦ mecanismo
# Figura 5: Cob. técnica vs Densidad (log-log)         — n=25, r=0.45  ✦ capital humano
# Figura 6: Panel comparativo correlaciones (barras)
# Figura 7: Tabla resumen de regresiones
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, ggrepel, dplyr, readr, scales, patchwork, tibble, gt)

RUTA_DATOS    <- "/Users/juanruedaarango/Desktop/X/Macro LP/Hechos_Estilizados/Datos"
RUTA_GRAFICAS <- file.path(RUTA_DATOS, "Graficas", "Investigacion")
dir.create(RUTA_GRAFICAS, recursive = TRUE, showWarnings = FALSE)

df <- read_csv(file.path(RUTA_DATOS, "Bases", "base_municipios_2022.csv"),
               show_col_types = FALSE)

df_53   <- df %>% filter(!is.na(densidad_pob_2022))
df_prod <- df %>% filter(!is.na(densidad_pob_2022), !is.na(prod_med2))
df_25   <- df %>% filter(!is.na(densidad_pob_2022), !is.na(eds_cob_universitaria))


# =============================================================================
# TEMA BASE
# =============================================================================

tema <- theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 13, hjust = 0),
    plot.subtitle    = element_text(size = 9.5, color = "grey40", hjust = 0),
    plot.caption     = element_text(size = 7.5, color = "grey55", hjust = 1),
    axis.title       = element_text(size = 10, color = "grey20"),
    axis.text        = element_text(size = 9, color = "grey30"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey93"),
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin      = margin(15, 15, 10, 15)
  )

CAPTION <- "Fuentes: OCDE (Densidad Poblacional 2022), DANE (Valor Agregado 2022), ICC-2025."

scatter_loglog <- function(datos, var_x, var_y, titulo, eje_x, eje_y,
                            color, fmt_x = "comma", fmt_y = "comma") {
  d <- datos %>%
    select(municipio, x = all_of(var_x), y = all_of(var_y)) %>%
    filter(!is.na(x), !is.na(y), x > 0, y > 0)

  beta <- coef(lm(log(y) ~ log(x), data = d))[["log(x)"]]
  r    <- cor(log(d$x), log(d$y))
  sub  <- paste0("β (log-log) = ", round(beta, 3),
                 "   |   r de Pearson = ", round(r, 3),
                 "   |   n = ", nrow(d), " ciudades")

  lbl_x <- if (fmt_x == "billones")
    label_number(scale = 1e-6, suffix = " B", accuracy = 0.1)
  else label_comma()

  lbl_y <- if (fmt_y == "millones")
    label_number(scale = 1e-6, suffix = " M", accuracy = 0.1)
  else label_comma()

  ggplot(d, aes(x = x, y = y)) +
    geom_smooth(method = "lm", se = TRUE,
                color = color, fill = color, alpha = 0.12, linewidth = 0.9) +
    geom_point(color = color, size = 2.8, alpha = 0.82) +
    geom_text_repel(aes(label = municipio), size = 2.6, color = "grey20",
                    max.overlaps = 20, box.padding = 0.35, point.padding = 0.3,
                    segment.color = "grey70", segment.size = 0.3) +
    scale_x_log10(labels = lbl_x, expand = expansion(mult = 0.05)) +
    scale_y_log10(labels = lbl_y, expand = expansion(mult = 0.08)) +
    annotation_logticks(sides = "bl", color = "grey60", linewidth = 0.3) +
    labs(title = titulo, subtitle = sub, x = eje_x, y = eje_y, caption = CAPTION) +
    tema
}


# =============================================================================
# FIGURA 1 — VA total vs Densidad Poblacional (log-log)
# Mensaje: la aglomeración predice fuertemente el tamaño económico
# =============================================================================

fig1 <- scatter_loglog(
  datos  = df_53,
  var_x  = "densidad_pob_2022",
  var_y  = "va_total",
  titulo = "Valor Agregado vs Densidad Poblacional",
  eje_x  = "Log Densidad Poblacional 2022 (hab. por km²)",
  eje_y  = "Log Valor Agregado 2022 (miles de millones COP)",
  color  = "#4D4D4D",
  fmt_y  = "comma"
)

ggsave(file.path(RUTA_GRAFICAS, "fig1_VA_total_vs_densidad.png"),
       fig1, width = 9, height = 6, dpi = 200, bg = "white")
cat("Fig 1 guardada\n")


# =============================================================================
# FIGURA 2 — VA per cápita vs Densidad Poblacional (log-log)
# Mensaje: la productividad por habitante NO escala con la densidad → paradoja
# =============================================================================

fig2 <- scatter_loglog(
  datos  = df_53,
  var_x  = "densidad_pob_2022",
  var_y  = "va_percapita",
  titulo = "Valor Agregado per Cápita vs Densidad Poblacional",
  eje_x  = "Log Densidad Poblacional 2022 (hab. por km²)",
  eje_y  = "Log VA per Cápita 2022 (COP por persona)",
  color  = "#2166AC",
  fmt_y  = "millones"
)

ggsave(file.path(RUTA_GRAFICAS, "fig2_VApc_vs_densidad.png"),
       fig2, width = 9, height = 6, dpi = 200, bg = "white")
cat("Fig 2 guardada\n")


# =============================================================================
# FIGURA 3 — VA/Empleo vs Densidad Poblacional (log-log)
# Mensaje: la productividad por trabajador tampoco escala con densidad
# =============================================================================

fig3 <- scatter_loglog(
  datos  = df_prod,
  var_x  = "densidad_pob_2022",
  var_y  = "prod_med2",
  titulo = "Productividad Laboral (VA / Empleo) vs Densidad Poblacional",
  eje_x  = "Log Densidad Poblacional 2022 (hab. por km²)",
  eje_y  = "Log VA por Empleado 2022 (COP)",
  color  = "#D6604D",
  fmt_y  = "millones"
)

ggsave(file.path(RUTA_GRAFICAS, "fig3_prod_laboral_vs_densidad.png"),
       fig3, width = 9, height = 6, dpi = 200, bg = "white")
cat("Fig 3 guardada\n")


# =============================================================================
# FIGURA 4 — Densidad empresarial vs Densidad Poblacional (log-log)
# Mensaje: el tejido empresarial sí escala con densidad → mecanismo proximal
# =============================================================================

fig4 <- scatter_loglog(
  datos  = df_25,
  var_x  = "densidad_pob_2022",
  var_y  = "neg_densidad_empresarial",
  titulo = "Densidad Empresarial vs Densidad Poblacional",
  eje_x  = "Log Densidad Poblacional 2022 (hab. por km²)",
  eje_y  = "Log Empresas por km²",
  color  = "#1A9641"
)

ggsave(file.path(RUTA_GRAFICAS, "fig4_densidad_empresarial_vs_densidad.png"),
       fig4, width = 9, height = 6, dpi = 200, bg = "white")
cat("Fig 4 guardada\n")


# =============================================================================
# FIGURA 5 — Cobertura técnica/tecnológica vs Densidad Poblacional (log-log)
# Mensaje: la formación técnica (no universitaria) escala con densidad
# =============================================================================

fig5 <- scatter_loglog(
  datos  = df_25,
  var_x  = "densidad_pob_2022",
  var_y  = "eds_cob_tecnica_tecnologica",
  titulo = "Cobertura Formación Técnica y Tecnológica vs Densidad Poblacional",
  eje_x  = "Log Densidad Poblacional 2022 (hab. por km²)",
  eje_y  = "Log Cobertura bruta (%)",
  color  = "#762A83"
)

ggsave(file.path(RUTA_GRAFICAS, "fig5_cob_tecnica_vs_densidad.png"),
       fig5, width = 9, height = 6, dpi = 200, bg = "white")
cat("Fig 5 guardada\n")


# =============================================================================
# FIGURA 6 — Panel comparativo Fig 1 vs Fig 2
# Mensaje directo: mismo eje X, resultados opuestos en Y
# =============================================================================

fig6 <- (fig1 + labs(caption = "")) /
        (fig2 + labs(caption = "")) +
  plot_annotation(
    title   = "Aglomeración y Producción: ¿Escala la Productividad?",
    subtitle = "Izquierda: el VA total crece con la densidad. Derecha: el VA per cápita no.",
    caption  = CAPTION,
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 15, hjust = 0.5),
      plot.subtitle = element_text(size = 10, color = "grey40", hjust = 0.5),
      plot.caption  = element_text(size = 8, color = "grey55")
    )
  )

ggsave(file.path(RUTA_GRAFICAS, "fig6_panel_VA_total_vs_percapita.png"),
       fig6, width = 9, height = 11, dpi = 200, bg = "white")
cat("Fig 6 guardada\n")


# =============================================================================
# FIGURA 7 — Gráfica de barras: correlaciones con densidad poblacional
# Mensaje: síntesis visual de qué escala y qué no con la densidad
# =============================================================================

corr_df <- tibble(
  variable = c(
    "VA total",
    "Densidad empresarial",
    "Tasa registro empresarial",
    "Investigadores per cápita",
    "Patentes",
    "Cobertura técnica/tecnológica",
    "Matriculados TIC",
    "VA / Empleo (productividad)",
    "VA per cápita",
    "Cobertura universitaria"
  ),
  r = c(0.721, 0.759, 0.583, 0.407, 0.428, 0.447, 0.359, 0.252, 0.058, -0.056),
  grupo = c(
    "Producción agregada",
    "Negocios", "Negocios",
    "Innovación", "Innovación",
    "Educación Superior", "TIC",
    "Productividad laboral",
    "Productividad laboral",
    "Educación Superior"
  ),
  sig = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
) %>%
  mutate(variable = forcats::fct_reorder(variable, r))

colores_barra <- c(
  "Producción agregada"  = "#4D4D4D",
  "Negocios"             = "#1A9641",
  "Innovación"           = "#D6604D",
  "Educación Superior"   = "#2166AC",
  "TIC"                  = "#762A83",
  "Productividad laboral"= "#B35806"
)

fig7 <- ggplot(corr_df, aes(x = variable, y = r, fill = grupo, alpha = sig)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0, color = "grey30", linewidth = 0.5) +
  geom_hline(yintercept = c(-0.3, 0.3), linetype = "dashed",
             color = "grey60", linewidth = 0.4) +
  geom_text(aes(label = round(r, 2),
                vjust = ifelse(r >= 0, -0.4, 1.3)),
            size = 3.2, color = "grey20") +
  scale_fill_manual(values = colores_barra, name = "Grupo") +
  scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.45),
                     guide = "none") +
  scale_y_continuous(limits = c(-0.2, 0.85),
                     breaks = seq(-0.2, 0.8, 0.2)) +
  coord_flip() +
  annotate("text", x = 0.5, y = 0.31, label = "Significativo (p<0.05)",
           size = 2.8, color = "grey50", hjust = 0) +
  annotate("text", x = 0.5, y = -0.29, label = "No significativo",
           size = 2.8, color = "grey70", hjust = 1) +
  labs(
    title    = "Correlación de Variables con la Densidad Poblacional",
    subtitle = "Barras transparentes: p > 0.05. Líneas punteadas: umbral ±0.3",
    x        = NULL,
    y        = "r de Pearson (con log densidad poblacional)",
    caption  = CAPTION
  ) +
  tema +
  theme(legend.position = "right",
        legend.title    = element_text(size = 9),
        legend.text     = element_text(size = 8.5))

# Cargar forcats si no está
if (!requireNamespace("forcats", quietly = TRUE)) install.packages("forcats")
library(forcats)
corr_df <- corr_df %>% mutate(variable = fct_reorder(variable, r))
fig7 <- fig7 %+% corr_df

ggsave(file.path(RUTA_GRAFICAS, "fig7_barras_correlaciones_densidad.png"),
       fig7, width = 10, height = 7, dpi = 200, bg = "white")
cat("Fig 7 guardada\n")


# =============================================================================
# FIGURA 8 — Tabla resumen de regresiones (gt)
# =============================================================================

tabla_reg <- tibble(
  Figura   = paste0("Fig. ", 1:5),
  Variable_Y = c(
    "VA total (miles de mill. COP)",
    "VA per cápita (COP/persona)",
    "VA/Empleo (COP/empleado)",
    "Densidad empresarial (emp/km²)",
    "Cobertura técnica/tecnológica (%)"
  ),
  Variable_X = rep("Log Densidad poblacional (hab/km²)", 5),
  N  = c(53, 53, 23, 25, 25),
  Beta_loglog = c(0.762, 0.349, 0.112, 0.689, 0.476),
  r   = c(0.721, 0.058, 0.252, 0.759, 0.447),
  R2  = c(0.520, 0.003, 0.063, 0.576, 0.200),
  p   = c("<0.001", "0.679", "0.153", "<0.001", "0.025"),
  Sig = c("***", "", "", "***", "**")
)

tbl <- tabla_reg %>%
  gt() %>%
  tab_header(
    title    = "Resumen de Regresiones Log-Log: Variables vs Densidad Poblacional",
    subtitle = "Colombia, 2022. Ciudades con datos OCDE."
  ) %>%
  cols_label(
    Figura      = "Figura",
    Variable_Y  = "Variable dependiente (Y)",
    Variable_X  = "Variable independiente (X)",
    N           = "n",
    Beta_loglog = "β (elasticidad)",
    r           = "r Pearson",
    R2          = "R²",
    p           = "p-valor",
    Sig         = ""
  ) %>%
  fmt_number(columns = c(Beta_loglog, r, R2), decimals = 3) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  tab_style(
    style = list(cell_fill(color = "#f0f7ff"), cell_text(weight = "bold")),
    locations = cells_body(rows = r > 0.5)
  ) %>%
  tab_style(
    style = cell_fill(color = "#fff4f4"),
    locations = cells_body(rows = abs(r) < 0.15)
  ) %>%
  tab_footnote(
    footnote = "*** p<0.001, ** p<0.05. Filas azules: correlación fuerte (r>0.5). Filas rojas: correlación débil (|r|<0.15).",
    locations = cells_column_labels(columns = Sig)
  ) %>%
  tab_source_note("Fuentes: OCDE, DANE, ICC-2025.") %>%
  opt_table_font(font = "Arial") %>%
  tab_options(table.width = pct(100))

gtsave(tbl, file.path(RUTA_GRAFICAS, "tabla1_resumen_regresiones.png"),
       vwidth = 1100, vheight = 400)
cat("Tabla 1 guardada\n")


cat("\n=== FIGURAS GENERADAS ===\n")
cat("fig1_VA_total_vs_densidad.png           — VA total vs densidad (r=0.72)\n")
cat("fig2_VApc_vs_densidad.png               — VA per cápita vs densidad (r=0.06)\n")
cat("fig3_prod_laboral_vs_densidad.png       — VA/Empleo vs densidad (r=0.25)\n")
cat("fig4_densidad_empresarial_vs_densidad   — Densidad emp. vs densidad (r=0.76)\n")
cat("fig5_cob_tecnica_vs_densidad.png        — Cob. técnica vs densidad (r=0.45)\n")
cat("fig6_panel_VA_total_vs_percapita.png    — Panel comparativo Figs 1 y 2\n")
cat("fig7_barras_correlaciones_densidad.png  — Barras: todas las correlaciones\n")
cat("tabla1_resumen_regresiones.png          — Tabla resumen\n")
cat("\nGuardadas en:", RUTA_GRAFICAS, "\n")