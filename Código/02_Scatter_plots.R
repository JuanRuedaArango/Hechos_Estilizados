# =============================================================================
# SCATTER PLOTS – ICC 2022 vs Valor Agregado Municipal
# Tres grupos de gráficas:
#   A) Densidad poblacional vs VA total          → 53 municipios (OCDE)
#   B) Variables ICC vs VA total                 → 25 municipios (OCDE ∩ ICC)
#   C) Variables ICC vs Densidad poblacional     → 25 municipios (OCDE ∩ ICC)
# =============================================================================

# --- 0. Librerías y configuración --------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, ggrepel, dplyr, purrr, readr, scales, patchwork)

# Ajustar ruta
# RUTA_DATOS    <- "/Users/juanruedaarango/Desktop/X/Macro LP/Hechos_Estilizados/Datos"
# RUTA_GRAFICAS <- file.path(RUTA_DATOS, "Graficas")
# dir.create(RUTA_GRAFICAS, showWarnings = FALSE)

df_raw <- read_csv(file.path(RUTA_DATOS, "Bases", "base_municipios_2022.csv"),
                   show_col_types = FALSE)

# Subconjuntos de datos
df_53 <- df_raw %>% filter(!is.na(densidad_pob_2022))          # 53 municipios OCDE
df_25 <- df_raw %>% filter(!is.na(densidad_pob_2022),
                            !is.na(eds_cob_universitaria))      # 25 municipios OCDE ∩ ICC

cat("Municipios con densidad poblacional (OCDE):", nrow(df_53), "\n")
cat("Municipios con densidad + ICC:             ", nrow(df_25), "\n")


# =============================================================================
# 1. PALETA Y TEMA
# =============================================================================

colores_grupo <- c(
  "Densidad Poblacional"      = "#4D4D4D",
  "Educación Superior"        = "#2166AC",
  "Entorno para los Negocios" = "#1A9641",
  "Innovación"                = "#D6604D",
  "Adopción TIC"              = "#762A83"
)

tema_base <- theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 12, hjust = 0),
    plot.subtitle    = element_text(size = 9, color = "grey45", hjust = 0),
    plot.caption     = element_text(size = 7.5, color = "grey55", hjust = 1),
    axis.title       = element_text(size = 9.5, color = "grey20"),
    axis.text        = element_text(size = 8.5, color = "grey30"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey93"),
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin      = margin(14, 14, 10, 14)
  )


# =============================================================================
# 2. FUNCIÓN SCATTER GENÉRICA
# =============================================================================

hacer_scatter <- function(datos, var_x, var_y, titulo,
                           eje_x, eje_y, grupo,
                           etiquetas = FALSE, log_escala = FALSE) {

  color <- colores_grupo[[grupo]]

  d <- datos %>%
    select(municipio, x = all_of(var_x), y = all_of(var_y)) %>%
    filter(!is.na(x), !is.na(y))

  r   <- cor(d$x, d$y)
  sub <- paste0("Grupo: ", grupo,
                "   |   r de Pearson = ", round(r, 3),
                "   |   n = ", nrow(d), " municipios")

  p <- ggplot(d, aes(x = x, y = y)) +
    geom_smooth(method = "lm", se = TRUE,
                color = color, fill = color,
                alpha = 0.12, linewidth = 0.8) +
    geom_point(color = color, size = 2.5, alpha = 0.82) +
    scale_y_continuous(expand = expansion(mult = 0.08)) +
    labs(title   = titulo, subtitle = sub,
         x = eje_x, y = eje_y,
         caption = "Fuentes: ICC-2025 (Valor original), DANE (Valor Agregado 2022), OCDE (Densidad Poblacional 2022)") +
    tema_base

  # Etiquetas con ggrepel (solo cuando se pide, p.ej. n pequeño)
  if (etiquetas) {
    p <- p + geom_text_repel(
      aes(label = municipio),
      size = 2.6, color = "grey20",
      max.overlaps = 25,
      box.padding  = 0.35, point.padding = 0.3,
      segment.color = "grey70", segment.size = 0.3
    )
  }

  # Formatear eje X según tipo de variable y escala
  if (log_escala) {
    r   <- cor(log(d$x), log(d$y))
    sub <- paste0("Grupo: ", grupo,
                  "   |   r de Pearson (log-log) = ", round(r, 3),
                  "   |   n = ", nrow(d), " municipios")
    p <- p +
      labs(subtitle = sub) +
      scale_x_log10(
        labels = label_number(scale = 1e-6, suffix = " B", accuracy = 0.1),
        expand = expansion(mult = 0.05)
      ) +
      scale_y_log10(
        labels = label_comma(),
        expand = expansion(mult = 0.08)
      ) +
      annotation_logticks(sides = "bl", color = "grey60", linewidth = 0.3)
  } else if (grepl("va_total", var_x)) {
    p <- p + scale_x_continuous(
      labels = label_number(scale = 1e-6, suffix = " B", accuracy = 0.1),
      expand = expansion(mult = 0.05)
    )
  } else {
    p <- p + scale_x_continuous(expand = expansion(mult = 0.05))
  }

  p
}


# =============================================================================
# 3. TABLAS DE VARIABLES POR GRUPO DE GRÁFICAS
# =============================================================================

# --- GRUPO A: Densidad poblacional vs VA total (53 municipios) ---------------
vars_A <- tribble(
  ~var_x,     ~var_y,              ~titulo,                                             ~eje_x,                                          ~eje_y,          ~grupo,          ~log,
  "va_total", "densidad_pob_2022", "Densidad Poblacional vs Valor Agregado",            "Valor Agregado Municipal 2022 (billones COP)",  "Hab. por km²",  "Densidad Poblacional", FALSE,
  "va_total", "densidad_pob_2022", "Densidad Poblacional vs Valor Agregado (log-log)",  "Log Valor Agregado Municipal 2022 (billones COP)", "Log Hab. por km²", "Densidad Poblacional", TRUE
)

# --- GRUPO B: Variables ICC vs VA total (25 municipios) ---------------------
eje_x_va <- "Valor Agregado Municipal 2022 (billones COP)"

vars_B <- tribble(
  ~var_x,     ~var_y,                           ~titulo,                                              ~eje_x,    ~eje_y,                           ~grupo,                       ~log,
  "va_total", "eds_cob_universitaria",           "Cobertura bruta en formación universitaria",         eje_x_va,  "Cobertura bruta (%)",             "Educación Superior",          FALSE,
  "va_total", "eds_graduados_posgrado",          "Graduados en posgrado",                              eje_x_va,  "Graduados (personas)",            "Educación Superior",          FALSE,
  "va_total", "eds_cob_tecnica_tecnologica",     "Cobertura bruta formación técnica y tecnológica",    eje_x_va,  "Cobertura bruta (%)",             "Educación Superior",          FALSE,
  "va_total", "eds_saber_pro",                   "Puntaje pruebas Saber Pro",                          eje_x_va,  "Puntaje promedio",                "Educación Superior",          FALSE,
  "va_total", "eds_calidad_docentes",            "Calidad de docentes de educación superior",          eje_x_va,  "Índice de calidad",               "Educación Superior",          FALSE,
  "va_total", "eds_acreditacion_alta_calidad",   "Cobertura IES con acreditación de alta calidad",     eje_x_va,  "Cobertura (%)",                   "Educación Superior",          FALSE,
  "va_total", "neg_tasa_registro_empresarial",   "Tasa de registro empresarial",                       eje_x_va,  "Empresas por cada 1.000 hab.",    "Entorno para los Negocios",   FALSE,
  "va_total", "neg_densidad_empresarial",        "Densidad empresarial",                               eje_x_va,  "Empresas por km²",                "Entorno para los Negocios",   FALSE,
  "va_total", "neg_part_medianas_grandes",       "Participación de medianas y grandes empresas",       eje_x_va,  "Participación (%)",               "Entorno para los Negocios",   FALSE,
  "va_total", "inn_investigacion_alta_calidad",  "Investigación de alta calidad",                      eje_x_va,  "Índice",                          "Innovación",                  FALSE,
  "va_total", "inn_investigadores_percapita",    "Investigadores per cápita",                          eje_x_va,  "Investigadores por 1.000 hab.",   "Innovación",                  FALSE,
  "va_total", "inn_productividad_cientifica",    "Productividad de la investigación científica",       eje_x_va,  "Artículos por investigador",      "Innovación",                  FALSE,
  "va_total", "inn_sinergia_investigacion",      "Sinergía de la investigación",                       eje_x_va,  "Índice de sinergia",              "Innovación",                  FALSE,
  "va_total", "inn_patentes",                    "Patentes",                                           eje_x_va,  "Solicitudes por millón de hab.",  "Innovación",                  FALSE,
  "va_total", "tic_matriculados",                "Matriculados en programas TIC",                      eje_x_va,  "Matriculados (personas)",         "Adopción TIC",                FALSE,
  "va_total", "tic_graduados",                   "Graduados en programas TIC",                         eje_x_va,  "Graduados (personas)",            "Adopción TIC",                FALSE,
  "va_total", "tic_programas",                   "Programas TIC",                                      eje_x_va,  "Número de programas",             "Adopción TIC",                FALSE
)

# --- GRUPO C: Variables ICC vs Densidad poblacional (25 municipios) ----------
eje_x_den <- "Densidad Poblacional 2022 (hab. por km²)"

vars_C <- vars_B %>%
  mutate(var_x = "densidad_pob_2022",
         eje_x = eje_x_den)


# =============================================================================
# 4. GENERAR Y GUARDAR
# =============================================================================

guardar_scatter <- function(datos, vars_df, prefijo, con_etiquetas = FALSE) {

  cat("\nGenerando", nrow(vars_df), "graficas [", prefijo, "]...\n")

  pwalk(vars_df, function(var_x, var_y, titulo, eje_x, eje_y, grupo, log) {

    p <- hacer_scatter(datos  = datos,
                       var_x  = var_x, var_y = var_y,
                       titulo = titulo,
                       eje_x  = eje_x,  eje_y = eje_y,
                       grupo  = grupo,
                       etiquetas  = con_etiquetas,
                       log_escala = log)

    sufijo_log <- if (log) "_log" else ""

    nombre <- paste0(prefijo, "_",
  sprintf("%02d", which(vars_df$var_y == var_y & vars_df$log == log)),
  "_", var_y, sufijo_log, ".png"
) %>%
  tolower() %>%                          # primero minúsculas
  iconv(to = "ASCII//TRANSLIT") %>%      # luego tildes
  gsub("[^a-z0-9_.]", "_", .)           # luego caracteres especiales

    ggsave(file.path(RUTA_GRAFICAS, nombre),
           plot = p, width = 8.5, height = 5.5,
           dpi = 180, bg = "white")

    cat("  OK:", nombre, "\n")
  })
}

# Grupo A: densidad vs VA — con etiquetas (n=53, manejable)
guardar_scatter(df_53, vars_A, prefijo = "A", con_etiquetas = TRUE)

# Grupo B: ICC vs VA — con etiquetas (n=25, muy manejable)
guardar_scatter(df_25, vars_B, prefijo = "B", con_etiquetas = TRUE)

# Grupo C: ICC vs densidad — con etiquetas (n=25)
guardar_scatter(df_25, vars_C, prefijo = "C", con_etiquetas = TRUE)


# =============================================================================
# 5. PANELES POR GRUPO DE PILAR
# =============================================================================

hacer_panel <- function(datos, vars_df, nombre_panel, con_etiquetas = FALSE) {

  walk(unique(vars_df$grupo), function(grp) {

    vars_grp <- vars_df %>% filter(grupo == grp)
    plots    <- pmap(vars_grp, function(var_x, var_y, titulo, eje_x, eje_y, grupo, log) {
      hacer_scatter(datos, var_x, var_y, titulo, eje_x, eje_y, grupo,
                    etiquetas = con_etiquetas, log_escala = log)
    })

    n     <- length(plots)
    ncols <- if (n <= 2) n else if (n <= 4) 2 else 3
    nrows <- ceiling(n / ncols)

    panel <- wrap_plots(plots, ncol = ncols) +
      plot_annotation(
        title   = paste(grp, "—", sub("_", " ", nombre_panel)),
        caption = "Fuentes: ICC-2025, DANE, OCDE",
        theme   = theme(
          plot.title   = element_text(face = "bold", size = 14, hjust = 0.5),
          plot.caption = element_text(size = 8.5, color = "grey55")
        )
      )

    archivo <- paste0("panel_", nombre_panel, "_",
                      iconv(tolower(gsub("[^a-zA-Z]", "_", grp)),
                            to = "ASCII//TRANSLIT"), ".png")

    ggsave(file.path(RUTA_GRAFICAS, archivo),
           plot = panel,
           width  = ncols * 8.5,
           height = nrows * 5.5,
           dpi    = 150, bg = "white", limitsize = FALSE)

    cat("  Panel:", archivo, "\n")
  })
}

cat("\nGenerando paneles...\n")
hacer_panel(df_53, vars_A, "A_densidad_vs_VA",    con_etiquetas = TRUE)
hacer_panel(df_25, vars_B, "B_ICC_vs_VA",         con_etiquetas = TRUE)
hacer_panel(df_25, vars_C, "C_ICC_vs_densidad",   con_etiquetas = TRUE)

cat("\nListo. Graficas guardadas en:", RUTA_GRAFICAS, "\n")