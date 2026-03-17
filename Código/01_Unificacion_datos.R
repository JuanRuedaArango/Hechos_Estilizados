# =============================================================================
# UNIFICACIÓN DE BASES DE DATOS A NIVEL MUNICIPAL - AÑO 2022
# Fuentes:
#   1. Base-de-datos-ICC-2025.xlsx                     → Variables ICC (EDS, NEG, INN)
#   2. Valor_agregado_municipio.xlsx                   → Valor agregado municipal
#   3. Population_density__inhabitants_per_km2_.csv    → Densidad poblacional OCDE
# =============================================================================

# --- 0. Directorio y librerías -----------------------------------------------

# CAMBIAR esta ruta a la carpeta donde están los archivos de datos
# RUTA_DATOS <- "/Users/juanruedaarango/Desktop/X/Macro LP/Hechos_Estilizados/Datos"

# setwd(RUTA_DATOS)

if (!require("pacman")) install.packages("pacman")
pacman::p_load(readxl, dplyr, readr, tidyr, stringr, janitor, writexl)

ruta_icc     <- file.path(RUTA_DATOS, "Bases", "Base-de-datos-ICC-2025.xlsx")
ruta_va      <- file.path(RUTA_DATOS, "Bases", "Valor_agregado_municipio.xlsx")
ruta_pop     <- file.path(RUTA_DATOS, "Bases", "Population_density__inhabitants_per_km2_.csv")
ruta_out_csv <- file.path(RUTA_DATOS, "Bases", "base_municipios_2022.csv")


# =============================================================================
# 1. CROSSWALK: Ciudad ICC → Código Municipio (DIVIPOLA)
# =============================================================================

crosswalk_icc <- tibble(
  ciudad_icc = c(
    "Arauca", "Armenia", "Barranquilla AM", "Bogotá D.C.",
    "Bucaramanga AM", "Cali AM", "Cartagena", "Cúcuta AM",
    "Florencia", "Ibagué", "Inírida", "Leticia",
    "Manizales AM", "Medellín AM", "Mitú", "Mocoa",
    "Montería", "Neiva", "Pasto", "Pereira AM",
    "Popayán", "Puerto Carreño", "Quibdó", "Riohacha",
    "San Andrés", "San José del Guaviare", "Santa Marta",
    "Sincelejo", "Tunja", "Valledupar", "Villavicencio", "Yopal"
  ),
  cod_municipio = c(
    81001L, 63001L,  8001L, 11001L,
    68001L, 76001L, 13001L, 54001L,
    18001L, 73001L, 94001L, 91001L,
    17001L,  5001L, 97001L, 86001L,
    23001L, 41001L, 52001L, 66001L,
    19001L, 99001L, 27001L, 44001L,
    88001L, 95001L, 47001L,
    70001L, 15001L, 20001L, 50001L, 85001L
  )
)


# =============================================================================
# 2. CROSSWALK: Ciudad OCDE → Código Municipio (DIVIPOLA)
# =============================================================================

crosswalk_ocde <- tibble(
  nombre_ocde = c(
    "Aguachica", "Apartadó", "Arauca", "Armenia",
    "Barrancabermeja", "Barranquilla", "Bogotá D.C.", "Bucaramanga",
    "Buenaventura", "Cali", "Cartagena", "Cartago",
    "Caucasia", "Ciénaga", "Cúcuta", "Duitama",
    "El Carmen de Bolívar", "Espinal", "Facatativá", "Florencia",
    "Fundación", "Fusagasugá", "Girardot", "Guadalajara de Buga",
    "Ibagué", "Ipiales", "La Dorada", "Magangué",
    "Maicao", "Manizales", "Medellín", "Montería",
    "Neiva", "Ocaña", "Palmira", "Pasto",
    "Pereira", "Popayán", "Quibdó", "Riohacha",
    "Rionegro", "Sabanalarga", "San Andres de Tumaco", "Santa Marta",
    "Santa Rosa de Cabal", "Sincelejo", "Sogamoso", "Tuluá",
    "Tunja", "Valledupar", "Villavicencio", "Yopal", "Zipaquirá"
  ),
  cod_municipio = c(
    20011L,  5045L, 81001L, 63001L,
    68081L,  8001L, 11001L, 68001L,
    76109L, 76001L, 13001L, 76147L,
     5154L, 47189L, 54001L, 15244L,
    13244L, 73268L, 25269L, 18001L,
    47288L, 25290L, 25307L, 76111L,
    73001L, 52356L, 17380L, 13430L,
    44430L, 17001L,  5001L, 23001L,
    41001L, 54498L, 76520L, 52001L,
    66001L, 19001L, 27001L, 44001L,
     5615L,  8573L, 52835L, 47001L,
    66682L, 70001L, 15762L, 76736L,
    15001L, 20001L, 50001L, 85001L, 25899L
  )
)


# =============================================================================
# 3. BASE ICC 2022
# =============================================================================

vars_icc <- c(
  "Ciudad o AM", "Año edición",
  "EDS-1-1", "EDS-1-2", "EDS-1-3", "EDS-2-1", "EDS-2-2", "EDS-2-3",
  "NEG-2-1", "NEG-2-2", "NEG-2-3",
  "INN-1-1", "INN-1-2", "INN-1-3", "INN-1-4",
  "INN-2-1", "INN-2-2", "INN-2-3", "INN-2-4",
  # Adopción TIC
  "TIC-2-1", "TIC-2-2", "TIC-2-3"
)

df_icc_2022 <- read_excel(ruta_icc, sheet = "Valor_original (winzo-imp)") %>%
  filter(`Año edición` == 2022) %>%
  select(all_of(vars_icc)) %>%
  rename(ciudad_icc = `Ciudad o AM`) %>%
  select(-`Año edición`) %>%
  rename(
    eds_cob_universitaria          = `EDS-1-1`,
    eds_graduados_posgrado         = `EDS-1-2`,
    eds_cob_tecnica_tecnologica    = `EDS-1-3`,
    eds_saber_pro                  = `EDS-2-1`,
    eds_calidad_docentes           = `EDS-2-2`,
    eds_acreditacion_alta_calidad  = `EDS-2-3`,
    neg_tasa_registro_empresarial  = `NEG-2-1`,
    neg_densidad_empresarial       = `NEG-2-2`,
    neg_part_medianas_grandes      = `NEG-2-3`,
    inn_investigacion_alta_calidad = `INN-1-1`,
    inn_investigadores_percapita   = `INN-1-2`,
    inn_productividad_cientifica   = `INN-1-3`,
    inn_sinergia_investigacion     = `INN-1-4`,
    inn_patentes                   = `INN-2-1`,
    inn_modelos_utilidad           = `INN-2-2`,
    inn_disenos_industriales       = `INN-2-3`,
    inn_registro_marcas            = `INN-2-4`,
    # Adopción TIC
    tic_matriculados               = `TIC-2-1`,
    tic_graduados                  = `TIC-2-2`,
    tic_programas                  = `TIC-2-3`
  ) %>%
  left_join(crosswalk_icc, by = "ciudad_icc")

cat("ICC 2022 - filas:", nrow(df_icc_2022), "\n")
cat("ICC 2022 - ciudades sin codigo municipio:",
    sum(is.na(df_icc_2022$cod_municipio)), "\n")


# =============================================================================
# 4. VALOR AGREGADO MUNICIPAL (2022)
# =============================================================================
# Nota: clean_names() normaliza los nombres del Excel (tildes, espacios, \n).
# Los nombres resultantes varían según la versión de janitor/readxl, por eso
# se identifican las columnas por posición, que sí es estable.

df_va_raw <- read_excel(ruta_va) %>% clean_names()

cat("Columnas de Valor Agregado tras clean_names():\n")
print(names(df_va_raw))

# Renombrar por posición (el orden de columnas en el Excel es fijo)
names(df_va_raw) <- c(
  "cod_municipio", "municipio", "cod_departamento", "departamento",
  "va_primario", "va_secundario", "va_terciario",
  "va_total", "va_peso_rel_dpto"
)

df_va <- df_va_raw %>%
  mutate(cod_municipio = as.integer(cod_municipio))

cat("Valor Agregado - municipios:", nrow(df_va), "\n")


# =============================================================================
# 5. DENSIDAD POBLACIONAL OCDE (2022)
# =============================================================================

df_pop_col <- read_csv(ruta_pop, skip = 1, show_col_types = FALSE) %>%
  filter(Country == "COL") %>%
  select(Code, Name, densidad_pob_2022 = `2022`) %>%
  rename(nombre_ocde = Name) %>%
  left_join(crosswalk_ocde, by = "nombre_ocde") %>%
  select(cod_municipio, densidad_pob_2022)

cat("Densidad poblacional OCDE - ciudades colombianas:", nrow(df_pop_col), "\n")
cat("Sin codigo municipio:", sum(is.na(df_pop_col$cod_municipio)), "\n")


# =============================================================================
# 6. UNIFICACIÓN FINAL
# =============================================================================

df_final <- df_va %>%
  left_join(df_pop_col,                          by = "cod_municipio") %>%
  left_join(df_icc_2022 %>% select(-ciudad_icc), by = "cod_municipio") %>%
  select(
    cod_municipio, municipio, cod_departamento, departamento,
    va_primario, va_secundario, va_terciario, va_total, va_peso_rel_dpto,
    densidad_pob_2022,
    eds_cob_universitaria, eds_graduados_posgrado, eds_cob_tecnica_tecnologica,
    eds_saber_pro, eds_calidad_docentes, eds_acreditacion_alta_calidad,
    neg_tasa_registro_empresarial, neg_densidad_empresarial, neg_part_medianas_grandes,
    inn_investigacion_alta_calidad, inn_investigadores_percapita,
    inn_productividad_cientifica, inn_sinergia_investigacion,
    inn_patentes, inn_modelos_utilidad, inn_disenos_industriales, inn_registro_marcas,
    # Adopción TIC
    tic_matriculados, tic_graduados, tic_programas
  )

cat("\n=== RESUMEN BASE FINAL ===\n")
cat("Municipios totales:           ", nrow(df_final), "\n")
cat("Municipios con datos ICC:     ", sum(!is.na(df_final$eds_cob_universitaria)), "\n")
cat("Municipios con densidad pob.: ", sum(!is.na(df_final$densidad_pob_2022)), "\n")
cat("Variables totales:            ", ncol(df_final), "\n")


# =============================================================================
# 7. EXPORTAR
# =============================================================================

write_csv(df_final,  ruta_out_csv,  na = "")

cat("\nArchivos exportados:\n")
cat("  ->", ruta_out_csv,  "\n")