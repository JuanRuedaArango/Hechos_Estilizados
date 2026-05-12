## HECHO ESTILIZADO

library(tidyverse)

# ── 1. Cargar los datos ────────────────────────────────────────────────────────
gdp     <- read.csv("/Users/eulalia/Desktop/UNIANDES/NOVENO SEMESTRE/MACRO LP/HECHO ESTILIZADO/Labour productivity, USD.csv", skip = 1)  
density <- read.csv("/Users/eulalia/Desktop/UNIANDES/NOVENO SEMESTRE/MACRO LP/HECHO ESTILIZADO/Population density (inhabitants per km2).csv", skip = 1) 


# Quitar la X del prefijo en todas las columnas numéricas
fix_colnames <- function(df) {
  names(df) <- str_remove(names(df), "^X(?=\\d)") 
  df
}

gdp     <- fix_colnames(gdp)
density <- fix_colnames(density)

gdp <- gdp |> filter(Country == "USA")

# ── 2. Años de interés ────────────────────────────────────────────────────────
years <- "2022"

# ── 3. Pivot + filtro ANTES del merge ─────────────────────────────────────────
gdp_long <- gdp |>
  select(Code, all_of(years)) |>                     
  pivot_longer(-Code, names_to = "year", values_to = "gdp") |>
  filter(year %in% years)                           

density_long <- density |>
  select(Code, all_of(years)) |>
  pivot_longer(-Code, names_to = "year", values_to = "density") |>
  filter(year %in% years)

# ── 4. Merge de los dos largos ya filtrados ────────────────────────────────────
plot_data <- inner_join(gdp_long, density_long, by = c("Code", "year")) |>
  filter(!is.na(gdp) & !is.na(density))      

plot_data <- plot_data |>
  mutate(
    log_gdp     = log(gdp),
    log_density = log(density)
  )

modelo <- lm(log_gdp ~ log_density, data = plot_data)
summary(modelo)
# ── 5. Scatter plot con facet por año ─────────────────────────────────────────
ggplot(plot_data, aes(x = log_density, y = log_gdp, label = Code)) +
  geom_point(color = "#1a6b9a", size = 3, alpha = 0.8) +
  geom_text(vjust = -0.7, size = 2.5, color = "gray30") +
  geom_smooth(method = "lm", se = TRUE, color = "#e05c2a", linetype = "dashed") +
  facet_wrap(~ year, nrow = 2) +
  labs(
    title    = "Productividad vs Densidad poblacional: USA",
    x        = "log(Densidad poblacional)",
    y        = "log(Productividad laboral)"
  ) +
  theme_minimal(base_size = 13)