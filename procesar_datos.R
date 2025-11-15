library(dplyr)
library(readxl)
library(janitor)
# Indicadores con registros administrativos 2024
# https://bidat.gob.cl/directorio/Indicadores%20de%20registros%20administrativos/indicadores-con-registros-administrativos-2024

# Promedio ingreso imponible de asalariados formales dependientes (meses cotizados)
# Porcentaje de asalariados formales dependientes con ingreso imponible igual al ingreso mínimo
# Mediana del ingreso imponible de los asalariados dependientes
# Porcentaje de asalariados formales dependientes con ingreso imponible menor al 50% de la mediana
# Promedio ingreso imponible de la población en edad de trabajar

# cargar ----
ruta_datos <- "datos/originales/indicadores_ingreso_anual_2024.xlsx"

# Porcentaje de asalariados formales dependientes con ingreso imponible igual al ingreso mínimo			
ingreso_minimo <- read_xlsx(ruta_datos,
                            sheet = 4,
                            skip = 2) |> 
  clean_names() |> 
  # filter(nivel == "comuna sexo") |> 
  filter(nivel %in% c("region", "comuna", "region sexo", "comuna sexo")) |> 
  mutate(variable = "Porcentaje de asalariados formales dependientes con ingreso imponible igual al ingreso mínimo")

# Promedio ingreso imponible de asalariados formales dependientes (meses cotizados)	
ingreso_cotizados <- read_xlsx(ruta_datos,
                               sheet = 3,
                               skip = 2) |> 
  clean_names() |> 
  # filter(nivel == "comuna sexo") |> 
  filter(nivel %in% c("region", "comuna", "region sexo", "comuna sexo")) |> 
  mutate(variable = "Promedio ingreso imponible de asalariados formales dependientes (meses cotizados)")

# Mediana del ingreso imponible de los asalariados dependientes	
ingreso_mediana <- read_xlsx(ruta_datos,
                             sheet = 5,
                             skip = 2) |> 
  clean_names() |> 
  # filter(nivel == "comuna sexo") |> 
  filter(nivel %in% c("region", "comuna", "region sexo", "comuna sexo")) |> 
  mutate(variable = "Mediana del ingreso imponible de los asalariados dependientes")

# Porcentaje de asalariados formales dependientes con ingreso imponible menor al 50% de la mediana
ingreso_menor_mediana <- read_xlsx(ruta_datos,
                                   sheet = 6,
                                   skip = 2) |> 
  clean_names() |> 
  # filter(nivel == "comuna sexo") |> 
  filter(nivel %in% c("region", "comuna", "region sexo", "comuna sexo")) |> 
  mutate(variable = "Porcentaje de asalariados formales dependientes con ingreso imponible menor al 50% de la mediana")

# Promedio ingreso imponible de la población en edad de trabajar			
ingreso_edad <- read_xlsx(ruta_datos,
                          sheet = 7,
                          skip = 2) |> 
  clean_names() |> 
  # filter(nivel == "comuna sexo") |> 
  filter(nivel %in% c("region", "comuna", "region sexo", "comuna sexo")) |> 
  mutate(variable = "Promedio ingreso imponible de la población en edad de trabajar")



# unir ----
ingresos <- bind_rows(ingreso_minimo,
                      ingreso_cotizados,
                      ingreso_mediana,
                      ingreso_menor_mediana,
                      ingreso_edad)


# comunas ----
ingresos_region <- ingresos |> 
  filter(nivel %in% c("region"))

ingresos_comuna <- ingresos |> 
  filter(nivel %in% c("comuna"))

cut_comunas <- readRDS("datos/cut_comunas.rds")

# aplicar a datos comunales
ingresos_comuna_2 <- ingresos_comuna |> 
  # corregir_comunas
  rename(comuna = desagregacion1) |> 
  mutate(comuna = case_match(comuna,
                             "Juan Fernandez" ~ "Juan Fernández",
                             "San Pedro de la Paz" ~ "San Pedro de La paz",
                             "O Higgins" ~ "O'Higgins",
                             "Treguaco" ~ "Trehuaco",
                             .default = comuna)) |> 
  # agregar datos de comunas
  left_join(cut_comunas, 
            join_by(comuna))

# aplicar a datos regionales
ingresos_region_2 <- ingresos_region |> 
  rename(region = desagregacion1) |> 
  # ordenar regiones
  mutate(codigo_region = case_match(region,
                                    "Tarapacá" ~ 1,
                                    "Antofagasta" ~ 2,
                                    "Atacama" ~ 3,
                                    "Coquimbo" ~ 4,
                                    "Valparaíso" ~ 5,
                                    "Libertador General Bernardo O'Higgins" ~ 6,
                                    "Maule" ~ 7,
                                    "Biobío" ~ 8,
                                    "La Araucanía" ~ 9,
                                    "Los Lagos" ~ 10,
                                    "Aysén del General Carlos Ibáñez del Campo" ~ 11,
                                    "Magallanes y de la Antártica Chilena" ~ 12,
                                    "Metropolitana de Santiago" ~ 13,
                                    "Los Ríos" ~ 14,
                                    "Arica y Parinacota" ~ 15,
                                    "Ñuble" ~ 16)) |> 
  select(-region) |>
  left_join(cut_comunas |> distinct(codigo_region, region),
            join_by(codigo_region))


# unir ambos datasets
ingresos_2 <- bind_rows(ingresos_comuna_2, 
                        ingresos_region_2)



# limpiar ----
ingresos_3 <- ingresos_2 |> 
  # sacar columnas
  select(-desagregacion2) |> 
  rename(valor = x2024) |> 
  # ordenar
  relocate(codigo_region, region, codigo_comuna, comuna, variable, valor) |> 
  # ordenar regiones
  mutate(codigo_region = case_match(region,
                                    "Tarapacá" ~ 1,
                                    "Antofagasta" ~ 2,
                                    "Atacama" ~ 3,
                                    "Coquimbo" ~ 4,
                                    "Valparaíso" ~ 5,
                                    "Libertador General Bernardo O'Higgins" ~ 6,
                                    "Maule" ~ 7,
                                    "Biobío" ~ 8,
                                    "La Araucanía" ~ 9,
                                    "Los Lagos" ~ 10,
                                    "Aysén del General Carlos Ibáñez del Campo" ~ 11,
                                    "Magallanes y de la Antártica Chilena" ~ 12,
                                    "Metropolitana de Santiago" ~ 13,
                                    "Los Ríos" ~ 14,
                                    "Arica y Parinacota" ~ 15,
                                    "Ñuble" ~ 16)) |> 
  mutate(region = factor(region),
         region = forcats::fct_reorder(region, codigo_region)) |> 
  # acortar región
  mutate(region_corta = stringr::str_remove(region,
                                            c(" del General Carlos Ibáñez del Campo",
                                              " y de la Antártica Chilena",
                                              "Libertador General Bernardo ") |> stringr::str_c(collapse = "|"))
  ) |> 
  mutate(comuna_corta = case_when(comuna == "Pedro Aguirre Cerda" ~ "PAC",
                                  comuna == "San Pedro de La paz" ~ "San Pedro",
                                  .default = comuna)) |> 
  # eliminar otras filas
  filter(!is.na(region) & !is.na(comuna))





# revisar ----
library(visdat)
vis_miss(ingresos_3)

library(pointblank)

# crear agente
agente <- create_agent(ingresos_3, 
                       actions = action_levels(warn_at = 1, 
                                               stop_at = 2))

# definir pruebas
agente |>
  col_is_numeric(valor) |>
  col_vals_not_null(codigo_comuna, 
                    preconditions = \(x) filter(x, 
                                                nivel == "comuna")) |> 
  col_vals_not_null(codigo_region, 
                    preconditions = \(x) filter(x, 
                                                nivel == "region")) |> 
  interrogate()

ingresos_3 |>
  filter(nivel == "region") |>
  filter(is.na(codigo_region)) |>
  distinct(region)

ingresos_3 |>
  filter(nivel == "comuna") |>
  filter(is.na(codigo_comuna))


n_distinct(ingresos_3$comuna)


# terminar
ingresos <- ingresos_3

# guardar ----
write.csv2(ingresos, "datos/mideso_ingresos.csv")
arrow::write_parquet(ingresos, "datos/mideso_ingresos.parquet")

# arrow::write_parquet(ingresos, "app/mideso_ingresos_genero.parquet")
