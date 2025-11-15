# cargar datos con arrow
datos <- arrow::read_parquet("datos/mideso_ingresos.parquet")


datos

library(dplyr)
library(sf)
library(chilemapas)

# unir datos con mapa comunas
mapa_comunas <- chilemapas::mapa_comunas |> 
  select(codigo_comuna, geometry) |> 
  mutate(codigo_comuna = as.numeric(codigo_comuna)) |> 
  st_set_geometry(chilemapas::mapa_comunas$geometry)


mapa_comunas_datos <- mapa_comunas |> 
  left_join(datos, by = c("codigo_comuna"))


library(mapgl)

mapboxgl()

maplibre()


.variable <- "Mediana del ingreso imponible de los asalariados dependientes"

mapa_comunas_datos_f <- mapa_comunas_datos |> 
  filter(variable == .variable) |> 
  mutate(valor = ifelse(valor > 1000000, 1000000, valor)) 


mapa <- mapa_comunas_datos_f |> 
  # maplibre_view(column = "valor") |> 
  mapboxgl_view(column = "valor", style = mapbox_style("dark"))


continuous_scale <- interpolate_palette(
  data = mapa_comunas_datos_f,
  column = "valor",
  method = "equal",
  n = 5,
  palette = viridisLite::plasma
)

mapa_2 <- mapa |> 
  add_fill_layer(
    id = "relleno",
    source = mapa_comunas_datos_f,
    fill_color = continuous_scale$expression,
    fill_opacity = 0.3,
    tooltip = "comuna"
  ) |> 
  add_legend(
    .variable,
    values = get_legend_labels(continuous_scale, digits = 0),
    colors = get_legend_colors(continuous_scale),
    type = "continuous", 
    style = legend_style(background_color = "#1F1F1F", 
                         title_color = "white",
                         text_color = "white",
                         border_radius = 5),
    width = "70%",position = "bottom-left"
  )

mapa_2 |> 
  fly_to(
    center = c(-70.6483, -33.4489),
    zoom = 9,
    pitch = 0,
    bearing = 0)|> 
  add_navigation_control()
