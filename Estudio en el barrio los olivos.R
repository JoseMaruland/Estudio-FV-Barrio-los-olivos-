# ==============================================================================
# CÁLCULO DE POTENCIAL FOTOVOLTAICO EN ÁREA ESPECÍFICA
# Basado en edificaciones de OpenStreetMap (OSM)
# ==============================================================================


# ==============================================================================
# 0. Librerías
# ==============================================================================

library(sf)
sf_use_s2(FALSE)
library(osmdata)
library(tidyverse)
library(units)
library(leaflet)
library(ggspatial)
library(htmlwidgets)
library(jsonlite)


rm(list = ls())
gc()



# ==============================================================================
# 1. Crear polígono del área de estudio
# ==============================================================================


cat("Creando polígono específico del área de estudio...\n")


coordenadas <- matrix(
  c(
    -72.9178864, 11.5323699,
    -72.9159740, 11.5323488,
    -72.9145680, 11.5322862,
    -72.9134493, 11.5322369,
    -72.9119397, 11.5322541,
    -72.9116600, 11.5263187,
    -72.9159176, 11.5253008,
    -72.9159984, 11.5256127,
    -72.9161917, 11.5259895,
    -72.9163176, 11.5270846,
    -72.9163735, 11.5275018,
    -72.9162549, 11.5286812,
    -72.9161471, 11.5294702,
    -72.9166084, 11.5294843,
    -72.9183661, 11.5297983,
    -72.9180922, 11.5312726,
    -72.9178864, 11.5323699
  ),
  ncol = 2,
  byrow = TRUE
)


# Crear polígono espacial

riohacha <- st_sf(
  geometry = st_sfc(
    st_polygon(
      list(coordenadas)
    ),
    crs = 4326
  )
)


# Desactivar motor S2 (evita errores de cruces de bordes)

sf_use_s2(FALSE)


# Reparar geometría automáticamente

sf_use_s2(FALSE)

riohacha <- riohacha %>%
  st_make_valid() %>%
  st_buffer(0)


# Confirmar geometría válida

if(!st_is_valid(riohacha)){
  stop("El polígono sigue siendo inválido.")
}

cat("Polígono corregido correctamente\n")


# Corregir geometría inválida

riohacha <- riohacha %>%
  st_make_valid() %>%
  st_buffer(0) %>%
  st_transform(4326)



cat("Polígono corregido correctamente\n")



# ==============================================================================
# 2. Descargar viviendas desde OpenStreetMap
# ==============================================================================


cat("Descargando edificaciones del área de estudio...\n")



options(timeout = 600)



bbox <- st_bbox(riohacha)



consulta <- paste0(
  '[out:json][timeout:600];',
  'way["building"](',
  bbox["ymin"], ",",
  bbox["xmin"], ",",
  bbox["ymax"], ",",
  bbox["xmax"],
  ');',
  'out geom;'
)



url <- "https://overpass-api.de/api/interpreter"



resultado <- fromJSON(
  paste0(
    url,
    "?data=",
    URLencode(consulta)
  ),
  flatten = TRUE
)



cat("Procesando edificaciones descargadas...\n")



lista_poligonos <- list()



for(i in seq_along(resultado$elements$id)){
  
  
  if(!is.null(resultado$elements$geometry[[i]])){
    
    
    coords <- resultado$elements$geometry[[i]]
    
    
    poligono <- cbind(
      coords$lon,
      coords$lat
    )
    
    
    poligono <- rbind(
      poligono,
      poligono[1,]
    )
    
    
    if(nrow(poligono)>=4){
      
      lista_poligonos[[length(lista_poligonos)+1]] <-
        st_polygon(list(poligono))
      
    }
    
  }
}



if(length(lista_poligonos)==0){
  
  stop("No se encontraron viviendas.")
  
}



edificios <- st_sf(
  geometry =
    st_sfc(
      lista_poligonos,
      crs = 4326
    )
)



cat(
  "Edificaciones encontradas:",
  nrow(edificios),
  "\n"
)



# ==============================================================================
# 3. Procesamiento espacial
# ==============================================================================


cat("Procesando geometrías...\n")



edificios_riohacha <- edificios %>%
  st_make_valid() %>%
  st_buffer(0) %>%
  st_intersection(
    riohacha
  )



# Proyección métrica Colombia

edificios_utm <- st_transform(
  edificios_riohacha,
  3116
)



# Área de techo

edificios_areas <- edificios_utm %>%
  
  mutate(
    area_m2 = st_area(geometry),
    area_m2 = drop_units(area_m2)
  ) %>%
  
  filter(area_m2 > 10)



if(nrow(edificios_areas)==0){
  
  stop("No existen viviendas válidas para analizar.")
  
}



# ==============================================================================
# 4. Cálculo potencial fotovoltaico
# ==============================================================================


factor_uso_techo <- 0.6

potencia_panel_kw_m2 <- 0.18

irradiacion_media_kwh_m2_dia <- 5.8

PR <- 0.75



cat("Calculando potencial energético...\n")



edificios_pv <- edificios_areas %>%
  
  mutate(
    
    area_util_m2 =
      area_m2 * factor_uso_techo,
    
    potencia_pico_kw =
      area_util_m2 * potencia_panel_kw_m2,
    
    prod_kwh_dia =
      area_util_m2 *
      irradiacion_media_kwh_m2_dia *
      PR,
    
    prod_kwh_anio =
      prod_kwh_dia * 365
    
  )



# ==============================================================================
# 5. Resultados
# ==============================================================================


pot_total_mw <-
  sum(edificios_pv$potencia_pico_kw,
      na.rm = TRUE)/1000



prod_total_gwh <-
  sum(edificios_pv$prod_kwh_anio,
      na.rm = TRUE)/1000000



cat("\n==============================\n")

cat("RESULTADOS DEL ESTUDIO\n")

cat("==============================\n")

cat(
  "Viviendas analizadas:",
  nrow(edificios_pv),
  "\n"
)

cat(
  "Potencia instalada:",
  round(pot_total_mw,2),
  "MW\n"
)

cat(
  "Producción anual:",
  round(prod_total_gwh,2),
  "GWh/año\n"
)



# ==============================================================================
# 6. Mapa interactivo
# ==============================================================================


centro <- st_centroid(
  st_union(riohacha)
) %>%
  st_coordinates()



mapa <- leaflet() %>%
  
  
  addProviderTiles(
    providers$Esri.WorldImagery,
    group="Satélite"
  ) %>%
  
  
  addProviderTiles(
    providers$OpenStreetMap,
    group="Calles"
  ) %>%
  
  
  addPolygons(
    data = riohacha,
    color="white",
    weight=2,
    fill=FALSE,
    group="Área estudio"
  ) %>%
  
  
  addPolygons(
    data = st_transform(edificios_pv,4326),
    
    color="yellow",
    
    weight=1,
    
    fillOpacity=0.6,
    
    popup=~paste0(
      "Área techo: ",
      round(area_m2,1),
      " m²<br>",
      "Producción: ",
      round(prod_kwh_anio,0),
      " kWh/año"
    ),
    
    group="Viviendas con potencial"
  ) %>%
  
  
  addLayersControl(
    
    baseGroups=c(
      "Satélite",
      "Calles"
    ),
    
    overlayGroups=c(
      "Área estudio",
      "Viviendas con potencial"
    ),
    
    options =
      layersControlOptions(
        collapsed=FALSE
      )
  ) %>%
  
  
  setView(
    lng=centro[1],
    lat=centro[2],
    zoom=16
  )



mapa



# ==============================================================================
# 7. Crear página web para GitHub
# ==============================================================================


saveWidget(
  mapa,
  "index.html",
  selfcontained = TRUE
)



browseURL(
  "index.html"
)



# ==============================================================================
# 8. Guardar resultados GIS
# ==============================================================================


st_write(
  edificios_pv,
  "potencial_fotovoltaico_barrio.gpkg",
  delete_dsn = TRUE
)