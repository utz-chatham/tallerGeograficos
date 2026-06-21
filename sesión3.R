library(dplyr); library(ggplot2); library(sf); library(terra); library(tmap)

# Los básicos de tmap -----------------------------------------------------

# Paso 1: como construir un tmap

setwd("C:/Users/utzry/Dropbox/Spring 2026 stuff/Taller datos geograficos")

lago <- st_read('./shapfilesDeAtitlan/lagoAtitlan.shp')

cuenca <- st_read('./shapfilesDeAtitlan/cuencaAtitlan.shp')

sitios <- readxl::read_excel("datosMacroinvertebratos.xlsx", 
                         sheet='sitios')
sitios <- st_as_sf(sitios, coords = c('lon', 'lat'), crs=4326)

tm_shape(cuenca)+
  tm_lines()+
  tm_shape(lago)+
  tm_polygons()+
  tm_shape(sitios)+
  tm_dots()

# Paso 3: los modos de tmap

tmap_mode("plot") # Como un mapa de ggplot
tmap_mode("view") # Mapa interactiva!

mapaBasica <-
  tm_shape(cuenca)+
  tm_lines(col='#8B795E', lwd=2)+
  
  tm_shape(lago)+
  tm_polygons(
    fill='cyan4', fill_alpha=0.5)+
  
  tm_shape(sitios)+
  tm_dots(
    shape=21,
    col='gray20', fill='gray80', 
    size=0.75
    )

mapaBasica

# Paso 4: otros capas de "basemap"

mapaBasica + 
  tm_basemap('Esri.WorldImagery')

# o si quieres mas de uno:

mapaBasica +
  tm_basemap(c("OpenStreetMap", "Esri.WorldImagery", "Esri.WorldTopoMap", 
               "CartoDB.Positron", "CartoDB.DarkMatter", "Esri.WorldShadedRelief"))

# Otros:

library(leaflet)
names(providers) # En total: 224 opciones

# Paso 5: los "pop-ups" para atributos de una capa más un barilla de escala:

mapaBasica <- mapaBasica+
  tm_shape(sitios)+
  tm_dots(
    shape=21,
    col='gray20', fill='gray80',
    popup.vars = c("Nombre" = "sitio",
                   "Fecha" = "fecha"),
    size=0.75
  )+
  tm_scalebar()
  
# Paso 6: guarda el mapa en la forma de un documento html:

mapaBasica <- mapaBasica+
  tm_basemap(c("OpenStreetMap", "Esri.WorldImagery", "Esri.WorldTopoMap", 
               "CartoDB.Positron", "CartoDB.DarkMatter", "Esri.WorldShadedRelief"))  
  
tmap_save(mapaBasica, "mapaAtitlan.html")
