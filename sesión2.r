setwd("C:/Users/utzry/Dropbox/Spring 2026 stuff/Taller datos geograficos")

library(reshape2); library(dplyr); library(ggplot2); library(sf); library(terra); library(rnaturalearth); library(rnaturalearthdata); library(ggspatial)

# 1) Datos externos y rasters ---------------------------------------------

# Paso 1: datos con solo coordinadas

list.files() # Cuales archivos están en el working directory?

d1 <- readxl::read_excel("datosMacroinvertebratos.xlsx", 
                   sheet='sitios')

# Se converte d1 al objeto de sf

d1 <- st_as_sf(d1, coords = c('lon', 'lat'), crs=4326)

# 

# Paso 2: datos de "shapefiles"

lago <- st_read('./shapefilesDeAtitlan/lagoAtitlan.shp')

cuenca <- st_read('./shapefilesDeAtitlan/cuencaAtitlan.shp')

arroyos <- st_read('./shapefilesDeAtitlan/arroyosAtitlan.shp')

ggplot()+
  geom_sf(data=lago)+
  geom_sf(data=d1)+
  geom_sf(data=cuenca) # Pero... porque no hay lago ni sitios?

# La mejor manera de organizar los datos:

st_write(d1, 'proyectoAtitlan.gpkg', layer='macroIsitios')
st_write(arroyos, 'proyectoAtitlan.gpkg', layer='arroyos')
st_write(lago, 'proyectoAtitlan.gpkg', layer='lago')
st_write(cuenca, 'proyectoAtitlan.gpkg', layer='cuenca')

# Cuales capas hay en el geopackage?

st_layers('proyectoAtitlan.gpkg')

# Leer un archivo

lago <- st_read('proyectoAtitlan.gpkg', layer='lago')

# Paso 3: datos de "rasters"

elev <- rast('./shapfilesDeAtitlan/elevacionAtitlan.tif')

library(tidyterra)

ggplot()+
  geom_spatraster(data=elev)

cat(crs(elev)) # Información del CRS

res(elev) # La resolución

ggplot()+
  geom_spatraster(data=elev)+
  labs(fill='Elevación, m:')+
  
  # Tres opciónes para colores topográficos:
  #scale_fill_hypso_c()+
  scale_fill_whitebox_c(palette = "atlas")+      
  #scale_fill_whitebox_c(palette = "high_relief")+
  
  # Las otras capas
  geom_sf(data=lago, color=NA, fill='#4A708B')+
  geom_sf(data=arroyos[grep('Perenne',arroyos$DESCRIPCIO),],
          color='#4A708B', alpha=0.7)+
  geom_sf(data=cuenca, fill=NA, color='gray25', size=0.5)+
  #geom_sf(data=d1, shape=21, fill='gray80')+
  
  # Si quieres sitios en la leyenda: 
  geom_sf(data=d1, aes(color='Sitios'),
          shape=21, fill='gray80')+
  scale_color_manual(values = c('Sitios' = 'black'),
                     name = NULL)+
  theme_bw()

ggsave('mapaDeSitios.png', width=6, height=8, dpi=400)

## TAREA 3 ##
# Crea un mapa de precipitación en Centroamerica y el sur de México.

estadosMex <- c('Chiapas', 'Tabasco', 'Campeche', 'Quintana Roo', 'Yucatán')
paises <- c('Mexico','Guatemala','Honduras','El Salvador', 'Belize', 'Nicaragua')

CAe <- ne_states(country = paises)
CAp <- ne_countries(country = paises, scale='large')

prCA <- rast("precipCentroamerica.tif")

# Aislar solo los países y estados mexicanos que quieres

CAeMenos <- CAe[CAe$admin %in% c('Guatemala', 'Belize', 'Honduras', 'El Salvador') | CAe$woe_name %in% estadosMex,]

precipCA <- crop(prCA, CAeMenos)

ggplot()+
  geom_spatraster(data=precipCA/1000)+
  scale_fill_whitebox_c(palette = "muted")+
  labs(fill='Precipitación, m')+
  geom_sf(data=CAe, fill=NA, size=0.5, color='white')+
  geom_sf(data=CAp, fill=NA, color='gray35', size=.7)+
  theme_bw()+
  coord_sf(xlim = st_bbox(CAeMenos)[c(1,3)], 
           ylim = st_bbox(CAeMenos)[c(2,4)])+
  scale_x_continuous(expand=c(0,0))+
  scale_y_continuous(expand=c(0,0))+
  theme(panel.background = element_rect(fill = "#a8ccd7"),
        legend.position = 'bottom')+
  annotation_scale(location='tr')+
  annotation_north_arrow(style=north_arrow_fancy_orienteering,
                         location='tr', pad_y = unit(1, 'cm'))
 
ggsave('precipCA.jpg', dpi=350, width=7, height=8)

# ¿De dónde obtuve los datos?

# library(geodata)
# 
# bio <- worldclim_global(var = "bio", res = 2.5, path = tempdir())
# precip_annual <- bio[[12]]
# 
# plot(precip_annual)
# 
# ca_ext <- ext(-120, -75, 5, 35)
# 
# precipCA <- crop(precip_annual, ca_ext)
# 
# # Ahorrarlo
# writeRaster(precipCA, "precipCentroamerica.tif", overwrite=T)

#  2) Operaciónes con rasters y más ---------------------------------------

# Paso 1: aislar Guatemala en su propio data frame

guate <- CAeMenos[CAeMenos$admin == "Guatemala", ] 

# Paso 2: calcular el promedio de cada departmento

precipDeps <- extract(precipCA, 
                      guate, 
                      fun = mean, 
                      na.rm = TRUE, 
                      bind = TRUE)

precipDeps <- st_as_sf(precipDeps)  # Objectos de sf son mas sencillo

# Paso 3: crear una figura de los niveles en orden de máximo a mínimo.

colnames(precipDeps)[length(precipDeps)-1] <- 'precipMedia'

ggplot(precipDeps, aes(x=reorder(woe_name, -precipMedia),
                       y=precipMedia))+
  geom_col(col='gray25', fill='cyan4')+
  scale_y_continuous(expand=c(0,0))+
  theme_classic()+
  theme(axis.text.x = element_text(angle=45, hjust=1))+
  labs(x='Departmento', y='Promedio de precipitación annual, mm')


# 3) Datos de elevación y trucos associados ----------------------------------

elSal <- ne_states(country = 'El Salvador')

library(elevatr)

# Si necesario:
#httr::set_config(httr::config(cainfo = system.file("CurlSSL", "cacert.pem", package = "RCurl")))

elSalElev <- get_elev_raster(elSal, z=8)
elSalElev <- rast(elSalElev)

elSalElev <- crop(elSalElev, elSal)
elSalElev <- mask(elSalElev, elSal)

plot(elSalElev)

# Crear rasters de pendiente y angulo
slope  <- terrain(elSalElev, "slope",  unit = "radians")
plot(slope)

aspect <- terrain(elSalElev, "aspect", unit = "radians")
plot(aspect)

# Crear un raster de "hill" (colina), o sea, un raster de elevación que aperece real
hill <- shade(slope, aspect, angle = 30, direction = 315)
plot(hill)

library(ggnewscale)

ggplot() +
  geom_spatraster(data = hill) +
  scale_fill_gradientn(colors = grey.colors(100), 
                       na.value = NA, guide = "none") +
  new_scale_fill() +
  geom_spatraster(data = elSalElev, alpha = 0.5) +
  labs(fill='Elevación (m):')+
  scale_fill_whitebox_c(palette = "atlas", 
                        na.value = NA) +
  guides(fill = guide_colorbar(frame.colour = "gray50", frame.linewidth = 0.5))+
  theme_void()+
  theme(legend.title = element_text(hjust = 0.5))

## TAREA 4 ##

guate <- ne_states(country = 'Guatemala')

library(elevatr)

# Si necesario:
#httr::set_config(httr::config(cainfo = system.file("CurlSSL", "cacert.pem", package = "RCurl")))

guateElev <- get_elev_raster(guate, z=7)
guateElev <- rast(guateElev)

guateElev <- crop(guateElev, guate)
guateElev <- mask(guateElev, guate)

slope  <- terrain(guateElev, "slope",  unit = "radians")

aspect <- terrain(guateElev, "aspect", unit = "radians")

# Crear un raster de "hill" (colina), o sea, un raster de elevación que aperece real
hill <- shade(slope, aspect, angle = 30, direction = 315)

remotes::install_github("yutannihilation/ggsflabel")

mapa <- ggplot() +
  geom_spatraster(data = hill) +
  scale_fill_gradientn(colors = grey.colors(100), 
                       na.value = NA, guide = "none") +
  new_scale_fill() +
  geom_spatraster(data = guateElev, alpha = 0.5) +
  labs(fill='Elevación (m):')+
  scale_fill_whitebox_c(palette = "atlas", 
                        na.value = NA) +
  guides(fill = guide_colorbar(frame.colour = "gray50", frame.linewidth = 0.5))+
  theme_void()+
  theme(legend.title = element_text(hjust = 0.5))+
  geom_sf(data=guate, color='gray80')+
  geom_sf_text(data=guate, aes(label=name), 
               color='gray95', size=3)+
  theme(legend.position = c(0.85, 0.75))+
  annotation_scale(location='br')+
  annotation_north_arrow(style=north_arrow_fancy_orienteering, 
                         location='br', 
                         pad_y = unit(1, 'cm'))

maxDeps <- extract(guateElev, 
                      guate, 
                      fun = max, 
                      na.rm = TRUE, 
                      bind = TRUE)

maxDeps <- st_as_sf(maxDeps)

colnames(maxDeps)[length(maxDeps)-1] <- 'maxElev'

figura <- ggplot(maxDeps, aes(x=reorder(woe_name, -maxElev),
                       y=maxElev))+
  geom_col(col='gray25', fill='#6E8B3D', alpha=0.4)+
  scale_y_continuous(expand=c(0,0))+
  theme_classic()+
  theme(axis.text.x = element_text(angle=45, hjust=1))+
  labs(x='Departmento', y='Máximo elevación, m')

library(patchwork)

mapa/figura + plot_layout(heights = c(2, 1))

ggsave('tarea4.jpg', dpi=400, height=12, width=8)

# 4) Exemplo de processo automatico ---------------------------------

guateElev <- get_elev_raster(guate, z=9) 
guateElev <- rast(guateElev)
guateElev[guateElev < 0] <- NA #Porque a veces los datos de elevatr vienen con errores extraños.
guateElev[guateElev > 4203] <- NA

slope  <- terrain(guateElev, "slope",  unit = "radians")

aspect <- terrain(guateElev, "aspect", unit = "radians")

hill <- shade(slope, aspect, angle = 30, direction = 315)

dir.create("imagenesDepartamentos", showWarnings = F) # Crea un archivo para guardar el mapa de cada departamento.

rangoElev <- as.numeric(global(guateElev, range, na.rm = TRUE)) # Para mantener la misma gama de colores en todos los mapas.

mapaDepartamento <- function(nombreDepto) {
  
  # Subconjunto de este departamento
  depto <- guate[guate$name == nombreDepto, ]
  
  # Recorta y enmascara ambos rásteres para que solo se muestre este departamento.
  hillDepto <- crop(hill, depto) |> mask(depto)
  elevDepto <- crop(guateElev, depto) |> mask(depto)
  
  # Haz el mapa
  mapa <- ggplot() +
    geom_spatraster(data = hillDepto) +
    scale_fill_gradientn(colors = grey.colors(100), 
                         na.value = NA, guide = "none") +
    new_scale_fill() +
    geom_spatraster(data = elevDepto, alpha = 0.5) +
    labs(fill = 'Elevación (m):') +
    scale_fill_whitebox_c(palette = "atlas", na.value = NA,
                          limits = rangoElev) +
    guides(fill = guide_colorbar(frame.colour = "gray50", frame.linewidth = 0.5)) +
    theme_void() +
    geom_sf(data = depto, color = 'gray30', fill = NA, size = 1)+
    ggtitle(nombreDepto)+
    theme(legend.title = element_text(hjust = 0.5),
          plot.title = element_text(hjust = 0.5, size = 16))
  
  # Ahorra el nombre del archivo
  nombreArchivo <- paste0("imagenesDepartamentos/", nombreDepto, ".jpg")
  
  # Ahorra el archivo
  ggsave(nombreArchivo, mapa, width = 7, height = 7, dpi = 300)
}


lapply(guate$name, mapaDepartamento)


