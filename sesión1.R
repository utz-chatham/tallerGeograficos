
setwd("C:/Users/utzry/Dropbox/Spring 2026 stuff/Taller datos geograficos")

# 1) Revista de operaciones sencillas y ggplot2 ------------------------------

library(reshape2); library(dplyr)

d1 <- read.csv('bancoMundialDatosAgua.csv')

str(d1)

# Paso 1: renombrar columnas más limpias

d1 <- d1 |>
  rename(
    pais     = Country.Name,
    codigo   = Country.Code,
    serie    = Series.Name,
    codSerie = Series.Code,
    valor    = X2022..YR2022.
  )

clave <- unique(d1[, c("codSerie", "serie")]) # Crea un "data frame" con los nombres de parámetros 

# Paso 2: reemplazar ".." (valor faltante del Banco Mundial) con NA

d1$valor[d1$valor == ".."] <- NA
d1$valor <- as.numeric(d1$valor) # Alternativamente: cuando cargar, usa na.strings: na.strings = '..'

# Paso 3: pasar de largo a ancho (países como filas, series como columnas)

d1 <- dcast(d1, pais + codigo ~ codSerie, value.var = "valor", mean) # "mean" aquí es irrelevante, podrías usar max, min, median porque solo hay un valor cada pais mas parámetro

# Paso 4: reemplazar los codigos con nombres sensibles 

d1 <- d1 |>
  rename(
    extraccionAgua     = ER.H2O.FWTL.ZS,
    estresHidrico      = ER.H2O.FWST.ZS,
    mortalidadAgua     = SH.STA.WASH.P5,
    accesoAguaBasica   = SH.H2O.BASW.ZS,
    accesoAguaSegura   = SH.H2O.SMDW.ZS,
    aguaRenovable.m3   = ER.H2O.INTR.PC,
    productividadAgua  = ER.GDP.FWTL.M3.KD,
    pibPercapita       = NY.GDP.PCAP.CD,
    precipitacion.mm   = AG.LND.PRCP.MM
  )

# Cual es la relación entre estres de agua y precipitación?

library(ggplot2)

options(scipen = 999) #Apagar notación cientifico

ggplot(d1, aes(y=estresHidrico, x=precipitacion.mm))+
  geom_point(shape=21, fill='gray50', size=3)+
  scale_y_log10()+ 
  scale_x_log10()+
  theme_classic()+ 
  geom_smooth(method='lm', color='gray25')+ # Linea
  labs(x='Precipitación, mm', y='Estrés hydrico, % de agua extraida') # Etiquetas 

# Cual es la distribución de precipitación entre países? Y el valor de Guatemala?

ggplot(d1, aes(x=precipitacion.mm))+
  geom_histogram(color='gray25', fill='lightcyan2')+
  scale_y_continuous(expand=c(0,0))+
  theme_classic()+
  labs(x='Precipitación, mm', y='Número de paises')+ # Etiquetas
  geom_vline(xintercept=d1$precipitacion.mm[d1$pais=='Guatemala'],
             linetype='dashed')

## TAREA 1 ##
# Cual es la relación entre producto interno bruto y acceso al agua segura? Incluya una linea de regresión.
ggplot(d1, aes(y=accesoAguaSegura, x=pibPercapita))+
  geom_point(shape=22, fill='darkolivegreen3', size=2)+
  scale_x_log10()+
  theme_classic()+ 
  geom_smooth(method='lm', color='gray25')+ # Linea
  labs(x='Producto interno bruto per capita, $', y='Poblacíon con acceso de agua segura, %') # Etiquetas 

###

# 2) Introducción a objetos geográficos y datos de vectores -------------------

library(rnaturalearth); library(rnaturalearthdata); library(sf)

# Paso 1: explorar datos mundiales en el paquete rnaturalearth

mundo <- ne_countries(scale='small')

str(mundo) # Estructura de "mundo"

st_crs(mundo) # Cual es el sistema de referencia de coordenadas?

# Ver el mundo:
ggplot()+
  geom_sf(data=mundo)

# Ver con otro CRS:
ggplot()+
  geom_sf(data=mundo)+
  coord_sf(crs="ESRI:54009")

# Cuales son otras opciónes? 

crsuggest::suggest_crs(mundo)

# Paso 2: objetos sf como data frames

coloresMeGustan <- c('darkolivegreen3','snow2','darkseagreen2','indianred4','lightblue3','lightsalmon','wheat','goldenrod')

ggplot()+
  geom_sf(data=mundo, aes(fill=continent))+
  theme_void()+
  theme(legend.position = 'null')+
  scale_fill_manual(values=coloresMeGustan)

mundo <- st_transform(mundo, crs = "+proj=moll")
mundo <- st_transform(mundo, crs = 4326)

paisesQuiero <- c('Belize', 'Guatemala', 'El Salvador', 'Honduras', 'Nicaragua', 'Costa Rica', 'Panama')

mundoGrande <- ne_countries(scale='large') #Porque queremos mejor resolución
centroAmerica <- mundoGrande[mundoGrande$admin %in% paisesQuiero, ]

library(ggspatial)

ggplot()+
  geom_sf(data=centroAmerica, aes(fill=admin))+
  theme_void()+
  theme(legend.position = 'null')+
  scale_fill_manual(values=coloresMeGustan)+
  annotation_scale(location='tr')+
  annotation_north_arrow(style=north_arrow_fancy_orienteering, location='tr', pad_y = unit(1, 'cm'))

## TAREA 2 ###
# Haz un mapa del Caribe con colores que significa PIB per capita. Usa un CRS ideal para la región.

mundoGrande <- ne_countries(scale='large')

# Calcula el PIB per cápita.

mundoGrande$PIB <- mundoGrande$gdp_md*1e6 / mundoGrande$pop_est

Car <- mundoGrande[mundoGrande$subregion=='Caribbean',]

library(ggrepel)

# Omitir lugares con menos de 20 mil personas

Car$nombreMap <- ifelse(Car$pop_est>20000, Car$name_sort, NA)
Car$nombreMap[Car$nombreMap=='Bahamas, The'] <- 'Bahamas'

# Crear el mapa

colors = c("#ffffcc", "#fd8d3c", "#800026")

ggplot(data=Car)+
  geom_sf(aes(fill=PIB))+
  scale_fill_gradientn(
    colors = c("#ffffcc", "#fd8d3c", "#800026"),
    #limits=c(1000, 40000), 
    trans='log10')+
  geom_text_repel(
    aes(label = nombreMap, geometry = geometry),
    stat = "sf_coordinates",
    size = 3,
    min.segment.length = 0,
    fill = alpha("white", 0.75),
    point.padding = 0.5,
    box.padding = 0.5,
    force = 1
  ) +
  annotation_scale(location='bl')+
  annotation_north_arrow(style=north_arrow_fancy_orienteering, location='bl', pad_y = unit(1, 'cm'))+
  theme_bw()+
  theme(axis.title = element_blank())+
  labs(fill='Producto Interno\nBruto, $ per capita')

# Guardar un imagen a un archivo del mapa

ggsave('Caribe.jpg', height=6, width=8, dpi=300)

# 3) Integrar otros datos y múltiples capas en mapas ---------------------------------------

# Paso 1: integrar d1 con el mundo

mundoMedio <- ne_countries(scale='medium')

colNum <- which(colnames(mundoMedio) %in% 'sovereignt')

colnames(mundoMedio)[colNum] <- 'pais'

d2 <- merge(mundoMedio, d1, all.x=T) # Porque all.x=T?

# Paso 2: afinar el mapa de Sudamérica

SA <- d2[d2$subregion == 'South America',]

# Crear un mapa básico de Sudamérica

ggplot()+
  geom_sf(data = SA, fill = '#d4c9a8', color = '#a89f8c', linewidth = 0.3) +
  theme(
    panel.background = element_rect(fill = "#b8d4e8"),
    panel.grid.major = element_line(color = "white", linewidth = 0.3)
  )

# Porque hay un hoyo en la cima del continente? 

Fr <- ne_states(country = "France", returnclass = "sf")

# ¿Qué aspecto tiene "Francia"?

ggplot(data=Fr) + geom_sf()

GF <- Fr[1,] # Guayana Francesa es la primera fila

# Ahora, se fue el hoyo

ggplot()+
  geom_sf(data = SA, fill = '#d4c9a8', color = '#a89f8c', linewidth = 0.3) +
  geom_sf(data=GF, fill='yellow')+
  theme(
    panel.background = element_rect(fill = "#b8d4e8"),
    panel.grid.major = element_line(color = "white", linewidth = 0.3)
  )

# Crear un mapa de extracción de agua entre países de Sudamérica

SAmapa <- ggplot()+
  # Primero, Sudameríca
  geom_sf(data = SA, aes(fill=extraccionAgua), color = "white", linewidth = 0.3) +
  # Cambiar el escalo de colores
  scale_fill_viridis_c(option = "viridis", 
                       direction = -1,
                       limits=c(0,20),
                       na.value = 'gray80')+ 
  # Augmentar Guayana Frencesca
  geom_sf(data=GF, fill='gray80', color='white')+
  theme(
    panel.background = element_rect(fill = "#b8d4e8"),
    panel.grid.major = element_line(color = "white", linewidth = 0.3)
  )+
  labs(fill='Extracción\nde agua, %')+
  # Limitar el extento del mapa 
  coord_sf(xlim = c(-82, -34),
           ylim = c(-56, 13))+
  # Augmentar detalles finos
  annotation_scale(location='br')+
  annotation_north_arrow(style=north_arrow_fancy_orienteering, 
                         location='br', 
                         pad_y = unit(1, 'cm'))

SAmapa

# Paso 3: los ríos

rivers <- ne_download(scale = 10, type = "rivers_lake_centerlines", category = "physical", returnclass = "sf")

ggplot(data=rivers)+geom_sf()

# Crear una capa de solo ríos de Sudamérica
riversSA <- st_intersection(rivers, SA)

ggplot(data=riversSA)+geom_sf()

# Paso 4: augmentar el mapa con ríos

SAmapa+
  geom_sf(data=riversSA, color='gray35')+
  coord_sf(xlim = c(-82, -34),
           ylim = c(-56, 13))

# Paso 5: ahorrar una versión afuera del R

ggsave('SAriosYExtraccion.jpg', height=10, width=6, dpi=300)
