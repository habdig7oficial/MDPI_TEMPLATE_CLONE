library(terra)
library(raster)
library(circular)
#library(FDDPhase)
library(filters)

source("/home/schreiner/Projekte/IC/MDPI_template/Code/dFuncGierullEq7.R")
source("/home/schreiner/Projekte/IC/MDPI_template/Code/LInSARRFE.R")

# Importando imgem (imagem .tif)
data <- raster("./phi_raster_noisy.tif")
print(dim(data))
y <- raster::as.matrix(data)

#mapa de coerencia
map.coherence <- raster("./map_coherence_gierull.tif")
map.coherence <- raster::as.matrix(map.coherence)

#aplicar o filtro
img_LInSARRFE <- LInSARRFE(y, map.coherence, param=c(r=0.7, theta=0, L=16), eth=0.01)

#plot
par(mfrow = c(1, 2))
par(bty = 'n') # remove a borda
plot(rast(y),  main = "", legend = T, axes = FALSE, col = rainbow(256))
plot(rast(img_LInSARRFE),  main = "", legend = T, axes = FALSE, col = rainbow(256))
