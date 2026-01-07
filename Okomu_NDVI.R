library(rgee)


rgee::ee_Initialize(
  user = "ayoolajohnoluwafemi@gmail")

reticulate::py_install('earthengine-api==1.6.11', envname='rgee')

# ---------------------------------
# Load data
# ---------------------------------
s2 <- ee$ImageCollection("COPERNICUS/S2_HARMONIZED")

study_area <- ee$FeatureCollection(
  "projects/ee-ayoolajohnoluwafemi/assets/Okomu"
)

# ---------------------------------
# Filter Sentinel-2
# ---------------------------------
filtered <- s2$
  filterBounds(study_area)$
  filterDate("2020-09-30", "2020-11-01")

# ---------------------------------
# Simple cloud mask (safe)
# ---------------------------------
maskS2clouds <- function(image) {
  qa <- image$select("QA60")
  mask <- qa$bitwiseAnd(bitwShiftL(1, 10))$eq(0)
  
  image$
    updateMask(mask)$
    clip(study_area)
}

# ---------------------------------
# Apply mask and create composite
# ---------------------------------
filtered_masked <- filtered$map(maskS2clouds)
okomuComposite <- filtered_masked$median()

# ---------------------------------
# NDVI (study area only)
# ---------------------------------
ndvi <- okomuComposite$
  normalizedDifference(c("B8", "B4"))$
  rename("NDVI")$
  clip(study_area)

# ---------------------------------
# Visualization parameters
# ---------------------------------
ndviVis <- list(
  min = 0,
  max = 0.6,
  palette = c(
    "FFFFFF", "CE7E45", "DF923D", "F1B555", "FCD163", "99B718",
    "74A901", "66A000", "529400", "3E8601", "207401", "056201",
    "004C00", "023B01", "012E01", "011D01", "011301"
  )
)

rgbVis <- list(
  min = 0.0, max = 3000,
  bands = c("B4", "B3", "B2"),
  gamma = c(0.95, 1.1, 1)
)

agriculture <- list(
  min = 0.0, max = 3000,
  bands = c("B11", "B8", "B2"),
  gamma = c(0.95, 1.1, 1)
)

rocks <- list(
  min = 0.0, max = 3000,
  bands = c("B12", "B11", "B4"),
  gamma = c(0.95, 1.1, 1)
)

colorInfrared <- list(
  min = 0.0, max = 3000,
  bands = c("B8", "B4", "B3"),
  gamma = c(0.95, 1.1, 1)
)

# ---------------------------------
# Boundary style
# ---------------------------------
boundaryVis <- list(
  color = "red",
  fillColor = "00000000",  # transparent fill
  width = 2
)

# ---------------------------------
# Map visualization
# ---------------------------------
Map$centerObject(study_area, 11)

# NDVI layer (visible)
Map$addLayer(ndvi, ndviVis, "NDVI (Okomu, 2020)", shown = TRUE)

# Study area boundary (visible)
Map$addLayer(study_area, boundaryVis, "Okomu Boundary", shown = TRUE)

# Optional Sentinel-2 composites (toggleable)
Map$addLayer(okomuComposite, rgbVis, "Composite (B4-B3-B2)", shown = FALSE)
Map$addLayer(okomuComposite, agriculture, "Agriculture (B11-B8-B2)", shown = FALSE)
Map$addLayer(okomuComposite, colorInfrared, "Color Infrared (B8-B4-B3)", shown = FALSE)
Map$addLayer(okomuComposite, rocks, "Rocks (B12-B11-B4)", shown = FALSE)
