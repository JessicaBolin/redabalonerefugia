# California place names for use with tmap

# Crescent City
# Eureka
# Shelter Cove
# Fort Bragg
# Point Arena
# Bodega Bay
# San Francisco
# Half Moon Bay
# Monterey
# Morro Bay
# Point Conception
# Santa Barbara
# L.A. 
# Dana Point
# San Diego 


# Dependencies ------------------------------------------------------------

library(sf)

make_point <- function(longitude, latitude, id) {
  assign(paste0(id, "_sf"), 
         st_as_sf(data.frame(longitude, latitude, id), 
                  coords = c("longitude", "latitude"), 
                  crs = 4326),
         envir = globalenv())
}

# Sf objects --------------------------------------------------------------

# NorCal
make_point(-124.208, 41.75, "Crescent City")
make_point(-124.16, 40.79, "Eureka")
make_point(-124.08, 40.03, "Shelter Cove")
make_point(-123.80, 39.44, "Fort Bragg")
make_point(-123.802, 39.3078, "Mendocino")
make_point(-123.7789, 39.2293, "Albion")

make_point(-123.69, 38.90, "Point Arena")
make_point(-123.05, 38.33, "Bodega Bay")
make_point(-122.44, 37.77, "San Francisco")
make_point(-123.114, 38.449, "Jenner")
make_point(-123.0756, 38.371, "Carmet")

# Central Cal
make_point(-122.42, 37.46, "Half Moon Bay")
make_point(-121.89, 36.6, "Monterey")
make_point(-121.812, 36.27, "Big Sur")
make_point(-120.94, 35.36, "Morro Bay")

# SoCal
make_point(-120.44, 34.45, "Point Conception")
make_point(-120.2001, 34.477, "Gaviota")
make_point(-119.67, 34.41, "Santa Barbara")
make_point(-117.96, 34.05, "L.A.")
make_point(-117.273, 32.831, "La Jolla")
