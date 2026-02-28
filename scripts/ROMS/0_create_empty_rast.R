# Create an empty raster of study extent (i.e., all cells subsetted to less 
# than 100m depth to reflect habitat pref of red abs)
# This stops cellID issues when cropping. Ideally this will be used to make
# extent, CRS, res etc. consistent
# Jessica Bolin

library(terra)

# Where the processed rasters are stored
wd1 <- "/Users/admin/Dropbox/postdoc/research/mer_roms_fields/bottom_depth_apr25_jb/"
# Any file, they all have same parameters
r <- rast(paste0(wd1, "gfdltv_1990_oxygen.nc"))[[1]] 
plot(r)

r[cells(r)] <- 1 #overwite cell values with 1 (random number)
length(cells(r)) #1571 cells in California above 100m

terra::writeCDF(r, "scripts/ROMS/empty_rast/empty_roms_cali_100m.nc")



