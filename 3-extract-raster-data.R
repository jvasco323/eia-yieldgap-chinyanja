
# define variables 
path <- 'C:/# JVASCO/Working Papers/EiA Yield Gaps/'
path2 <- paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates.csv')
vars <- c('X_uuid', 'country', 'farmer_id', 'crop_name')
latlon <- c('X_field_gps_longitude', 'X_field_gps_latitude')

# gyga climate
source(paste0(path, '0-generic-functions/f-gyga-data.R'))
df_gyga <- gyga_cz(df=read.csv(path2), latlon=latlon, path=paste0(path, '2-geodata-layers/gyga_cz'))
write.csv(df_gyga, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates-gyga-cz.csv'), row.names=F)

# soilgrids
source(paste0(path, '0-generic-functions/f-soilgrids-data.R'))
df_soil <- sgrids(df=read.csv(path2), latlon=latlon, path=paste0(path, '2-geodata-layers'))
write.csv(df_soil, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates-soilgrids.csv'), row.names=F)
