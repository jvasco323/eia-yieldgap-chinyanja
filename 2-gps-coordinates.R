
# ------------------------------------------------------------------------------
# ids for merging
ids <- c('X_uuid', 'country', 'farmer_id', 'crop_name')
oth <- c('X_field_gps_latitude', 'X_field_gps_longitude', 'date_planting', 'date_harvest')

# ------------------------------------------------------------------------------
# survey data
path <- 'C:/# JVASCO/Working Papers/EiA Yield Gaps/'
moz <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-moz.csv'))
mwi_zmb <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-mwi-zmb.csv'))
both <- rbind(moz, mwi_zmb)
write.csv(both, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean.csv'), row.names=F)

# ------------------------------------------------------------------------------
# map

all <- geodata::gadm(c('MOZ', 'MWI', 'ZMB'), level=0, path=paste0(path, '2-geodata-layers'))
zmb <- geodata::gadm('ZMB', level=2, path=paste0(path, '2-geodata-layers'))
mwi <- geodata::gadm('MWI', level=1, path=paste0(path, '2-geodata-layers'))
moz <- geodata::gadm('MOZ', level=2, path=paste0(path, '2-geodata-layers'))
zmb <- subset(zmb, zmb$NAME_2 == 'Chipata' | zmb$NAME_2 == 'Lundazi' | zmb$NAME_2 == 'Sinda' | zmb$NAME_2 == 'Katete' | zmb$NAME_2 == 'Chadiza' | zmb$NAME_2 == 'Petauke' | zmb$NAME_2 == 'Chipangali' | zmb$NAME_2 == 'Chasefu' | zmb$NAME_2 == 'Lumezi' | zmb$NAME_2 == 'Kasenengwa' | zmb$NAME_2 == 'Vubwi' | zmb$NAME_2 == 'Mambwe')
mwi <- subset(mwi, mwi$NAME_1 == 'Dedza' | mwi$NAME_1 == 'Lilongwe' | mwi$NAME_1 == 'Kasungu' | mwi$NAME_1 == 'Mchinji' | mwi$NAME_1 == 'Salima' | mwi$NAME_1 == 'Dowa' | mwi$NAME_1 == 'Ntcheu' | mwi$NAME_1 == 'Mwanza' | mwi$NAME_1 == 'Nkhotakota' | mwi$NAME_1 == 'Balaka' | mwi$NAME_1 == 'Neno' | mwi$NAME_1 == 'Ntchisi')
moz <- subset(moz, moz$NAME_2 == 'Angónia' | moz$NAME_2 == 'Zumbu' | moz$NAME_2 == 'Moatize' | moz$NAME_2 == 'Maravia' | moz$NAME_2 == 'Chifunde' | moz$NAME_2 == 'Tsangano' | moz$NAME_2 == 'Macanga' | moz$NAME_2 == 'Chiuta')
cty <- rbind(zmb, mwi, moz)
cland <- geodata::cropland(source='QED', path=paste0(path, '2-geodata-layers'))
cland <- terra::crop(cland, cty, mask=T)
png(paste0(path, '3-output-files/maize-soy-chinyanja/descriptive-stats/map.png'), units='in', 
    width=6, height=6, res=1000)
df_agg <- aggregate(both[c('X_field_gps_longitude', 'X_field_gps_latitude')], by=list('country'=both$country, 'epa'=both$epa), FUN=mean, na.rm=T)
mwi <- subset(df_agg, country=='Malawi')
moz <- subset(df_agg, country=='Mozambique')
zmb <- subset(df_agg, country=='Zambia')
terra::plot(cty, mar=c(1.5,1.5,2,1), clip=F, col='white', main='', panel.first=grid(col="gray", lty="solid"), pax=list(cex.axis=1.6))
terra::plot(cland, breaks=c(0,0.2,0.4,0.6,0.8,1), legend=F, col=colorspace::lighten(rev(terra::map.pal('grass',20)), 0.2)[c(1,4,8,12,16,20)], axes=F, add=T)
terra::plot(terra::aggregate(cty, by = "COUNTRY", dissolve=T), add=T, border='white', lwd=4)
terra::plot(cty, add=T, border='black', lwd=1)
terra::points(mwi$X_field_gps_longitude, mwi$X_field_gps_latitude, cex=2, pch=21, col=viridis::inferno(14)[3], bg=viridis::inferno(14, alpha=0.7)[4])
terra::points(moz$X_field_gps_longitude, moz$X_field_gps_latitude, cex=2, pch=21, col=viridis::inferno(14)[7], bg=viridis::inferno(14, alpha=0.7)[8])
terra::points(zmb$X_field_gps_longitude, zmb$X_field_gps_latitude, cex=2, pch=21, col=viridis::inferno(14)[11], bg=viridis::inferno(14, alpha=0.7)[12])
legend(30.15, -11.65, bty='y', bg='white', cex=1, ncol=1, box.col="white", title="Cropland\npresence (%)", 
       legend=c('< 20', '20 - 40', '40 - 60', '60 - 80', '> 80'), 
       fill=colorspace::lighten(rev(terra::map.pal('grass',20)), 0.2)[c(1,4,8,12,16,20)], horiz=F)
legend("top", inset=c(0, -0.085), xpd=T, bty='n', ncol=3, legend=c('Malawi', 'Mozambique', 'Zambia'), pch=21, cex=1.1, pt.cex = 1.5,
       col=c(viridis::inferno(14)[3], viridis::inferno(14)[7], viridis::inferno(14)[11]), 
       pt.bg=c(viridis::inferno(14)[4], viridis::inferno(14)[8], viridis::inferno(14)[12]))
dev.off()

# ------------------------------------------------------------------------------
# save file
data <- both[,c(ids, oth)]
write.csv(data, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates.csv'), row.names=F)
