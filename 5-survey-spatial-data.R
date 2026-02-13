
# ids for merging
ids <- c('X_uuid', 'country', 'farmer_id', 'crop_name')
path <- 'C:/# JVASCO/Working Papers/EiA Yield Gaps/'

# gyga-climate
gyga_cz <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates-gyga-cz.csv'))
gyga_cz <- subset(gyga_cz, select=-c(X_field_gps_latitude, X_field_gps_longitude, date_planting, date_harvest))

# agera5
agera5 <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates-agera5.csv'))

# soilgrids
sgrids <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates-soilgrids.csv'))
sgrids <- subset(sgrids, select=-c(X_field_gps_latitude, X_field_gps_longitude, date_planting, date_harvest))
sgrids$clay_silt <- sgrids$clay + sgrids$silt
sgrids$ecec <- sgrids$acid.exch + sgrids$bases.exch

# variables for analysis
x1 <- c('district', 'epa', "maize_plantpop_plha", "maize_yield_kgha", "soy_biomass_kgha", "soy_yield_kgha", 
        "plot_geotraced_area_m2", "crop_condition", "slope",  "date_planting", "date_harvest", 
        "seed_kgha", "seed_type", "nfert_kgha", "pfert_kgha", "kfert_kgha", "orgfert_yn",   # "variety_name_corr",
        "weed_mgt", "weeding_1st_das", "weeding_2nd_das", "diasease_damage", "pest_damage")
x2 <- c("season_days", "tmax_av", "tmax_max", "tmax_min", "tmax_cv", "tmin_av", "tmin_max", "tmin_min", "tmin_cv",               
        "tmean_av", "tmean_cv", "degree_day", "max_consec_summer_days",
        "rad_sum", "rain_sum", "rain_cv", "wet_days", "heavy_rain_days", "very_heavy_rain_days",
        "max_consec_wet_days", "max_consec_dry_days",
        'gyga_ai', 'gyga_gdd', 'gyga_tseas', 'clay_silt', 'SOC', 'pH', 'ecec')

# crop survey
crop <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean.csv'))
df_list <- list(crop, agera5, sgrids, gyga_cz)
crop_m <- Reduce(function(x, y) merge(x, y, by=ids, all.x=T), df_list)
print(paste0('original=', nrow(crop), ' // merged=', nrow(crop_m)))  
write.csv(crop_m, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-spatial.csv'), row.names=F)
# dataset for analysis
crop_m_analysis <- crop_m[c(ids, x1, x2)]
# remove NA in yield
maize <- subset(crop_m_analysis, crop_name=='maize' & !is.na(crop_m_analysis$maize_yield_kgha))
soybean <- subset(crop_m_analysis, crop_name=='soybean' & !is.na(crop_m_analysis$soy_yield_kgha))
crop_m_analysis <- rbind(maize, soybean)
# planting date to doy
crop_m_analysis$date_planting <- lubridate::yday(crop_m_analysis$date_planting)
crop_m_analysis$date_harvest <- lubridate::yday(crop_m_analysis$date_harvest)
# save file
write.csv(crop_m_analysis, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis.csv'), row.names=F)

# maize file
maize <- subset(crop_m_analysis, crop_name=='maize')
maize <- subset(maize, select=-c(crop_name, soy_biomass_kgha, soy_yield_kgha))
write.csv(maize, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-maize.csv'), row.names=F)

# soybean file
soybean <- subset(crop_m_analysis, crop_name=='soybean')
soybean <- subset(soybean, select=-c(crop_name, maize_plantpop_plha, maize_yield_kgha, nfert_kgha, pfert_kgha, kfert_kgha))
write.csv(soybean, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-soybean.csv'), row.names=F)
