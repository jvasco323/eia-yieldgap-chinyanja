
# set variables
path <- 'C:/# JVASCO/Working Papers/EiA Yield Gaps/'
path2 <- paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates.csv')
latlon <- c('X_field_gps_longitude', 'X_field_gps_latitude')
data <- read.csv(paste0(path2))

# get agera5 data
source(paste0(path, '0-generic-functions/f-agera5-data.R'))
w1 <- agera5_master(df=data, id=data$X_uuid, id_var='X_uuid', latlon=latlon, sowing='date_planting', harvest='date_harvest',
                    start_dt=as.Date("2020-01-01"), end_dt=as.Date("2023-12-31"), w_variables=c('srad', 'tmax', 'tmin', 'prec'),
                    path=paste0(path, '2-geodata-layers'))
data <- merge(data, do.call(rbind, lapply(unique(w1$id), function(x){agera5_vars(df=w1, field=x)})), by.x='X_uuid', by.y='field')
data <- subset(data, select=-c(X_field_gps_latitude, X_field_gps_longitude, date_planting, date_harvest))
write.csv(data, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-gps-coordinates-agera5.csv'), row.names=F)
