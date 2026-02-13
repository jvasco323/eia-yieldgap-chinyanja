
# load machine learning workflow
path <- 'C:/# JVASCO/Working Papers/EiA Yield Gaps/'
path1 <- '3-output-files/maize-soy-chinyanja/machine-learning/'
source(paste0(path, "0-generic-functions/f-automl-h2o.R"))

# maize data
maize <- read.csv(paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-maize.csv"))
maize$date_planting <- ifelse(maize$date_planting < 250, 365+maize$date_planting, maize$date_planting)
maize$cc_yield_tha <- maize$maize_yield_kgha / 1000
maize <- subset(maize, select=-c(maize_yield_kgha))
maize <- subset(maize, !is.na(weeding_1st_das))

# soybean data
soybean <- read.csv(paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-soybean.csv"))
soybean$date_planting <- ifelse(soybean$date_planting < 250, 365+soybean$date_planting, soybean$date_planting)
soybean$cc_yield_tha <- soybean$soy_yield_kgha / 1000
soybean <- subset(soybean, select=-c(soy_yield_kgha))
soybean <- subset(soybean, !is.na(weeding_1st_das))

# ------------------------------------------------------------------------------
# load data
datasets <- function(){
  crop_list <- list(maize=maize, soybean=soybean)
  crop_names <- names(crop_list)
  df_final_list <- list() 
  for(crop in crop_names){
    df <- crop_list[[crop]]
    df <- df %>% mutate(ID = 1:n()) %>% relocate(ID, .before = 1)
    write.csv(df, file=paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-", crop, "-ID.csv"), row.names = F)
    excl_set1 <- c('X_uuid', 'country', 'farmer_id', 'district', 'epa', 'plot_geotraced_area_m2', 
                   'date_harvest', 'weeding_2nd_das', 'crop_condition')
    excl_set2 <- c('ecec', "gyga_ai", "gyga_gdd", "gyga_tseas", "degree_day",
                   "tmin_max", "tmax_max", "tmax_min", "tmin_min", "tmin_cv", "tmax_cv", 
                   "tmean_cv", "tmean_av", "wet_days", "heavy_rain_days", "very_heavy_rain_days", 
                   "max_consec_summer_days", "max_consec_wet_days", "max_consec_dry_days")
    if(crop=='soybean'){excl_set3 <- c('soy_biomass_kgha')} else{excl_set3 <- c()}
    to_exclude <- c(excl_set1, excl_set2, excl_set3)
    df_final <- dplyr::select(df, !all_of(to_exclude))
    df_final_list[[crop]] <- df_final
    }
  return(df_final_list)
  }

# ------------------------------------------------------------------------------
# function to run h2o
run_h2o <- function(max_models, max_runtime_secs, export_dir){
  # initialize server
  h2o.init(nthreads=-1) # means to use all the cores
  for(crop in names(data)){
    message <- paste0("Crop: ", toupper(crop), "\n")
    cat(message)
    y_var <- "cc_yield_tha" 
    df_final <- data[[crop]]
    # preprocess data
    prepro <- suppressWarnings(preprocess_data(df_final, y_var, rfe=F))
    df_train <- prepro[[1]]
    df_test <- prepro[[2]]
    df_split <- prepro[[3]]
    recipe <- prepro[[4]]
    prep_recipe <- prepro[[5]]
    advanced_h2o(prep_recipe, df_test, crop, y_var, seed=123, max_models=max_models, max_runtime_secs=max_runtime_secs, export_dir=export_dir)
  }
}

# ------------------------------------------------------------------------------
# run pipeline
data <- datasets()
run_h2o(max_models=500, max_runtime_secs=900, export_dir=paste0(path, path1))
