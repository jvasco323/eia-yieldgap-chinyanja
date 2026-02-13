
# ------------------------------------------------------------------------------
# household master 

# file names
path <- 'D:/# Jvasco/Working Papers/EiA Yield Gaps/'
moz_file <- 'farmer_segmentation_July_2023_Sol_Use_Case_8_portuguese_2024_01_03_11_43_29_645232.xlsx'
mwi_file <- 'farmer_segmentation_July_2023_Sol_Use_Case_5_2024_05_23_08_28_09_159567.xlsx'
zam_file <- 'farmer_segmentation_July_2023_Sol_Use_Case_7_2024_05_23_08_24_17_162171.xlsx'

# columns to keep
id_cols <- c("use_case_name", "today", "country", "admin_1", "_uuid", "_index", "latitude", "longitude")
hh_cols <- c("beneficiary", "count_infants", "count_children_2_4", "count_children_5_14", "count_adults", "hh_age")                                                          
areas_cols <- c("farmsize_ha", "cultland_ha", "ownland_ha", "maize_ha", "soybean_ha", "maize_areashare", "soybean_areashare")
crops_cols <- c("crop_cultivated_all")
prod_cols <- c("total_kg", "maize_kg", "soybean_kg", "other_legumes_kg")
sold_cols <- c("total_sold_kg", "maize_sold_kg", "soybean_sold_kg", "other_legumes_sold_kg")
fertuse_cols <- c("fertiliser_amount", "fertiliser_units", "fertiliser_type", "access_fertilizers", "constraint_fertilizers", "access_organic_inputs", "inputspurchase", "Fertilizer_use_subsidy", "subsidized_fert_kg")
mpract_cols <- c("Agric_Inputs", "cultivated_forages_yn", "manage_trees", "till_land", "tillage_power", "intercrop_legumes", "legume_importance", "use_legumes_fertility", "agroforestry", "land_irrigated", "water_cons_practices", "water_limited_rainfed", "rhizobial", "rhizobial_apply", "rhizobial_access")
fallow_cols <- c("erosion_problem", "soil_fert_problem", "clear_land", "clear_land_5yrs", "years_fallow")
livest_cols <- c("livestock_owners", "livestock_heads_cattle", "livestock_heads_sheep", "livestock_heads_goats", "livestock_heads_pigs", "livestock_heads_chicken", "livestock_heads_otherpoultry")
draught_cols <- c("draught_use", "draught_use_rent", "plough_cattle_rentout")
foodav_cols <- c("foodshortagetime", "food_worst_month", "food_best_month", "_1st_choice_food", "_2nd_choice_food", "_3rd_choice_food")   
offarm_cols <- c("offfarm_incomes_any", "offfarm_incomes", "offfarm_incomes_other", "offfarm_income_proportion", "coop_incomeuse", "outgoing_remittances", "incoming_remittances")
assets_cols <- c("building_hh", "leisure_items_hh", "big_items_hh", "other_land_hh", "vehicles_non_motorized_hh", "vehicles_motorized_hh", "asset_house", "asset_ownhouse", "asset_electricity", "asset_cookingfuel", "asset_lightsource")
labour_cols <- c("hh_prod_workers", "hh_hirelab", "hh_selllab", "work_other_farms", "labour_constraints", "Labor_regime", "Struggle_hire_ganyu", "Struggle_sell_ganyu")
advice_cols <- c("devices", "devices_type", "phone_network_residence", "phone_network_village", "internet_residence", "internet_village", "social_media_frequency", "ag_apps", "advice_crpselection", "advice_residue_mgt", "advice_fert", "advice_land_prep")
prefer_cols <- c("preference_seeds", "preference_fert", "preference_FYM", "preference_compost", "preference_insecticides", "preference_fungicides", "preference_herbicides", "preference_pumps", "csa_certseed", "csa_seedbank", "csa_dtvar", "csa_smallgrain", "csa_croprot", "csa_inter", "csa_cover", "csa_mulch", "csa_ipm", "csa_organic", "csa_irrig", "csa_plantdens")
list_cols <- c(id_cols, hh_cols, areas_cols, crops_cols, prod_cols, sold_cols, fertuse_cols, mpract_cols, fallow_cols, livest_cols, draught_cols, foodav_cols, offarm_cols, assets_cols, labour_cols, advice_cols, prefer_cols)

# function to load data
load_data <- function(cty_file){
  # ---------
  # main file
  country_full <- readxl::read_xlsx(paste0(path, '1-field-data/maize-soy-chinyanja/raw/', cty_file), sheet='EiA_AddOn_Full_Survey_Solidarid')[c(-1),]
  country <- country_full[,colSums(is.na(country_full)) < nrow(country_full)]
  cols_to_remove <- apply(country, 2, function(col) all(is.na(col) | col == FALSE))
  country <- country[, !cols_to_remove]
  # numeric columns
  numeric_cols <- c("hh_prod_workers", "livestock_heads_cattle", "livestock_heads_sheep", "livestock_heads_goats", "livestock_heads_pigs", "livestock_heads_chicken", "livestock_heads_otherpoultry", "fertiliser_amount", "count_infants", "count_children_2_4", "count_children_5_14", "count_adults", "hh_age")                                                          
  country[numeric_cols] <- lapply(country[numeric_cols], as.numeric)
  country[numeric_cols] <- lapply(country[numeric_cols], function(x) ifelse(is.na(x), 0, x))
  # variable cleaning
  country <- subset(country, beneficiary == 'beneficiary' | beneficiary == 'Non_beneficiary')
  country <- subset(country, !is.na(livestock_owners) & livestock_owners!='no_answer')
  country$outgoing_remittances[country$outgoing_remittances=='no_answer'] <- 'None'
  country$incoming_remittances[country$incoming_remittances=='no_answer'] <- 'None'
  country$preference_pumps[country$preference_pumps=='No'] <- 'Dislike'
  country$incoming_remittances[is.na(country$incoming_remittances)] <- 'None'
  cols <- c("csa_certseed", "csa_seedbank", "csa_dtvar", "csa_smallgrain", "csa_croprot", "csa_inter", "csa_cover", "csa_mulch", "csa_ipm", "csa_organic", "csa_irrig", "csa_plantdens", 'advice_crpselection', 'advice_residue_mgt',	'advice_fert', 'advice_land_prep', "ag_apps", "phone_network_residence", "labour_constraints", "work_other_farms", "access_organic_inputs", "till_land", "legume_importance", "use_legumes_fertility", "land_irrigated", "erosion_problem", "soil_fert_problem", "clear_land", "clear_land_5yrs", "offfarm_income_proportion", "incoming_remittances", "building_hh", "leisure_items_hh", "big_items_hh", "other_land_hh", "vehicles_non_motorized_hh", "vehicles_motorized_hh", "Fertilizer_use_subsidy", "Agric_Inputs")
  country[cols] <- lapply(country[cols], function(x) ifelse(x=='no_answer', 'No', x))
  cols <- c('advice_crpselection', 'advice_residue_mgt',	'advice_fert', 'advice_land_prep', "intercrop_legumes", "preference_pumps", "draught_use_rent", "plough_cattle_rentout")
  country[cols] <- lapply(country[cols], function(x) ifelse(is.na(x), 'No', x))
  cols <- c('food_worst_month', 'food_best_month')
  country[cols] <- lapply(country[cols], function(x) ifelse(is.na(x), 'no_answer', x))
  # ------------------
  # fertilizer subsidy
  country_fert_raw <- readxl::read_xlsx(paste0(path, '1-field-data/maize-soy-chinyanja/raw/', cty_file), sheet='Fertilizer_use_subsidytype_boug')[c(-1),]
  country_fert <- country_fert_raw[,colSums(is.na(country_fert_raw)) < nrow(country_fert_raw)]
  cols_to_remove <- c('_index', '_parent_table_name')
  country_fert <- country_fert[, !(colnames(country_fert) %in% cols_to_remove)]
  country_fert$Fertilizer_use_subsidytype_qty <- as.numeric(country_fert$Fertilizer_use_subsidytype_qty)
  country_fert$Fertilizer_use_subsidytype_qty <- ifelse(country_fert$Fertilizer_use_subsidytype_qty > 50, NA, country_fert$Fertilizer_use_subsidytype_qty)
  country_fert$subsidized_fert_kg <- country_fert$Fertilizer_use_subsidytype_qty * 50
  country_fert <- aggregate(country_fert$subsidized_fert_kg, by=list('_parent_index'=country_fert$`_parent_index`), FUN=sum, na.rm=T)
  names(country_fert)[2] <- 'subsidized_fert_kg' 
  country <- merge(country, country_fert, by.x='_index', by.y='_parent_index', all.x=T)
  # ---------------
  # cultivated land
  country_land_raw <- readxl::read_xlsx(paste0(path, '1-field-data/maize-soy-chinyanja/raw/', cty_file), sheet='hh_plots_repeat')[c(-1),]
  country_land <- country_land_raw[,colSums(is.na(country_land_raw)) < nrow(country_land_raw)]
  cols_to_remove <- apply(country_land, 2, function(col) all(is.na(col) | col == FALSE))
  country_land <- country_land[, !cols_to_remove]
  country_land$unitland <- ifelse(country_land$unitland == 'other', country_land$areaunits_other, country_land$unitland)
  if(cty_file==mwi_file){
    country_land$plot_size_ha <- ifelse(country_land$unitland=='acres', as.numeric(country_land$plot_size) * 0.4046856, as.numeric(country_land$plot_size)) 
    country_land <- subset(country_land, plot_size_ha < 10)
  } else if(cty_file==moz_file){
    acre <- c('acres', 'Acre', 'Ecra', "Metros quadrados (acre)")
    m2 <- c("M2", "m2", "metros quadrados", "Metros quadardos", "Metros quadros", "Metro ao quadrado", "Metros quadrados",
            "Metro quadrado", "Metros", "Metro", "Metros ao quadro", "Metros quadrados.",
            "Metros quadrado", "metros quadrado", "Metros ao quadrado", "M²", "metro quadrado")
    ha <- c("Meio Hectare", "Meio hectare", "Meio hectar", "Um quarto de meio hectare", "Uma quarto de meio hectare", "A proximidamente 1hectare", "Aproximadamente 1hectare", "Aproximadamente 1h")
    country_land$plot_size_ha <- ifelse(country_land$unitland %in% acre, as.numeric(country_land$plot_size) * 0.4046856, NA) 
    country_land$plot_size_ha <- ifelse(country_land$unitland %in% m2, as.numeric(country_land$plot_size) / 10000, as.numeric(country_land$plot_size_ha)) 
    country_land$plot_size_ha <- ifelse(country_land$unitland %in% ha, as.numeric(country_land$plot_size), as.numeric(country_land$plot_size_ha)) 
    country_land <- subset(country_land, plot_size_ha < 10)
  } else if(cty_file==zam_file){
    acre <- c('acres')
    lima <- c("One lima", "Lima")
    half_lima <- c("Half Lima", "Half Iima", "Half lima")
    ha <- c('Hectare (ha)')
    country_land$plot_size_ha <- ifelse(country_land$unitland %in% acre, as.numeric(country_land$plot_size) * 0.4046856, NA) 
    country_land$plot_size_ha <- ifelse(country_land$unitland %in% lima, as.numeric(country_land$plot_size) * 0.25, as.numeric(country_land$plot_size_ha)) 
    country_land$plot_size_ha <- ifelse(country_land$unitland %in% half_lima, as.numeric(country_land$plot_size) * 0.25 / 2, as.numeric(country_land$plot_size_ha)) 
    country_land$plot_size_ha <- ifelse(country_land$unitland %in% ha, as.numeric(country_land$plot_size), as.numeric(country_land$plot_size_ha)) 
    country_land <- subset(country_land, plot_size_ha < 10) }
  country_land$plot_cultivated <- ifelse(country_land$plot_cultivated == 'Yes', 1, 0)
  country_land$plot_tenure_status <- ifelse(country_land$plot_tenure_status == 'own_land', 1, 0)
  farmsize_ha <- aggregate(country_land$plot_size_ha, by=list('_parent_index'=country_land$`_parent_index`), FUN=sum, na.rm=T); names(farmsize_ha)[2] <- 'farmsize_ha'
  cultland_ha <- aggregate(country_land$plot_size_ha*country_land$plot_cultivated, by=list('_parent_index'=country_land$`_parent_index`), FUN=sum, na.rm=T); names(cultland_ha)[2] <- 'cultland_ha'
  ownland_ha <- aggregate(country_land$plot_size_ha*country_land$plot_tenure_status, by=list('_parent_index'=country_land$`_parent_index`), FUN=sum, na.rm=T); names(ownland_ha)[2] <- 'ownland_ha'
  maize <- subset(country_land, grepl("maize", country_land$plot_crops))
  soybean <- subset(country_land, grepl("soybean", country_land$plot_crops))
  maize_ha <- aggregate(maize$plot_size_ha, by=list('_parent_index'=maize$`_parent_index`), FUN=sum, na.rm=T); names(maize_ha)[2] <- 'maize_ha'
  soybean_ha <- aggregate(soybean$plot_size_ha, by=list('_parent_index'=soybean$`_parent_index`), FUN=sum, na.rm=T); names(soybean_ha)[2] <- 'soybean_ha'
  dfs <- list(farmsize_ha, cultland_ha, ownland_ha, maize_ha, soybean_ha)
  area_calcs <- Reduce(function(x, y) merge(x, y, all=T, by='_parent_index'), dfs)
  area_calcs$maize_areashare <- 100 * area_calcs$maize_ha/area_calcs$cultland_ha
  area_calcs$soybean_areashare <- 100 * area_calcs$soybean_ha/area_calcs$cultland_ha
  area_calcs[is.na(area_calcs)] <- 0
  country <- merge(country, area_calcs, by.x='_index', by.y='_parent_index', all.x=T)
  # -------------
  # crop disposal
  country_crops_raw <- readxl::read_xlsx(paste0(path, '1-field-data/maize-soy-chinyanja/raw/', cty_file), sheet='crop_repeat')[c(-1),]
  country_crops <- country_crops_raw[,colSums(is.na(country_crops_raw)) < nrow(country_crops_raw)]
  cols_to_remove <- apply(country_crops, 2, function(col) all(is.na(col) | col == FALSE))
  country_crops <- country_crops[, !cols_to_remove]
  country_crops$crop_yield_units <- ifelse(country_crops$crop_yield_units == 'other', country_crops$crop_yield_units_other, country_crops$crop_yield_units)
  if(cty_file==zam_file){
    kg <- c("kg")
    kg50 <- c("sacks_50kg", '50 kgs unshelled bags', 'Unshelled 50kgs bags', '50 Kgs bag unshelled')
    kg100 <- c('sacks_100kg')
    oxcart <- c('oxcart_250_to_500_kg')
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg, as.numeric(country_crops$crop_yield), NA) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg50, as.numeric(country_crops$crop_yield) * 50, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg100, as.numeric(country_crops$crop_yield) * 100, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% oxcart, as.numeric(country_crops$crop_yield) * 350, country_crops$yield_kg) 
  } else if(cty_file==mwi_file){
    kg <- c("kg")
    kg50 <- c("sacks_50kg")
    kg100 <- c('sacks_100kg')
    oxcart <- c('oxcart_250_to_500_kg')
    ton <- c("tonnes")
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg, as.numeric(country_crops$crop_yield), NA) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg50, as.numeric(country_crops$crop_yield) * 50, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg100, as.numeric(country_crops$crop_yield) * 100, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% oxcart, as.numeric(country_crops$crop_yield) * 400, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% ton, as.numeric(country_crops$crop_yield) * 100, country_crops$yield_kg) 
  } else if(cty_file==moz_file){
    kg <- c("kg")
    kg25 <- c('25kg')
    kg50 <- c("sacks_50kg")
    kg100 <- c('sacks_100kg')
    oxcart <- c('oxcart_250_to_500_kg')
    ton <- c("tonnes")
    oth <- c('22 fardo de tabaco de 43kg')
    
    # aa <- subset(country_crops, crop_name == 'soybean')[c('crop_yield', 'crop_yield_units', 'yield_kg')]
    # boxplot(country_crops$yield_kg~country_crops$crop_name, ylim=c(0,4000))
    
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg, as.numeric(country_crops$crop_yield), NA) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg & as.numeric(country_crops$crop_yield) < 10, as.numeric(country_crops$crop_yield) * 50, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg25, as.numeric(country_crops$crop_yield) * 25, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg50, as.numeric(country_crops$crop_yield) * 50, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% kg100, as.numeric(country_crops$crop_yield) * 100, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% oxcart, as.numeric(country_crops$crop_yield) * 350, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% ton, as.numeric(country_crops$crop_yield) * 100, country_crops$yield_kg) 
    country_crops$yield_kg <- ifelse(country_crops$crop_yield_units %in% oth, as.numeric(country_crops$crop_yield) * 43, country_crops$yield_kg) }
  # calculate total crop production
  crop_kg <- aggregate(country_crops$yield_kg, by=list('_parent_index'=country_crops$`_parent_index`, 'crop'=country_crops$crop_name), FUN=sum, na.rm=T); names(crop_kg)[3] <- 'crop_kg'
  crop_kg <- reshape2::dcast(crop_kg, `_parent_index` ~ crop, value.var='crop_kg')
  crop_kg$total <- rowSums(crop_kg[, !(names(crop_kg)%in%c('_parent_index'))], na.rm=T)
  if(cty_file==moz_file){
    crop_kg$other_legumes <- rowSums(crop_kg[c('beansCommon', 'cowpea', 'groundnuts')], na.rm=T)
  } else if(cty_file==mwi_file){
    crop_kg$other_legumes <- rowSums(crop_kg[c('beansBush', 'peas', 'groundnuts')], na.rm=T)
  } else if(cty_file==zam_file){
    crop_kg$other_legumes <- rowSums(crop_kg[c('beansClimbing', 'peas', 'groundnuts')], na.rm=T) }
  crop_kg <- crop_kg[c('_parent_index', 'total', 'maize', 'soybean', 'other_legumes')]
  crop_kg[is.na(crop_kg)] <- 0
  names(crop_kg)[2:5] <- paste0(names(crop_kg)[2:5], '_kg')
  # convert categorical to value with assumptions
  country_crops$crop_consumed_prop[is.na(country_crops$crop_consumed_prop)] <- 0
  country_crops$crop_consumed_prop <- ifelse(country_crops$crop_consumed_prop=='Half', 0.5,
                                             ifelse(country_crops$crop_consumed_prop=='UnderHalf', 0.3,
                                                    ifelse(country_crops$crop_consumed_prop=='Little', 0.15,
                                                           ifelse(country_crops$crop_consumed_prop=='Most', 0.8,
                                                                  ifelse(country_crops$crop_consumed_prop=='All', 1,
                                                                         ifelse(country_crops$crop_consumed_prop=='None', 0, country_crops$crop_consumed_prop))))))
  country_crops$crop_sold_prop[is.na(country_crops$crop_sold_prop)] <- 0
  country_crops$crop_sold_prop <- ifelse(country_crops$crop_sold_prop=='Half', 0.5,
                                         ifelse(country_crops$crop_sold_prop=='UnderHalf', 0.3,
                                                ifelse(country_crops$crop_sold_prop=='Little', 0.15,
                                                       ifelse(country_crops$crop_sold_prop=='Most', 0.8,
                                                              ifelse(country_crops$crop_sold_prop=='All', 1,
                                                                     ifelse(country_crops$crop_sold_prop=='None', 0, country_crops$crop_sold_prop))))))
  # estimated sold crop production only, market engagement
  # but the same could be done for consumed, livestock, and seed
  country_crops$sold_kg <- country_crops$yield_kg*as.numeric(country_crops$crop_sold_prop)
  crop_sold_kg <- aggregate(country_crops$sold_kg, by=list('_parent_index'=country_crops$`_parent_index`, 'crop'=country_crops$crop_name), FUN=sum, na.rm=T); names(crop_sold_kg)[3] <- 'crop_kg'
  crop_sold_kg <- reshape2::dcast(crop_sold_kg, `_parent_index` ~ crop, value.var='crop_kg')
  crop_sold_kg$total <- rowSums(crop_sold_kg[, !(names(crop_sold_kg)%in%c('_parent_index'))], na.rm=T)
  if(cty_file==moz_file){
    crop_sold_kg$other_legumes <- rowSums(crop_sold_kg[c('beansCommon', 'cowpea', 'groundnuts')], na.rm=T)
  } else if(cty_file==mwi_file){
    crop_sold_kg$other_legumes <- rowSums(crop_sold_kg[c('beansBush', 'peas', 'groundnuts')], na.rm=T) 
  } else if(cty_file==zam_file){
    crop_sold_kg$other_legumes <- rowSums(crop_sold_kg[c('beansClimbing', 'peas', 'groundnuts')], na.rm=T) }
  crop_sold_kg <- crop_sold_kg[c('_parent_index', 'total', 'maize', 'soybean', 'other_legumes')]
  crop_sold_kg[is.na(crop_sold_kg)] <- 0
  names(crop_sold_kg)[2:5] <- paste0(names(crop_sold_kg)[2:5], '_sold_kg')
  # merge with country
  country <- merge(country, crop_kg, by.x='_index', by.y='_parent_index', all.x=T)
  country <- merge(country, crop_sold_kg, by.x='_index', by.y='_parent_index', all.x=T)
  # ------
  # return
  return(country) }

# load data
moz <- load_data(moz_file)
mwi <- load_data(mwi_file)
zam <- load_data(zam_file)

# select columns and bind countries
moz <- moz[,list_cols]
mwi <- mwi[,list_cols]
zam <- zam[,list_cols]
all_survey <- rbind(moz, mwi, zam)
map <- sf::st_as_sf(all_survey, coords = c("longitude", "latitude"), crs = 4326)
mapview::mapview(map, zcol='admin_1')

# calculate variables
all_survey$hh_size <- rowSums(all_survey[hh_cols[2:5]])
all_survey$tlu <- 1 * all_survey$livestock_heads_cattle + 0.2 * all_survey$livestock_heads_sheep + 0.2 * all_survey$livestock_heads_goats + 0.3 * all_survey$livestock_heads_pigs + 0.04 * all_survey$livestock_heads_chicken + 0.04 * all_survey$livestock_heads_otherpoultry
all_survey$crop_diversity <- sapply(all_survey$crop_cultivated_all, function(x) length(strsplit(x, " ")[[1]]))
all_survey$livestock_diversity <- apply(all_survey[livest_cols[-1]], 1, function(row) sum(row != 0))
all_survey$offincome_diversity <- sapply(all_survey$offfarm_incomes, function(x) length(strsplit(x, " ")[[1]]))

# fertilizer corrections, farm size needed hence do them here
all_survey$fertilizer_use <- ifelse(all_survey$fertiliser_amount==999, 0, all_survey$fertiliser_amount)
all_survey$fertilizer_use <- ifelse(all_survey$fertiliser_units=='litres', 0, all_survey$fertilizer_use)
all_survey$fertilizer_use <- ifelse(is.na(all_survey$fertiliser_units), 0, all_survey$fertilizer_use)
all_survey$fertilizer_use <- ifelse(all_survey$fertilizer_use > 9000 & all_survey$fertiliser_units=='sacks_50kg', 0, all_survey$fertilizer_use)
all_survey$fertilizer_use <- ifelse(all_survey$fertilizer_use < 50 & all_survey$fertiliser_units=='sacks_50kg', all_survey$fertilizer_use*50, all_survey$fertilizer_use)
all_survey$fertilizer_use <- ifelse(all_survey$fertilizer_use >= 50 & all_survey$fertiliser_units=='sacks_50kg', all_survey$fertilizer_use, all_survey$fertilizer_use)
all_survey$fertilizer_use <- ifelse(is.na(all_survey$fertilizer_use), 0, all_survey$fertilizer_use)
all_survey$fertilizer_use <- ifelse(all_survey$fertilizer_use < 25, all_survey$fertilizer_use*50, all_survey$fertilizer_use)
all_survey$subsidized_fert_kg <- ifelse(is.na(all_survey$subsidized_fert_kg), 0, all_survey$subsidized_fert_kg)
all_survey <- subset(all_survey, select=-c(fertiliser_amount,	fertiliser_units,	fertiliser_type))

# outliers
all_survey$use_legumes_fertility <- ifelse(all_survey$use_legumes_fertility != 'No' | all_survey$use_legumes_fertility != 'Yes', 'No', all_survey$use_legumes_fertility)
all_survey$manage_trees <- ifelse(all_survey$manage_trees == 'Only_felling', 'Yes', all_survey$manage_trees)
all_survey <- subset(all_survey, cultland_ha > 0.1 & !is.na(cultland_ha))
all_survey <- subset(all_survey, maize_kg < 14000)
all_survey$maize_ha <- ifelse(all_survey$maize_ha==0 & all_survey$maize_kg>0, mean(all_survey$maize_ha, na.rm=T), all_survey$maize_ha)
all_survey$soybean_ha <- ifelse(all_survey$soybean_ha==0 & all_survey$soybean_kg>0, mean(all_survey$soybean_ha, na.rm=T), all_survey$soybean_ha)

# final variables
# farm assets?
pca <- all_survey[c(id_cols, 'hh_size', 'hh_age', 'cultland_ha', 'years_fallow',
                    'fertilizer_use', 'subsidized_fert_kg',
                    'maize_ha', 'maize_kg', 'maize_sold_kg', 'soybean_ha', 'soybean_kg', 'soybean_sold_kg', 'total_kg', 'total_sold_kg', 
                    'tlu', 'livestock_heads_cattle',
                    'crop_diversity', 'livestock_diversity', 'offincome_diversity')]

# save file
write.csv(all_survey, paste0(path, '1-field-data/maize-soy-chinyanja/processed/typology-all-countries.csv'), row.names=F)
write.csv(pca, paste0(path, '1-field-data/maize-soy-chinyanja/processed/typology-all-countries-pca.csv'), row.names=F)

# ------------------------------------------------------------------------------
# the end
