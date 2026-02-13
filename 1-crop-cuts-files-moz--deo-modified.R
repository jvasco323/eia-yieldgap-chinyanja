
# file names
path <- 'C:/# JVASCO/Working Papers/EiA Yield Gaps/'
moz_file <- '1-field-data/maize-soy-chinyanja/raw/temp_survey_query_results_22_05_2024_08_22_06_256.xlsx'
oth_file <- '1-field-data/maize-soy-chinyanja/raw/temp_survey_query_results_22_05_2024_08_20_44_651.xlsx'

# load data and check coordinates
data_full <- readxl::read_xlsx(paste0(path, moz_file), sheet='data')[c(-1),]
data_full <- data_full[,colSums(is.na(data_full)) < nrow(data_full)]

# columns to numeric
numeric_cols <- names(data_full[c(43,45:74)])                                                          
data_full[numeric_cols] <- lapply(data_full[numeric_cols], as.numeric)

# remove columns F or NA only
cols_to_remove <- apply(data_full, 2, function(col) all(is.na(col) | col == FALSE))
data <- data_full[, !cols_to_remove]

# check coordinates
map <- sf::st_as_sf(data, coords = c("_field_gps_longitude", "_field_gps_latitude"), crs = 4326)
mapview::mapview(map, zcol='epa')

# planting and harvest dates
data$date_planting <- as.Date(as.numeric(data$date_planting), origin = "1899-12-30")
data$date_planting <- as.character(data$date_planting)
data$date_planting <- ifelse(data$date_planting == '2021-12-22', '2022-12-22', data$date_planting)
data$date_planting <- ifelse(data$date_planting == '2023-12-21', '2022-12-21', data$date_planting)
data$date_planting <- ifelse(data$date_planting == '2023-12-16', '2022-12-16', data$date_planting)
data$date_planting <- ifelse(data$date_planting == '2023-12-14', '2022-12-14', data$date_planting)
data$date_planting <- ifelse(data$date_planting == '2023-12-11', '2022-12-11', data$date_planting)
data$date_planting <- ifelse(data$date_planting == '2023-12-12', '2022-12-12', data$date_planting)
data$date_planting <- ifelse(data$date_planting == '2023-12-13', '2022-12-13', data$date_planting)
maize_wrong_plant <- c("2023-04-25", "2023-05-06", "2023-05-12", "2023-05-19", "2023-05-22") 
soy_wrong_plant <- c("2022-02-16", "2023-02-05", "2023-04-17", "2023-04-20", "2023-04-22", "2023-04-25", "2023-04-27", "2023-04-29", "2023-05-18")
data$date_planting <- ifelse(data$date_planting %in% maize_wrong_plant, '2022-12-24', data$date_planting) # average maize plant date
data$date_planting <- ifelse(data$date_planting %in% soy_wrong_plant, '2022-12-14', data$date_planting) # average soybean plant date
data$date_harvest <- as.Date(as.numeric(data$date_harvest), origin = "1899-12-30")
data$date_harvest <- as.character(data$date_harvest)
data$date_harvest <- ifelse(data$date_harvest == '2023-03-29', '2023-04-29', data$date_harvest)
data$date_harvest <- ifelse(data$date_harvest == '2023-04-03', '2023-05-03', data$date_harvest)
data$date_harvest <- ifelse(data$date_harvest == '2023-04-04', '2023-05-04', data$date_harvest)
data$growing_days <- as.Date(data$date_harvest) - as.Date(data$date_planting)
par(mfrow=c(2,2), mar=c(5,5,1,1))
plot(as.Date(data$date_planting[data$crop_name=='maize']), as.Date(data$date_harvest[data$crop_name=='maize']), col=2)
plot(as.Date(data$date_planting[data$crop_name=='soybean']), as.Date(data$date_harvest[data$crop_name=='soybean']), col=3)
plot(as.Date(data$date_planting[data$crop_name=='maize']), data$growing_days[data$crop_name=='maize'], col=2)
plot(as.Date(data$date_planting[data$crop_name=='soybean']), data$growing_days[data$crop_name=='soybean'], col=3)
dev.off()

# weeding dates
data$weeding_1st <- as.Date(as.numeric(data$weeding_1st), origin = "1899-12-30")
data$weeding_1st <- as.character(data$weeding_1st)
data$weeding_1st <- ifelse(data$weeding_1st == '2023-12-30', '2022-12-30', data$weeding_1st)
wrong_late <- c("2023-04-03", "2023-04-29", "2023-04-04", "2023-05-29", "2023-05-15", "2023-05-20")
data$weeding_1st <- ifelse(data$weeding_1st %in% wrong_late, '2023-01-10', data$weeding_1st)
data$weeding_1st_das <- as.Date(data$weeding_1st) - as.Date(data$date_planting)
data$weeding_1st_das <- ifelse(data$weeding_1st_das < 0, 0, data$weeding_1st_das)
boxplot(data$weeding_1st_das~data$crop_name)
data$weeding_2nd <- as.Date(as.numeric(data$weeding_2nd), origin = "1899-12-30")
data$weeding_2nd <- as.character(data$weeding_2nd)
wrong_late <- c("2023-04-10", "2023-04-26", "2023-04-20", "2023-04-27", "2023-03-15", "2023-04-07", "2023-05-23", "2023-05-02", "2023-05-24", "2023-05-22", "2023-05-25")
data$weeding_2nd <- ifelse(data$weeding_2nd %in% wrong_late, '2023-02-10', data$weeding_2nd)
data$weeding_2nd_das <- as.Date(data$weeding_2nd) - as.Date(data$date_planting)
boxplot(data$weeding_2nd_das~data$crop_name)

# --------------------------------------
# check carefully and tranform into DAS:
data$date_landprep <- as.Date(as.numeric(data$date_landprep), origin = "1899-12-30")
data$date_inorg_input1 <- as.Date(as.numeric(data$date_inorg_input1), origin = "1899-12-30")
data$date_inorg_input2 <- as.Date(as.numeric(data$date_inorg_input2), origin = "1899-12-30")
data$date_measurement <- as.Date(as.numeric(data$date_measurement), origin = "1899-12-30")
# --------------------------------------

# clean data
unique(data$crop_name) # table(data$crop_harvested)
data$plot_geotraced_area_m2 <- as.numeric(data$plot_geotraced_area_m2)
data$plot_geotraced_area_m2 <- ifelse(data$plot_geotraced_area_m2 > 40000, data$plot_geotraced_area_m2/10000, data$plot_geotraced_area_m2)
data$slope <- ifelse(data$slope>4, 4, data$slope)
data$crop_condition <- ifelse(data$crop_condition==99, 4, data$crop_condition) # check what 4 stands for...

# mineral fertilizer inputs
a1 <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/raw/inorg_input1 MOZ.csv'))
a2 <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/raw/inorg_input2 MOZ.csv'))
data <- merge(data, a1, by=c("country", "crop_name", "inorg_input1"), all.y=T)
data <- merge(data, a2, by=c("country", "crop_name", "inorg_input2"), all.y=T)
boxplot(as.numeric(data$inorg_input1_kg) ~ data$inorg_input1_corr)
data$inorg_input1_kg <- as.numeric(data$inorg_input1_kg)
data$inorg_input1_kg <- ifelse(is.na(data$inorg_input1_kg), 0, data$inorg_input1_kg)
data$inorg_input1_kg <- ifelse(data$inorg_input1_kg > 1500, data$inorg_input1_kg/10, data$inorg_input1_kg)
data$n1_kg <- as.numeric(data$inorg_input1_kg) * data$N_inorg_input1 / 100
data$p1_kg <- as.numeric(data$inorg_input1_kg) * 0.4365 * data$P_inorg_input1 / 100
data$k1_kg <- as.numeric(data$inorg_input1_kg) * 0.8300 * data$K_inorg_input1 / 100
boxplot(as.numeric(data$inorg_input2_kg) ~ data$inorg_input2_corr)
data$inorg_input2_kg <- as.numeric(data$inorg_input2_kg)
data$inorg_input2_kg <- ifelse(is.na(data$inorg_input2_kg), 0, data$inorg_input2_kg)
data$inorg_input2_kg <- ifelse(data$inorg_input2_kg > 800, data$inorg_input2_kg/10, data$inorg_input2_kg)
data$n2_kg <- as.numeric(data$inorg_input2_kg) * data$N_inorg_input2 / 100
data$p2_kg <- as.numeric(data$inorg_input2_kg) * 0.4365 * data$P_inorg_input2 / 100
data$k2_kg <- as.numeric(data$inorg_input2_kg) * 0.8300 * data$K_inorg_input2 / 100

# organic fertilizer inputs
a4 <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/raw/org_input1 MOZ.csv'))
a5 <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/raw/org_input2 MOZ.csv'))
data <- merge(data, a4, by=c("country", "crop_name", "org_input1"), all.y=T)
data <- merge(data, a5, by=c("country", "crop_name", "org_input2"), all.y=T)
boxplot(as.numeric(data$org_input1_kg) ~ data$org_input1_corr)
data$org_input1_kg <- ifelse(is.na(data$org_input1_kg), 0, data$org_input1_kg)
data$n4_kg <- as.numeric(data$org_input1_kg) * data$N_org_input1 / 100
data$p4_kg <- as.numeric(data$org_input1_kg) * 0.4365 * data$P_org_input1 / 100
data$k4_kg <- as.numeric(data$org_input1_kg) * 0.8300 * data$K_org_input1 / 100
boxplot(as.numeric(data$org_input2_kg) ~ data$org_input2_corr)
data$org_input2_kg <- ifelse(is.na(data$org_input2_kg), 0, data$org_input2_kg)
data$n5_kg <- as.numeric(data$org_input2_kg) * data$N_org_input2 / 100
data$p5_kg <- as.numeric(data$org_input2_kg) * 0.4365 * data$P_org_input2 / 100
data$k5_kg <- as.numeric(data$org_input2_kg) * 0.8300 * data$K_org_input2 / 100

# seed and fertilizer rates
data$nfert_kg <- data$n1_kg + data$n2_kg + data$n4_kg + data$n5_kg
data$pfert_kg <- data$p1_kg + data$p2_kg + data$p4_kg + data$p5_kg
data$kfert_kg <- data$k1_kg + data$k2_kg + data$k4_kg + data$k5_kg
data$nfert_kgha <- 10000 * data$nfert_kg / as.numeric(data$plot_area_m2)
data$pfert_kgha <- 10000 * data$pfert_kg / as.numeric(data$plot_area_m2)
data$kfert_kgha <- 10000 * data$kfert_kg / as.numeric(data$plot_area_m2)
data$seed_kgha <- 10000 * as.numeric(data$seed_rate) / as.numeric(data$plot_area_m2)

# organic fertilizer
# rate should probably also have to be greater than 0, likely but not checked
data$orgfert_yn <- ifelse(data$inorg_input1_corr=='Manure' | data$org_input1_corr=='Manure' | data$org_input2_corr=='Manure', 'y', 'n')

# variety
a6 <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/raw/variety MOZ.csv'))
data <- merge(data, a6, by=c("country", "crop_name", "variety_name"), all.y=T)

# --------------------------------------
# save and correct manually:
# "labour_used" "amount_peracre" "field_condition" "field_condition_other"    
# --------------------------------------

# soybean yield
# poor data on moisture content: # "soy_airdry_grainwt_kg_q1" "soy_airdry_grainwt_kg_q2" "soy_airdry_grainwt_kg_q3"
data$soy_biomass_q1_kgha <- 10000 * data$soy_totalwt_kg_q1 / as.numeric(data$quadrant_area)
data$soy_biomass_q2_kgha <- 10000 * data$soy_totalwt_kg_q2 / as.numeric(data$quadrant_area)
data$soy_biomass_q3_kgha <- 10000 * data$soy_totalwt_kg_q3 / as.numeric(data$quadrant_area)
data$soy_yield_q1_kgha <- 10000 * data$soy_fresh_grainwt_kg_q1 / as.numeric(data$quadrant_area)
data$soy_yield_q2_kgha <- 10000 * data$soy_fresh_grainwt_kg_q2 / as.numeric(data$quadrant_area)
data$soy_yield_q3_kgha <- 10000 * data$soy_fresh_grainwt_kg_q3 / as.numeric(data$quadrant_area)
data$soy_biomass_q1_kgha <- ifelse(data$soy_biomass_q1_kgha > 4900, NA, data$soy_biomass_q1_kgha)
data$soy_biomass_q2_kgha <- ifelse(data$soy_biomass_q2_kgha > 4900, NA, data$soy_biomass_q2_kgha)
data$soy_biomass_q3_kgha <- ifelse(data$soy_biomass_q3_kgha > 4900, NA, data$soy_biomass_q3_kgha)
data$soy_biomass_kgha <- rowMeans(data[c('soy_biomass_q1_kgha', 'soy_biomass_q2_kgha', 'soy_biomass_q3_kgha')], na.rm=T)
data$soy_yield_q1_kgha <- ifelse(data$soy_yield_q1_kgha > 1800, NA, data$soy_yield_q1_kgha)
data$soy_yield_q2_kgha <- ifelse(data$soy_yield_q2_kgha > 1800, NA, data$soy_yield_q2_kgha)
data$soy_yield_q3_kgha <- ifelse(data$soy_yield_q3_kgha > 1800, NA, data$soy_yield_q3_kgha)
data$soy_yield_q1_kgha <- ifelse(data$soy_yield_q1_kgha == 25, data$soy_yield_q1_kgha * 10, data$soy_yield_q1_kgha)
data$soy_yield_q1_kgha <- ifelse(data$soy_yield_q1_kgha == 0, NA, data$soy_yield_q1_kgha)
data$soy_yield_q2_kgha <- ifelse(data$soy_yield_q2_kgha == 0, NA, data$soy_yield_q2_kgha)
data$soy_yield_q3_kgha <- ifelse(data$soy_yield_q3_kgha == 0, NA, data$soy_yield_q3_kgha)
data$soy_yield_kgha <- rowMeans(data[c('soy_yield_q1_kgha', 'soy_yield_q2_kgha', 'soy_yield_q3_kgha')], na.rm=T)
data <- subset(data, soy_yield_kgha > 0 | is.na(soy_yield_kgha)) # remove 0 yields
plot(data$soy_biomass_q1_kgha, data$soy_yield_q1_kgha, ylim=c(0,1500), xlim=c(0,5000), col=3)
points(data$soy_biomass_q2_kgha, data$soy_yield_q2_kgha, col=2)
points(data$soy_biomass_q3_kgha, data$soy_yield_q3_kgha, col=4)
plot(data$soy_biomass_kgha, data$soy_yield_kgha, col=1)
plot(data$nfert_kgha, data$soy_yield_kgha, ylim=c(0,1500), xlim=c(0,400), col=1)
plot(data$pfert_kgha, data$soy_yield_kgha, ylim=c(0,1500), xlim=c(0,50), col=1)
plot(data$kfert_kgha, data$soy_yield_kgha, ylim=c(0,1500), xlim=c(0,50), col=1)

# maize yield
# poor data on moisture content: # "shelledcobs_airdrywt_g_q1" "shelledcobs_airdrywt_g_q2" "shelledcobs_airdrywt_g_q3"
data$maize_plantpop_q1 <- 10000 * as.numeric(data$plant_nr_q1) / 6
data$maize_plantpop_q2 <- 10000 * as.numeric(data$plant_nr_q2) / 6
data$maize_plantpop_q3 <- 10000 * as.numeric(data$plant_nr_q3) / 6
data$shelledcobs_freshwt_kg_q1 <- ifelse(data$shelledcobs_freshwt_g_q1 > 10, data$shelledcobs_freshwt_g_q1/1000, data$shelledcobs_freshwt_g_q1)
data$shelledcobs_freshwt_kg_q2 <- ifelse(data$shelledcobs_freshwt_g_q2 > 10, data$shelledcobs_freshwt_g_q2/1000, data$shelledcobs_freshwt_g_q2)
data$shelledcobs_freshwt_kg_q3 <- ifelse(data$shelledcobs_freshwt_g_q3 > 10, data$shelledcobs_freshwt_g_q3/1000, data$shelledcobs_freshwt_g_q3)
data$totalshelledcobs_freshwt_kg_q1 <- data$shelledcobs_freshwt_kg_q1 * data$cobs_nr_q1 / 5
data$totalshelledcobs_freshwt_kg_q2 <- data$shelledcobs_freshwt_kg_q2 * data$cobs_nr_q2 / 5
data$totalshelledcobs_freshwt_kg_q3 <- data$shelledcobs_freshwt_kg_q3 * data$cobs_nr_q3 / 5
data$maize_yield_q1_kgha <- 10000 * data$totalshelledcobs_freshwt_kg_q1 / 6
data$maize_yield_q2_kgha <- 10000 * data$totalshelledcobs_freshwt_kg_q2 / 6
data$maize_yield_q3_kgha <- 10000 * data$totalshelledcobs_freshwt_kg_q3 / 6
data$maize_yield_q1_kgha <- ifelse(data$maize_yield_q1_kgha > 40000, data$maize_yield_q1_kgha/100, data$maize_yield_q1_kgha)
data$maize_yield_q2_kgha <- ifelse(data$maize_yield_q2_kgha > 40000, data$maize_yield_q2_kgha/100, data$maize_yield_q2_kgha)
data$maize_yield_q3_kgha <- ifelse(data$maize_yield_q3_kgha > 40000, data$maize_yield_q3_kgha/100, data$maize_yield_q3_kgha)
data$maize_plantpop_q1 <- ifelse(data$maize_yield_q1_kgha > 10000 & data$maize_plantpop_q1 < 30000, NA, data$maize_plantpop_q1)
data$maize_plantpop_q2 <- ifelse(data$maize_yield_q2_kgha > 10000 & data$maize_plantpop_q2 < 30000, NA, data$maize_plantpop_q2)
data$maize_plantpop_q3 <- ifelse(data$maize_yield_q3_kgha > 10000 & data$maize_plantpop_q3 < 30000, NA, data$maize_plantpop_q3)
data$maize_plantpop_plha <- rowMeans(data[c('maize_plantpop_q1', 'maize_plantpop_q2', 'maize_plantpop_q3')], na.rm=T)
data$maize_yield_q1_kgha <- ifelse(data$maize_yield_q1_kgha > 15000, NA, data$maize_yield_q1_kgha)
data$maize_yield_q2_kgha <- ifelse(data$maize_yield_q2_kgha > 15000, NA, data$maize_yield_q2_kgha)
data$maize_yield_q3_kgha <- ifelse(data$maize_yield_q3_kgha > 15000, NA, data$maize_yield_q3_kgha)
data$maize_yield_q1_kgha <- ifelse(data$maize_yield_q1_kgha > 10000 & data$maize_plantpop_q1 < 30000, NA, data$maize_yield_q1_kgha)
data$maize_yield_q2_kgha <- ifelse(data$maize_yield_q2_kgha > 10000 & data$maize_plantpop_q2 < 30000, NA, data$maize_yield_q2_kgha)
data$maize_yield_q3_kgha <- ifelse(data$maize_yield_q3_kgha > 10000 & data$maize_plantpop_q3 < 30000, NA, data$maize_yield_q3_kgha)
data$maize_yield_q1_kgha <- ifelse(data$maize_yield_q1_kgha < 100, data$maize_yield_q1_kgha * 10, data$maize_yield_q1_kgha)
data$maize_yield_q1_kgha_original  <- ifelse(data$maize_yield_q1_kgha == 0, NA, data$maize_yield_q1_kgha)
data$maize_yield_q2_kgha_original  <- ifelse(data$maize_yield_q2_kgha == 0, NA, data$maize_yield_q2_kgha)
data$maize_yield_q3_kgha_original <- ifelse(data$maize_yield_q3_kgha == 0, NA, data$maize_yield_q3_kgha)
data$maize_yield_kgha_original <- rowMeans(data[c('maize_yield_q1_kgha', 'maize_yield_q2_kgha', 'maize_yield_q3_kgha')], na.rm=T)
# Deo thinks the enumerators truly reported the fresh weight of the 5 cobs in the field, but it was too wet.
# He proposes to halve these values based on the AID-I data
data$grain_cob_weight_ratio_q1 <- data$shelledcobs_freshwt_kg_q1 / data$cobs_5freshwt_kg_q1
data$grain_cob_weight_ratio_q2 <- data$shelledcobs_freshwt_kg_q2 / data$cobs_5freshwt_kg_q2
data$grain_cob_weight_ratio_q3 <- data$shelledcobs_freshwt_kg_q3 / data$cobs_5freshwt_kg_q3
# subjective decision to keep all original ratios below 0.5, and to change all above with conversion factor = 0.48
data$maize_yield_q1_kgha_corrected <- ifelse(data$grain_cob_weight_ratio_q1 < 0.5,
                                             data$cobs_freshwt_kg_q1 * data$grain_cob_weight_ratio_q1,
                                             data$cobs_freshwt_kg_q1 * 0.48) * 10000 / 6
data$maize_yield_q2_kgha_corrected <- ifelse(data$grain_cob_weight_ratio_q2 < 0.5,
                                             data$cobs_freshwt_kg_q2 * data$grain_cob_weight_ratio_q2,
                                             data$cobs_freshwt_kg_q2 * 0.48) * 10000 / 6
data$maize_yield_q3_kgha_corrected <- ifelse(data$grain_cob_weight_ratio_q3 < 0.5,
                                             data$cobs_freshwt_kg_q3 * data$grain_cob_weight_ratio_q3,
                                             data$cobs_freshwt_kg_q3 * 0.48) * 10000 / 6
# # !!! if you don't like the above mentioned decision, uncomment the following lines
# data$maize_yield_q1_kgha_corrected <- data$cobs_freshwt_kg_q1 * 0.48 * 10000 / 6
# data$maize_yield_q2_kgha_corrected <- data$cobs_freshwt_kg_q2 * 0.48 * 10000 / 6
# data$maize_yield_q3_kgha_corrected <- data$cobs_freshwt_kg_q3 * 0.48 * 10000 / 6
data$maize_yield_q1_kgha_corrected <- ifelse(data$maize_yield_q1_kgha_corrected > 15000, NA, data$maize_yield_q1_kgha_corrected)
data$maize_yield_q2_kgha_corrected <- ifelse(data$maize_yield_q2_kgha_corrected > 15000, NA, data$maize_yield_q2_kgha_corrected)
data$maize_yield_q3_kgha_corrected <- ifelse(data$maize_yield_q3_kgha_corrected > 15000, NA, data$maize_yield_q3_kgha_corrected)
data$maize_yield_kgha_corrected <- rowMeans(data[,c('maize_yield_q1_kgha_corrected', 'maize_yield_q2_kgha_corrected', 'maize_yield_q3_kgha_corrected')], na.rm = T)
data$maize_yield_kgha <- data$maize_yield_kgha_corrected 

# I did not touch the following lines up to the end!
data <- subset(data, maize_plantpop_plha < 100000 | is.na(maize_plantpop_plha)) # remove weird data...
plot(data$maize_plantpop_q1, data$maize_yield_q1_kgha, ylim=c(0,15000), xlim=c(10000,90000), col=3)
points(data$maize_plantpop_q2, data$maize_yield_q2_kgha, col=2)
points(data$maize_plantpop_q3, data$maize_yield_q3_kgha, col=4)
points(data$maize_plantpop_plha, data$maize_yield_kgha, col=1)
dev.off()
plot(data$nfert_kgha, data$maize_yield_kgha, ylim=c(0,15000), xlim=c(0,400), col=1)
plot(data$pfert_kgha, data$maize_yield_kgha, ylim=c(0,15000), xlim=c(0,50), col=1)
plot(data$kfert_kgha, data$maize_yield_kgha, ylim=c(0,15000), xlim=c(0,50), col=1)
dev.off()

# planting date plot for Patricia
par(mfrow=c(1,1))
moz <- subset(data, country=='Mozambique')
plot(as.Date(moz$date_planting[moz$crop_name=='maize']), moz$maize_yield_kgha[moz$crop_name=='maize'], col=2, ylim=c(0,15000))
abline(v=mean(as.Date(moz$date_planting[moz$crop_name=='maize'])), col=2)
abline(h=mean(moz$maize_yield_kgha[moz$crop_name=='maize'], na.rm=T), col=2)
plot(as.Date(moz$date_planting[moz$crop_name=='soybean']), moz$soy_yield_kgha[moz$crop_name=='soybean'], col=4, ylim=c(0, 1500))
abline(v=mean(as.Date(moz$date_planting[moz$crop_name=='soybean'])), col=4)
abline(h=mean(moz$soy_yield_kgha[moz$crop_name=='soybean'], na.rm=T), col=4)
dev.off()

# fill NA with means
data$seed_kgha <- ifelse(data$crop_name=='maize' & data$seed_kgha > 100, NA, data$seed_kgha)
data$seed_kgha <- ifelse(data$crop_name=='maize' & is.na(data$seed_kgha), mean(data$seed_kgha[data$crop_name=='maize'], na.rm=T), data$seed_kgha)
data$seed_kgha <- ifelse(data$crop_name=='soybean' & data$seed_kgha > 180, NA, data$seed_kgha)
data$seed_kgha <- ifelse(data$crop_name=='soybean' & is.na(data$seed_kgha), mean(data$seed_kgha[data$crop_name=='soybean'], na.rm=T), data$seed_kgha)
boxplot(data$seed_kgha~data$crop_name)
data$nfert_kgha <- ifelse(data$crop_name=='maize' & is.na(data$nfert_kgha), 0, data$nfert_kgha)
data$nfert_kgha <- ifelse(data$crop_name=='maize' & data$nfert_kgha > 200, NA, data$nfert_kgha)
data$nfert_kgha <- ifelse(data$crop_name=='maize' & is.na(data$nfert_kgha), mean(data$nfert_kgha[data$crop_name=='maize'], na.rm=T), data$nfert_kgha)
data$nfert_kgha <- ifelse(data$crop_name=='soybean' & is.na(data$nfert_kgha), 0, data$nfert_kgha)
data$nfert_kgha <- ifelse(data$crop_name=='soybean' & data$nfert_kgha > 100, NA, data$nfert_kgha)
data$nfert_kgha <- ifelse(data$crop_name=='soybean' & is.na(data$nfert_kgha), mean(data$nfert_kgha[data$crop_name=='soybean'], na.rm=T), data$nfert_kgha)
boxplot(data$nfert_kgha~data$crop_name)
data$pfert_kgha <- ifelse(data$crop_name=='maize' & is.na(data$pfert_kgha), 0, data$pfert_kgha)
data$pfert_kgha <- ifelse(data$crop_name=='maize' & data$pfert_kgha > 60, NA, data$pfert_kgha)
data$pfert_kgha <- ifelse(data$crop_name=='maize' & is.na(data$pfert_kgha), mean(data$pfert_kgha[data$crop_name=='maize'], na.rm=T), data$pfert_kgha)
data$pfert_kgha <- ifelse(data$crop_name=='soybean' & is.na(data$pfert_kgha), 0, data$pfert_kgha)
data$pfert_kgha <- ifelse(data$crop_name=='soybean' & data$pfert_kgha > 60, NA, data$pfert_kgha)
data$pfert_kgha <- ifelse(data$crop_name=='soybean' & is.na(data$pfert_kgha), mean(data$pfert_kgha[data$crop_name=='soybean'], na.rm=T), data$pfert_kgha)
boxplot(data$pfert_kgha~data$crop_name)

# correct 2nd weeding
data$weeding_2nd_das <- ifelse(data$weeding_2nd_das < data$weeding_1st_das, data$weeding_2nd_das+50, data$weeding_2nd_das)
plot(data$weeding_1st_das, data$weeding_2nd_das)
abline(a=0, b=1)

# save data frame
ids <- c('_uuid', 'country', 'farmer_id', 'crop_name', 'district', 'epa')
vars <- c("maize_plantpop_plha", "maize_yield_kgha", "soy_biomass_kgha", "soy_yield_kgha", "_field_gps_longitude", "_field_gps_latitude", "crop_condition", "slope", "plot_geotraced_area_m2", "date_planting", "date_harvest", "variety_name_corr", "seed_kgha", "seed_type", "nfert_kgha", "pfert_kgha", "kfert_kgha", "orgfert_yn", "weed_mgt", "weeding_1st_das", "weeding_2nd_das", "diasease_damage", "pest_damage")
data <- data[c(ids, vars)]
data <- subset(data, !is.na(data$farmer_id))
data$crop_name <- ifelse(is.na(data$maize_yield_kgha), 'soybean', 'maize')

# categorical variables
data$slope <- ifelse(data$slope == 1, 'flat', 
                     ifelse(data$slope == 2, 'gentle', 
                            ifelse(data$slope == 3, 'moderate',
                                   ifelse(data$slope == 4, 'steep', 'extremely_steep'))))
data$weed_mgt <- ifelse(data$weed_mgt == 1, 'no_weeds', 
                        ifelse(data$weed_mgt == 2, 'some_weeds', 'many_weeds'))
data$diasease_damage <- ifelse(data$diasease_damage == 1, 'no_disease', 
                               ifelse(data$diasease_damage == 2, 'limited_disease', 
                                      ifelse(data$diasease_damage == 3, 'some_disease', 'some_disease')))
data$pest_damage <- ifelse(data$pest_damage == 1, 'no_pest', 
                           ifelse(data$pest_damage == 2, 'limited_pest', 
                                  ifelse(data$pest_damage == 3, 'some_pest', 'some_pest')))
data$crop_condition <- ifelse(data$crop_condition == 1, 'good_stand', 
                              ifelse(data$crop_condition == 2, 'sparse_stand', 
                                     ifelse(data$crop_condition == 3, 'patch_stand', 'poor_stand')))

# save data
data <- subset(data, plot_geotraced_area_m2 > 100) # remove tiny plots...
data <- subset(data, maize_yield_kgha < 8000 | is.na(data$maize_yield_kgha)) # remove high yields...
write.csv(data, paste0(path, '1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-moz.csv'), row.names=F)
