
# ------------------------------------------------------------------------------
# make plots data
# ------------------------------------------------------------------------------

# libraries
library(ggplot2)
library(viridis)

# custom theme
theme <- theme(legend.position='none',
               legend.background = element_rect(fill = "whitesmoke", size = 0.5),               
               panel.background=element_rect(fill='whitesmoke', color='whitesmoke'),
               panel.grid.major=element_line(color='grey', size=.5),
               panel.grid.minor=element_line(color='white', size=.5),
               panel.border=element_rect(colour="black", fill=NA, size=.3),
               strip.text.x=element_text(size=12),
               axis.text=element_text(size=12), axis.title=element_text(size=13))

# ------------------------------------------------------------------------------
# water-limited yields
# ------------------------------------------------------------------------------

# maize data
path <- 'D:/Working Papers/EiA Yield Gaps/'
maize_yw <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/maizeWLY_selected_sites_updated_P1.csv'))
maize_yw$sowing_date <- as.Date(as.character(maize_yw$sowing_date), format = "%Y%j")
maize_yw$anthesis_date <- as.Date(as.character(maize_yw$anthesis_date), format = "%Y%j")
maize_yw$harvest_date <- as.Date(as.character(maize_yw$harvest_date), format = "%Y%j")
maize_yw$duration <- as.Date(maize_yw$harvest_date) - as.Date(maize_yw$sowing_date)
# criteria: (1) sowing window within observed window, (2) no long variety, (3) extremes...
exclude <- c("2001-01-26", "2001-02-02", "2001-02-09", "2001-02-16", "2001-02-23", "2001-03-02", "2002-01-26", "2002-02-02", "2002-02-09", "2002-02-16", "2002-02-23", "2002-03-02", "2003-01-26", "2003-02-02", "2003-02-09", "2003-02-16", "2003-02-23", "2003-03-02", "2004-01-26", "2004-02-02", "2004-02-09", "2004-02-16", "2004-02-23", "2004-03-01", "2005-01-26", "2005-02-02", "2005-02-09", "2005-02-16", "2005-02-23", "2005-03-02")
maize_yw <- maize_yw[!(maize_yw$sowing_date %in% exclude), ]
maize_yw <- subset(maize_yw, variety!='Long')
maize_yw <- subset(maize_yw, grain_yield > 0 & grain_yield < 15000)
# final estimate
maize_yw_final <- aggregate(maize_yw$grain_yield, by=list('location'=maize_yw$location), FUN=function(x) quantile(x, 0.9))
colnames(maize_yw_final)[1] <- 'district'
colnames(maize_yw_final)[2] <- 'value'
maize_yw_final[nrow(maize_yw_final) + 1,] = c("Sinda",11198.6)
maize_yw_final[nrow(maize_yw_final) + 1,] = c("Lilongwe",8801.5)
maize_yw_final$variable <- 'Yw'
maize_yw_final$country <- ifelse(maize_yw_final$district=='Angonia', 'Mozambique', ifelse(maize_yw_final$district=='Katete' | maize_yw_final$district=='Sinda', 'Zambia', 'Malawi'))
maize_yw_final$value <- as.numeric(maize_yw_final$value)/1000
# yield over sowing date averaged per variety, one panel per location
boxplot(maize_yw$grain_yield~maize_yw$sowing_date)
boxplot(maize_yw$grain_yield~maize_yw$location)
# harvest index, biomass vs. yield
plot(maize_yw$total_biomass, maize_yw$grain_yield)
# water productivity, masked by variety or location
plot(maize_yw$crop_ET + maize_yw$soil_evaporation, maize_yw$grain_yield, xlim=c(0,900))
i <- 1
for(var in unique(maize_yw$variety)){
  st <- subset(maize_yw, variety==var)
  points(st$crop_ET + st$soil_evaporation, st$grain_yield, pch=21, bg=viridis::mako(6)[i])
  i <- i + 2
  }

# soybean data
path <- 'D://Working Papers/EiA Yield Gaps/'
soy_yw <- read.csv(paste0(path, '1-field-data/maize-soy-chinyanja/soybeanWLY_selected_sites_updated_P1.csv'))
soy_yw$sowing_date <- as.Date(as.character(soy_yw$sowing_date), format = "%Y%j")
soy_yw$anthesis_date <- as.Date(as.character(soy_yw$anthesis_date), format = "%Y%j")
soy_yw$harvest_date <- as.Date(as.character(soy_yw$harvest_date), format = "%Y%j")
soy_yw$duration <- as.Date(soy_yw$harvest_date) - as.Date(soy_yw$sowing_date)
# criteria: (1) sowing window within observed window, (2) no long variety, (3) extremes...
exclude <- c("2000-12-01", "2000-12-08", "2000-12-15", "2000-12-22", "2000-12-29", "2001-01-06", "2001-01-13", "2001-01-20", "2001-12-02", "2001-12-09", "2001-12-16", "2001-12-23", "2001-12-30", "2002-01-06", "2002-01-13", "2002-01-20", "2002-12-09", "2002-12-16", "2002-12-23", "2002-12-30", "2003-01-06", "2003-01-13", "2003-01-20", "2003-12-02", "2003-12-09", "2003-12-16", "2003-12-23", "2003-12-30", "2004-01-06", "2004-01-13", "2004-01-20", "2004-12-01", "2004-12-08", "2004-12-15", "2004-12-22", "2004-12-29", "2005-01-06", "2005-01-13", "2005-01-20", "2005-12-02", "2005-12-09", "2005-12-16", "2005-12-23", "2005-12-30", "2006-01-06", "2006-01-13", "2006-01-20", "2006-12-02", "2006-12-09", "2006-12-16", "2006-12-23", "2006-12-30", "2007-01-06", "2007-01-13", "2007-01-20", "2007-12-02", "2007-12-09", "2007-12-16", "2007-12-23", "2007-12-30", "2008-01-06", "2008-01-13", "2008-01-20", "2008-12-01", "2008-12-08", "2008-12-15", "2008-12-22", "2008-12-29", "2009-01-06", "2009-01-13", "2009-01-20", "2009-12-02", "2009-12-09", "2009-12-16", "2009-12-23", "2009-12-30", "2010-01-06","2010-01-13", "2010-01-20")
soy_yw <- soy_yw[!(soy_yw$sowing_date %in% exclude), ]
soy_yw <- subset(soy_yw, variety!='Long')
soy_yw <- subset(soy_yw, grain_yield > 0 & grain_yield < 6000)
# final estimate
soy_yw_final <- aggregate(soy_yw$grain_yield, by=list('location'=soy_yw$location), FUN=function(x) quantile(x, 0.9))
colnames(soy_yw_final)[1] <- 'district'
colnames(soy_yw_final)[2] <- 'value'
soy_yw_final[nrow(soy_yw_final) + 1,] = c("Sinda",4810.26)
soy_yw_final[nrow(soy_yw_final) + 1,] = c("Lilongwe",4014.70)
soy_yw_final$variable <- 'Yw'
soy_yw_final$country <- ifelse(soy_yw_final$district=='Angonia', 'Mozambique', ifelse(soy_yw_final$district=='Katete' | soy_yw_final$district=='Sinda', 'Zambia', 'Malawi'))
soy_yw_final$value <- as.numeric(soy_yw_final$value)/1000
# yield over sowing date averaged per variety, one panel per location
boxplot(soy_yw$grain_yield~soy_yw$sowing_date)
boxplot(soy_yw$grain_yield~soy_yw$location)
# harvest index, biomass vs. yield
plot(soy_yw$total_biomass, soy_yw$grain_yield)
# water productivity, masked by variety or location
plot(soy_yw$crop_ET + soy_yw$soil_evaporation, soy_yw$grain_yield, xlim=c(0,900))
i <- 1
for(var in unique(soy_yw$variety)){
  st <- subset(soy_yw, variety==var)
  points(st$crop_ET + st$soil_evaporation, st$grain_yield, pch=21, bg=viridis::mako(6)[i])
  i <- i + 2
  }

# ------------------------------------------------------------------------------
# main figure
# ------------------------------------------------------------------------------

# yield gap closure
maize <- read.csv(paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-", 'maize', ".csv"))
maize$Yw <- ifelse(maize$district == 'Angonia', 8.3173, NA)
maize$Yw <- ifelse(maize$district == 'Kasungu' | maize$district == 'Lilongwe', 8.8015, maize$Yw)
maize$Yw <- ifelse(maize$district == 'Sinda' | maize$district == 'Katete', 11.1986, maize$Yw)
maize$yg_closure <- 100 * maize$maize_yield_kgha/1000 / maize$Yw
mean(maize$yg_closure)
maize_agg <- aggregate(maize$yg_closure, by=list('district'=maize$district), FUN=mean)
soy <- read.csv(paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-", 'soybean', ".csv"))
soy$Yw <- ifelse(soy$district == 'Angonia', 3.77320, NA)
soy$Yw <- ifelse(soy$district == 'Kasungu' | soy$district == 'Lilongwe', 4.01470, soy$Yw)
soy$Yw <- ifelse(soy$district == 'Sinda' | soy$district == 'Katete', 4.81026, soy$Yw)
soy$yg_closure <- 100 * soy$soy_yield_kgha/1000 / soy$Yw
mean(soy$yg_closure)
soy_agg <- aggregate(soy$yg_closure, by=list('district'=soy$district), FUN=mean)

# figures
path <- 'D:/Working Papers/EiA Yield Gaps/'
for(crop in c('maize', 'soybean')){
  df <- read.csv(paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-", crop, ".csv"))
  if(crop=='maize'){ df$cc_yield_tha <- df$maize_yield_kgha / 1000 } else{ df$cc_yield_tha <- df$soy_yield_kgha / 1000 }
  yields <- df[c('country', 'district', 'X_uuid', 'cc_yield_tha')]
  yhf <- aggregate(yields$cc_yield_tha, by=list('country'=yields$country, 'district'=yields$district), FUN=function(x) quantile(x, 0.9))
  yhf$variable <- 'YHF'
  yields <- reshape2::melt(yields, id.vars=c('country', 'district', 'X_uuid'))
  yields$variable <- ifelse(yields$variable=='cc_yield_tha', 'Ya', NA)
  yields <- aggregate(yields$value, by=list('country'=yields$country, 'district'=yields$district, 'variable'=yields$variable), FUN=mean, na.rm=T)
  yields <- rbind(yields, yhf)
  yields <- reshape2::dcast(yields, country + district ~ variable, value.var='x')
  yields$YHF <- yields$YHF - yields$Ya
  yields <- reshape2::melt(yields, id.vars=c('country', 'district'))
  if(crop=='maize'){ yw_data <- maize_yw_final } else{ yw_data <- soy_yw_final }
  yw <- rbind(yields, yw_data)
  yields <- reshape2::dcast(yw, country + district ~ variable, value.var='value')
  yields$Yw <- yields$Yw - yields$YHF  - yields$Ya
  yields <- reshape2::melt(yields, id.vars=c('country', 'district'))
  yields$variable <- factor(yields$variable, levels=c('Yw', 'YHF', 'Ya'))
  df_ya <- yields[yields$variable == "Ya", ]
  yields$district <- ifelse(yields$district == 'Sinda', 'Sinda\n(Zambia)', yields$district)
  yields$district <- ifelse(yields$district == 'Katete', 'Katete\n(Zambia)', yields$district)
  yields$district <- ifelse(yields$district == 'Kasungu', 'Kasungu\n(Malawi)', yields$district)
  yields$district <- ifelse(yields$district == 'Lilongwe', 'Lilongwe\n(Malawi)', yields$district)
  yields$district <- ifelse(yields$district == 'Angonia', 'Angonia\n(Mozambique)', yields$district)
  unique(yields$district)
  yields$district <- factor(yields$district, levels=c('Sinda\n(Zambia)', 'Katete\n(Zambia)', 'Kasungu\n(Malawi)', 'Lilongwe\n(Malawi)', 'Angonia\n(Mozambique)'))
  if(crop=='maize'){
    yieldgap_lim <- c(0, 12) 
    yieldgaps_maize <- ggplot(yields, aes(x = district, y=value, fill = variable)) + 
      geom_bar(stat="identity", col='black') + 
      scale_fill_manual(name=NULL, values=viridis::mako(9)[c(8,5,3)], labels=c(expression("Yw", "Y"["HF"]), "Ya")) + 
      scale_y_continuous(limits=yieldgap_lim) +
      ylab('Maize yields & yield gaps (t/ha)') + xlab('') + theme +
      theme(axis.text.x=element_text(angle=0, vjust=1, hjust=0.5)) +
      theme(legend.position = c(0.95, 0.8), legend.justification = c(1, 0), legend.text = element_text(size = 13)) +
      guides(fill = guide_legend(ncol = 1)) +
      annotate("text", x = -Inf, y = Inf, label = "A)", hjust = -0.5, vjust = 2, size = 6) }
  if(crop=='soybean'){
    yieldgap_lim <- c(0, 5.5) 
    yieldgaps_soybean <- ggplot(yields, aes(x = district, y=value, fill = variable)) + 
      geom_bar(stat="identity", col='black') + 
      scale_fill_manual(name=NULL, values=viridis::mako(9)[c(8,5,3)], labels=c(expression("Yw", "Y"["HF"]), "Ya")) + 
      scale_y_continuous(limits=yieldgap_lim) +
      ylab('Soybean yields & yield gaps (t/ha)') + xlab('') + theme +
      theme(axis.text.x=element_text(angle=0, vjust=1, hjust=0.5)) +
      theme(legend.position = c(0.95, 0.8), legend.justification = c(1, 0), legend.text = element_text(size = 13)) +
      guides(fill = guide_legend(ncol = 1)) +
      annotate("text", x = -Inf, y = Inf, label = "B)", hjust = -0.5, vjust = 2, size = 6) }
  if(crop=='maize'){
    df$field_ha <- df$plot_geotraced_area_m2 / 10000
    df$yield_tha <- df$maize_yield_kgha / 1000 
    field_size_lim <- c(0, 2)
    yield_lim <- c(0, 7)
    maize_field <- 
      ggplot(df, aes(x=field_ha, y=yield_tha, color=country)) + 
      geom_point(size=3) +
      scale_color_manual(values = c("Malawi" = viridis::mako(8, alpha=0.7)[c(7)], "Zambia" = viridis::mako(8, alpha=0.7)[c(3)], "Mozambique"= viridis::mako(8, alpha=0.7)[c(5)])) + 
      scale_y_continuous(limits=yield_lim) + scale_x_continuous(limits=field_size_lim) + 
      ylab('Maize yield (t/ha)') + xlab('Field size (ha)') + theme +
      theme(legend.position = c(0.95, 0.75), legend.title = element_blank(), legend.justification = c(1, 0), legend.text = element_text(size = 12)) +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14)) +
      guides(fill = guide_legend(ncol = 1)) +
      annotate("text", x = -Inf, y = Inf, label = "A)", hjust = -0.5, vjust = 2, size = 6) }
  if(crop=='soybean'){
    df$field_ha <- df$plot_geotraced_area_m2 / 10000 
    df$yield_tha <- df$soy_yield_kgha / 1000 
    field_size_lim <- c(0, 2)
    yield_lim <- c(0, 3.2)
    soybean_field <- 
      ggplot(df, aes(x=field_ha, y=yield_tha, color=country)) + 
      geom_point(size=3) +
      scale_color_manual(values = c("Malawi" = viridis::mako(8, alpha=0.7)[c(7)], "Zambia" = viridis::mako(8, alpha=0.7)[c(3)], "Mozambique"= viridis::mako(8, alpha=0.7)[c(5)])) + 
      scale_y_continuous(limits=yield_lim) + scale_x_continuous(limits=field_size_lim) + 
      ylab('Soybean yield (t/ha)') + xlab('Field size (ha)') + theme +
      theme(legend.position = c(0.95, 0.75), legend.title = element_blank(), legend.justification = c(1, 0), legend.text = element_text(size = 12)) +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14)) +
      guides(fill = guide_legend(ncol = 1)) +
      annotate("text", x = -Inf, y = Inf, label = "B)", hjust = -0.5, vjust = 2, size = 6) }
  if(crop=='maize'){
    df$plantpop <- df$maize_plantpop_plha / 1000 
    df$yield_tha <- df$maize_yield_kgha / 1000 
    plantpop_lim <- c(0, 100)
    yield_lim <- c(0, 7)
    maize_plantpop <- 
      ggplot(df, aes(x=plantpop, y=yield_tha, color=country)) + 
      geom_point(size=3) +
      geom_abline(slope = 0.10, intercept = 0) +
      scale_color_manual(values = c("Malawi" = viridis::mako(8, alpha=0.7)[c(7)], "Zambia" = viridis::mako(8, alpha=0.7)[c(3)], "Mozambique"= viridis::mako(8, alpha=0.7)[c(5)])) + 
      scale_y_continuous(limits=yield_lim) + scale_x_continuous(limits=plantpop_lim) + 
      ylab('Maize yield (t/ha)') + xlab('Plant population (x1000 plants/ha)') + theme +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14)) +
      annotate("text", x = -Inf, y = Inf, label = "A)", hjust = -0.5, vjust = 2, size = 6) }
  if(crop=='soybean'){
    df$biomass_tha <- (df$soy_yield_kgha / 1000) + (df$soy_biomass_kgha / 1000) 
    df$yield_tha <- df$soy_yield_kgha / 1000 
    biomass_lim <- c(0, 12)
    yield_lim <- c(0, 3.2)
    soybean_biomass <- 
      ggplot(df, aes(x=biomass_tha, y=yield_tha, color=country)) + 
      geom_point(size=3) +
      geom_abline(slope = 0.35, intercept = 0) +
      scale_color_manual(values = c("Malawi" = viridis::mako(8, alpha=0.7)[c(7)], "Zambia" = viridis::mako(8, alpha=0.7)[c(3)], "Mozambique"= viridis::mako(8, alpha=0.7)[c(5)])) + 
      scale_y_continuous(limits=yield_lim) + scale_x_continuous(limits=biomass_lim) + 
      ylab('Soybean yield (t/ha)') + xlab('Soybean aboveground biomass (t/ha)') + theme + 
      theme(legend.position = c(0.95, 0.07), legend.title = element_blank(), legend.justification = c(1, 0), legend.text = element_text(size = 12)) +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14)) +
      guides(fill = guide_legend(ncol = 1)) +
      annotate("text", x = -Inf, y = Inf, label = "B)", hjust = -0.5, vjust = 2, size = 6) }
}
png(paste0(path, '3-output-files/maize-soy-chinyanja/descriptive-stats/panel-descriptives-yieldgaps-a.png'), units='in', width=11, height=5.6, res=500)
( panel_descriptives <- ggpubr::ggarrange(yieldgaps_maize, yieldgaps_soybean, nrow=1, ncol=2) )
dev.off()
# png(paste0(path, '3-output-files/maize-soy-chinyanja/descriptive-stats/panel-descriptives-yieldgaps-b.png'), units='in', width=8.5, height=8.5, res=500)
# ( panel_descriptives <- ggpubr::ggarrange(maize_field, maize_plantpop, soybean_field, soybean_biomass, nrow=2, ncol=2) )
# dev.off()
png(paste0(path, '3-output-files/maize-soy-chinyanja/descriptive-stats/panel-descriptives-yieldgaps-c.png'), units='in', width=9, height=4.35, res=500)
( panel_descriptives <- ggpubr::ggarrange(maize_field, soybean_field, nrow=1, ncol=2) )
dev.off()
png(paste0(path, '3-output-files/maize-soy-chinyanja/descriptive-stats/panel-descriptives-yieldgaps-d.png'), units='in', width=9, height=4.35, res=500)
( panel_descriptives <- ggpubr::ggarrange(maize_plantpop, soybean_biomass, nrow=1, ncol=2) )
dev.off()

# ------------------------------------------------------------------------------
# partial factor productivity (for maize only)
# ------------------------------------------------------------------------------

crop <- 'maize'
maize <- read.csv(paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-", crop, ".csv"))
png(paste0(path, '3-output-files/maize-soy-chinyanja/descriptive-stats/panel-descriptives-maize-nutrients.png'), units='in', width=12.25, height=8, res=500)
par(mfrow=c(2,3), mar=c(4.5,5,1,1), xaxs='i', yaxs='i', cex.axis=1.5, cex.lab=1.7)
# yield response to N
plot(maize$nfert_kgha, maize$maize_yield_kgha/1000, col='white', xlab='N fertilizer applied (kg N/ha)', ylab='Maize yield (t/ha)', xlim=c(0, 250), ylim=c(0, 6))
grid(nx=NULL, ny=NULL)
cols <- c(alpha('#f7d13d', 0.7), alpha('#cf4446', 0.7), alpha('#4a0c6b', 0.7))
i <- 1
for(cty in unique(maize$country)){
  sb <- subset(maize, country == cty)
  points(sb$nfert_kgha, sb$maize_yield_kgha/1000, pch=21, cex=1.8, col='grey20', bg=cols[i])
  i <- i + 1 }
box()
# yield response to P
plot(maize$pfert_kgha, maize$maize_yield_kgha/1000, col='white', xlab='P fertilizer applied (kg P/ha)', ylab='Maize yield (t/ha)', xlim=c(0, 40), ylim=c(0, 6))
grid(nx=NULL, ny=NULL)
cols <- c(alpha('#f7d13d', 0.7), alpha('#cf4446', 0.7), alpha('#4a0c6b', 0.7))
i <- 1
for(cty in unique(maize$country)){
  sb <- subset(maize, country == cty)
  points(sb$pfert_kgha, sb$maize_yield_kgha/1000, pch=21, cex=1.8, col='grey20', bg=cols[i])
  i <- i + 1 }
box()
# yield response to K
plot(maize$kfert_kgha, maize$maize_yield_kgha/1000, col='white', xlab='K fertilizer applied (kg K/ha)', ylab='Maize yield (t/ha)', xlim=c(0, 50), ylim=c(0, 6))
grid(nx=NULL, ny=NULL)
cols <- c(alpha('#f7d13d', 0.7), alpha('#cf4446', 0.7), alpha('#4a0c6b', 0.7))
i <- 1
for(cty in unique(maize$country)){
  sb <- subset(maize, country == cty)
  points(sb$kfert_kgha, sb$maize_yield_kgha/1000, pch=21, cex=1.8, col='grey20', bg=cols[i])
  i <- i + 1 }
box()
# PFP-N
plot(maize$nfert_kgha, maize$maize_yield_kgha/maize$nfert_kgha, col='white', xlab='N fertilizer applied (kg N/ha)', ylab='PFP-N (kg grain/kg N)', xlim=c(0, 250), ylim=c(0, 300))
grid(nx=NULL, ny=NULL)
cols <- c(alpha('#f7d13d', 0.7), alpha('#cf4446', 0.7), alpha('#4a0c6b', 0.7))
i <- 1
for(cty in unique(maize$country)){
  sb <- subset(maize, country == cty)
  points(sb$nfert_kgha, sb$maize_yield_kgha/sb$nfert_kgha, pch=21, cex=1.8, col='grey20', bg=cols[i])
  i <- i + 1 }
legend('topright', cex=1.6, bty='n', legend=c('Malawi', 'Zambia', 'Mozambique'), pch=21, pt.bg=cols, pt.cex=1.9)
box()
# PFP-P
plot(maize$pfert_kgha, maize$maize_yield_kgha/maize$pfert_kgha, col='white', xlab='P fertilizer applied (kg P/ha)', ylab='PFP-P (kg grain/kg P)', xlim=c(0, 40), ylim=c(0, 1500))
grid(nx=NULL, ny=NULL)
cols <- c(alpha('#f7d13d', 0.7), alpha('#cf4446', 0.7), alpha('#4a0c6b', 0.7))
i <- 1
for(cty in unique(maize$country)){
  sb <- subset(maize, country == cty)
  points(sb$pfert_kgha, sb$maize_yield_kgha/sb$pfert_kgha, pch=21, cex=1.8, col='grey20', bg=cols[i])
  i <- i + 1 }
legend('topright', cex=1.6, bty='n', legend=c('Malawi', 'Zambia', 'Mozambique'), pch=21, pt.bg=cols, pt.cex=1.9)
box()
# PFP-K
plot(maize$kfert_kgha, maize$maize_yield_kgha/maize$kfert_kgha, col='white', xlab='K fertilizer applied (kg K/ha)', ylab='PFP-K (kg grain/kg K)', xlim=c(0, 50), ylim=c(0, 800))
grid(nx=NULL, ny=NULL)
cols <- c(alpha('#f7d13d', 0.7), alpha('#cf4446', 0.7), alpha('#4a0c6b', 0.7))
i <- 1
for(cty in unique(maize$country)){
  sb <- subset(maize, country == cty)
  points(sb$kfert_kgha, sb$maize_yield_kgha/sb$kfert_kgha, pch=21, cex=1.8, col='grey20', bg=cols[i])
  i <- i + 1 }
legend('topright', cex=1.6, bty='n', legend=c('Malawi', 'Zambia', 'Mozambique'), pch=21, pt.bg=cols, pt.cex=1.9)
box()
dev.off()

# for tek and fasil
maize$pfpn <- ifelse(maize$nfert_kgha > 10, maize$maize_yield_kgha/maize$nfert_kgha, NA) 
par(mfrow=c(1,2), mar=c(5,5,3,1), las=2)
zmb <- subset(maize, country=='Zambia')
boxplot(zmb$pfpn ~ zmb$district, ylim=c(0, 250), xlab='', ylab='PFP-N (kg grain/kg N applied)')
abline(h=mean(zmb$pfpn, na.rm=T), col=2, lwd=2)
title(paste0('Zambia, PFP = ', round(mean(zmb$pfpn, na.rm=T), 1), ' kg grain/kg N applied'))
mwi <- subset(maize, country=='Malawi')
boxplot(mwi$pfpn ~ mwi$district, ylim=c(0,250), xlab='', ylab='PFP-N (kg grain/kg N applied)')
abline(h=mean(mwi$pfpn, na.rm=T), col=2, lwd=2)
title(paste0('Malawi, PFP = ', round(mean(mwi$pfpn, na.rm=T), 1), ' kg grain/kg N applied'))
dev.off()

# ------------------------------------------------------------------------------
# main figure
# ------------------------------------------------------------------------------

# load and wrangle data
path <- 'D:/Working Papers/EiA Yield Gaps/'
crop <- 'soybean'
df <- read.csv(paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-", crop, ".csv"))
if(crop=='maize'){
  crop_data <- df[c('district', 'maize_yield_kgha', 'plot_geotraced_area_m2', 'date_planting', 'maize_plantpop_plha', 'nfert_kgha', 'pfert_kgha', 'kfert_kgha', 'weeding_1st_das')]
  colnames(crop_data)[colnames(crop_data) == 'maize_yield_kgha'] <- 'cc_yield_tha'
  colnames(crop_data)[colnames(crop_data) == 'maize_plantpop_plha'] <- 'seed_kgha'
} else{
  crop_data <- df[c('district', 'soy_yield_kgha', 'plot_geotraced_area_m2', 'date_planting', 'seed_kgha', 'weeding_1st_das')]
  colnames(crop_data)[colnames(crop_data) == 'soy_yield_kgha'] <- 'cc_yield_tha'
  crop_data$nfert_kgha <- 0
  crop_data$pfert_kgha <- 0
  crop_data$kfert_kgha <- 0
  } 
crop_data$plot_geotraced_area_m2 <- crop_data$plot_geotraced_area_m2/10000
crop_data$date_planting <- ifelse(crop_data$date_planting < 100, crop_data$date_planting+365, crop_data$date_planting)
# aggregate and order factors
mean_values <- aggregate(. ~ district, crop_data, mean)
mean_values <- mean_values[order(mean_values$cc_yield_tha), ]
mean_values$district <- factor(mean_values$district, levels=mean_values$district)
melted_df <- reshape2::melt(mean_values, id.vars='district')
# perform pairwise comparisons and get letters
get_letters <- function(variable) {
  model <- aov(as.formula(paste(variable, "~ district")), data=crop_data)
  emmeans_result <- emmeans::emmeans(model, pairwise ~ district)
  cld_result <- multcomp::cld(emmeans_result, alpha=0.05, Letters=letters)
  return(data.frame(district=cld_result$district, letters=cld_result$.group)) }
letters_list <- lapply(names(mean_values)[-c(1)], get_letters)
names(letters_list) <- names(mean_values)[-c(1)]
# add letters to data frame with means
for(variable in names(letters_list)) { letters_list[[variable]]$variable <- variable }
letters_df <- do.call(rbind, letters_list)
melted_df <- merge(melted_df, letters_df, by=c("variable", 'district'))
melted_df$letters <- gsub(' ', '', melted_df$letters)
# order variables for plotting
variable_order <- c('weeding_1st_das', 'kfert_kgha', 'pfert_kgha', "nfert_kgha", "seed_kgha", "date_planting", "plot_geotraced_area_m2", "cc_yield_tha")
melted_df$variable <- factor(melted_df$variable, levels=variable_order)
# final table
melted_df_final <- melted_df
melted_df_final$value_let <- paste0(round(melted_df_final$value, 1), ' ', melted_df_final$letters)
melted_df_final <- reshape2::dcast(melted_df_final, district ~ variable, value.var='value_let')
melted_df_final$crop <- crop
melted_df_final <- melted_df_final[c('crop', 'district', 'cc_yield_tha', 'plot_geotraced_area_m2', 'date_planting', 'seed_kgha', 'nfert_kgha', 'pfert_kgha', 'kfert_kgha', 'weeding_1st_das')]
write.csv(melted_df_final, paste0(path, '3-output-files/maize-soy-chinyanja/descriptive-stats/', crop, '-table.csv'), row.names=F)
