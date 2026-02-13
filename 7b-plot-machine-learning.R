
# ------------------------------------------------------------------------------
# load data
# ------------------------------------------------------------------------------

path <- 'C:/# JVASCO/Working Papers/EiA Yield Gaps/'

# ------------------------------------------------------------------------------
# libraries
# ------------------------------------------------------------------------------

library(ggplot2)
library(viridis)
library(ggpubr)
library(ggpattern)

# ------------------------------------------------------------------------------
# custom theme
# ------------------------------------------------------------------------------

theme <- theme(legend.position = 'none',
               legend.background = element_rect(fill = "whitesmoke", size = 0.5),               
               panel.background=element_rect(fill='whitesmoke', color='whitesmoke'),
               panel.grid.major=element_line(color='gainsboro', size=.5),
               panel.grid.minor=element_line(color='whitesmoke', size=.5),
               panel.border=element_rect(colour="black", fill=NA, size=.3),
               strip.text.x=element_text(size=12),
               axis.text=element_text(size=12), axis.title=element_text(size=13))

# ------------------------------------------------------------------------------
# model evaluation
# ------------------------------------------------------------------------------

maize <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/maize-train-predictions.csv"))[c('cc_yield_tha', 'predict')]
maize$crop <- 'Maize'
soybean <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/soybean-train-predictions.csv"))[c('cc_yield_tha', 'predict')]
soybean$crop <- 'Soybean'
train_pred <- rbind(maize, soybean)
mako_colors <- viridis::inferno(10)[c(7,4)]
train_plot <- 
  ggplot(train_pred, aes(x=cc_yield_tha, y=predict, color=crop)) + # color=country
  geom_abline() + geom_point(alpha=0.5, size=2.5) + 
  geom_smooth(method='lm', formula=y ~ x, aes(color = crop), fill='white', alpha=0.7, size=5, linewidth=0.7) +
  stat_regline_equation(label.x=c(0.5,2.5), label.y=4.5, aes(label=after_stat(eq.label)), size=3) +
  stat_regline_equation(label.x=c(0.5,2.5), label.y=4.2, aes(label=after_stat(rr.label)), size=3) +
  annotate("text", x = 1.0, y = 5, label = "Maize", fontface = "bold", size = 4, color = viridis::inferno(10)[c(7)]) +
  annotate("text", x = 3.2, y = 5, label = "Soybean", fontface = "bold", size = 4, color = viridis::inferno(10)[c(3)]) +
  scale_color_manual(values = mako_colors) +
  scale_y_continuous(limits=c(0,6), breaks = seq(0, 6, by = 1)) + scale_x_continuous(limits=c(0,6), breaks = seq(0, 6, by = 1)) + 
  ylab('Predicted crop yield (t/ha)') + xlab('Observed crop yield (t/ha)') +
  annotate("text", x = -Inf, y = Inf, label = "A)", hjust = -0.5, vjust = 2, size = 5) + theme +
  theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14)) 
maize <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/maize-test-predictions.csv"))[c('cc_yield_tha', 'predict')]
maize$crop <- 'maize'
soybean <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/soybean-test-predictions.csv"))[c('cc_yield_tha', 'predict')]
soybean$crop <- 'Soybean'
test_pred <- rbind(maize, soybean)
mako_colors <- viridis::inferno(10)[c(7,4)]
test_plot <- 
  ggplot(test_pred, aes(x=cc_yield_tha, y=predict, color=crop)) + # color=country
  geom_abline() + geom_point(alpha=0.5, size=2.5) + 
  geom_smooth(method='lm', formula=y ~ x, aes(color = crop), fill='white', alpha=0.7, size=5, linewidth=0.7) +
  stat_regline_equation(label.x=c(0.5,2.5), label.y=4.5, aes(label=after_stat(eq.label)), size=3) +
  stat_regline_equation(label.x=c(0.5,2.5), label.y=4.2, aes(label=after_stat(rr.label)), size=3) +
  annotate("text", x = 1.0, y = 5, label = "Maize", fontface = "bold", size = 4, color = viridis::inferno(10)[c(7)]) +
  annotate("text", x = 3.2, y = 5, label = "Soybean", fontface = "bold", size = 4, color = viridis::inferno(10)[c(3)]) +
  scale_color_manual(values = mako_colors) +
  scale_y_continuous(limits=c(0,6), breaks = seq(0, 6, by = 1)) + scale_x_continuous(limits=c(0,6), breaks = seq(0, 6, by = 1)) + 
  ylab('Predicted crop yield (t/ha)') + xlab('Observed crop yield (t/ha)') +
  annotate("text", x = -Inf, y = Inf, label = "B)", hjust = -0.5, vjust = 2, size = 5) + theme + 
  theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14)) 
png(paste0(path, '3-output-files/maize-soy-chinyanja/machine-learning/figures/rf-evaluation.png'), units='in', width=9, height=4.5, res=500)
( panel_evaluation <- ggpubr::ggarrange(train_plot, test_plot, nrow=1, ncol=2) )
dev.off()

# ------------------------------------------------------------------------------
# variable importance
# ------------------------------------------------------------------------------

climate <- c('rain_cv', 'tmax_av', 'tmin_av', "rad_sum", "rain_sum", "season_days")
soil <- c("ph_water", 'soc', 'slope', 'clay_silt')
planting <- c("plantpop_ha", 'seed_type', "sowing_doy", "seed_kgha")    
nutrient <- c("pfert_kgha", "nfert_kgha", "orgfert_yn", "kfert_kgha", "crop_stand")    
diseases <- c("weeds", "pests", "weeding_1st", "diseases")    

# feature importance
for(crop in c('maize', 'soybean')){
  print(crop)
  varimp <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/", crop, "-feature-importance.csv"))
  varimp$Variable <- gsub('maize_plantpop_plha', 'plantpop_ha', varimp$Variable)
  varimp$Variable <- gsub('date_planting', 'sowing_doy', varimp$Variable)
  varimp$Variable <- gsub('weed_mgt', 'weeds', varimp$Variable)
  varimp$Variable <- gsub('pest_damage', 'pests', varimp$Variable)
  varimp$Variable <- gsub('diseases_damage', 'diseases', varimp$Variable)
  varimp$Variable <- gsub('pH', 'ph_water', varimp$Variable)
  varimp$Variable <- gsub('SOC', 'soc', varimp$Variable)
  varimp$Variable <- gsub('_das', '', varimp$Variable)
  varimp$Variable <- gsub('crop_condition', 'crop_stand', varimp$Variable)
  varimp$group <- ifelse(unique(varimp$Variable) %in% climate, 'Climate', NA)
  varimp$group <- ifelse(unique(varimp$Variable) %in% soil, 'Soil', varimp$group)
  varimp$group <- ifelse(unique(varimp$Variable) %in% planting, 'Planting', varimp$group)
  varimp$group <- ifelse(unique(varimp$Variable) %in% nutrient, 'Nutrition', varimp$group)
  varimp$group <- ifelse(unique(varimp$Variable) %in% diseases, 'Biotic', varimp$group)
  varimp$group <- factor(varimp$group, level=c('Climate', 'Soil', 'LandPrep', 'Planting', 'Nutrition', 'Biotic'))
  myColors <- viridis::mako(8, direction=1)[c(8,7,6,5,4,3)]
  names(myColors) <- levels(varimp$group)
  varimp_bioph <- subset(varimp, group=='Climate' | group=='Soil')[1:6,]
  varimp_agron <- subset(varimp, group!='Climate' & group!='Soil')[1:6,]
  varimp <- rbind(varimp_bioph, varimp_agron)
  varimp <- varimp[order(varimp$Relative.Importance, decreasing=T),]
  if(crop=='maize'){
    if(length(unique(varimp$group))==4){
      pt <- c("none", "none", "stripe", "stripe")
    }else if(length(unique(varimp$group))==5){ 
      pt <- c("none", "none", "stripe", "stripe", "stripe")
    }else if(length(unique(varimp$group))==6){ 
      pt <- c("none", "none", "stripe", "stripe", "stripe", "stripe")
    } 
    varimp_maize <- 
      ggplot(varimp, aes(x=reorder(Variable, Scaled.Importance), weight=Scaled.Importance, fill=group, pattern=group, colour=group)) + 
      geom_bar_pattern(color="black", pattern_fill = "black", pattern_angle = 30, pattern_density = 0.05, pattern_spacing = 0.02) + 
      coord_flip() +
      scale_pattern_manual(values = c(Climate="none", Soil="none", Planting='stripe', Nutrition='stripe', Biotic='stripe')) +
      scale_fill_manual(values=myColors) + 
      ylab("Scaled feature importance") +
      xlab("") + theme + theme(legend.position = c(0.95, 0.05), legend.justification = c(1, 0), legend.text = element_text(size = 12)) +
      guides(fill = guide_legend(title='A) Maize', override.aes = list(pattern = pt)), pattern = "none", colour = "none") +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    ggpubr::ggarrange(varimp_maize, nrow=1, ncol=1) }  
  if(crop=='soybean'){
    if(length(unique(varimp$group))==4){
      pt <- c("none", "none", "stripe", "stripe")
    }else if(length(unique(varimp$group))==5){ 
      pt <- c("none", "none", "stripe", "stripe", "stripe")
    }else if(length(unique(varimp$group))==6){ 
      pt <- c("none", "none", "stripe", "stripe", "stripe", "stripe")
    } 
    varimp_soy <- 
      ggplot(varimp, aes(x=reorder(Variable, Scaled.Importance), weight=Scaled.Importance, fill=group, pattern=group, colour=group)) + 
      geom_bar_pattern(color="black", pattern_fill = "black", pattern_angle = 30, pattern_density = 0.05, pattern_spacing = 0.02) + 
      coord_flip() +
      scale_pattern_manual(values = c(Climate="none", Soil="none", Planting='stripe', Nutrition='stripe', Biotic='stripe')) +
      scale_fill_manual(values=myColors) + 
      ylab("Scaled feature importance") +
      xlab("") + theme + theme(legend.position = c(0.95, 0.05), legend.justification = c(1, 0), legend.text = element_text(size = 12)) +
      guides(fill = guide_legend(title='B) Soybean', override.aes = list(pattern = pt)), pattern = "none", colour = "none") +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    ggpubr::ggarrange(varimp_soy, nrow=1, ncol=1) } 
}

# absolute shap values
for(crop in c('maize', 'soybean')){
  print(crop)
  shaps <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/", crop, "-shap-values.csv"))
  shaps <- subset(shaps, select=-c(BiasTerm))
  data.table::setnames(shaps, old=c('date_planting', 'pH', 'SOC'), new=c('sowing_doy', 'ph_water', 'soc'), skip_absent=T)
  names(shaps) <- gsub('_das', '', names(shaps))
  # absolute
  shaps <- stack(as.data.frame(t(colMeans(abs(shaps)))))
  names(shaps) <- c("value", "variable")
  shaps$variable <- gsub('maize_plantpop_plha', 'plantpop_ha', shaps$variable)
  shaps$variable <- gsub('date_planting', 'sowing_doy', shaps$variable)
  shaps$variable <- gsub('weed_mgt', 'weeds', shaps$variable)
  shaps$variable <- gsub('pest_damage', 'pests', shaps$variable)
  shaps$variable <- gsub('diseases_damage', 'diseases', shaps$variable)
  shaps$variable <- gsub('pH', 'ph_water', shaps$variable)
  shaps$variable <- gsub('SOC', 'soc', shaps$variable)
  shaps$variable <- gsub('_das', '', shaps$variable)
  shaps$variable <- gsub('crop_condition', 'crop_stand', shaps$variable)
  shaps <- shaps[order(shaps$value, decreasing=T),]
  shaps$group <- ifelse(unique(shaps$variable) %in% climate, 'Climate', NA)
  shaps$group <- ifelse(unique(shaps$variable) %in% soil, 'Soil', shaps$group)
  shaps$group <- ifelse(unique(shaps$variable) %in% planting, 'Planting', shaps$group)
  shaps$group <- ifelse(unique(shaps$variable) %in% nutrient, 'Nutrition', shaps$group)
  shaps$group <- ifelse(unique(shaps$variable) %in% diseases, 'Biotic', shaps$group)
  shaps$group <- factor(shaps$group, level=c('Climate', 'Soil', 'LandPrep', 'Planting', 'Nutrition', 'Biotic'))
  myColors <- viridis::mako(8, direction=1)[c(8,7,6,5,4,3)]
  names(myColors) <- levels(shaps$group)
  shaps_bioph <- subset(shaps, group=='Climate' | group=='Soil')[1:6,]
  shaps_agron <- subset(shaps, group!='Climate' & group!='Soil')[1:6,]
  shaps <- rbind(shaps_bioph, shaps_agron)
  shaps <- shaps[order(shaps$value, decreasing=T),]
  if(crop=='maize'){
    if(length(unique(shaps$group))==4){
      pt <- c("none", "none", "stripe", "stripe")
    }else if(length(unique(shaps$group))==5){ 
      pt <- c("none", "none", "stripe", "stripe", "stripe")
    }else if(length(unique(shaps$group))==6){ 
      pt <- c("none", "none", "stripe", "stripe", "stripe", "stripe")
    } 
    shaps_maize <- 
      ggplot(shaps, aes(x=reorder(variable, value), weight=value, fill=group, pattern=group, colour=group)) + 
      geom_bar_pattern(color="black", pattern_fill = "black", pattern_angle = 30, pattern_density = 0.05, pattern_spacing = 0.02) + 
      coord_flip() +
      scale_pattern_manual(values = c(Climate="none", Soil="none", Planting='stripe', Nutrition='stripe', Biotic='stripe')) +
      scale_fill_manual(values=myColors) + 
      ylab("|SHAP values|") +
      xlab("") + theme + theme(legend.position = c(0.95, 0.05), legend.justification = c(1, 0), legend.text = element_text(size = 12)) +
      guides(fill = guide_legend(title='C) Maize', override.aes = list(pattern = pt)), pattern = "none", colour = "none") +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    ggpubr::ggarrange(shaps_maize, nrow=1, ncol=1) }  
  if(crop=='soybean'){
    if(length(unique(shaps$group))==4){
      pt <- c("none", "none", "stripe", "stripe")
    }else if(length(unique(shaps$group))==5){ 
      pt <- c("none", "none", "stripe", "stripe", "stripe")
    }else if(length(unique(shaps$group))==6){ 
      pt <- c("none", "none", "stripe", "stripe", "stripe", "stripe")
    } 
    shaps_soy <- 
      ggplot(shaps, aes(x=reorder(variable, value), weight=value, fill=group, pattern=group, colour=group)) + 
      geom_bar_pattern(color="black", pattern_fill = "black", pattern_angle = 30, pattern_density = 0.05, pattern_spacing = 0.02) + 
      coord_flip() +
      scale_pattern_manual(values = c(Climate="none", Soil="none", Planting='stripe', Nutrition='stripe', Biotic='stripe')) +
      scale_fill_manual(values=myColors) + 
      ylab("|SHAP values|") +
      xlab("") + theme + theme(legend.position = c(0.95, 0.05), legend.justification = c(1, 0), legend.text = element_text(size = 12)) +
      guides(fill = guide_legend(title='D) Soybean', override.aes = list(pattern = pt)), pattern = "none", colour = "none") +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    ggpubr::ggarrange(shaps_soy, nrow=1, ncol=1) }  
}

# final plot
png(paste0(path, '3-output-files/maize-soy-chinyanja/machine-learning/figures/varimp-final.png'), units='in', width=9.5, height=8, res=500)
( panel_varimp <- ggpubr::ggarrange(varimp_maize, varimp_soy, shaps_maize, shaps_soy, nrow=2, ncol=2, align=c('h')) )
dev.off()

# ------------------------------------------------------------------------------
# shap values
# ------------------------------------------------------------------------------

for(crop in c('maize', 'soybean')){
  shaps <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/", crop, "-shap-values.csv"))
  data.table::setnames(shaps, old=c('crop_condition', 'date_planting', 'pH', 'SOC', 'maize_plantpop_plha', 'weed_mgt', 'pest_damage', 'disease_damage', 'weeding_1st_das'), new=c('crop_stand', 'sowing_doy', 'ph_water', 'soc', 'plantpop_ha', 'weeds', 'pests', 'diseases', 'weeding_1st'), skip_absent=T)
  shaps <- shaps[order(shaps$ID),]
  shaps <- subset(shaps, select=-c(BiasTerm))
  shaps_boxp <- subset(shaps, select=colnames(shaps)%in%c('ID', 'seed_type', 'weeds')) 
  shaps <- subset(shaps, select=colnames(shaps)%in%c(planting, nutrient, diseases)) 
  train_pred <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/", crop, "-train-predictions.csv"))
  test_pred <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/", crop, "-test-predictions.csv"))
  full <- rbind(train_pred, test_pred)
  full <- full[order(full$ID),]
  data.table::setnames(full, old=c('crop_condition', 'date_planting', 'pH', 'SOC', 'maize_plantpop_plha', 'weed_mgt', 'pest_damage', 'disease_damage', 'weeding_1st_das'), new=c('crop_stand', 'sowing_doy', 'ph_water', 'soc', 'plantpop_ha', 'weeds', 'pests', 'diseases', 'weeding_1st'), skip_absent=T)
  if(crop=='maize'){ full$plantpop_ha <- full$plantpop_ha / 1000 }
  # contributions
  sv <- shapviz::shapviz(as.matrix(shaps), subset(full, select=-c(cc_yield_tha)))
  shap_sum <- shapviz::sv_importance(sv, kind='beeswarm', max_display=12, bee_adjust=1, viridis_args=list(begin=0.1, end=0.9, option='mako'))
  # partial dependency
  if(crop=='maize'){
    shap_maize <- shap_sum + 
      theme + theme(legend.position = c(0.95, 0.05), legend.justification = c(1, 0), legend.text = element_text(size = 12)) +
      annotate("text", x = -Inf, y = Inf, label = "A)", hjust = -0.5, vjust = 2, size = 5) +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    pd_variable <- 'plantpop_ha'
    pd_color <- 'seed_type'
    xlab <- 'Plant population (x1000 plants/ha)'
    ylab <- 'SHAP value (t/ha)'
    xlimit <- c(0, 100)
    ylimit <- c(min(shaps[pd_variable])-0.05, max(shaps[pd_variable])+0.05)
    seed_levels <- unique(full$seed_type)
    mako_colors <- viridisLite::viridis(length(seed_levels), option = "mako", begin = 0.3, end = 0.7)
    names(mako_colors) <- seed_levels  # Name colors for mapping
    pd_maize <- shapviz::sv_dependence(sv, v=pd_variable, color_var=pd_color, viridis_args=list(begin=0.1, end=0.9, option='mako'))
    pd_maize <- pd_maize + scale_x_continuous(limits=xlimit) + scale_y_continuous(limits=ylimit) + 
      geom_point(size=2) + 
      scale_color_manual(values = mako_colors) +
      xlab(xlab) + ylab(ylab) + theme + 
      theme(legend.position = c(0.75, 0.15), legend.direction = "vertical", legend.title = element_text(hjust = 0.5), legend.text = element_text(size = 12), axis.text = element_text(size = 12.5), axis.title = element_text(size = 14)) +
      guides(color = guide_legend(title.position = "top", title.hjust = 0.5)) +
      annotate("text", x = -Inf, y = Inf, label = "B)", hjust = -0.5, vjust = 2, size = 5) + 
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    pd_variable <- 'nfert_kgha'
    pd_color <- 'plantpop_ha'
    xlab <- 'N fertilizer (kg N/ha)'
    ylab <- 'SHAP value (t/ha)'
    xlimit <- c(0, 250)
    ylimit <- c(min(shaps[pd_variable])-0.05, max(shaps[pd_variable])+0.05)
    pd_maize2 <- shapviz::sv_dependence(sv, v=pd_variable, color_var=pd_color, viridis_args=list(begin=0.1, end=0.9, option='mako'))
    pd_maize2 <- pd_maize2 + scale_x_continuous(limits=xlimit) + scale_y_continuous(limits=ylimit) + 
      geom_point(size=2) + 
      xlab(xlab) + ylab(ylab) + theme + 
      theme(legend.position = c(0.75, 0.15), legend.direction = "horizontal", legend.title = element_text(hjust = 0.5), legend.text = element_text(size = 12)) +
      guides(color = guide_colorbar(title.position = "top", title.hjust = 0.5)) +
      annotate("text", x = -Inf, y = Inf, label = "C)", hjust = -0.5, vjust = 2, size = 5) + 
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    ggpubr::ggarrange(shap_maize, pd_maize, pd_maize2, nrow=1, ncol=3) } 
  if(crop=='soybean'){
    shap_soy <- shap_sum + 
      theme + theme(legend.position = c(0.95, 0.05), legend.justification = c(1, 0), legend.text = element_text(size = 12)) + 
      annotate("text", x = -Inf, y = Inf, label = "D)", hjust = -0.5, vjust = 2, size = 5) + 
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    pd_variable <- 'seed_kgha'
    pd_color <- 'seed_type'
    xlab <- 'Seed rate (kg/ha)'
    ylab <- 'SHAP value (t/ha)'
    xlimit <- c(0, 100)
    ylimit <- c(min(shaps[pd_variable])-0.02, max(shaps[pd_variable])+0.02)
    seed_levels <- unique(full$seed_type)
    mako_colors <- viridisLite::viridis(length(seed_levels), option = "mako", begin = 0.3, end = 0.7)
    names(mako_colors) <- seed_levels  # Name colors for mapping
    pd_soy <- shapviz::sv_dependence(sv, v=pd_variable, color_var=pd_color, viridis_args=list(begin=0.1, end=0.9, option='mako'))
    pd_soy <- pd_soy + scale_x_continuous(limits=xlimit) + scale_y_continuous(limits=ylimit) + 
      geom_point(size=2) + 
      scale_color_manual(values = mako_colors) +
      xlab(xlab) + ylab(ylab) + theme + 
      theme(legend.position = c(0.75, 0.15), legend.direction = "vertical", legend.title = element_text(hjust = 0.5), legend.text = element_text(size = 12), axis.text = element_text(size = 12.5), axis.title = element_text(size = 14)) +
      guides(color = guide_legend(title.position = "top", title.hjust = 0.5)) +
      annotate("text", x = -Inf, y = Inf, label = "F)", hjust = -0.5, vjust = 2, size = 5) +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    boxpl_variety <- merge(shaps_boxp, full[c('ID', 'seed_type')], by='ID')
    xlab <- 'Variety type'
    ylab <- 'SHAP value (t/ha)'
    ylimit <- c(min(boxpl_variety['seed_type.x'])-0.0025, max(boxpl_variety['seed_type.x'])+0.0025)
    pd_soy2 <- ggplot(boxpl_variety, aes(x = factor(seed_type.y), y = seed_type.x)) +
      geom_point(size=2) + 
      geom_boxplot(outlier.shape = NA, fill = "whitesmoke", alpha = 0.8) +
      geom_jitter(aes(color = seed_type.x), width = 0.22, alpha = 0.5) +
      scale_y_continuous(limits=ylimit) + 
      xlab(xlab) + ylab(ylab) + theme + 
      # theme(legend.position = c(0.75, 0.8), legend.direction = "horizontal", legend.title = element_text(hjust = 0.5), legend.text = element_text(angle=90, size = 12)) +
      guides(color = guide_colorbar(title.position = "top", title.hjust = 0.5)) +
      annotate("text", x = -Inf, y = Inf, label = "E)", hjust = -0.5, vjust = 2, size = 5) +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    ggpubr::ggarrange(shap_soy, pd_soy, pd_soy2, nrow=1, ncol=2) } 
}

# final plot
png(paste0(path, '3-output-files/maize-soy-chinyanja/machine-learning/figures/shaps-final.png'), units='in', width=13.25, height=8, res=500)
( panel_shaps <- ggpubr::ggarrange(shap_maize, shap_soy, nrow=2, ncol=1, align=c('v')) )
( panel_pdps1 <- ggpubr::ggarrange(pd_maize, pd_soy2, nrow=2, ncol=1, align=c('v')) )
( panel_pdps2 <- ggpubr::ggarrange(pd_maize2, pd_soy, nrow=2, ncol=1, align=c('v')) )
( panel_both <- ggpubr::ggarrange(panel_shaps, panel_pdps1, panel_pdps2, nrow=1, ncol=3, align=c('h')) )
dev.off()

# ------------------------------------------------------------------------------
# shap values by regions
# ------------------------------------------------------------------------------

for(crop in c('maize', 'soybean')){
  # load shaps
  shaps <- read.csv(paste0(path, "3-output-files/maize-soy-chinyanja/machine-learning/", crop, "-shap-values.csv"))
  data.table::setnames(shaps, old=c('crop_condition', 'date_planting', 'pH', 'SOC', 'maize_plantpop_plha', 'weed_mgt', 'pest_damage', 'disease_damage', 'weeding_1st_das'), new=c('crop_stand', 'sowing_doy', 'ph_water', 'soc', 'plantpop_ha', 'weeds', 'pests', 'diseases', 'weeding_1st'), skip_absent=T)
  shaps <- subset(shaps, select=-c(BiasTerm))
  shaps <- subset(shaps, select=colnames(shaps)%in%c('ID', 'rain_cv', soil, planting, nutrient)) 
  colnames(shaps)[-1] <- paste0('shaps_', colnames(shaps)[-1])
  # load data
  ids <- read.csv(paste0(path, "1-field-data/maize-soy-chinyanja/processed/#-crop-cuts-clean-analysis-", crop, "-ID.csv"))
  ids <- ids[c("ID", "X_uuid", "country", "district")]
  # merge both
  data <- merge(ids, shaps, by='ID')
  # make plot
  if(crop=='maize'){
    group_ordered <- with(data, reorder(district, shaps_plantpop_ha, median))
    data_ordered <- data
    data_ordered$district <- factor(data_ordered$district, levels=levels(group_ordered))
    colors <- viridis(6, option = "G", direction = -1)[c(1,2,3,4,5)]
    ylim <- c(min(data_ordered$shaps_plantpop_ha)-0.05, max(data_ordered$shaps_plantpop_ha)+0.05)
    maize_pop <- 
      ggplot(data_ordered, aes(y=shaps_plantpop_ha, x=district, fill=district)) + 
      geom_hline(yintercept = 0, linetype = "solid", color = "black") +
      geom_boxplot(outlier.colour="black", outlier.shape=16, outlier.size=1, notch=F) +
      scale_fill_manual(values = colors) +
      scale_y_continuous(limits=ylim, labels = scales::number_format(accuracy = 0.01)) + 
      ylab('SHAP for plant population (t/ha)') + xlab('') + 
      annotate("text", x = -Inf, y = Inf, label = "A) Maize", hjust = -0.2, vjust = 2, size = 5) +
      scale_x_discrete(labels = c("Angonia" = "Angonia\n(MOZ)", "Sinda" = "Sinda\n(ZMB)", "Katete" = "Katete\n(ZMB)", "Lilongwe" = "Lilongwe\n(MWI)", "Kasungu" = "Kasungu\n(MWI)")) +
      theme(axis.text.x=element_text(angle=0, vjust=1, hjust=0.5)) + theme +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    group_ordered <- with(data, reorder(district, shaps_nfert_kgha, median))
    data_ordered <- data
    data_ordered$district <- factor(data_ordered$district, levels=levels(group_ordered))
    colors <- viridis(6, option = "G", direction = -1)[c(1,2,3,4,5)]
    ylim <- c(min(data_ordered$shaps_nfert_kgha)-0.05, max(data_ordered$shaps_nfert_kgha)+0.05)
    maize_nrate <- 
      ggplot(data_ordered, aes(y=shaps_nfert_kgha, x=district, fill=district)) + 
      geom_hline(yintercept = 0, linetype = "solid", color = "black") +
      geom_boxplot(outlier.colour="black", outlier.shape=16, outlier.size=1, notch=F) +
      scale_fill_manual(values = colors) +
      scale_y_continuous(limits=ylim, labels = scales::number_format(accuracy = 0.01)) + 
      ylab('SHAP for N fertilizer (t/ha)') + xlab('') + 
      annotate("text", x = -Inf, y = Inf, label = "B) Maize", hjust = -0.2, vjust = 2, size = 5) +
      scale_x_discrete(labels = c("Angonia" = "Angonia\n(MOZ)", "Sinda" = "Sinda\n(ZMB)", "Katete" = "Katete\n(ZMB)", "Lilongwe" = "Lilongwe\n(MWI)", "Kasungu" = "Kasungu\n(MWI)")) +
      theme(axis.text.x=element_text(angle=0, vjust=1, hjust=0.5)) + theme +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    group_ordered <- with(data, reorder(district, shaps_rain_cv, median))
    data_ordered <- data
    data_ordered$district <- factor(data_ordered$district, levels=levels(group_ordered))
    colors <- viridis(6, option = "G", direction = -1)[c(1,2,3,4,5)]
    ylim <- c(min(data_ordered$shaps_rain_cv)-0.05, max(data_ordered$shaps_rain_cv)+0.05)
    maize_rain <- 
      ggplot(data_ordered, aes(y=shaps_rain_cv, x=district, fill=district)) + 
      geom_hline(yintercept = 0, linetype = "solid", color = "black") +
      geom_boxplot(outlier.colour="black", outlier.shape=16, outlier.size=1, notch=F) +
      scale_fill_manual(values = colors) +
      scale_y_continuous(limits=ylim, labels = scales::number_format(accuracy = 0.01)) + 
      ylab('SHAP for rainfall variability (t/ha)') + xlab('') + 
      annotate("text", x = -Inf, y = Inf, label = "C) Maize", hjust = -0.2, vjust = 2, size = 5) +
      scale_x_discrete(labels = c("Angonia" = "Angonia\n(MOZ)", "Sinda" = "Sinda\n(ZMB)", "Katete" = "Katete\n(ZMB)", "Lilongwe" = "Lilongwe\n(MWI)", "Kasungu" = "Kasungu\n(MWI)")) +
      theme(axis.text.x=element_text(angle=0, vjust=1, hjust=0.5)) + theme +
      theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    }
    if(crop=='soybean'){
      group_ordered <- with(data, reorder(district, shaps_ph_water, median))
      data_ordered <- data
      data_ordered$district <- factor(data_ordered$district, levels=levels(group_ordered))
      colors <- viridis(6, option = "G", direction = -1)[c(1,2,3,4,5)]
      ylim <- c(min(data_ordered$shaps_ph_water)-0.01, max(data_ordered$shaps_ph_water)+0.01)
      soy_ph <- 
        ggplot(data_ordered, aes(y=shaps_ph_water, x=district, fill=district)) + 
        geom_hline(yintercept = 0, linetype = "solid", color = "black") +
        geom_boxplot(outlier.colour="black", outlier.shape=16, outlier.size=1, notch=F) +
        scale_fill_manual(values = colors) +
        scale_y_continuous(limits=ylim, labels = scales::number_format(accuracy = 0.01)) + 
        ylab('SHAP for soil pH (t/ha)') + xlab('') + 
        annotate("text", x = -Inf, y = Inf, label = "D) Soybean", hjust = -0.2, vjust = 2, size = 5) +
        scale_x_discrete(labels = c("Angonia" = "Angonia\n(MOZ)", "Sinda" = "Sinda\n(ZMB)", "Katete" = "Katete\n(ZMB)", "Lilongwe" = "Lilongwe\n(MWI)", "Kasungu" = "Kasungu\n(MWI)")) +
        theme(axis.text.x=element_text(angle=0, vjust=1, hjust=0.5)) + theme +
        theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
      group_ordered <- with(data, reorder(district, shaps_seed_type, median))
      data_ordered <- data
      data_ordered$district <- factor(data_ordered$district, levels=levels(group_ordered))
      colors <- viridis(6, option = "G", direction = -1)[c(1,2,3,4,5)]
      ylim <- c(min(data_ordered$shaps_seed_type)-0.01, max(data_ordered$shaps_seed_type)+0.01)
      soy_sowing <- 
        ggplot(data_ordered, aes(y=shaps_seed_type, x=district, fill=district)) + 
        geom_hline(yintercept = 0, linetype = "solid", color = "black") +
        geom_boxplot(outlier.colour="black", outlier.shape=16, outlier.size=1, notch=F) +
        scale_fill_manual(values = colors) +
        scale_y_continuous(limits=ylim, labels = scales::number_format(accuracy = 0.01)) + 
        ylab('SHAP for variety type (t/ha)') + xlab('') + 
        annotate("text", x = -Inf, y = Inf, label = "E) Soybean", hjust = -0.2, vjust = 2, size = 5) +
        scale_x_discrete(labels = c("Angonia" = "Angonia\n(MOZ)", "Sinda" = "Sinda\n(ZMB)", "Katete" = "Katete\n(ZMB)", "Lilongwe" = "Lilongwe\n(MWI)", "Kasungu" = "Kasungu\n(MWI)")) +
        theme(axis.text.x=element_text(angle=0, vjust=1, hjust=0.5)) + theme +
        theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
      group_ordered <- with(data, reorder(district, shaps_rain_cv, median))
      data_ordered <- data
      data_ordered$district <- factor(data_ordered$district, levels=levels(group_ordered))
      colors <- viridis(6, option = "G", direction = -1)[c(1,2,3,4,5)]
      ylim <- c(min(data_ordered$shaps_rain_cv)-0.01, max(data_ordered$shaps_rain_cv)+0.01)
      soy_rain <- 
        ggplot(data_ordered, aes(y=shaps_rain_cv, x=district, fill=district)) + 
        geom_hline(yintercept = 0, linetype = "solid", color = "black") +
        geom_boxplot(outlier.colour="black", outlier.shape=16, outlier.size=1, notch=F) +
        scale_fill_manual(values = colors) +
        scale_y_continuous(limits=ylim, labels = scales::number_format(accuracy = 0.01)) + 
        ylab('SHAP for rainfall variability (t/ha)') + xlab('') + 
        annotate("text", x = -Inf, y = Inf, label = "F) Soybean", hjust = -0.2, vjust = 2, size = 5) +
        scale_x_discrete(labels = c("Angonia" = "Angonia\n(MOZ)", "Sinda" = "Sinda\n(ZMB)", "Katete" = "Katete\n(ZMB)", "Lilongwe" = "Lilongwe\n(MWI)", "Kasungu" = "Kasungu\n(MWI)")) +
        theme(axis.text.x=element_text(angle=0, vjust=1, hjust=0.5)) + theme +
        theme(axis.text=element_text(size=12.5), axis.title=element_text(size=14))
    }
  }

# final plot
png(paste0(path, '3-output-files/maize-soy-chinyanja/machine-learning/figures/shaps-district.png'), units='in', width=14, height=9.4, res=500)
( panel_shaps <- ggpubr::ggarrange(maize_pop, maize_nrate, maize_rain,
                                   soy_ph, soy_sowing, soy_rain, nrow=2, ncol=3, align=c('hv')) + 
                                   theme(plot.margin = margin(t = 20, r = 10, b = 10, l = 10)) )
dev.off()
