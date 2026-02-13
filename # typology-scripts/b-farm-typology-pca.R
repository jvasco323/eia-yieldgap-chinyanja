
library(ggplot2)
library(viridis)

data <- read.csv('final_data.csv')

# boxplots
par(mfrow=c(1,2))
boxplot(data$soybean_kg~data$types)
boxplot(data$soybean_sold_kg~data$types)
boxplot(data$maize_sold_kg~data$types)

# ------------------------------------------------------------------------------
# summary

coord_plot_final <- data[,c("hh_size", "hh_age", "cultland_ha", "fertilizer_use", "maize_sold_kg", "soybean_ha", "soybean_kg", "soybean_sold_kg", "total_kg", "tlu", "types")] 
coord_plot <- aggregate(coord_plot_final[1:10], by=list('type'=coord_plot_final$types), FUN=mean, na.rm=T)

# process data
range01 <- function(x){x/mean(x, na.rm=T)}
coord_plot$hh_size <- range01(coord_plot$hh_size)
coord_plot$hh_age <- range01(coord_plot$hh_age)
coord_plot$cultland_ha <- range01(coord_plot$cultland_ha)
coord_plot$fertilizer_use <- range01(coord_plot$fertilizer_use)
coord_plot$maize_sold_kg <- range01(coord_plot$maize_sold_kg)
coord_plot$soybean_ha <- range01(coord_plot$soybean_ha)
coord_plot$soybean_kg <- range01(coord_plot$soybean_kg)
coord_plot$soybean_sold_kg <- range01(coord_plot$soybean_sold_kg)
coord_plot$total_kg <- range01(coord_plot$total_kg)
coord_plot$tlu <- range01(coord_plot$tlu)
variables <- tidyr::gather(coord_plot, Metric, Value, "hh_size":"tlu")

# rename variables
variables$Metric = ifelse(variables$Metric == 'hh_size', 'Household \n size', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'hh_age', 'Age hh \n head', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'cultland_ha', 'Cult. \n land', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'fertilizer_use', 'Fertiliser \n use', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'maize_sold_kg', 'Maize \n sold', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'soybean_ha', 'Soybean \n area', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'soybean_kg', 'Soybean \n produced', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'soybean_sold_kg', 'Soybean \n sold', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'total_kg', 'Total \n production', variables$Metric)
variables$Metric = ifelse(variables$Metric == 'tlu', 'TLU', variables$Metric)

# plot ft1
var_ft1 <- subset(variables, type == 1)
f1 <- ggplot(var_ft1, aes(x = Metric, y = Value, fill=factor(Metric))) +
  geom_col(width=1, col='black') +
  coord_polar() +
  labs(x="", y="", title="Farm type 1") +
  scale_fill_viridis(discrete=T, option='D', labels=c(var_ft1$Metric)) +
  theme(plot.title=element_text(hjust=0.5, size=14, face="bold"),
        panel.border=element_blank(),
        axis.title=element_blank(),
        axis.ticks=element_blank(),
        axis.text.y=element_blank(),
        text = element_text(color = "gray12"),
        axis.text.x=element_text(color = "gray12", size = 9),
        panel.background = element_rect(fill = "white", color = "white"),
        panel.grid.major=element_line(colour='grey65', size=0.3), 
        legend.position='bottom',
        legend.text=element_text(color="black", size=16),
        legend.spacing.x=unit(1.0, 'cm'),
        legend.key.height=unit(0.85, "cm"),
        legend.key.width=unit(0.85, "cm")) +
  ylim(0, 2.6) +
  annotate(x = 1.5, y = 1, label = "1.0", geom = "text", color = "black") +  
  annotate(x = 1.5, y = 1.5, label = "1.5", geom = "text", color = "black") +  
  annotate(x = 1.5, y = 2, label = "2.0", geom = "text", color = "black") +
  annotate(x = 1.5, y = 2.5, label = "2.5", geom = "text", color = "black") 
f1

# plot ft2
var_ft2 <- subset(variables, type == 2)
f2 <- ggplot(var_ft2, aes(x = Metric, y = Value, fill=factor(Metric))) +
  geom_col(width=1, col='black') +
  coord_polar() +
  labs(x="", y="", title="Farm type 2") +
  scale_fill_viridis(discrete=T, option='D', labels=c(var_ft2$Metric)) +
  theme(plot.title=element_text(hjust=0.5, size=14, face="bold"),
        panel.border=element_blank(),
        axis.title=element_blank(),
        axis.ticks=element_blank(),
        axis.text.y=element_blank(),
        text = element_text(color = "gray12"),
        axis.text.x=element_text(color = "gray12", size = 9),
        panel.background = element_rect(fill = "white", color = "white"),
        panel.grid.major=element_line(colour='grey65', size=0.3), 
        legend.position='bottom',
        legend.text=element_text(color="black", size=16),
        legend.spacing.x=unit(1.0, 'cm'),
        legend.key.height=unit(0.85, "cm"),
        legend.key.width=unit(0.85, "cm")) +
  ylim(0, 2.6) +
  annotate(x = 1.5, y = 1, label = "1.0", geom = "text", color = "black") +  
  annotate(x = 1.5, y = 1.5, label = "1.5", geom = "text", color = "black") +  
  annotate(x = 1.5, y = 2, label = "2.0", geom = "text", color = "black") +
  annotate(x = 1.5, y = 2.5, label = "2.5", geom = "text", color = "black") 
f2

# plot ft3
var_ft3 <- subset(variables, type == 3)
f3 <- ggplot(var_ft3, aes(x = Metric, y = Value, fill=Metric)) +
  geom_col(width=1, col='black') +
  coord_polar() +
  labs(x="", y="", title="Farm type 3") +
  scale_fill_viridis(discrete=T, option='D', labels=c(var_ft3$Metric)) +
  theme(plot.title=element_text(hjust=0.5, size=14, face="bold"),
        panel.border=element_blank(),
        axis.title=element_blank(),
        axis.ticks=element_blank(),
        axis.text.y=element_blank(),
        text = element_text(color = "gray12"),
        axis.text.x=element_text(color = "gray12", size = 9),
        panel.background = element_rect(fill = "white", color = "white"),
        panel.grid.major=element_line(colour='grey65', size=0.3), 
        legend.title=element_blank(),
        legend.position='bottom',
        legend.text=element_text(color="black", size=16),
        legend.spacing.x=unit(1.0, 'cm'),
        legend.key.height=unit(0.85, "cm"),
        legend.key.width=unit(0.85, "cm")) +
  ylim(0, 2.6) + 
  annotate(x = 1.5, y = 1.5, label = "1.5", geom = "text", color = "black") +  
  annotate(x = 1.5, y = 2, label = "2.0", geom = "text", color = "black") +
  annotate(x = 1.5, y = 2.5, label = "2.5", geom = "text", color = "black") 
f3

# plot ft4
var_ft4 <- subset(variables, type == 4)
f4 <- ggplot(var_ft4, aes(x = Metric, y = Value, fill=Metric)) +
  geom_col(width=1, col='black') +
  coord_polar() +
  labs(x="", y="", title="Farm type 4") +
  scale_fill_viridis(discrete=T, option='D', labels=c(var_ft4$Metric)) +
  theme(plot.title=element_text(hjust=0.5, size=14, face="bold"),
        panel.border=element_blank(),
        axis.title=element_blank(),
        axis.ticks=element_blank(),
        axis.text.y=element_blank(),
        text = element_text(color = "gray12"),
        axis.text.x=element_text(color = "gray12", size = 9),
        panel.background = element_rect(fill = "white", color = "white"),
        panel.grid.major=element_line(colour='grey65', size=0.3), 
        legend.title=element_blank(),
        legend.position='bottom',
        legend.text=element_text(color="black", size=16),
        legend.spacing.x=unit(1.0, 'cm'),
        legend.key.height=unit(0.85, "cm"),
        legend.key.width=unit(0.85, "cm")) +
  ylim(0, 2.6) + 
  annotate(x = 1.5, y = 1.5, label = "1.5", geom = "text", color = "black") +  
  annotate(x = 1.5, y = 2, label = "2.0", geom = "text", color = "black") +
  annotate(x = 1.5, y = 2.5, label = "2.5", geom = "text", color = "black") 
f4

# save
png('final-pca-coord-polar.png', width=7, height=7, units="in", res=1000)
library(gridExtra)
figure <- grid.arrange(arrangeGrob(f1 + theme(legend.position="none"), 
                                   f2 + theme(legend.position="none"), 
                                   f3 + theme(legend.position="none"), 
                                   f4 + theme(legend.position="none"), 
                                   nrow = 2, ncol = 2, widths=c(1, 1)))
dev.off()


# ------------------------------------------------------------------------------
# barplot

df <- data
df$unique <- 1
df_agg <- aggregate(df$unique, by=list('country'=df$country, 'farm_type'=df$types, 'admin_1'=df$admin_1), FUN=sum)

# eastern
e <- subset(df_agg, country=='Zambia')
df_sorted <- plyr::arrange(e, farm_type, plyr::desc(admin_1)) 
df_cumsum <- plyr::ddply(df_sorted, "farm_type", transform, label_ypos=cumsum(x))
df_cumsum$label_ypos <- ifelse(df_cumsum$label_ypos==109, 109+3, df_cumsum$label_ypos)
df_cumsum$label_ypos <- ifelse(df_cumsum$label_ypos==81, 81+2, df_cumsum$label_ypos)
eastern <- ggplot(data=df_cumsum, aes(x=farm_type, y=x, fill=admin_1)) +
  geom_bar(stat="identity", color="black") +
  geom_text(aes(y=label_ypos, label=x), vjust=1.6, color="black", size=4.5) +
  scale_fill_brewer(palette='YlGnBu') +
  scale_y_continuous(limits = c(0, 180)) + 
  xlab('Farm type') +
  ylab('Number of farm-year combinations') +
  annotate("text", x=1.5, y=180, label= "A) Zambia", size=5.5, fontface=2) + 
  theme(legend.position = "top",
        legend.key.size = unit(1, 'cm'), 
        legend.key.height = unit(1, 'cm'),
        legend.key.width = unit(1, 'cm'), 
        legend.title = element_text(size=13),
        legend.text = element_text(size=13),
        panel.background = element_rect(fill='whitesmoke', color='whitesmoke'),
        panel.grid.major = element_line(color='grey', size=.5),
        panel.grid.minor = element_line(color='white', size=.5),
        panel.border = element_rect(colour="black", fill=NA, size=.3),
        strip.text.x = element_text(size = 17),
        axis.text=element_text(size=14),
        axis.title=element_text(size=16))

# southern
s <- subset(df_agg, country=='Malawi')
df_sorted <- plyr::arrange(s, farm_type, plyr::desc(admin_1)) 
df_cumsum <- plyr::ddply(df_sorted, "farm_type", transform, label_ypos=cumsum(x))
df_cumsum$label_ypos <- ifelse(df_cumsum$label_ypos==26, 26+3.5, df_cumsum$label_ypos)
df_cumsum$label_ypos <- ifelse(df_cumsum$label_ypos==83, 83+4.5, df_cumsum$label_ypos)
southern <- ggplot(data=df_cumsum, aes(x=farm_type, y=x, fill=admin_1)) +
  geom_bar(stat="identity", color="black") +
  geom_text(aes(y=label_ypos, label=x), vjust=1.6, color="black", size=4.5) +
  scale_fill_brewer(palette='YlGnBu') +
  scale_y_continuous(limits = c(0, 180)) + 
  xlab('Farm type') +
  ylab('Number of farm-year combinations') +
  annotate("text", x=1.5, y=180, label= "B) Malawi", size=5.5, fontface=2) + 
  theme(legend.position = "top",
        legend.key.size = unit(1, 'cm'), 
        legend.key.height = unit(1, 'cm'),
        legend.key.width = unit(1, 'cm'), 
        legend.title = element_text(size=13),
        legend.text = element_text(size=13),
        panel.background = element_rect(fill='whitesmoke', color='whitesmoke'),
        panel.grid.major = element_line(color='grey', size=.5),
        panel.grid.minor = element_line(color='white', size=.5),
        panel.border = element_rect(colour="black", fill=NA, size=.3),
        strip.text.x = element_text(size = 17),
        axis.text=element_text(size=14),
        axis.title=element_text(size=16))

# northern
n <- subset(df_agg, country=='Mozambique')
df_sorted <- plyr::arrange(n, farm_type, plyr::desc(admin_1)) 
df_cumsum <- plyr::ddply(df_sorted, "farm_type", transform, label_ypos=cumsum(x))
df_cumsum$label_ypos <- ifelse(df_cumsum$label_ypos==27, 27+3, df_cumsum$label_ypos)
northern <- ggplot(data=df_cumsum, aes(x=farm_type, y=x, fill=admin_1)) +
  geom_bar(stat="identity", color="black") +
  geom_text(aes(y=label_ypos, label=x), vjust=1.6, color="black", size=4.5) +
  scale_fill_brewer(palette='YlGnBu') +
  scale_y_continuous(limits = c(0, 180)) + 
  xlab('Farm type') +
  ylab('Number of farm-year combinations') +
  annotate("text", x=1.5, y=180, label= "C) Mozambique", size=5.5, fontface=2) + 
  theme(legend.position = "top",
        legend.key.size = unit(1, 'cm'), 
        legend.key.height = unit(1, 'cm'),
        legend.key.width = unit(1, 'cm'), 
        legend.title = element_text(size=13),
        legend.text = element_text(size=13),
        panel.background = element_rect(fill='whitesmoke', color='whitesmoke'),
        panel.grid.major = element_line(color='grey', size=.5),
        panel.grid.minor = element_line(color='white', size=.5),
        panel.border = element_rect(colour="black", fill=NA, size=.3),
        strip.text.x = element_text(size = 17),
        axis.text=element_text(size=14),
        axis.title=element_text(size=16))

# final figure
png(file = "type-over-type.png", units='in', height = 7, width = 12, res=1000)
figure <- ggpubr::ggarrange(eastern, southern, northern, ncol=3, nrow=1, common.legend=F, legend="top")
figure
dev.off()
