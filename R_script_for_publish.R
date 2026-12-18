library(cowplot)
library(dagitty)
library(emmeans)
library(ggdag)
library(ggsignif)
library(ggpubr)
library(ggparty)
library(grid)
library(lme4)
library(lmerTest)
library(mice)
library(naniar)
library(partykit)
library(performance)
library(ranger)
library(rstatix)
library(readxl)
library(see)
library(tidyverse)
library(terra)
library(xgboost)


#################################################Figure 1 & 2
all<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data3/NOx_3.xlsx", sheet = 6)
all$Value<-as.numeric(all$Value)

all$Method<-factor(all$Method, levels = c("TNO/N2O","NitNO/N2O", "DenitNO/N2O", "NO%nit", "NO%denit"))

all$Continent<-factor(all$Continent, levels = c("Africa", "Asia","Australia","Europe",
                                                "North America", "South America"))

all$Land_cover<-factor(all$Land_cover, levels = c("Cropland", "Grassland", "Forest", "Fallow" ))

all$Koppen<-factor(all$Koppen, levels = c("Arid", "Cold", "Polar", "Temperate", "Tropical"))


##methods
ggplot(all, aes(x=all$Method, y=log10(all$Value)))+
  geom_violin(lwd=0.3)+
  geom_hline(yintercept = 0, color="red", linetype=3, size=0.5)+
  labs(x="Method", y=expression(Log[10]*(Value)))+
  scale_x_discrete(labels=c(expression(To[NO/N2O]), expression(Nit[NO/N2O]), 
                            expression(Denit[NO/N2O]),expression(NO[nit]),
                            expression(NO[denit])))+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        plot.margin = unit(c(0,0,0,0), "pt"),
        legend.position = "none",
        axis.title.y = element_text(margin = margin(r = -5)),
        axis.ticks = element_line(linewidth = 0.4),
        axis.text.x = element_text(size = 11),
        axis.text.y = element_text(size = 10),
        axis.title = element_text(size = 12))


#continent
continent<-all[, c(1, 5, 6)] %>% na.omit()

stat_test_con <- continent %>% group_by(Method) %>% wilcox_test(Value ~ Continent) %>%   
  adjust_pvalue(method = "BH") %>% add_significance("p.adj") %>%
  filter(p.adj.signif != "ns") %>%
  add_xy_position(x = "Method", dodge = 0.75)%>%mutate(y.position = log10(y.position))


contin_v2<-ggplot(continent, aes(x = Method, y = log10(Value), fill = Continent)) +
  geom_boxplot(outlier.size = 0.2, size = 0.3) +
  geom_hline(yintercept = 0, color="red", linetype=3, size=0.5)+
  stat_pvalue_manual(stat_test_con, label = "p.adj.signif", tip.length = 0.01,
                     size = 3.5, vjust = 1) +
  labs(x="Method", y=expression(Log[10]*(Value)), fill="Continents")+
  scale_x_discrete(labels=c(expression(To[NO/N2O]), expression(Nit[NO/N2O]), 
                            expression(Denit[NO/N2O]),expression(NO[nit]),
                            expression(NO[denit])))+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        plot.margin = unit(c(0,0,0,0), "pt"),
        legend.background = element_blank(),
        legend.box.spacing = unit(2, "pt"),
        legend.key.size = unit(8, "pt"),
        legend.text = element_text(size = 8),
        legend.title = element_text(size = 10),
        axis.title.y = element_text(margin = margin(r = -5)),
        axis.text = element_text(size = 10),
        axis.ticks = element_line(linewidth = 0.4),
        axis.title = element_text(size = 12))


#land cover
Landc<-all[, c(2, 5, 6)] %>% na.omit()

Tlandc<-Landc[Landc$Method %in% c("TNO/N2O","NitNO/N2O","DenitNO/N2O","NO%denit"),]

stat_test_lc <- Tlandc %>% group_by(Method) %>% wilcox_test(Value ~ Land_cover) %>%   
  adjust_pvalue(method = "BH") %>% add_significance("p.adj") %>%
  filter(p.adj.signif != "ns") %>%
  add_xy_position(x = "Method", dodge = 0.75)%>%mutate(y.position = log10(y.position))

Lc_v2<-ggplot(Landc, aes(x = Method, y = log10(Value), fill = Land_cover)) +
  geom_boxplot(outlier.size = 0.2, size = 0.3) +
  geom_hline(yintercept = 0, color="red", linetype=3, size=0.5)+
  stat_pvalue_manual(stat_test_lc, label = "p.adj.signif", tip.length = 0.01,
                     size = 3.5, vjust = 0.9, step.increase = 0.03) +
  labs(x="Method", y=expression(Log[10]*(Value)), fill="Land cover")+
  scale_x_discrete(labels=c(expression(To[NO/N2O]), expression(Nit[NO/N2O]), 
                            expression(Denit[NO/N2O]),expression(NO[nit]),
                            expression(NO[denit])))+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        plot.margin = unit(c(0,16,0,0), "pt"),
        legend.background = element_blank(),
        legend.box.spacing = unit(2, "pt"),
        legend.key.size = unit(8, "pt"),
        legend.text = element_text(size = 8),
        legend.title = element_text(size = 10),
        axis.title.y = element_text(margin = margin(r = -5)),
        axis.text = element_text(size = 10),
        axis.ticks = element_line(linewidth = 0.4),
        axis.title = element_text(size = 12))


#Koppen
koppen<-all[, c(4,5, 6)] %>% na.omit()


stat_test_K <- koppen %>% group_by(Method) %>% wilcox_test(Value ~ Koppen) %>%   
  adjust_pvalue(method = "BH") %>% add_significance("p.adj") %>%
  filter(p.adj.signif != "ns") %>%
  add_xy_position(x = "Method", dodge = 0.75)%>%mutate(y.position = log10(y.position))


kopp_v2<-ggplot(koppen, aes(x = Method, y = log10(Value), fill = Koppen)) +
  geom_boxplot(outlier.size = 0.2, size = 0.3) +
  geom_hline(yintercept = 0, color="red", linetype=3, size=0.5)+
  stat_pvalue_manual(stat_test_K, label = "p.adj.signif", tip.length = 0.01,
                     size = 3.5, step.increase = 0.03, vjust = 1) +
  labs(x="Method", y=expression(Log[10]*(Value)), fill="Climates")+
  scale_x_discrete(labels=c(expression(To[NO/N2O]), expression(Nit[NO/N2O]), 
                            expression(Denit[NO/N2O]),expression(NO[nit]),
                            expression(NO[denit])))+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        plot.margin = unit(c(0,15,0,0), "pt"), 
        legend.box.spacing = unit(2, "pt"),
        legend.key.size = unit(8, "pt"),
        legend.text = element_text(size = 8),
        legend.title = element_text(size = 10),
        legend.background = element_blank(),
        axis.text = element_text(size = 10),
        axis.title.y = element_text(margin = margin(r = -5)),
        axis.ticks = element_line(linewidth = 0.4),
        axis.title = element_text(size = 12))

cowplot::plot_grid(contin_v2, Lc_v2, kopp_v2, ncol = 1, labels = "AUTO",label_size = 9)


#soil texture
Tsoiltexture<-all[, c(3, 5, 6)] %>% na.omit()
soiltexture<-Tsoiltexture[-829,] #only one value

soiltexture$Method<-factor(soiltexture$Method, levels = c("TNO/N2O","NitNO/N2O",
                                                          "DenitNO/N2O","NO%denit"))


stat_test_soil <- soiltexture %>% group_by(Method) %>% wilcox_test(Value ~ Soil_texture) %>%   
  adjust_pvalue(method = "BH") %>% add_significance("p.adj") %>%
  filter(p.adj.signif != "ns") %>%
  add_xy_position(x = "Method", dodge = 0.75)%>%mutate(y.position = log10(y.position))


ggplot(soiltexture, aes(x = Method, y = log10(Value), fill = Soil_texture)) +
  geom_boxplot(outlier.size = 0.2, size = 0.3) +
  geom_hline(yintercept = 0, color="red", linetype=3, size=0.5)+
  stat_pvalue_manual(stat_test_soil, label = "p.adj.signif", tip.length = 0.01,
                     size = 3.5, vjust = 1, step.increase = 0.01) +
  labs(x="Method", y=expression(Log[10]*(Value)), fill="")+
  scale_x_discrete(labels=c(expression(To[NO/N2O]), expression(Nit[NO/N2O]), 
                            expression(Denit[NO/N2O]),expression(NO[denit])))+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        plot.margin = unit(c(0,0,0,0), "pt"),
        legend.background = element_blank(),
        legend.direction = "horizontal",
        legend.position = c(0.7, 0.09),
        legend.key.size = unit(10, "pt"),
        legend.text = element_text(size = 8),
        axis.title.y = element_text(margin = margin(r = -5)),
        axis.text = element_text(size = 10),
        axis.ticks = element_line(linewidth = 0.4),
        axis.title = element_text(size = 12))





############################################################FIgure 3
Totalratio<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data3/NOx_3.xlsx", sheet = 1)

Totalratio$N_amounts<-as.numeric(Totalratio$N_amounts)
Totalratio$Sand<-as.numeric(Totalratio$Sand)
Totalratio$Silt<-as.numeric(Totalratio$Silt)
Totalratio$Clay<-as.numeric(Totalratio$Clay)
Totalratio$BK<-as.numeric(Totalratio$BK)
Totalratio$pH<-as.numeric(Totalratio$pH)
Totalratio$CN_ratio<-as.numeric(Totalratio$CN_ratio)
Totalratio$AI<-as.numeric(Totalratio$AI)
Totalratio$NO_N2O<-as.numeric(Totalratio$NO_N2O)
Totalratio$soil_T<-as.numeric(Totalratio$soil_T)
Totalratio$WFPS<-as.numeric(Totalratio$WFPS)


#Sand
Sand<-Totalratio[,c(5, 14)] %>% na.omit()

Sand<-Sand[Sand$Sand>2.5,]
Sand<-Sand[Sand$Sand<90,]

Tot_sandlm<-lm(log10(NO_N2O) ~ Sand + I(Sand^2), Sand) 

Tot_sandfit<-nls(log10(NO_N2O) ~ a*Sand^2 + b*Sand +c, Sand,
                 start = list(a=0.0002539, b=-0.0112171, c=-0.5177275))


TSand_predic <- data.frame(Sand = seq(min(Sand$Sand, na.rm = TRUE),
                                      max(Sand$Sand, na.rm = TRUE), length.out = 30)) 

pred_TSand <- predictNLS(Tot_sandfit, newdata = TSand_predic,interval = "confidence",alpha = 0.05)


TSand_predic$fit <- pred_TSand$summary$mean.1
TSand_predic$lwr <- pred_TSand$summary$`2.5%`
TSand_predic$upr <- pred_TSand$summary$`97.5%`


sand<-ggplot() +
  geom_ribbon(data = TSand_predic, aes(x = Sand, ymin = lwr, ymax = upr),
              fill = "blue", alpha = 0.20) +
  geom_point(data = Sand, aes(Sand, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = TSand_predic,aes(x = Sand, y = fit), col = "blue", linewidth = 0.8) +
  labs(x = "Sand (%)",y = expression(Log[10]*(To[NO/N2O]))) +
  annotate(geom = "text", x=45, y=1.9, size=2.9,
           label=expression(y==0.00025*x^2-0.011*x-0.52))+
  annotate(geom = "text", x=70, y=-3, size=3, label=expression(AR^2==0.10))+
  annotate(geom = "text", x=20, y=-3, size=3, label="p<0.01")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))


rss <- sum((log10(Sand$NO_N2O) - predict(Tot_sandfit))^2)     
tss <- sum((log10(Sand$NO_N2O) - mean(log10(Sand$NO_N2O)))^2)  
r_squared <- 1 - rss/tss   

length(coef(Tot_sandfit))
adjuR2<-1-(1-r_squared) * (463-1)/(463-3-1)




#Silt
Silt<-Totalratio[,c(6, 14)] %>% na.omit()
Silt<-Silt[Silt$Silt>1,]


Tot_siltlm<-lm(log10(NO_N2O) ~ Silt + I(Silt^2), Silt) 

Tot_siltfit<-nls(log10(NO_N2O) ~ a*Silt^2 + b*Silt +c, Silt,
                 start = list(a=0.0003666, b=-0.0420143, c=0.5096083)) 


Tsilt_predic <- data.frame(Silt = seq(min(Silt$Silt, na.rm = TRUE),
                                      max(Silt$Silt, na.rm = TRUE), length.out = 30))

pred_Tsilt <- predictNLS(Tot_siltfit, newdata = Tsilt_predic,interval = "confidence",alpha = 0.05)

Tsilt_predic$fit <- pred_Tsilt$summary$mean.1
Tsilt_predic$lwr <- pred_Tsilt$summary$`2.5%`
Tsilt_predic$upr <- pred_Tsilt$summary$`97.5%`


silt<-ggplot() +
  geom_ribbon(data = Tsilt_predic, aes(x = Silt, ymin = lwr, ymax = upr),
              fill = "blue", alpha = 0.20) +
  geom_point(data = Silt, aes(Silt, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = Tsilt_predic,aes(x = Silt, y = fit), col = "blue", linewidth = 0.8) +
  labs(x = "Silt (%)",y = expression(Log[10]*(To[NO/N2O]))) +
  annotate(geom = "text", x=46, y=1.7, size=2.9,
           label=expression(y==0.00037*x^2-0.042*x+0.51))+
  annotate(geom = "text", x=75, y=-3.3, size=3, label=expression(AR^2==0.1))+
  annotate(geom = "text", x=30, y=-3.3, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))


length(coef(Tot_siltfit))
adjuR2<-1-(1-0.11) * (491-1)/(491-3-1)




#CN_ratio
CN<-Totalratio[,c(10, 14)] %>% na.omit()

Tot_CNlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), CN) 

Tot_CNfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + CN_ratio*b +c, CN,
               start = list(a=0.00083, b=-0.0941, c=0.7144)) 


CNratio<-ggplot(CN, aes(CN_ratio, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_CNfit)), col="blue", lwd=0.8)+
  labs(x="C/N ratio", y=expression(Log[10]*(To[NO/N2O])))+
  annotate(geom = "text", x=45, y=-3.3, size=2.9,
           label=expression(y==0.00083*x^2-0.094*x+0.71))+
  annotate(geom = "text", x=70, y=1.9, size=3, label=expression(R^2==0.14))+
  annotate(geom = "text", x=30, y=1.9, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(Pdenit_pHfit))
adjuR2<-1-(1-0.69) * (43-1)/(43-3-1)



CN<-CN[CN$CN_ratio<40,]

Tot_CNlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), CN) 

Tot_CNfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + CN_ratio*b +c, CN,
               start = list(a=-0.003552 , b=0.061865, c=-0.471269)) 

TCN_predic <- data.frame(CN_ratio = seq(min(CN$CN_ratio, na.rm = TRUE),
                                        max(CN$CN_ratio, na.rm = TRUE), length.out = 30))


pred_TCN <- predictNLS(Tot_CNfit, newdata = TCN_predic,interval = "confidence",alpha = 0.05)

TCN_predic$fit <- pred_TCN$summary$mean.1
TCN_predic$lwr <- pred_TCN$summary$`2.5%`
TCN_predic$upr <- pred_TCN$summary$`97.5%`


CNratio<-ggplot() +
  geom_ribbon(data = TCN_predic, aes(x = CN_ratio, ymin = lwr, ymax = upr),
              fill = "blue", alpha = 0.20) +
  geom_point(data = CN, aes(CN_ratio, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = TCN_predic,aes(x = CN_ratio, y = fit), col = "blue", linewidth = 0.8) +
  labs(x = "C/N ratio",y = expression(Log[10]*(To[NO/N2O]))) +
  annotate(geom = "text", x=20, y=1.9, size=2.9,
           label=expression(y==-0.0036*x^2+0.062*x-0.47))+
  annotate(geom = "text", x=30, y=-3.3, size=3, label=expression(AR^2==0.18))+
  annotate(geom = "text", x=15, y=-3.3, size=3, label="p<0.01")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(Tot_CNfit))
adjuR2<-1-(1-0.19) * (301-1)/(301-3-1)



#AI
AI<-Totalratio[,c(12, 14)] %>% na.omit()
AI<-AI[AI$AI>0.65,]

Tot_ailm<-lm(log10(NO_N2O) ~ AI + I(AI^2), AI) 

Tot_aifit<-nls(log10(NO_N2O) ~ a*AI^2 + AI*b +c, AI,
               start = list(a=-0.2404, b=0.7170, c=-0.8169)) 

Tai_predic <- data.frame(AI = seq(min(AI$AI, na.rm = TRUE),
                                  max(AI$AI, na.rm = TRUE), length.out = 30))

pred_Tai <- predictNLS(Tot_aifit, newdata = Tai_predic,interval = "confidence",alpha = 0.05)

Tai_predic$fit <- pred_Tai$summary$mean.1
Tai_predic$lwr <- pred_Tai$summary$`2.5%`
Tai_predic$upr <- pred_Tai$summary$`97.5%`


AIindex<-ggplot() +
  geom_ribbon(data = Tai_predic, aes(x = AI, ymin = lwr, ymax = upr),
              fill = "blue", alpha = 0.20) +
  geom_point(data = AI, aes(AI, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = Tai_predic,aes(x = AI, y = fit), col = "blue", linewidth = 0.8) +
  labs(x = "Aridity index",y = expression(Log[10]*(To[NO/N2O]))) +
  annotate(geom = "text", x=2.5, y=2.3, size=2.9,
           label=expression(y==-0.24*x^2+0.72*x-0.82))+
  annotate(geom = "text", x=3.5, y=-3.3, size=3, label=expression(AR^2==0.10))+
  annotate(geom = "text", x=1.5, y=-3.3, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))


length(coef(Tot_aifit))
adjuR2<-1-(1-0.1) * (812-1)/(812-3-1)



#WFPS
WFPS<-Totalratio[,c(16, 14)] %>% na.omit()

Tot_wfpslm<-lm(log10(NO_N2O) ~ WFPS, WFPS) 

Tot_wfpsfit<-nls(log10(NO_N2O) ~ WFPS*a +b, WFPS,
                 start = list(a=-0.01897, b=0.5713)) 


TWFPS_predic <- data.frame(WFPS = seq(min(WFPS$WFPS, na.rm = TRUE),
                                      max(WFPS$WFPS, na.rm = TRUE), length.out = 30))

pred_TWFPS <- predictNLS(Tot_wfpsfit, newdata = TWFPS_predic,interval = "confidence",alpha = 0.05)

TWFPS_predic$fit <- pred_TWFPS$summary$mean.1
TWFPS_predic$lwr <- pred_TWFPS$summary$`2.5%`
TWFPS_predic$upr <- pred_TWFPS$summary$`97.5%`


WFPSp<-ggplot() +
  geom_ribbon(data = TWFPS_predic, aes(x = WFPS, ymin = lwr, ymax = upr),
              fill = "blue", alpha = 0.20) +
  geom_point(data = WFPS, aes(WFPS, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = TWFPS_predic,aes(x = WFPS, y = fit), col = "blue", linewidth = 0.8) +
  labs(x = "WFPS (%)",y = expression(Log[10]*(To[NO/N2O]))) +
  annotate(geom = "text", x=110, y=1.5, size=2.9,
           label=expression(y==-0.019*x+0.57))+
  annotate(geom = "text", x=110, y=-3.3, size=3, label=expression(AR^2==0.2))+
  annotate(geom = "text", x=50, y=-3.3, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(Tot_wfpsfit))
adjuR2<-1-(1-0.21) * (307-1)/(307-2-1)


cowplot::plot_grid(sand, silt, CNratio, AIindex, WFPSp, ncol = 3, labels = "AUTO",
                   label_size = 9)





################################################################Figure 3 continents
Totalratio<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 1)

Totalratio$N_amounts<-as.numeric(Totalratio$N_amounts)
Totalratio$Sand<-as.numeric(Totalratio$Sand)
Totalratio$Silt<-as.numeric(Totalratio$Silt)
Totalratio$Clay<-as.numeric(Totalratio$Clay)
Totalratio$BK<-as.numeric(Totalratio$BK)
Totalratio$pH<-as.numeric(Totalratio$pH)
Totalratio$CN_ratio<-as.numeric(Totalratio$CN_ratio)
Totalratio$AI<-as.numeric(Totalratio$AI)
Totalratio$NO_N2O<-as.numeric(Totalratio$NO_N2O)
Totalratio$soil_T<-as.numeric(Totalratio$soil_T)
Totalratio$WFPS<-as.numeric(Totalratio$WFPS)


##################Asia
Asia<-Totalratio[Totalratio$Continent=="Asia",]

#Sand
ASand<-Asia[,c(5, 14)] %>% na.omit()

Tot_Asandlm<-lm(log10(NO_N2O) ~ Sand + I(Sand^2), ASand) 

Tot_Asandfit<-nls(log10(NO_N2O) ~ a*Sand^2 + b*Sand +c, ASand,
                  start = list(a=0.00073, b=-0.0518, c=0.0645)) 

A<-ggplot(ASand, aes(Sand, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_Asandfit)), col="red", lwd=0.8)+
  labs(x="Sand (%)", y=expression(Log[10]*(To[NO/N2O])))+
  annotate(geom = "text", x=35, y=1, size=2.9,
           label=expression(y==0.00073*x^2-0.052*x+0.065))+
  annotate(geom = "text", x=15, y=-3.3, size=3, label=expression(AR^2==0.14))+
  annotate(geom = "text", x=45, y=-3.3, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("indianred1", 0.2)),
        plot.margin = unit(c(2,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_Asandfit))
adjuR2<-1-(1-0.15) * (200-1)/(200-3-1)



#Clay
AClay<-Asia[,c(7, 14)] %>% na.omit()

Tot_Aclaylm<-lm(log10(NO_N2O) ~ Clay + I(Clay^2), AClay) 

Tot_Aclayfit<-nls(log10(NO_N2O) ~ a*Clay^2 + b*Clay +c, AClay,
                  start = list(a=-0.00031, b=0.0401, c=-1.1039)) 


B<-ggplot(AClay, aes(Clay, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_Aclayfit)), col="red", lwd=0.8)+
  labs(x="Clay (%)", y="")+
  annotate(geom = "text", x=35, y=1.5, size=2.9,
           label=expression(y==-0.00031*x^2+0.040*x-1.10))+
  annotate(geom = "text", x=15, y=-3.3, size=3, label=expression(AR^2==0.15))+
  annotate(geom = "text", x=45, y=-3.3, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("indianred1", 0.3)),
        plot.margin = unit(c(2,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_Aclayfit))
adjuR2<-1-(1-0.16) * (239-1)/(239-3-1)



#WFPS
AWFPS<-Asia[,c(16, 14)] %>% na.omit()

Tot_Awfpslm<-lm(log10(NO_N2O) ~ WFPS, AWFPS) 

Tot_Awfpsfit<-nls(log10(NO_N2O) ~ WFPS*a +b, AWFPS,
                  start = list(a=-0.0388, b=2.098)) 


C<-ggplot(AWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_Awfpsfit)), col="red", lwd=0.8)+
  labs(x="WFPS (%)", y="")+
  annotate(geom = "text", x=70, y=1.5, size=2.9,
           label=expression(y==-0.039*x+2.10))+
  annotate(geom = "text", x=40, y=-3.3, size=3, label=expression(AR^2==0.28))+
  annotate(geom = "text", x=70, y=-3.3, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("indianred1", 0.3)),
        plot.margin = unit(c(2,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_Awfpsfit))
adjuR2<-1-(1-0.3) * (77-1)/(77-2-1)


Tasia<-cowplot::plot_grid(Asand, Aclay, Awfps, ncol = 3, label_size = 9)





##########################australia
Austra<-Totalratio[Totalratio$Continent=="Australia",]


#AI
AuAI<-Austra[,c(12, 14)] %>% na.omit()

Tot_Auailm<-lm(log10(NO_N2O) ~ AI + I(AI^2), AuAI) 

Tot_Auaifit<-nls(log10(NO_N2O) ~ a*AI^2 + AI*b +c, AuAI,
                 start = list(a=0.09037, b=-0.62880, c=0.84032 )) 


D<-ggplot(AuAI, aes(AI, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_Auaifit)), col="green4", lwd=0.8)+
  labs(x="Aridity index", y=expression(Log[10]*(To[NO/N2O])))+
  annotate(geom = "text", x=1.35, y=1.2, size=2.9,
           label=expression(y==0.090*x^2-0.63*x+0.84))+
  annotate(geom = "text", x=0.5, y=-0.3, size=3, label=expression(AR^2==0.21))+
  annotate(geom = "text", x=1.5, y=-0.3, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("seagreen2", 0.2)),
        axis.line = element_line(linewidth = 0.2),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_Auaifit))
adjuR2<-1-(1-0.28) * (35-1)/(35-3-1)



#WFPS
AuWFPS<-Austra[,c(16, 14)] %>% na.omit()

Tot_Auwfpslm<-lm(log10(NO_N2O) ~ WFPS, AuWFPS) 

Tot_Auwfpsfit<-nls(log10(NO_N2O) ~ WFPS*a +b, AuWFPS,
                   start = list(a=-0.0238, b=1.8309)) 

E<-ggplot(AuWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_Auwfpsfit)), col="green4", lwd=0.8)+
  labs(x="WFPS (%)", y="")+
  annotate(geom = "text", x=45, y=-0.35, size=2.9,
           label=expression(y==-0.024*x+1.83))+
  annotate(geom = "text", x=37, y=0.1, size=3, label=expression(AR^2==0.78))+
  annotate(geom = "text", x=55, y=0.1, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("seagreen2", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_Auwfpsfit))
adjuR2<-1-(1-0.81) * (16-1)/(16-2-1)

Austr<-cowplot::plot_grid(Auai, wfps_aus, label_size=9, ncol = 3)




#######################################south america
Soame<-Totalratio[Totalratio$Continent=="South America",]


#Sand
SASand<-Soame[,c(5, 14)] %>% na.omit()

Tot_SAsandlm<-lm(log10(NO_N2O) ~ Sand, SASand) 

Tot_SAsandfit<-nls(log10(NO_N2O) ~ b*Sand +c, SASand,
                   start = list(b=0.01763, c=-1.2247)) 

FF<-ggplot(SASand, aes(Sand, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_SAsandfit)), col="orchid4", lwd=0.8)+
  labs(x="Sand (%)", y="")+
  annotate(geom = "text", x=40, y=0.8, size=2.9,
           label=expression(y==0.018*x-1.22))+
  annotate(geom = "text", x=30, y=-1.8, size=3, label=expression(AR^2==0.26))+
  annotate(geom = "text", x=60, y=-1.8, size=3, label="p<0.01")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("orchid1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_SAsandfit))
adjuR2<-1-(1-0.32) * (27-1)/(27-2-1)



#Clay
SAClay<-Soame[,c(7, 14)] %>% na.omit()

Tot_SAclaylm<-lm(log10(NO_N2O) ~ Clay + I(Clay^2), SAClay) 

Tot_SAclayfit<-nls(log10(NO_N2O) ~ a*Clay^2 + b*Clay +c, SAClay,
                   start = list(a=0.00297, b=-0.2034, c= 2.1723)) 

G<-ggplot(SAClay, aes(Clay, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_SAclayfit)), col="orchid4", lwd=0.8)+
  labs(x="Clay (%)", y=expression(Log[10]*(To[NO/N2O])))+
  annotate(geom = "text", x=30, y=0.8, size=2.9,
           label=expression(y==0.0030*x^2-0.20*x+2.17))+
  annotate(geom = "text", x=20, y=-1.8, size=3, label=expression(AR^2==0.32))+
  annotate(geom = "text", x=40, y=-1.8, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("orchid1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_SAclayfit))
adjuR2<-1-(1-0.4) * (27-1)/(27-3-1)



#pH
SApH<-Soame[,c(9, 14)] %>% na.omit()

Tot_SApHlm<-lm(log10(NO_N2O) ~ pH + I(pH^2), SApH) 

Tot_SApHfit<-nls(log10(NO_N2O) ~ a*pH^2 + b*pH +c, SApH,
                 start = list(a=0.1202, b=-1.6833, c=5.3751)) 

H<-ggplot(SApH, aes(pH, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_SApHfit)), col="orchid4", lwd=0.8)+
  labs(x="pH", y="")+
  annotate(geom = "text", x=6, y=1.2, size=2.9,
           label=expression(y==0.12*x^2-1.68*x+5.38))+
  annotate(geom = "text", x=5, y=-1.3, size=3, label=expression(AR^2==0.12))+
  annotate(geom = "text", x=7.5, y=-1.3, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("orchid1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_SApHfit))
adjuR2<-1-(1-0.23) * (25-1)/(25-3-1)



#WFPS
SAWFPS<-Soame[,c(16, 14)] %>% na.omit()

Tot_SAwfpslm<-lm(log10(NO_N2O) ~ WFPS, SAWFPS) 

Tot_SAwfpsfit<-nls(log10(NO_N2O) ~ WFPS*a +b, SAWFPS,
                   start = list(a=-0.02491, b=0.8364)) 

I<-ggplot(SAWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_SAwfpsfit)), col="orchid4", lwd=0.8)+
  labs(x="WFPS (%)", y="")+
  annotate(geom = "text", x=60, y=0.8, size=2.9,
           label=expression(y==-0.025*x+0.84))+
  annotate(geom = "text", x=40, y=-1.8, size=3, label=expression(AR^2==0.44))+
  annotate(geom = "text", x=70, y=-1.8, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("orchid1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_SAwfpsfit))
adjuR2<-1-(1-0.49) * (24-1)/(24-2-1)


Same<-cowplot::plot_grid(Sasand, Saclay, SAph, SAwfps, label_size=9, ncol = 3)




#######################################Europe
Europe<-Totalratio[Totalratio$Continent=="Europe",]


#CN_ratio
EUCN<-Europe[,c(10, 14)] %>% na.omit()

Tot_EUCNlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), EUCN) 

Tot_EUCNfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + CN_ratio*b +c, EUCN,
                 start = list(a=-0.00422, b=0.1076, c=-1.2121)) 

J<-ggplot(EUCN, aes(CN_ratio, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_EUCNfit)), col="orange4", lwd=0.8)+
  labs(x="C/N ratio", y=expression(Log[10]*(To[NO/N2O])))+
  annotate(geom = "text", x=24, y=1.8, size=2.9,
           label=expression(y==-0.0042*x^2+0.11*x-1.21))+
  annotate(geom = "text", x=20, y=-3.5, size=3, label=expression(AR^2==0.19))+
  annotate(geom = "text", x=30, y=-3.5, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("orange1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_EUCNfit))
adjuR2<-1-(1-0.21) * (106-1)/(106-3-1)



#AI
EUAI<-Europe[,c(12, 14)] %>% na.omit()

Tot_EUailm<-lm(log10(NO_N2O) ~ AI + I(AI^2), EUAI) 

Tot_EUaifit<-nls(log10(NO_N2O) ~ a*AI^2 + AI*b +c, EUAI,
                 start = list(a=0.05979, b=-0.6874, c=0.1621)) 

K<-ggplot(EUAI, aes(AI, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_EUaifit)), col="orange4", lwd=0.8)+
  labs(x="Aridity index", y="")+
  annotate(geom = "text", x=2.2, y=2.2, size=2.9,
           label=expression(y==0.060*x^2-0.69*x+0.16))+
  annotate(geom = "text", x=1, y=-3.5, size=3, label=expression(AR^2==0.1))+
  annotate(geom = "text", x=3, y=-3.5, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("orange1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_EUaifit))
adjuR2<-1-(1-0.1) * (331-1)/(331-3-1)



#WFPS
EUWFPS<-Europe[,c(16, 14)] %>% na.omit()

Tot_EUwfpslm<-lm(log10(NO_N2O) ~ WFPS, EUWFPS) 

Tot_EUwfpsfit<-nls(log10(NO_N2O) ~ WFPS*a +b, EUWFPS,
                   start = list(a=-0.01227 , b=-0.1188)) 

L<-ggplot(EUWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_EUwfpsfit)), col="orange4", lwd=0.8)+
  labs(x="WFPS (%)", y="")+
  annotate(geom = "text", x=105, y=1.2, size=2.9,
           label=expression(y==-0.12*x-0.12))+
  annotate(geom = "text", x=50, y=-3.2, size=3, label=expression(AR^2==0.1))+
  annotate(geom = "text", x=100, y=-3.2, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("orange1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_EUwfpsfit))
adjuR2<-1-(1-0.11) * (141-1)/(141-2-1)

EU<-cowplot::plot_grid(EU_CNratio, EUai, EUwfps, label_size=9, ncol = 3)




################################north america
Noame<-Totalratio[Totalratio$Continent=="North America",]


#Sand
NASand<-Noame[,c(5, 14)] %>% na.omit()

Tot_NAsandlm<-lm(log10(NO_N2O) ~ Sand, NASand) 

Tot_NAsandfit<-nls(log10(NO_N2O) ~ b*Sand +c, NASand,
                   start = list(b=0.01902, c=-0.9799)) 

M<-ggplot(NASand, aes(Sand, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_NAsandfit)), col="paleturquoise4", lwd=0.8)+
  labs(x="Sand (%)", y=expression(Log[10]*(To[NO/N2O])))+
  annotate(geom = "text", x=45, y=1.2, size=2.9,
           label=expression(y==0.019*x-0.98))+
  annotate(geom = "text", x=30, y=-1.2, size=3, label=expression(AR^2==0.37))+
  annotate(geom = "text", x=60, y=-1.2, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("paleturquoise1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_NAsandfit))
adjuR2<-1-(1-0.39) * (75-1)/(75-2-1)



#Silt
NASilt<-Noame[,c(6, 14)] %>% na.omit()

Tot_NAsiltlm<-lm(log10(NO_N2O) ~ Silt + I(Silt^2), NASilt) 

Tot_NAsiltfit<-nls(log10(NO_N2O) ~ a*Silt^2 + b*Silt +c, NASilt,
                   start = list(a=0.00088, b=-0.0797 , c=1.3301)) 

N<-ggplot(NASilt, aes(Silt, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_NAsiltfit)), col="paleturquoise4", lwd=0.8)+
  labs(x="Silt (%)", y="")+
  annotate(geom = "text", x=33, y=1.2, size=2.9,
           label=expression(y==0.00088*x^2-0.080*x+1.33))+
  annotate(geom = "text", x=25, y=-1.2, size=3, label=expression(AR^2==0.3))+
  annotate(geom = "text", x=50, y=-1.2, size=3, label="p<0.01")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("paleturquoise1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_NAsiltfit))
adjuR2<-1-(1-0.33) * (75-1)/(75-3-1)



#Clay
NAClay<-Noame[,c(7, 14)] %>% na.omit()

Tot_NAclaylm<-lm(log10(NO_N2O) ~ Clay + I(Clay^2), NAClay) 

Tot_NAclayfit<-nls(log10(NO_N2O) ~ a*Clay^2 + b*Clay +c, NAClay,
                   start = list(a=0.00035, b=-0.0510, c= 0.8821)) 

O<-ggplot(NAClay, aes(Clay, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_NAclayfit)), col="paleturquoise4", lwd=0.8)+
  labs(x="Clay (%)", y="")+
  annotate(geom = "text", x=27, y=1.2, size=2.9,
           label=expression(y==0.00035*x^2-0.051*x+0.88))+
  annotate(geom = "text", x=18, y=-1.2, size=3, label=expression(AR^2==0.3))+
  annotate(geom = "text", x=35, y=-1.2, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("paleturquoise1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_NAclayfit))
adjuR2<-1-(1-0.33) * (75-1)/(75-3-1)



#CN_ratio
NACN<-Noame[,c(10, 14)] %>% na.omit()

Tot_NACNlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), NACN) 

Tot_NACNfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + CN_ratio*b +c, NACN,
                 start = list(a=0.03447, b=-1.0655, c=7.1063)) 

P<-ggplot(NACN, aes(CN_ratio, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_NACNfit)), col="paleturquoise4", lwd=0.8)+
  labs(x="C/N ratio", y=expression(Log[10]*(To[NO/N2O])))+
  annotate(geom = "text", x=13.5, y=1.2, size=2.9,
           label=expression(y==0.034*x^2-1.07*x+7.11))+
  annotate(geom = "text", x=11, y=-1.1, size=3, label=expression(AR^2==0.31))+
  annotate(geom = "text", x=15, y=-1.1, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("paleturquoise1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_NACNfit))
adjuR2<-1-(1-0.38) * (32-1)/(32-3-1)



#soil T
NAsoilT<-Noame[,c(15, 14)] %>% na.omit()

Tot_NATlm<-lm(log10(NO_N2O) ~ soil_T + I(soil_T^2), NAsoilT) 

Tot_NATfit<-nls(log10(NO_N2O) ~ a*soil_T^2 + soil_T*b +c, NAsoilT,
                start = list(a=0.00911, b=-0.5039, c=5.7918)) 

Q<-ggplot(NAsoilT, aes(soil_T, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_NATfit)), col="paleturquoise4", lwd=0.8)+
  labs(x="Soil T (°C)", y="")+
  annotate(geom = "text", x=25, y=1.2, size=2.9,
           label=expression(y==0.0091*x^2-0.50*x+5.79))+
  annotate(geom = "text", x=15, y=-2.2, size=3, label=expression(AR^2==0.6))+
  annotate(geom = "text", x=35, y=-2.2, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("paleturquoise1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_NATfit))
adjuR2<-1-(1-0.62) * (62-1)/(62-3-1)



#WFPS
NAWFPS<-Noame[,c(16, 14)] %>% na.omit()

Tot_NAwfpslm<-lm(log10(NO_N2O) ~ WFPS, NAWFPS) 

Tot_NAwfpsfit<-nls(log10(NO_N2O) ~ WFPS*a +b, NAWFPS,
                   start = list(a=-0.02659, b=0.8671)) 

R<-ggplot(NAWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point(size=0.15) +
  geom_line(aes(y=predict(Tot_NAwfpsfit)), col="paleturquoise4", lwd=0.8)+
  labs(x="WFPS (%)", y="")+
  annotate(geom = "text", x=60, y=1.2, size=2.7,
           label=expression(y==-0.027*x+0.87))+
  annotate(geom = "text", x=25, y=-2, size=3, label=expression(AR^2==0.6))+
  annotate(geom = "text", x=60, y=-2, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = scales::alpha("paleturquoise1", 0.2)),
        plot.margin = unit(c(0,0,0,0), "pt"),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 9))

length(coef(Tot_NAwfpsfit))
adjuR2<-1-(1-0.62) * (46-1)/(46-2-1)

NAmer<-cowplot::plot_grid(NAsand, NAsilt, Naclay, NACNratio, NAsoilt,NAwfps,label_size=9,ncol = 3)


cowplot::plot_grid(A, B,C, D, E, FF, G, H, I, J, K, L, M, N, O, P, Q, R,
                   labels = "AUTO",label_size=9, ncol = 3)




#############################################################Figure 4
NOnit<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 2)

NOnit$Sand<-as.numeric(NOnit$Sand)
NOnit$Silt<-as.numeric(NOnit$Silt)
NOnit$Clay<-as.numeric(NOnit$Clay)
NOnit$BK<-as.numeric(NOnit$BK)
NOnit$pH<-as.numeric(NOnit$pH)
NOnit$CN_ratio<-as.numeric(NOnit$CN_ratio)
NOnit$AI<-as.numeric(NOnit$AI)
NOnit$NO_N2O<-as.numeric(NOnit$NO_N2O)


#BK
BK<-NOnit[,c(7, 13)] %>% na.omit()

#log10 with quadratic
nit_BKlm<-lm(log10(NO_N2O) ~ BK + I(BK^2), BK) 

nit_BKfit<-nls(log10(NO_N2O) ~ a*BK^2 + b*BK +c, BK,
               start = list(a=-22.88, b=48.18, c=-24.06)) 

BK_predic <- data.frame(BK = seq(min(BK$BK, na.rm = TRUE),
                                 max(BK$BK, na.rm = TRUE), length.out = 30))

pred_BK <- predictNLS(nit_BKfit, newdata = BK_predic,interval = "confidence",alpha = 0.05)

BK_predic$fit <- pred_BK$summary$mean.1
BK_predic$lwr <- pred_BK$summary$`2.5%`
BK_predic$upr <- pred_BK$summary$`97.5%`


BKnit<-ggplot() +
  geom_ribbon(data = BK_predic, aes(x = BK, ymin = lwr, ymax = upr),
              fill = "blue", alpha = 0.20) +
  geom_point(data = BK, aes(BK, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = BK_predic,aes(x = BK, y = fit), col = "blue", linewidth = 0.8) +
  labs(x = "Bulk density",y = expression(Log[10]*(Nit[NO/N2O]))) +
  annotate(geom = "text", x=1.06, y=1.6, size=2.9,
           label=expression(y==-22.88*x^2+48.18*x-24.06))+
  annotate(geom = "text", x=1, y=0.5, size=3, label=expression(AR^2==0.34))+
  annotate(geom = "text", x=1.15, y=0.5, size=3, label="p<0.01")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(nit_BKfit))
adjuR2<-1-(1-0.43) * (22-1)/(22-3-1)



#########################################################NO% from nit
Pnonit <-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 3)

Pnonit$Clay<-as.numeric(Pnonit$Clay)
Pnonit$BK<-as.numeric(Pnonit$BK)
Pnonit$pH<-as.numeric(Pnonit$pH)
Pnonit$CN_ratio<-as.numeric(Pnonit$CN_ratio)
Pnonit$AI<-as.numeric(Pnonit$AI)
Pnonit$`NO%`<-as.numeric(Pnonit$`NO%`)


#pH
PnopH<-Pnonit[,c(5, 10)] %>% na.omit()

Pnit_pHlm<-lm(log(`NO%`) ~ pH, PnopH) 

Pnit_pHfit<-nls(`NO%` ~ a*exp(b*pH), PnopH,
                start = list(a=15.40358, b=-0.3981)) 

PpH_predic <- data.frame(pH = seq(min(PnopH$pH, na.rm = TRUE),
                                  max(PnopH$pH, na.rm = TRUE), length.out = 30))

pred_PpH <- predictNLS(Pnit_pHfit, newdata = PpH_predic,interval = "confidence",alpha = 0.05)

PpH_predic$fit <- pred_PpH$summary$mean.1
PpH_predic$lwr <- pred_PpH$summary$`2.5%`
PpH_predic$upr <- pred_PpH$summary$`97.5%`


Pphnit<-ggplot() +
  geom_ribbon(data = PpH_predic, aes(x = pH, ymin = lwr, ymax = upr),
              fill = "red", alpha = 0.20) +
  geom_point(data = PnopH, aes(pH, `NO%`), size = 0.1, shape = 1) +
  geom_line(data = PpH_predic,aes(x = pH, y = fit), col = "red", linewidth = 0.8) +
  labs(x = "pH",y = expression(NO[nit])) +
  annotate(geom = "text", x=7, y=3, size=2.9,
           label=expression(y==15.40*e^(-0.40*x)))+
  annotate(geom = "text", x=5.5, y=0.5, size=3, label=expression(AR^2==0.24))+
  annotate(geom = "text", x=7, y=0.5, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(Pnit_pHfit))
adjuR2<-1-(1-0.34) * (16-1)/(16-2-1)




######################################################################NOdenit
NOdenit<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 4)

NOdenit$Clay<-as.numeric(NOdenit$Clay)
NOdenit$Silt<-as.numeric(NOdenit$Silt)
NOdenit$Clay<-as.numeric(NOdenit$Clay)
NOdenit$BK<-as.numeric(NOdenit$BK)
NOdenit$pH<-as.numeric(NOdenit$pH)
NOdenit$CN_ratio<-as.numeric(NOdenit$CN_ratio)
NOdenit$AI<-as.numeric(NOdenit$AI)
NOdenit$NO_N2O<-as.numeric(NOdenit$NO_N2O)
NOdenit$WFPS<-as.numeric(NOdenit$WFPS)


#pH
denitpH<-NOdenit[,c(8, 13)] %>% na.omit()

denit_pHlm<-lm(log10(NO_N2O) ~ pH + I(pH^2), denitpH) 

denit_pHfit<-nls(log10(NO_N2O) ~ a*pH^2 + b*pH +c, denitpH,
                 start = list(a=-0.1084, b=1.6139, c=-5.6190))

dpH_predic <- data.frame(pH = seq(min(denitpH$pH, na.rm = TRUE),
                                  max(denitpH$pH, na.rm = TRUE), length.out = 30))

pred_dpH <- predictNLS(denit_pHfit, newdata = dpH_predic, interval = "confidence",alpha = 0.05)

dpH_predic$fit <- pred_dpH$summary$mean.1
dpH_predic$lwr <- pred_dpH$summary$`2.5%`
dpH_predic$upr <- pred_dpH$summary$`97.5%`

pHdenit<-ggplot() +
  geom_ribbon(data = dpH_predic, aes(x = pH, ymin = lwr, ymax = upr),
              fill = "cyan4", alpha = 0.20) +
  geom_point(data = denitpH, aes(pH, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = dpH_predic,aes(x = pH, y = fit), col = "cyan4", linewidth = 0.8) +
  labs(x = "pH",y = expression(Log[10](Denit[NO/N2O]))) +
  annotate(geom = "text", x=6, y=1.3, size=2.9,
           label=expression(y==-0.11*x^2+1.61*x-5.62))+
  annotate(geom = "text", x=5, y=-1, size=3, label=expression(AR^2==0.17))+
  annotate(geom = "text", x=7.5, y=-1, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(denit_pHfit))
adjuR2<-1-(1-0.20) * (76-1)/(76-3-1)



#CN_ratio
CN<-NOdenit[,c(9, 13)] %>% na.omit()
CN<-CN[CN$CN_ratio<20,]

denit_CNlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), CN) 

denit_CNfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + b*CN_ratio +c, CN,
                 start = list(a= 0.06881, b=-1.0851, c=2.2831)) 


dCN_predic <- data.frame(CN_ratio = seq(min(CN$CN_ratio, na.rm = TRUE),
                                        max(CN$CN_ratio, na.rm = TRUE), length.out = 30))

pred_dCN <- predictNLS(denit_CNfit, newdata = dCN_predic,interval = "confidence",alpha = 0.05)

dCN_predic$fit <- pred_dCN$summary$mean.1
dCN_predic$lwr <- pred_dCN$summary$`2.5%`
dCN_predic$upr <- pred_dCN$summary$`97.5%`

CNdenit<-ggplot() +
  geom_ribbon(data = dCN_predic, aes(x = CN_ratio, ymin = lwr, ymax = upr),
              fill = "cyan4", alpha = 0.20) +
  geom_point(data = CN, aes(CN_ratio, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = dCN_predic,aes(x = CN_ratio, y = fit), col = "cyan4", linewidth = 0.8) +
  labs(x="C/N ratio", y=expression(Log[10](Denit[NO/N2O]))) +
  annotate(geom = "text", x=11, y=0.2, size=2.9,
           label=expression(y==0.069*x^2-1.09+2.28))+
  annotate(geom = "text", x=10, y=-2.2, size=3, label=expression(AR^2==0.31))+
  annotate(geom = "text", x=12, y=-2.2, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(denit_CNfit))
adjuR2<-1-(1-0.48) * (13-1)/(13-3-1)



#AI
AI<-NOdenit[,c(11, 13)] %>% na.omit()

denit_AIlm<-lm(log10(NO_N2O) ~ AI + I(AI^2), AI) 

denit_AIfit<-nls(log10(NO_N2O) ~ a*AI^2 + b*AI +c, AI,
                 start = list(a=-4.337, b=5.053, c=-1.211)) 

AI_predic <- data.frame(AI = seq(min(AI$AI, na.rm = TRUE),
                                 max(AI$AI, na.rm = TRUE), length.out = 30))

pred_AI <- predictNLS(denit_AIfit, newdata = AI_predic,interval = "confidence",alpha = 0.05)

AI_predic$fit <- pred_AI$summary$mean.1
AI_predic$lwr <- pred_AI$summary$`2.5%`
AI_predic$upr <- pred_AI$summary$`97.5%`


AIdenit<-ggplot() +
  geom_ribbon(data = AI_predic, aes(x = AI, ymin = lwr, ymax = upr),
              fill = "cyan4", alpha = 0.20) +
  geom_point(data = AI, aes(AI, log10(NO_N2O)), size = 0.1, shape = 1) +
  geom_line(data = AI_predic,aes(x = AI, y = fit), col = "cyan4", linewidth = 0.8) +
  labs(x="Aridity index", y=expression(Log[10](Denit[NO/N2O]))) +
  annotate(geom = "text", x=0.73, y=1.5, size=2.9,
           label=expression(y==-4.34*x^2+5.053*x-1.21))+
  annotate(geom = "text", x=0.44, y=-2.6, size=3, label=expression(AR^2==0.19))+
  annotate(geom = "text", x=1, y=-2.6, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(denit_AIfit))
adjuR2<-1-(1-0.21) * (105-1)/(105-3-1)



#WFPS
WFPS<-NOdenit[,c(14, 13)] %>% na.omit()

denit_wfpslm<-lm(log(NO_N2O) ~ WFPS, WFPS) 

denit_wfpsfit<-nls(NO_N2O ~ a*exp(b*WFPS), WFPS,
                   start = list(a=69.9542, b=-0.0917)) 

dWFPS_predic <- data.frame(WFPS = seq(min(WFPS$WFPS, na.rm = TRUE),
                                      max(WFPS$WFPS, na.rm = TRUE), length.out = 30))

pred_dWFPS <- predictNLS(denit_wfpsfit, newdata = dWFPS_predic,interval = "confidence",alpha = 0.05)

dWFPS_predic$fit <- pred_dWFPS$summary$mean.1
dWFPS_predic$lwr <- pred_dWFPS$summary$`2.5%`
dWFPS_predic$upr <- pred_dWFPS$summary$`97.5%`


WFPSdenit<-ggplot() +
  geom_ribbon(data = dWFPS_predic, aes(x = WFPS, ymin = lwr, ymax = upr),
              fill = "cyan4", alpha = 0.20) +
  geom_point(data = WFPS, aes(WFPS, NO_N2O), size = 0.1, shape = 1) +
  geom_line(data = dWFPS_predic,aes(x = WFPS, y = fit), col = "cyan4", linewidth = 0.8) +
  labs(x = "WFPS (%)",y = expression(Denit[NO/N2O])) +
  annotate(geom = "text", x=60, y=35, size=2.9,
           label=expression(y==69.95*e^(-0.092*x)))+
  annotate(geom = "text", x=60, y=25, size=2.9, label=expression(AR^2==0.69))+
  annotate(geom = "text", x=60, y=17, size=2.9, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(denit_wfpsfit))
adjuR2<-1-(1-0.71) * (28-1)/(28-2-1)




##################################################################NOdenit%
Pnodenit <-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 5)

Pnodenit$Sand<-as.numeric(Pnodenit$Sand)
Pnodenit$Silt<-as.numeric(Pnodenit$Silt)
Pnodenit$Clay<-as.numeric(Pnodenit$Clay)
Pnodenit$BK<-as.numeric(Pnodenit$BK)
Pnodenit$pH<-as.numeric(Pnodenit$pH)
Pnodenit$AI<-as.numeric(Pnodenit$AI)
Pnodenit$`NO%`<-as.numeric(Pnodenit$`NO%`)
Pnodenit$WFPS<-as.numeric(Pnodenit$WFPS)


#Silt
PSilt<-Pnodenit[,c(5, 12)] %>% na.omit()

Pdenit_siltlm<-lm(log10(`NO%`) ~ Silt + I(Silt^2), PSilt) 

Pdenit_siltfit<-nls(log10(`NO%`) ~ a*Silt^2 + b*Silt +c, PSilt,
                    start = list(a=-0.00044, b=0.0229, c=0.5582)) 

Psilt_predic <- data.frame(Silt = seq(min(PSilt$Silt, na.rm = TRUE),
                                      max(PSilt$Silt, na.rm = TRUE), length.out = 30))

pred_Psilt <- predictNLS(Pdenit_siltfit, newdata = Psilt_predic,interval = "confidence",alpha = 0.05)

Psilt_predic$fit <- pred_Psilt$summary$mean.1
Psilt_predic$lwr <- pred_Psilt$summary$`2.5%`
Psilt_predic$upr <- pred_Psilt$summary$`97.5%`


Psiltdenit<-ggplot() +
  geom_ribbon(data = Psilt_predic, aes(x = Silt, ymin = lwr, ymax = upr),
              fill = "orange", alpha = 0.20) +
  geom_point(data = PSilt, aes(Silt, log10(`NO%`)), size = 0.1, shape = 1) +
  geom_line(data = Psilt_predic,aes(x = Silt, y = fit), col = "orange", linewidth = 0.8) +
  labs(x="Silt (%)", y=expression(Log[10](NO[denit]))) +
  annotate(geom = "text", x=49.5, y=-0.9, size=2.8,
           label=expression(y==-0.00044*x^2+0.023*x+0.56))+
  annotate(geom = "text", x=70, y=1.3, size=3, label=expression(AR^2==0.26))+
  annotate(geom = "text", x=70, y=0.8, size=3, label="p<0.05")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(Pdenit_siltfit))
adjuR2<-1-(1-0.3) * (53-1)/(53-3-1)



#pH
PdenitpH<-Pnodenit[,c(8, 12)] %>% na.omit()

Pdenit_pHlm<-lm(log10(`NO%`) ~ pH + I(pH^2), PdenitpH) 

Pdenit_pHfit<-nls(log10(`NO%`) ~ a*pH^2 + b*pH +c, PdenitpH,
                  start = list(a=-0.2893, b=2.8749, c=-5.8091)) 


pdpH_predic <- data.frame(pH = seq(min(PdenitpH$pH, na.rm = TRUE),
                                   max(PdenitpH$pH, na.rm = TRUE), length.out = 30))

pred_pdpH <- predictNLS(Pdenit_pHfit, newdata = pdpH_predic,interval = "confidence",alpha = 0.05)

pdpH_predic$fit <- pred_pdpH$summary$mean.1
pdpH_predic$lwr <- pred_pdpH$summary$`2.5%`
pdpH_predic$upr <- pred_pdpH$summary$`97.5%`


Pphdenit<-ggplot() +
  geom_ribbon(data = pdpH_predic, aes(x = pH, ymin = lwr, ymax = upr),
              fill = "orange", alpha = 0.20) +
  geom_point(data = PdenitpH, aes(pH, log10(`NO%`)), size = 0.1, shape = 1) +
  geom_line(data = pdpH_predic,aes(x = pH, y = fit), col = "orange", linewidth = 0.8) +
  labs(x="pH", y=expression(Log[10](NO[denit]))) +
  annotate(geom = "text", x=5.5, y=-0.7, size=2.9,
           label=expression(y==-0.29*x^2+2.87*x-5.81))+
  annotate(geom = "text", x=4.5, y=-0.2, size=3, label=expression(AR^2==0.67))+
  annotate(geom = "text", x=6.5, y=-0.2, size=3, label="p<0.001")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 9))

length(coef(Pdenit_pHfit))
adjuR2<-1-(1-0.69) * (43-1)/(43-3-1)


cowplot::plot_grid(BKnit, Pphnit, pHdenit, CNdenit, AIdenit, WFPSdenit, Psiltdenit,
                   Pphdenit, ncol = 3, labels = "AUTO", label_size = 9)




#################################################################Figure S3
all<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data4/Mix_effect_To/Data_To.xlsx", sheet =2)


#laboratory vs field
lab_fie<-all[, c(4,20)] %>% na.omit()
lab_fie$logNO<-log10(lab_fie$NO_N2O)


stat_test_lf <- lab_fie %>% t_test(logNO ~ Experiment) %>%
  adjust_pvalue(method = "BH") %>% add_significance("p.adj") %>%
  filter(p.adj.signif != "ns") %>% 
  add_xy_position(x = "Experiment")


F_labfie<-ggplot() +
  geom_boxplot(aes(x = lab_fie$Experiment, y = log10(lab_fie$NO_N2O), 
                   fill = lab_fie$Experiment), outlier.size = 0.2, size = 0.3) +
  stat_pvalue_manual(stat_test_lf, label = "p.adj.signif", tip.length = 0.01,
                     size = 4, vjust = 1, step.increase = 0.05) +
  labs(x=NULL, y=expression(Log[10](To[NO/N2O])), fill="")+
  scale_fill_brewer(palette = "Set3")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.3),
        plot.margin = unit(c(1.5,0,0,0), "pt"),
        legend.position = "none",
        axis.text = element_text(size = 8),
        axis.ticks = element_line(linewidth = 0.4),
        axis.title = element_text(size = 10))


#long vs short
long_short<-all[, c(6,20)] %>% na.omit()
long_short$logNO<-log10(long_short$NO_N2O)

stat_test_ls <- long_short %>% t_test(logNO ~ Duration) %>%
  adjust_pvalue(method = "BH") %>% add_significance("p.adj") %>%
  filter(p.adj.signif != "ns") %>% 
  add_xy_position(x = "Duration")

F_longshort<-ggplot() +
  geom_boxplot(aes(x = long_short$Duration, y = log10(long_short$NO_N2O), 
                   fill = long_short$Duration), outlier.size = 0.2, size = 0.3) +
  stat_pvalue_manual(stat_test_ls, label = "p.adj.signif", tip.length = 0.01,
                     size = 4, vjust = 1, step.increase = 0.05) +
  labs(x=NULL, y=expression(Log[10](To[NO/N2O])), fill="")+
  scale_x_discrete(labels=c("Long"="Long-term", "Short"="Short-term"))+
  scale_fill_brewer(palette = "Set3")+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(linewidth = 0.3),
        plot.margin = unit(c(1.5,0,0,0), "pt"),
        legend.position = "none",
        axis.text = element_text(size = 8),
        axis.ticks = element_line(linewidth = 0.4),
        axis.title = element_text(size = 10))


cowplot::plot_grid(F_labfie, F_longshort, ncol = 2, labels = "AUTO", label_size = 9)





##########################################################################CIT analysis
#########TONO/N2O
Totalratio<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 1)

Totalratio<-Totalratio[!is.na(Totalratio$NO_N2O),]

Totalratio$NO_N2O<-as.numeric(Totalratio$NO_N2O)

Totalratio$logNO<-log10(Totalratio$NO_N2O)

Totalratio<-Totalratio[,c(1,2,4,11,17)]

Totalratio$Continent<-factor(Totalratio$Continent, levels = c("Asia","Europe", "North America",
                                                              "Australia","South America","Africa"))

Totalratio$Land_cover<-factor(Totalratio$Land_cover, levels = c("Cropland","Grassland",
                                                                "Fallow","Forest"))

Totalratio$Soil_texture<-factor(Totalratio$Soil_texture, levels = c( "Sandy loam","Clay loam",
                                                                     "Silty clay","Sand",         
                                                                     "Silt loam","Clay","Sandy clay",
                                                                     "Loam", "Silty clay loam",
                                                                     "Sandy clay loam", "Loamy sand",
                                                                     "Silt"))

Totalratio$Koppen<-factor(Totalratio$Koppen, levels=c("Temperate","Cold","Arid","Tropical","Polar"))



ToNo_ctree <- partykit::ctree(Totalratio$logNO ~ Continent+Land_cover+Soil_texture+Koppen ,
                              data = Totalratio,
                              control = partykit::ctree_control(alpha = 0.001))

plot(ToNo_ctree, gp = gpar(fontsize = 6.5))


plot(ToNo_ctree, gp = gpar(fontsize = 7.5))

grid.force()

txt <- grid.ls(print = FALSE)$name
txt <- txt[grep("text", txt)]

for (t in txt) {
  lab <- grid.get(t)$label
  if (is.character(lab)) {
    lab_new <- paste(strwrap(lab, width = 18), collapse = "\n")
    
    grid.gedit(t, label = lab_new)
  }
}

dev.off()




#########NitNO/N2O
NOnit<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 2)

NOnit<-NOnit[!is.na(NOnit$NO_N2O),]

NOnit$NO_N2O<-as.numeric(NOnit$NO_N2O)

NOnit$LogNO<-log10(NOnit$NO_N2O)

NOnit<-NOnit[,c(1,2,3,10,14)]

NOnit$Continent<-factor(NOnit$Continent, levels = c("Europe", "Asia", "North America"))

NOnit$Land_cover<-factor(NOnit$Land_cover, levels = c("Cropland", "Forest"))

NOnit$Soil_texture<-factor(NOnit$Soil_texture, levels = c("Silt loam" , "Sandy loam"))

NOnit$Koppen<-factor(NOnit$Koppen, levels = c("Temperate", "Cold","Arid"))


NitNo_ctree <- partykit::ctree(NOnit$LogNO ~ Continent+Land_cover+Soil_texture+Koppen,data = NOnit)

plot(NitNo_ctree, gp = gpar(fontsize = 6)) 




##########NOnit
Pnonit <-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 3)

Pnonit<-Pnonit[!is.na(Pnonit$`NO%`),]

Pnonit$`NO%`<-as.numeric(Pnonit$`NO%`)

Pnonit$LogNo<-log10(Pnonit$`NO%`)

Pnonit<-Pnonit[, c(1,2,7,11)]

Pnonit$Continent<-factor(Pnonit$Continent, levels = c( "Asia", "Europe","North America"))

Pnonit$Land_cover<-factor(Pnonit$Land_cover, levels = c("Cropland"))

Pnonit$Koppen<-factor(Pnonit$Koppen, levels = c("Cold", "Arid", "Temperate"))


Pnonit_ctree <- partykit::ctree(Pnonit$LogNo ~ Continent+Land_cover+Koppen,data = Pnonit)

plot(Pnonit_ctree, gp = gpar(fontsize = 6)) 




##########DenitNO/N2O
NOdenit<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 4)

NOdenit<-NOdenit[!is.na(NOdenit$NO_N2O),] 

NOdenit<-NOdenit[-57,] 

NOdenit$NO_N2O<-as.numeric(NOdenit$NO_N2O)

NOdenit$LogNO<-log10(NOdenit$NO_N2O)

NOdenit<-NOdenit[,c(1,2,3,10,15)]

NOdenit$Continent<-factor(NOdenit$Continent, levels = c("Europe", "North America", "Asia" ))

NOdenit$Land_cover<-factor(NOdenit$Land_cover, levels = c("Cropland" , "Grassland", "Forest"))

NOdenit$Soil_texture<-factor(NOdenit$Soil_texture, levels = c("Silt", "Silt loam", "Clay loam",
                                                              "Sandy loam", "Silty clay","Loam",
                                                              "Loamy sand","Clay","Silty clay loam"))

NOdenit$Koppen<-factor(NOdenit$Koppen, levels = c("Temperate", "Arid", "Cold"))


DenitNO_ctree <- partykit::ctree(NOdenit$LogNO ~ Continent+Land_cover+Soil_texture+Koppen ,
                                 data = NOdenit, 
                                 control = partykit::ctree_control(alpha = 0.001,
                                                                   majority = T))

plot(DenitNO_ctree, gp = gpar(fontsize = 6)) 

plot(DenitNO_ctree, gp = gpar(fontsize = 7.5))

grid.force()

txt <- grid.ls(print = FALSE)$name
txt <- txt[grep("text", txt)]

for (t in txt) {
  lab <- grid.get(t)$label
  if (is.character(lab)) {
    lab_new <- paste(strwrap(lab, width = 20), collapse = "\n")
    
    grid.gedit(t, label = lab_new)
  }
}

dev.off()



###########NOdenit
Pnodenit <-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 5)

Pnodenit<-Pnodenit[!is.na(Pnodenit$`NO%`),]

Pnodenit$`NO%`<-as.numeric(Pnodenit$`NO%`)

Pnodenit$LogNO<-log10(Pnodenit$`NO%`)

Pnodenit<-Pnodenit[, c(1,2,3,9,14)]

Pnodenit$Continent<-factor(Pnodenit$Continent, levels = c("Europe", "North America","Asia"))

Pnodenit$Land_cover<-factor(Pnodenit$Land_cover, levels = c("Cropland",  "Grassland", "Forest"))

Pnodenit$Soil_texture<-factor(Pnodenit$Soil_texture, levels = c("Silt", "Silt loam","Clay loam",
                                                                "Clay","Sandy loam", "Loamy sand"))

Pnodenit$Koppen<-factor(Pnodenit$Koppen, levels = c("Temperate", "Cold", "Arid"))


Pdenit_ctree <- partykit::ctree(Pnodenit$LogNO ~ Continent+Land_cover+Soil_texture+Koppen ,
                                data = Pnodenit,
                                control = partykit::ctree_control(alpha = 0.001,
                                                                  majority = T))

plot(Pdenit_ctree, gp = gpar(fontsize = 6)) 

plot(Pdenit_ctree, gp = gpar(fontsize = 8))

grid.force()

txt <- grid.ls(print = FALSE)$name
txt <- txt[grep("text", txt)]

for (t in txt) {
  lab <- grid.get(t)$label
  if (is.character(lab)) {
    lab_new <- paste(strwrap(lab, width = 20), collapse = "\n")
    
    grid.gedit(t, label = lab_new)
  }
}

dev.off()





####################################################normality analysis
##total nit+denit
Totalratio<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data1/NOx_nor.xlsx", sheet = 1)

Totalratio$N_amounts<-as.numeric(Totalratio$N_amounts)
Totalratio$Sand<-as.numeric(Totalratio$Sand)
Totalratio$Silt<-as.numeric(Totalratio$Silt)
Totalratio$Clay<-as.numeric(Totalratio$Clay)
Totalratio$BK<-as.numeric(Totalratio$BK)
Totalratio$pH<-as.numeric(Totalratio$pH)
Totalratio$CN_ratio<-as.numeric(Totalratio$CN_ratio)
Totalratio$AI<-as.numeric(Totalratio$AI)
Totalratio$NO_N2O<-as.numeric(Totalratio$NO_N2O)
Totalratio$soil_T<-as.numeric(Totalratio$soil_T)
Totalratio$WFPS<-as.numeric(Totalratio$WFPS)

shapiro.test(Totalratio$N_amounts)
shapiro.test(Totalratio$Sand)
shapiro.test(Totalratio$Silt)
shapiro.test(Totalratio$Clay)
shapiro.test(Totalratio$BK)
shapiro.test(Totalratio$pH)
shapiro.test(Totalratio$CN_ratio)
shapiro.test(Totalratio$AI)
shapiro.test(Totalratio$NO_N2O)
shapiro.test(Totalratio$soil_T)
shapiro.test(Totalratio$WFPS)

ggqqplot(Totalratio$N_amouts)
ggqqplot(Totalratio$Sand)
ggqqplot(Totalratio$Silt)
ggqqplot(Totalratio$Clay)
ggqqplot(Totalratio$BK)
ggqqplot(Totalratio$pH)
ggqqplot(Totalratio$CN_ratio)
ggqqplot(Totalratio$AI)
ggqqplot(Totalratio$NO_N2O)
ggqqplot(Totalratio$soil_T)
ggqqplot(Totalratio$WFPS)




##nit
nitratio<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data1/NOx_nor.xlsx", sheet = 3)

nitratio$Sand<-as.numeric(nitratio$Sand)
nitratio$Silt<-as.numeric(nitratio$Silt)
nitratio$Clay<-as.numeric(nitratio$Clay)
nitratio$BK<-as.numeric(nitratio$BK)
nitratio$pH<-as.numeric(nitratio$pH)
nitratio$CN_ratio<-as.numeric(nitratio$CN_ratio)
nitratio$AI<-as.numeric(nitratio$AI)
nitratio$NO_N2O<-as.numeric(nitratio$NO_N2O)

shapiro.test(nitratio$Sand)
shapiro.test(nitratio$Silt)
shapiro.test(nitratio$Clay)
shapiro.test(nitratio$BK)
shapiro.test(nitratio$pH)
shapiro.test(nitratio$CN_ratio)
shapiro.test(nitratio$AI)
shapiro.test(nitratio$NO_N2O)

ggqqplot(nitratio$Sand)
ggqqplot(nitratio$Silt)
ggqqplot(nitratio$Clay)
ggqqplot(nitratio$BK)
ggqqplot(nitratio$pH)
ggqqplot(nitratio$CN_ratio)
ggqqplot(nitratio$AI)
ggqqplot(nitratio$NO_N2O)



#denit
denitratio<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data1/NOx_nor.xlsx", sheet = 5)

denitratio$Sand<-as.numeric(denitratio$Sand)
denitratio$Silt<-as.numeric(denitratio$Silt)
denitratio$Clay<-as.numeric(denitratio$Clay)
denitratio$BK<-as.numeric(denitratio$BK)
denitratio$pH<-as.numeric(denitratio$pH)
denitratio$CN_ratio<-as.numeric(denitratio$CN_ratio)
denitratio$AI<-as.numeric(denitratio$AI)
denitratio$NO_N2O<-as.numeric(denitratio$NO_N2O)
denitratio$WFPS<-as.numeric(denitratio$WFPS)

shapiro.test(denitratio$Sand)
shapiro.test(denitratio$Silt)
shapiro.test(denitratio$Clay)
shapiro.test(denitratio$BK)
shapiro.test(denitratio$pH)
shapiro.test(denitratio$CN_ratio)
shapiro.test(denitratio$AI)
shapiro.test(denitratio$NO_N2O)
shapiro.test(denitratio$WFPS)

ggqqplot(denitratio$Sand)
ggqqplot(denitratio$Silt)
ggqqplot(denitratio$Clay)
ggqqplot(denitratio$BK)
ggqqplot(denitratio$pH)
ggqqplot(denitratio$CN_ratio)
ggqqplot(denitratio$AI)
ggqqplot(denitratio$NO_N2O)
ggqqplot(denitratio$WFPS)






############################################################regression lab/field/long/short
###########################################################lab
lab<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data4/Mix_effect_To/Data_To.xlsx", sheet =3)


#################################Sand
labSand<-lab[,c(10, 19)] %>% na.omit()

#quadratic model
Sand_Nlm<-lm(NO_N2O ~ Sand + I(Sand^2), labSand) 

Sand_Nfit<-nls(NO_N2O ~ a*Sand^2 + b*Sand +c, labSand,
               start = list(a=-0.006782443, b=0.762944148, c=-9.945388882)) 

#log quadratic model
Sand_Nlm<-lm(log10(NO_N2O) ~ Sand + I(Sand^2), labSand) 

Sand_Nfit<-nls(log10(NO_N2O) ~ a*Sand^2 + b*Sand +c, labSand,
               start = list(a=-0.0002526914, b=0.0328910010, c=-1.5087982362))

#exponential model
Sand_Nlm<-lm(log(NO_N2O) ~ Sand , labSand)

Sand_Nfit<-nls(NO_N2O ~ a*exp(b*Sand), labSand,
               start = list(a=-2.29842081, b=0.01624952)) 

ggplot(labSand, aes(Sand, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Sand_Nfit)))+
  theme_bw()


ggplot(labSand, aes(Sand, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Sand_Nfit)))+
  theme_bw()


rss <- sum((log10(labSand$NO_N2O) - predict(Sand_Nfit))^2)     
tss <- sum((log10(labSand$NO_N2O) - mean(log10(labSand$NO_N2O)))^2)  
r_squared <- 1 - rss/tss

rss <- sum((labSand$NO_N2O - predict(Sand_Nfit))^2)     
tss <- sum((labSand$NO_N2O - mean(labSand$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Sand_Nfit))
adjuR2<-1-(1-0.034) * (136-1)/(136-3-1) 



#################################Silt
labSilt<-lab[,c(11, 19)] %>% na.omit()

#quadratic model
Silt_Nlm<-lm(NO_N2O ~ Silt + I(Silt^2), labSilt) 

Silt_Nfit<-nls(NO_N2O ~ a*Silt^2 + b*Silt +c, labSilt,
               start = list(a=0.002346087, b=-0.394114596, c=15.862613891))

#log quadratic model
Silt_Nlm<-lm(log10(NO_N2O) ~ Silt + I(Silt^2), labSilt) 

Silt_Nfit<-nls(log10(NO_N2O) ~ a*Silt^2 + b*Silt +c, labSilt,
               start = list(a=0.0003317759, b=-0.0453782165, c=0.2528985495))

#exponential model
Silt_Nlm<-lm(log(NO_N2O) ~ Silt, labSilt)

Silt_Nfit<-nls(NO_N2O ~ a*exp(b*Silt), labSilt,
               start = list(a=-0.40130519, b=0.9647976)) 

ggplot(labSilt, aes(Silt, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Silt_Nfit)))+
  theme_bw()


ggplot(labSilt, aes(Silt, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Silt_Nfit)))+
  theme_bw()


rss <- sum((log10(labSilt$NO_N2O) - predict(Silt_Nfit))^2)     
tss <- sum((log10(labSilt$NO_N2O) - mean(log10(labSilt$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((labSilt$NO_N2O - predict(Silt_Nfit))^2)     
tss <- sum((labSilt$NO_N2O - mean(labSilt$NO_N2O))^2)  
r_squared <- 1 - rss/tss 


length(coef(Silt_Nfit))
adjuR2<-1-(1-0.1012) * (136-1)/(136-3-1) 



#################################clay
labClay<-lab[,c(12, 19)] %>% na.omit()

#quadratic model
Clay_Nlm<-lm(NO_N2O ~ Clay + I(Clay^2), labClay) 

Clay_Nfit<-nls(NO_N2O ~ a*Clay^2 + b*Clay +c, labClay,
               start = list(a=-0.02105229, b=1.32578245, c=-5.90837397))

#log quadratic model
Clay_Nlm<-lm(log10(NO_N2O) ~ Clay + I(Clay^2), labClay) 

Clay_Nfit<-nls(log10(NO_N2O) ~ a*Clay^2 + b*Clay +c, labClay,
               start = list(a=-0.00112522, b=0.0761872, c=-1.44403650))

#exponential model
Clay_Nlm<-lm(log(NO_N2O) ~ Clay , labClay)

Clay_Nfit<-nls(NO_N2O ~ a*exp(b*Clay), labClay,
               start = list(a=-2.19914178, b=0.03431964)) 

ggplot(labClay, aes(Clay, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Clay_Nfit)))+
  theme_bw()


ggplot(labClay, aes(Clay, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Clay_Nfit)))+
  theme_bw()


rss <- sum((log10(labClay$NO_N2O) - predict(Clay_Nfit))^2)     
tss <- sum((log10(labClay$NO_N2O) - mean(log10(labClay$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((labClay$NO_N2O - predict(Clay_Nfit))^2)     
tss <- sum((labClay$NO_N2O - mean(labClay$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Clay_Nfit))
adjuR2<-1-(1-0.0912) * (144-1)/(144-2-1) 




#################################BD
labBD<-lab[,c(13, 19)] %>% na.omit()

#quadratic model
BD_Nlm<-lm(NO_N2O ~ BK + I(BK^2), labBD) 

BD_Nfit<-nls(NO_N2O ~ a*BK^2 + b*BK +c, labBD,
             start = list(a=-14.525367, b=28.724248, c=-5.640158))


#log quadratic model
BD_Nlm<-lm(log10(NO_N2O) ~ BK + I(BK^2), labBD) 

BD_Nfit<-nls(log10(NO_N2O) ~ a*BK^2 + b*BK +c, labBD,
             start = list(a=0.5301205, b=-0.8790013, c=-0.3349688))


#exponential model
BD_Nlm<-lm(log(NO_N2O) ~ BK, labBD)

BD_Nfit<-nls(NO_N2O ~ a*exp(b*BK), labBD,
             start = list(a=-1.8461158, b=0.4287772)) 

ggplot(labBD, aes(BK, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(BD_Nfit)))+
  theme_bw()


ggplot(labBD, aes(BK, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(BD_Nfit)))+
  theme_bw()


rss <- sum((log10(labBD$NO_N2O) - predict(BD_Nfit))^2)     
tss <- sum((log10(labBD$NO_N2O) - mean(log10(labBD$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((labBD$NO_N2O - predict(BD_Nfit))^2)     
tss <- sum((labBD$NO_N2O - mean(labBD$NO_N2O))^2)  
r_squared <- 1 - rss/tss 


length(coef(BD_Nfit))
adjuR2<-1-(1-0.034) * (136-1)/(136-3-1) 




#################################pH
labpH<- lab[,c(14, 19)] %>% na.omit()


#quadratic model
pH_Nlm<-lm(NO_N2O ~ pH + I(pH^2), labpH) 

pH_Nfit<-nls(NO_N2O ~ a*pH^2 + b*pH +c, labpH,
             start = list(a=-0.7781832, b=8.0674246, c=-8.4568809))

#log quadratic model
pH_Nlm<-lm(log10(NO_N2O) ~ pH + I(pH^2), labpH)

pH_Nfit<-nls(log10(NO_N2O) ~ a*pH^2 + b*pH +c, labpH,
             start = list(a=-0.07100054, b=1.01909324, c=-3.68060612))

#exponential model
pH_Nlm<-lm(log(NO_N2O) ~ pH, labpH)

pH_Nfit<-nls(NO_N2O ~ a*exp(b*pH), labpH,
             start = list(a=0.001409134, b=0.01251)) 

ggplot(labpH, aes(pH, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(pH_Nfit)))+
  theme_bw()


ggplot(labpH, aes(pH, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(pH_Nfit)))+
  theme_bw()


rss <- sum((log10(labpH$NO_N2O) - predict(pH_Nfit))^2)     
tss <- sum((log10(labpH$NO_N2O) - mean(log10(labpH$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((labpH$NO_N2O - predict(pH_Nfit))^2)     
tss <- sum((labpH$NO_N2O - mean(labpH$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(pH_Nfit))
adjuR2<-1-(1-0.0499) * (152-1)/(152-3-1) 



#################################C/N ratio
labCN<-lab[,c(15, 19)] %>% na.omit()

#quadratic model
CN_Nlm<-lm(NO_N2O ~ CN_ratio + I(CN_ratio^2), labCN) 

CN_Nfit<-nls(NO_N2O ~ a*CN_ratio^2 + b*CN_ratio +c, labCN,
             start = list(a=-0.0470997, b=1.6562325, c=-5.7092577))

#log quadratic model
CN_Nlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), labCN) 

CN_Nfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + b*CN_ratio +c, labCN,
             start = list(a=-0.005546358, b=0.127148187, c=-0.958482353))

#exponential model
CN_Nlm<-lm(log(NO_N2O) ~ CN_ratio , labCN)

CN_Nfit<-nls(NO_N2O ~ a*exp(b*CN_ratio), labCN,
             start = list(a=0.001409134, b=0.01251)) 
 
ggplot(labCN, aes(CN_ratio, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(CN_Nfit)))+
  theme_bw()


ggplot(labCN, aes(CN_ratio, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(CN_Nfit)))+
  theme_bw()


rss <- sum((log10(labCN$NO_N2O) - predict(CN_Nfit))^2)     
tss <- sum((log10(labCN$NO_N2O) - mean(log10(labCN$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((labCN$NO_N2O - predict(Sand_Nfit))^2)     
tss <- sum((labCN$NO_N2O - mean(labCN$NO_N2O))^2)  
r_squared <- 1 - rss/tss 


length(coef(CN_Nfit))
adjuR2<-1-(1-0.29) * (149-1)/(149-3-1) 




#################################AI
labAI<-lab[,c(17, 19)] %>% na.omit()

#quadratic model
AI_Nlm<-lm(NO_N2O ~ AI + I(AI^2), labAI) 

AI_Nfit<-nls(NO_N2O ~ a*AI^2 + b*AI +c, labAI,
             start = list(a=-3.311981, b=13.895769, c=-2.125673))

#log quadratic model
AI_Nlm<-lm(log10(NO_N2O) ~ AI + I(AI^2), labAI) 

AI_Nfit<-nls(log10(NO_N2O) ~ a*AI^2 + b*AI +c, labAI,
             start = list(a=-0.3032107, b=0.9404531, c=-1.0984236))

#exponential model
AI_Nlm<-lm(log(NO_N2O) ~ AI, labAI)

AI_Nfit<-nls(NO_N2O ~ a*exp(b*AI), labAI,
             start = list(a=0.001409134, b=0.01251)) 

ggplot(labAI, aes(AI, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(AI_Nfit)))+
  theme_bw()


ggplot(labAI, aes(AI, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(AI_Nfit)))+
  theme_bw()


rss <- sum((log10(labAI$NO_N2O) - predict(AI_Nfit))^2)     
tss <- sum((log10(labAI$NO_N2O) - mean(log10(labAI$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((labAI$NO_N2O - predict(AI_Nfit))^2)     
tss <- sum((labAI$NO_N2O - mean(labAI$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(AI_Nfit))
adjuR2<-1-(1-0.085) * (311-1)/(311-3-1) 




#################################T
labT<-lab[,c(20, 19)] %>% na.omit()

#quadratic model
T_Nlm<-lm(NO_N2O ~ soil_T + I(soil_T^2), labT) 

T_Nfit<-nls(NO_N2O ~ a*soil_T^2 + b*soil_T +c, labT,
            start = list(a=-0.01794336, b=0.56532057, c=6.54022802))

#log quadratic model
T_Nlm<-lm(log10(NO_N2O) ~ soil_T + I(soil_T^2), labT) 

T_Nfit<-nls(log10(NO_N2O) ~ a*soil_T^2 + b*soil_T +c, labT,
            start = list(a=-0.001751093, b=0.074863634, c=-0.074493652))

#exponential model
T_Nlm<-lm(log(NO_N2O) ~ soil_T , labT)

T_Nfit<-nls(FN2O ~ a*exp(b*soil_T), labT,
            start = list(a=0.001409134, b=0.01251)) 

ggplot(labT, aes(soil_T, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(T_Nfit)))+
  theme_bw()


ggplot(labT, aes(soil_T, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(T_Nfit)))+
  theme_bw()


rss <- sum((log10(labT$NO_N2O) - predict(T_Nfit))^2)     
tss <- sum((log10(labT$NO_N2O) - mean(log10(labT$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((labT$NO_N2O - predict(T_Nfit))^2)     
tss <- sum((labT$NO_N2O - mean(labT$NO_N2O))^2)  
r_squared <- 1 - rss/tss 


length(coef(T_Nfit))
adjuR2<-1-(1-0.2855) * (34-1)/(34-3-1) 




#################################WFPS
labWFPS<-lab[,c(21, 19)] %>% na.omit()


#quadratic model
WFPS_Nlm<-lm(NO_N2O ~ WFPS + I(WFPS^2), labWFPS) 

WFPS_Nfit<-nls(NO_N2O ~ a*WFPS^2 + b*WFPS +c, labWFPS,
               start = list(a=0.0007675772, b=-0.1984911220, c=12.0219772720))

#log quadratic model
WFPS_Nlm<-lm(log10(NO_N2O) ~ WFPS + I(WFPS^2), labWFPS) 

WFPS_Nfit<-nls(log10(NO_N2O) ~ a*WFPS^2 + b*WFPS +c, labWFPS,
               start = list(a=-0.0000127833, b=-0.0142764239, c=0.1394086409))

#exponential model
WFPS_Nlm<-lm(log(NO_N2O) ~ WFPS, labWFPS)

WFPS_Nfit<-nls(NO_N2O ~ a*exp(b*WFPS), labWFPS,
               start = list(a=0.001409134, b=0.01251)) 


ggplot(labWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(WFPS_Nfit)))+
  theme_bw()


ggplot(labWFPS, aes(WFPS, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(WFPS_Nfit)))+
  theme_bw()


rss <- sum((log10(labWFPS$NO_N2O) - predict(WFPS_Nfit))^2)     
tss <- sum((log10(labWFPS$NO_N2O) - mean(log10(labWFPS$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((labWFPS$NO_N2O - predict(WFPS_Nfit))^2)     
tss <- sum((labWFPS$NO_N2O - mean(labWFPS$NO_N2O))^2)  
r_squared <- 1 - rss/tss 


length(coef(WFPS_Nfit))
adjuR2<-1-(1-0.156) * (185-1)/(185-3-1) 





#############################################################field
field<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data4/Mix_effect_To/Data_To.xlsx", sheet =4)

#################################Sand
fieSand<-field[,c(10, 19)] %>% na.omit()


#quadratic model
Sand_Nlm<-lm(NO_N2O ~ Sand + I(Sand^2), fieSand) 

Sand_Nfit<-nls(NO_N2O ~ a*Sand^2 + b*Sand +c, fieSand,
               start = list(a=0.001662732, b=-0.106302510, c=2.325363956)) 

#log quadratic model
Sand_Nlm<-lm(log10(NO_N2O) ~ Sand + I(Sand^2), fieSand) 

Sand_Nfit<-nls(log10(NO_N2O) ~ a*Sand^2 + b*Sand +c, fieSand,
               start = list(a=0.0003879388, b=-0.0268587457, c=-0.0611545004))

#exponential model
Sand_Nlm<-lm(log(NO_N2O) ~ Sand , fieSand)

Sand_Nfit<-nls(NO_N2O ~ a*exp(b*Sand), fieSand,
               start = list(a=-2.29842081, b=0.01624952)) 


ggplot(fieSand, aes(Sand, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Sand_Nfit)))+
  theme_bw()


ggplot(fieSand, aes(Sand, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Sand_Nfit)))+
  theme_bw()


rss <- sum((log10(fieSand$NO_N2O) - predict(Sand_Nfit))^2)     
tss <- sum((log10(fieSand$NO_N2O) - mean(log10(fieSand$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((fieSand$NO_N2O - predict(Sand_Nfit))^2)     
tss <- sum((fieSand$NO_N2O - mean(fieSand$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Sand_Nfit))
adjuR2<-1-(1-0.175) * (363-1)/(363-3-1) 




#################################Silt
fieSilt<-field[,c(11, 19)] %>% na.omit()

#quadratic model
Silt_Nlm<-lm(NO_N2O ~ Silt + I(Silt^2), fieSilt) 

Silt_Nfit<-nls(NO_N2O ~ a*Silt^2 + b*Silt +c, fieSilt,
               start = list(a=0.0007901578, b=-0.1095585842, c=4.4487834196))

#log quadratic model
Silt_Nlm<-lm(log10(NO_N2O) ~ Silt + I(Silt^2), fieSilt) 

Silt_Nfit<-nls(log10(NO_N2O) ~ a*Silt^2 + b*Silt +c, fieSilt,
               start = list(a=0.0003135712, b=-0.0328465131, c=0.3821661758))


#exponential model
Silt_Nlm<-lm(log(NO_N2O) ~ Silt, fieSilt)

Silt_Nfit<-nls(NO_N2O ~ a*exp(b*Silt), fieSilt,
               start = list(a=-0.40130519, b=0.9647976)) 

ggplot(fieSilt, aes(Silt, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Silt_Nfit)))+
  theme_bw()


ggplot(fieSilt, aes(Silt, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Silt_Nfit)))+
  theme_bw()


rss <- sum((log10(fieSilt$NO_N2O) - predict(Silt_Nfit))^2)     
tss <- sum((log10(fieSilt$NO_N2O) - mean(log10(fieSilt$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((fieSilt$NO_N2O - predict(Silt_Nfit))^2)     
tss <- sum((fieSilt$NO_N2O - mean(fieSilt$NO_N2O))^2)  
r_squared <- 1 - rss/tss 


length(coef(Silt_Nfit))
adjuR2<-1-(1-0.09) * (363-1)/(363-3-1) 




#################################clay
fieClay<-field[,c(12, 19)] %>% na.omit()
fieClay<-fieClay[fieClay$Clay<60,]
fieClay<-fieClay[fieClay$Clay>5,]

#quadratic model
Clay_Nlm<-lm(NO_N2O ~ Clay + I(Clay^2), fieClay) 

Clay_Nfit<-nls(NO_N2O ~ a*Clay^2 + b*Clay +c, fieClay,
               start = list(a=0.009764431, b=-0.577121716, c=8.360804102))

#log quadratic model
Clay_Nlm<-lm(log10(NO_N2O) ~ Clay + I(Clay^2), fieClay) 

Clay_Nfit<-nls(log10(NO_N2O) ~ a*Clay^2 + b*Clay +c, fieClay,
               start = list(a= 0.0003401117, b=-0.0299356016, c=0.1641517686))

#exponential model
Clay_Nlm<-lm(log(NO_N2O) ~ Clay , fieClay)

Clay_Nfit<-nls(NO_N2O ~ a*exp(b*Clay), fieClay,
               start = list(a=-2.19914178, b=0.03431964)) 


ggplot(fieClay, aes(Clay, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Clay_Nfit)))+
  theme_bw()

ggplot(fieClay, aes(Clay, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Clay_Nfit)))+
  theme_bw()

rss <- sum((log10(fieClay$NO_N2O) - predict(Clay_Nfit))^2)     
tss <- sum((log10(fieClay$NO_N2O) - mean(log10(fieClay$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((fieClay$NO_N2O - predict(Clay_Nfit))^2)     
tss <- sum((fieClay$NO_N2O - mean(fieClay$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Clay_Nfit))
adjuR2<-1-(1-0.0912) * (144-1)/(144-2-1) 




#################################BD
fieBD<-field[,c(13, 19)] %>% na.omit()

#quadratic model
BD_Nlm<-lm(NO_N2O ~ BK + I(BK^2), fieBD) 

BD_Nfit<-nls(NO_N2O ~ a*BK^2 + b*BK +c, fieBD,
             start = list(a=-7.593883, b=15.717054, c=-5.532355))

#log quadratic model
BD_Nlm<-lm(log10(NO_N2O) ~ BK + I(BK^2), fieBD) 

BD_Nfit<-nls(log10(NO_N2O) ~ a*BK^2 + b*BK +c, fieBD,
             start = list(a=-1.471763, b=3.207670, c=-1.971870))

#exponential model
BD_Nlm<-lm(log(NO_N2O) ~ BK, fieBD)

BD_Nfit<-nls(NO_N2O ~ a*exp(b*BK), fieBD,
             start = list(a=-1.8461158, b=0.4287772))

ggplot(fieBD, aes(BK, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(BD_Nfit)))+
  theme_bw()


ggplot(fieBD, aes(BK, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(BD_Nfit)))+
  theme_bw()


rss <- sum((log10(fieBD$NO_N2O) - predict(BD_Nfit))^2)     
tss <- sum((log10(fieBD$NO_N2O) - mean(log10(fieBD$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((fieBD$NO_N2O - predict(BD_Nfit))^2)     
tss <- sum((fieBD$NO_N2O - mean(fieBD$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(BD_Nfit))
adjuR2<-1-(1-0.034) * (136-1)/(136-3-1) 




#################################pH
fiepH<- field[,c(14, 19)] %>% na.omit()
fiepH$pH<-as.numeric(fiepH$pH)


#quadratic model
pH_Nlm<-lm(NO_N2O ~ pH + I(pH^2), fiepH) 

pH_Nfit<-nls(NO_N2O ~ a*pH^2 + b*pH +c, fiepH,
             start = list(a=0.2435126, b=-9.4206880, c=59.7386996))

#log quadratic model
pH_Nlm<-lm(log10(NO_N2O) ~ pH + I(pH^2), fiepH) 

pH_Nfit<-nls(log10(NO_N2O) ~ a*pH^2 + b*pH +c, fiepH,
             start = list(a=0.0242609, b=-0.4467412, c=1.5216953))

#exponential model
pH_Nlm<-lm(log(NO_N2O) ~ pH, fiepH)

pH_Nfit<-nls(NO_N2O ~ a*exp(b*pH), fiepH,
             start = list(a=0.001409134, b=0.01251)) 

ggplot(fiepH, aes(pH, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(pH_Nfit)))+
  theme_bw()


ggplot(fiepH, aes(pH, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(pH_Nfit)))+
  theme_bw()


rss <- sum((log10(fiepH$NO_N2O) - predict(pH_Nfit))^2)     
tss <- sum((log10(fiepH$NO_N2O) - mean(log10(fiepH$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((fiepH$NO_N2O - predict(pH_Nfit))^2)     
tss <- sum((fiepH$NO_N2O - mean(fiepH$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(pH_Nfit))
adjuR2<-1-(1-0.0499) * (152-1)/(152-3-1) 




#################################C/N ratio
fieCN<-field[,c(15, 19)] %>% na.omit()
fieCN<-fieCN[fieCN$CN_ratio<18,]

#quadratic model
CN_Nlm<-lm(NO_N2O ~ CN_ratio + I(CN_ratio^2), fieCN) 

CN_Nfit<-nls(NO_N2O ~ a*CN_ratio^2 + b*CN_ratio +c, fieCN,
             start = list(a=-0.008038706, b=0.673407194, c=-4.035751960))

#log quadratic model
CN_Nlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), fieCN) 

CN_Nfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + b*CN_ratio +c, fieCN,
             start = list(a=0.0006527631, b=-0.0898069321, c=0.6065998888))

#exponential model
CN_Nlm<-lm(log(NO_N2O) ~ CN_ratio , fieCN)

CN_Nfit<-nls(NO_N2O ~ a*exp(b*CN_ratio), fieCN,
             start = list(a=0.001409134, b=0.01251)) 

ggplot(fieCN, aes(CN_ratio, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(CN_Nfit)))+
  theme_bw()


ggplot(fieCN, aes(CN_ratio, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(CN_Nfit)))+
  theme_bw()


rss <- sum((log10(fieCN$NO_N2O) - predict(CN_Nfit))^2)     
tss <- sum((log10(fieCN$NO_N2O) - mean(log10(fieCN$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((fieCN$NO_N2O - predict(Sand_Nfit))^2)     
tss <- sum((fieCN$NO_N2O - mean(fieCN$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(CN_Nfit))
adjuR2<-1-(1-0.097) * (125-1)/(125-3-1) 




#################################AI
fieAI<-field[,c(17, 19)] %>% na.omit()

#quadratic model
AI_Nlm<-lm(NO_N2O ~ AI + I(AI^2), fieAI) 

AI_Nfit<-nls(NO_N2O ~ a*AI^2 + b*AI +c, fieAI,
             start = list(a=1.6484597, b=-0.8601838, c=4.2597532))

#log quadratic model
AI_Nlm<-lm(log10(NO_N2O) ~ AI + I(AI^2), fieAI) 

AI_Nfit<-nls(log10(NO_N2O) ~ a*AI^2 + b*AI +c, fieAI,
             start = list(a=-0.1044539, b=0.2439694, c=-0.4096706))

#exponential model
AI_Nlm<-lm(log(NO_N2O) ~ AI, fieAI)

AI_Nfit<-nls(NO_N2O ~ a*exp(b*AI), fieAI,
             start = list(a=0.001409134, b=0.01251)) 

ggplot(fieAI, aes(AI, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(AI_Nfit)))+
  theme_bw()


ggplot(fieAI, aes(AI, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(AI_Nfit)))+
  theme_bw()


rss <- sum((log10(fieAI$NO_N2O) - predict(AI_Nfit))^2)     
tss <- sum((log10(fieAI$NO_N2O) - mean(log10(fieAI$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((fieAI$NO_N2O - predict(AI_Nfit))^2)     
tss <- sum((fieAI$NO_N2O - mean(fieAI$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(AI_Nfit))
adjuR2<-1-(1-0.085) * (311-1)/(311-3-1) 



#################################T
fieT<-field[,c(20, 19)] %>% na.omit()

#quadratic model
T_Nlm<-lm(NO_N2O ~ soil_T + I(soil_T^2), fieT) 

T_Nfit<-nls(NO_N2O ~ a*soil_T^2 + b*soil_T +c, fieT,
            start = list(a=0.003152295, b=-0.335398985, c=7.831694078))

#log quadratic model
T_Nlm<-lm(log10(NO_N2O) ~ soil_T + I(soil_T^2), fieT) 

T_Nfit<-nls(log10(NO_N2O) ~ a*soil_T^2 + b*soil_T +c, fieT,
            start = list(a=0.0002860026, b=-0.0481456898, c=0.4479654142))


#exponential model
T_Nlm<-lm(log(NO_N2O) ~ soil_T , fieT)

T_Nfit<-nls(FN2O ~ a*exp(b*soil_T), fieT,
            start = list(a=0.001409134, b=0.01251)) 

ggplot(fieT, aes(soil_T, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(T_Nfit)))+
  theme_bw()


ggplot(fieT, aes(soil_T, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(T_Nfit)))+
  theme_bw()


rss <- sum((log10(fieT$NO_N2O) - predict(T_Nfit))^2)     
tss <- sum((log10(fieT$NO_N2O) - mean(log10(fieT$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((fieT$NO_N2O - predict(T_Nfit))^2)     
tss <- sum((fieT$NO_N2O - mean(fieT$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(T_Nfit))
adjuR2<-1-(1-0.13) * (101-1)/(101-3-1) 




#################################WFPS
fieWFPS<-field[,c(21, 19)] %>% na.omit()


#quadratic model
WFPS_Nlm<-lm(NO_N2O ~ WFPS + I(WFPS^2), fieWFPS) 

WFPS_Nfit<-nls(NO_N2O ~ a*WFPS^2 + b*WFPS +c, fieWFPS,
               start = list(a=-0.001750417, b=0.080305057, c=4.730792075))

#log quadratic model
WFPS_Nlm<-lm(log10(NO_N2O) ~ WFPS + I(WFPS^2), fieWFPS) 

WFPS_Nfit<-nls(log10(NO_N2O) ~ a*WFPS^2 + b*WFPS +c, fieWFPS,
               start = list(a=-0.00009621844, b=-0.00834686866, c=0.62779767840))

#exponential model
WFPS_Nlm<-lm(log(NO_N2O) ~ WFPS, fieWFPS)

WFPS_Nfit<-nls(NO_N2O ~ a*exp(b*WFPS), fieWFPS,
               start = list(a=0.001409134, b=0.01251)) 

ggplot(fieWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(WFPS_Nfit)))+
  theme_bw()


ggplot(fieWFPS, aes(WFPS, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(WFPS_Nfit)))+
  theme_bw()


rss <- sum((log10(fieWFPS$NO_N2O) - predict(WFPS_Nfit))^2)     
tss <- sum((log10(fieWFPS$NO_N2O) - mean(log10(fieWFPS$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((fieWFPS$NO_N2O - predict(WFPS_Nfit))^2)     
tss <- sum((fieWFPS$NO_N2O - mean(fieWFPS$NO_N2O))^2)  
r_squared <- 1 - rss/tss

length(coef(WFPS_Nfit))
adjuR2<-1-(1-0.19) * (140-1)/(140-3-1) 




##############################################################long
long<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data4/Mix_effect_To/Data_To.xlsx", sheet =5)

#################################Sand
longSand<-long[,c(10, 19)] %>% na.omit()

#quadratic model
Sand_Nlm<-lm(NO_N2O ~ Sand + I(Sand^2), longSand) 

Sand_Nfit<-nls(NO_N2O ~ a*Sand^2 + b*Sand +c, longSand,
               start = list(a=0.000962728, b=-0.023636111, c=0.626613766)) 

#log quadratic model
Sand_Nlm<-lm(log10(NO_N2O) ~ Sand + I(Sand^2), longSand) 

Sand_Nfit<-nls(log10(NO_N2O) ~ a*Sand^2 + b*Sand +c, longSand,
               start = list(a=0.0003311409, b=-0.0176893732, c=-0.2599525029))

#exponential model
Sand_Nlm<-lm(log(NO_N2O) ~ Sand , longSand)

Sand_Nfit<-nls(NO_N2O ~ a*exp(b*Sand), longSand,
               start = list(a=-2.29842081, b=0.01624952)) 

ggplot(longSand, aes(Sand, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Sand_Nfit)))+
  theme_bw()


ggplot(longSand, aes(Sand, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Sand_Nfit)))+
  theme_bw()


rss <- sum((log10(longSand$NO_N2O) - predict(Sand_Nfit))^2)     
tss <- sum((log10(longSand$NO_N2O) - mean(log10(longSand$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longSand$NO_N2O - predict(Sand_Nfit))^2)     
tss <- sum((longSand$NO_N2O - mean(longSand$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Sand_Nfit))
adjuR2<-1-(1-0.191) * (224-1)/(224-3-1) 





#################################Silt
longSilt<-long[,c(11, 19)] %>% na.omit()

#quadratic model
Silt_Nlm<-lm(NO_N2O ~ Silt + I(Silt^2), longSilt) 

Silt_Nfit<-nls(NO_N2O ~ a*Silt^2 + b*Silt +c, longSilt,
               start = list(a=0.0008123548, b=-0.1180834956, c=4.8036413713))

#log quadratic model
Silt_Nlm<-lm(log10(NO_N2O) ~ Silt + I(Silt^2), longSilt) 

Silt_Nfit<-nls(log10(NO_N2O) ~ a*Silt^2 + b*Silt +c, longSilt,
               start = list(a=0.00037227, b=-0.04226551, c=0.67399563))

#exponential model
Silt_Nlm<-lm(log(NO_N2O) ~ Silt, longSilt)

Silt_Nfit<-nls(NO_N2O ~ a*exp(b*Silt), longSilt,
               start = list(a=-0.40130519, b=0.9647976)) 

ggplot(longSilt, aes(Silt, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Silt_Nfit)))+
  theme_bw()


ggplot(longSilt, aes(Silt, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Silt_Nfit)))+
  theme_bw()


rss <- sum((log10(longSilt$NO_N2O) - predict(Silt_Nfit))^2)     
tss <- sum((log10(longSilt$NO_N2O) - mean(log10(longSilt$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longSilt$NO_N2O - predict(Silt_Nfit))^2)     
tss <- sum((longSilt$NO_N2O - mean(longSilt$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Silt_Nfit))
adjuR2<-1-(1-0.134) * (224-1)/(224-3-1) 






#################################clay
longClay<-long[,c(12, 19)] %>% na.omit()

#quadratic model
Clay_Nlm<-lm(NO_N2O ~ Clay + I(Clay^2), longClay) 

Clay_Nfit<-nls(NO_N2O ~ a*Clay^2 + b*Clay +c, longClay,
               start = list(a=0.004094006, b=-0.294035951, c=5.478380497))

#log quadratic model
Clay_Nlm<-lm(log10(NO_N2O) ~ Clay + I(Clay^2), longClay) 

Clay_Nfit<-nls(log10(NO_N2O) ~ a*Clay^2 + b*Clay +c, longClay,
               start = list(a=-0.0003047934, b=0.0041149352, c=-0.2097951908))

#exponential model
Clay_Nlm<-lm(log(NO_N2O) ~ Clay , longClay)

Clay_Nfit<-nls(NO_N2O ~ a*exp(b*Clay), longClay,
               start = list(a=-2.19914178, b=0.03431964)) 

ggplot(longClay, aes(Clay, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Clay_Nfit)))+
  theme_bw()


ggplot(longClay, aes(Clay, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Clay_Nfit)))+
  theme_bw()


rss <- sum((log10(longClay$NO_N2O) - predict(Clay_Nfit))^2)     
tss <- sum((log10(longClay$NO_N2O) - mean(log10(longClay$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longClay$NO_N2O - predict(Clay_Nfit))^2)     
tss <- sum((longClay$NO_N2O - mean(longClay$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Clay_Nfit))
adjuR2<-1-(1-0.038) * (255-1)/(255-3-1) 



#################################BD
longBD<-long[,c(13, 19)] %>% na.omit()

#quadratic model
BD_Nlm<-lm(NO_N2O ~ BK + I(BK^2), longBD) 

BD_Nfit<-nls(NO_N2O ~ a*BK^2 + b*BK +c, longBD,
             start = list(a=-8.024335, b=17.424682, c=-7.247871 ))

#log quadratic model
BD_Nlm<-lm(log10(NO_N2O) ~ BK + I(BK^2), longBD)

BD_Nfit<-nls(log10(NO_N2O) ~ a*BK^2 + b*BK +c, longBD,
             start = list(a=-2.887952, b=6.810390, c=-4.241431))

#exponential model
BD_Nlm<-lm(log(NO_N2O) ~ BK, longBD)

BD_Nfit<-nls(NO_N2O ~ a*exp(b*BK), longBD,
             start = list(a=-1.8461158, b=0.4287772)) 

ggplot(longBD, aes(BK, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(BD_Nfit)))+
  theme_bw()


ggplot(longBD, aes(BK, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(BD_Nfit)))+
  theme_bw()


rss <- sum((log10(longBD$NO_N2O) - predict(BD_Nfit))^2)     
tss <- sum((log10(longBD$NO_N2O) - mean(log10(longBD$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longBD$NO_N2O - predict(BD_Nfit))^2)     
tss <- sum((longBD$NO_N2O - mean(longBD$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(BD_Nfit))
adjuR2<-1-(1-0.071) * (215-1)/(215-3-1) 




#################################pH
longpH<- long[,c(14, 19)] %>% na.omit()
longpH$pH<- as.numeric(longpH$pH)

#quadratic model
pH_Nlm<-lm(NO_N2O ~ pH + I(pH^2), longpH) 

pH_Nfit<-nls(NO_N2O ~ a*pH^2 + b*pH +c, longpH,
             start = list(a=0.5346589, b=-7.4618059, c=26.7346401))

#log quadratic model
pH_Nlm<-lm(log10(NO_N2O) ~ pH + I(pH^2), longpH) 

pH_Nfit<-nls(log10(NO_N2O) ~ a*pH^2 + b*pH +c, longpH,
             start = list(a=0.04058485, b=-0.59726889, c=1.76988343))

#exponential model
pH_Nlm<-lm(log(NO_N2O) ~ pH, longpH)

pH_Nfit<-nls(NO_N2O ~ a*exp(b*pH), longpH,
             start = list(a=0.001409134, b=0.01251))

ggplot(longpH, aes(pH, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(pH_Nfit)))+
  theme_bw()


ggplot(longpH, aes(pH, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(pH_Nfit)))+
  theme_bw()


rss <- sum((log10(longpH$NO_N2O) - predict(pH_Nfit))^2)     
tss <- sum((log10(longpH$NO_N2O) - mean(log10(longpH$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longpH$NO_N2O - predict(pH_Nfit))^2)     
tss <- sum((longpH$NO_N2O - mean(longpH$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(pH_Nfit))
adjuR2<-1-(1-0.062) * (178-1)/(178-3-1) 



#################################C/N ratio
longCN<-long[,c(15, 19)] %>% na.omit()
longCN<-longCN[longCN$CN_ratio<23,]

#quadratic model
CN_Nlm<-lm(NO_N2O ~ CN_ratio + I(CN_ratio^2), longCN) 

CN_Nfit<-nls(NO_N2O ~ a*CN_ratio^2 + b*CN_ratio +c, longCN,
             start = list(a=-0.005845581, b=0.349255170, c=-0.953380595))

#log quadratic model
CN_Nlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), longCN) 

CN_Nfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + b*CN_ratio +c, longCN,
             start = list(a=0.01035147, b=-0.34645295, c=2.28463858))

#exponential model
CN_Nlm<-lm(log(NO_N2O) ~ CN_ratio , longCN)

CN_Nfit<-nls(NO_N2O ~ a*exp(b*CN_ratio), longCN,
             start = list(a=0.001409134, b=0.01251)) 

ggplot(longCN, aes(CN_ratio, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(CN_Nfit)))+
  theme_bw()


ggplot(longCN, aes(CN_ratio, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(CN_Nfit)))+
  theme_bw()


rss <- sum((log10(longCN$NO_N2O) - predict(CN_Nfit))^2)     
tss <- sum((log10(longCN$NO_N2O) - mean(log10(longCN$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longCN$NO_N2O - predict(Sand_Nfit))^2)     
tss <- sum((longCN$NO_N2O - mean(longCN$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(CN_Nfit))
adjuR2<-1-(1-0.1) * (117-1)/(117-3-1) 




#################################AI
longAI<-long[,c(17, 19)] %>% na.omit()

#quadratic model
AI_Nlm<-lm(NO_N2O ~ AI + I(AI^2), longAI) 

AI_Nfit<-nls(NO_N2O ~ a*AI^2 + b*AI +c, longAI,
             start = list(a=5.143694, b=-9.070245, c=4.850261))

#log quadratic model
AI_Nlm<-lm(log10(NO_N2O) ~ AI + I(AI^2), longAI) 

AI_Nfit<-nls(log10(NO_N2O) ~ a*AI^2 + b*AI +c, longAI,
             start = list(a=-0.05006804, b=0.01793913, c=-0.27470259))

#exponential model
AI_Nlm<-lm(log(NO_N2O) ~ AI, longAI)

AI_Nfit<-nls(NO_N2O ~ a*exp(b*AI), longAI,
             start = list(a=0.001409134, b=0.01251)) 

ggplot(longAI, aes(AI, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(AI_Nfit)))+
  theme_bw()


ggplot(longAI, aes(AI, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(AI_Nfit)))+
  theme_bw()


rss <- sum((log10(longAI$NO_N2O) - predict(AI_Nfit))^2)     
tss <- sum((log10(longAI$NO_N2O) - mean(log10(longAI$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longAI$NO_N2O - predict(AI_Nfit))^2)     
tss <- sum((longAI$NO_N2O - mean(longAI$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(AI_Nfit))
adjuR2<-1-(1-0.0177) * (427-1)/(427-3-1) 




#################################T
longT<-long[,c(20, 19)] %>% na.omit()
longT<-longT[longT$soil_T<20,]

#quadratic model
T_Nlm<-lm(NO_N2O ~ soil_T + I(soil_T^2), longT) 

T_Nfit<-nls(NO_N2O ~ a*soil_T^2 + b*soil_T +c, longT,
            start = list(a=-0.03253658, b=0.85032877, c=0.72307459))

#log quadratic model
T_Nlm<-lm(log10(NO_N2O) ~ soil_T + I(soil_T^2), longT) 

T_Nfit<-nls(log10(NO_N2O) ~ a*soil_T^2 + b*soil_T +c, longT,
            start = list(a=-0.02069609, b=0.55709500, c=-3.10473296))

#exponential model
T_Nlm<-lm(log(NO_N2O) ~ soil_T , longT)

T_Nfit<-nls(FN2O ~ a*exp(b*soil_T), longT,
            start = list(a=0.001409134, b=0.01251)) 


ggplot(longT, aes(soil_T, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(T_Nfit)))+
  theme_bw()


ggplot(longT, aes(soil_T, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(T_Nfit)))+
  theme_bw()


rss <- sum((log10(longT$NO_N2O) - predict(T_Nfit))^2)     
tss <- sum((log10(longT$NO_N2O) - mean(log10(longT$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longT$NO_N2O - predict(T_Nfit))^2)     
tss <- sum((longT$NO_N2O - mean(longT$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(T_Nfit))
adjuR2<-1-(1-0.2357) * (39-1)/(39-3-1) 




#################################WFPS
longWFPS<-long[,c(21, 19)] %>% na.omit()


#quadratic model
WFPS_Nlm<-lm(NO_N2O ~ WFPS + I(WFPS^2), longWFPS) 

WFPS_Nfit<-nls(NO_N2O ~ a*WFPS^2 + b*WFPS +c, longWFPS,
               start = list(a=-0.001741475, b=0.108942747, c=3.605808455))

#log quadratic model
WFPS_Nlm<-lm(log10(NO_N2O) ~ WFPS + I(WFPS^2), longWFPS) 

WFPS_Nfit<-nls(log10(NO_N2O) ~ a*WFPS^2 + b*WFPS +c, longWFPS,
               start = list(a=3.391365e-05, b=-1.369279e-02, c=6.323784e-01))

#exponential model
WFPS_Nlm<-lm(log(NO_N2O) ~ WFPS, longWFPS)

WFPS_Nfit<-nls(NO_N2O ~ a*exp(b*WFPS), longWFPS,
               start = list(a=0.001409134, b=0.01251)) 

ggplot(longWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(WFPS_Nfit)))+
  theme_bw()


ggplot(longWFPS, aes(WFPS, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(WFPS_Nfit)))+
  theme_bw()


rss <- sum((log10(longWFPS$NO_N2O) - predict(WFPS_Nfit))^2)     
tss <- sum((log10(longWFPS$NO_N2O) - mean(log10(longWFPS$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((longWFPS$NO_N2O - predict(WFPS_Nfit))^2)     
tss <- sum((longWFPS$NO_N2O - mean(longWFPS$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(WFPS_Nfit))
adjuR2<-1-(1-0.07) * (84-1)/(84-3-1)




##############################################################short
short<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data4/Mix_effect_To/Data_To.xlsx", sheet =6)

#################################Sand
shortSand<-short[,c(10, 19)] %>% na.omit()

#quadratic model
Sand_Nlm<-lm(NO_N2O ~ Sand + I(Sand^2), shortSand) 

Sand_Nfit<-nls(NO_N2O ~ a*Sand^2 + b*Sand +c, shortSand,
               start = list(a=-0.002314, b=0.248980, c=-0.412379)) 

#log quadratic model
Sand_Nlm<-lm(log10(NO_N2O) ~ Sand + I(Sand^2), shortSand) 

Sand_Nfit<-nls(log10(NO_N2O) ~ a*Sand^2 + b*Sand +c, shortSand,
               start = list(a=0.0001847677, b=-0.0129520615, c=-0.3772839316))

#exponential model
Sand_Nlm<-lm(log(NO_N2O) ~ Sand , shortSand)

Sand_Nfit<-nls(NO_N2O ~ a*exp(b*Sand), shortSand,
               start = list(a=-2.29842081, b=0.01624952)) 

ggplot(shortSand, aes(Sand, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Sand_Nfit)))+
  theme_bw()


ggplot(shortSand, aes(Sand, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Sand_Nfit)))+
  theme_bw()


rss <- sum((log10(shortSand$NO_N2O) - predict(Sand_Nfit))^2)     
tss <- sum((log10(shortSand$NO_N2O) - mean(log10(shortSand$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((shortSand$NO_N2O - predict(Sand_Nfit))^2)     
tss <- sum((shortSand$NO_N2O - mean(shortSand$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Sand_Nfit))
adjuR2<-1-(1-0.034) * (275-1)/(275-3-1) 



#################################Silt
shortSilt<-short[,c(11, 19)] %>% na.omit()

#quadratic model
Silt_Nlm<-lm(NO_N2O ~ Silt + I(Silt^2), shortSilt) 

Silt_Nfit<-nls(NO_N2O ~ a*Silt^2 + b*Silt +c, shortSilt,
               start = list(a=0.001381958, b=-0.232898728, c=9.788788753))

#log quadratic model
Silt_Nlm<-lm(log10(NO_N2O) ~ Silt + I(Silt^2), shortSilt) 

Silt_Nfit<-nls(log10(NO_N2O) ~ a*Silt^2 + b*Silt +c, shortSilt,
               start = list(a=0.0002660008, b=-0.0323641214, c=0.1675181747))

#exponential model
Silt_Nlm<-lm(log(NO_N2O) ~ Silt, shortSilt)

Silt_Nfit<-nls(NO_N2O ~ a*exp(b*Silt), shortSilt,
               start = list(a=-0.40130519, b=0.9647976)) 


ggplot(shortSilt, aes(Silt, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Silt_Nfit)))+
  theme_bw()


ggplot(shortSilt, aes(Silt, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Silt_Nfit)))+
  theme_bw()


rss <- sum((log10(shortSilt$NO_N2O) - predict(Silt_Nfit))^2)     
tss <- sum((log10(shortSilt$NO_N2O) - mean(log10(shortSilt$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((shortSilt$NO_N2O - predict(Silt_Nfit))^2)     
tss <- sum((shortSilt$NO_N2O - mean(shortSilt$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(Silt_Nfit))
adjuR2<-1-(1-0.062) * (275-1)/(275-3-1) 





#################################clay
shortClay<-short[,c(12, 19)] %>% na.omit()

#quadratic model
Clay_Nlm<-lm(NO_N2O ~ Clay + I(Clay^2), shortClay) 

Clay_Nfit<-nls(NO_N2O ~ a*Clay^2 + b*Clay +c, shortClay,
               start = list(a=-0.004854312, b=0.406551525, c=-0.897367020))

#log quadratic model
Clay_Nlm<-lm(log10(NO_N2O) ~ Clay + I(Clay^2), shortClay) 

Clay_Nfit<-nls(log10(NO_N2O) ~ a*Clay^2 + b*Clay +c, shortClay,
               start = list(a=-0.0002892257, b=0.0250130486, c=-0.7838978815))

#exponential model
Clay_Nlm<-lm(log(NO_N2O) ~ Clay , shortClay)

Clay_Nfit<-nls(NO_N2O ~ a*exp(b*Clay), shortClay,
               start = list(a=-2.19914178, b=0.03431964)) 

ggplot(shortClay, aes(Clay, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(Clay_Nfit)))+
  theme_bw()


ggplot(shortClay, aes(Clay, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(Clay_Nfit)))+
  theme_bw()


rss <- sum((log10(shortClay$NO_N2O) - predict(Clay_Nfit))^2)     
tss <- sum((log10(shortClay$NO_N2O) - mean(log10(shortClay$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((shortClay$NO_N2O - predict(Clay_Nfit))^2)     
tss <- sum((shortClay$NO_N2O - mean(shortClay$NO_N2O))^2)  
r_squared <- 1 - rss/tss 


length(coef(Clay_Nfit))
adjuR2<-1-(1-0.0199) * (283-1)/(283-2-1) 




#################################BD
shortBD<-short[,c(13, 19)] %>% na.omit()

#quadratic model
BD_Nlm<-lm(NO_N2O ~ BK + I(BK^2), shortBD) 

BD_Nfit<-nls(NO_N2O ~ a*BK^2 + b*BK +c, shortBD,
             start = list(a=-10.500244, b=19.613363, c=-2.999968))

#log quadratic model
BD_Nlm<-lm(log10(NO_N2O) ~ BK + I(BK^2), shortBD) 

BD_Nfit<-nls(log10(NO_N2O) ~ a*BK^2 + b*BK +c, shortBD,
             start = list(a=0.2396198, b=-0.3891149, c=-0.3673269))

#exponential model
BD_Nlm<-lm(log(NO_N2O) ~ BK, shortBD)

BD_Nfit<-nls(NO_N2O ~ a*exp(b*BK), shortBD,
             start = list(a=-1.8461158, b=0.4287772)) 

ggplot(shortBD, aes(BK, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(BD_Nfit)))+
  theme_bw()


ggplot(shortBD, aes(BK, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(BD_Nfit)))+
  theme_bw()


rss <- sum((log10(shortBD$NO_N2O) - predict(BD_Nfit))^2)     
tss <- sum((log10(shortBD$NO_N2O) - mean(log10(shortBD$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 


rss <- sum((shortBD$NO_N2O - predict(BD_Nfit))^2)     
tss <- sum((shortBD$NO_N2O - mean(shortBD$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(BD_Nfit))
adjuR2<-1-(1-0.0017) * (301-1)/(301-3-1) 




#################################pH
shortpH<- short[,c(14, 19)] %>% na.omit()
shortpH<-shortpH[shortpH$pH<9,]

#quadratic model
pH_Nlm<-lm(NO_N2O ~ pH + I(pH^2), shortpH) 

pH_Nfit<-nls(NO_N2O ~ a*pH^2 + b*pH +c, shortpH,
             start = list(a=-1.367620, b= 12.010273, c=-5.615608))


#log quadratic model
pH_Nlm<-lm(log10(NO_N2O) ~ pH + I(pH^2), shortpH) 

pH_Nfit<-nls(log10(NO_N2O) ~ a*pH^2 + b*pH +c, shortpH,
             start = list(a=-0.07154856, b=0.90886585, c=-3.08760121))



#exponential model
pH_Nlm<-lm(log(NO_N2O) ~ pH, shortpH)

pH_Nfit<-nls(NO_N2O ~ a*exp(b*pH), shortpH,
             start = list(a=0.001409134, b=0.01251)) 


ggplot(shortpH, aes(pH, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(pH_Nfit)))+
  theme_bw()


ggplot(shortpH, aes(pH, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(pH_Nfit)))+
  theme_bw()


rss <- sum((log10(shortpH$NO_N2O) - predict(pH_Nfit))^2)     
tss <- sum((log10(shortpH$NO_N2O) - mean(log10(shortpH$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((shortpH$NO_N2O - predict(pH_Nfit))^2)     
tss <- sum((shortpH$NO_N2O - mean(shortpH$NO_N2O))^2)  
r_squared <- 1 - rss/tss 


length(coef(pH_Nfit))
adjuR2<-1-(1-0.0169) * (271-1)/(271-3-1) 



#################################C/N ratio
shortCN<-short[,c(15, 19)] %>% na.omit()
shortCN<- shortCN[shortCN$CN_ratio<40,]

#quadratic model
CN_Nlm<-lm(NO_N2O ~ CN_ratio + I(CN_ratio^2), shortCN) 

CN_Nfit<-nls(NO_N2O ~ a*CN_ratio^2 + b*CN_ratio +c, shortCN,
             start = list(a=-0.001229119, b=-0.023376041, c=6.307308527))

#log quadratic model
CN_Nlm<-lm(log10(NO_N2O) ~ CN_ratio + I(CN_ratio^2), shortCN) 

CN_Nfit<-nls(log10(NO_N2O) ~ a*CN_ratio^2 + b*CN_ratio +c, shortCN,
             start = list(a=-0.005442328, b=0.124488844 , c=-0.950677942))


#exponential model
CN_Nlm<-lm(log(NO_N2O) ~ CN_ratio , shortCN)

CN_Nfit<-nls(NO_N2O ~ a*exp(b*CN_ratio), shortCN,
             start = list(a=0.001409134, b=0.01251))

ggplot(shortCN, aes(CN_ratio, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(CN_Nfit)))+
  theme_bw()


ggplot(shortCN, aes(CN_ratio, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(CN_Nfit)))+
  theme_bw()


rss <- sum((log10(shortCN$NO_N2O) - predict(CN_Nfit))^2)     
tss <- sum((log10(shortCN$NO_N2O) - mean(log10(shortCN$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((shortCN$NO_N2O - predict(Sand_Nfit))^2)     
tss <- sum((shortCN$NO_N2O - mean(shortCN$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(CN_Nfit))
adjuR2<-1-(1-0.28) * (180-1)/(180-3-1) 




#################################AI
shortAI<-short[,c(17, 19)] %>% na.omit()


#quadratic model
AI_Nlm<-lm(NO_N2O ~ AI + I(AI^2), shortAI) 

AI_Nfit<-nls(NO_N2O ~ a*AI^2 + b*AI +c, shortAI,
             start = list(a=-3.3321197, b=11.9830548, c=0.9969499))

#log quadratic model
AI_Nlm<-lm(log10(NO_N2O) ~ AI + I(AI^2), shortAI) 

AI_Nfit<-nls(log10(NO_N2O) ~ a*AI^2 + b*AI +c, shortAI,
             start = list(a=-0.2503114, b=0.6941074, c=-0.7793486))

#exponential model
AI_Nlm<-lm(log(NO_N2O) ~ AI, shortAI)

AI_Nfit<-nls(NO_N2O ~ a*exp(b*AI), shortAI,
             start = list(a=0.001409134, b=0.01251))


ggplot(shortAI, aes(AI, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(AI_Nfit)))+
  theme_bw()


ggplot(shortAI, aes(AI, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(AI_Nfit)))+
  theme_bw()


rss <- sum((log10(shortAI$NO_N2O) - predict(AI_Nfit))^2)     
tss <- sum((log10(shortAI$NO_N2O) - mean(log10(shortAI$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((shortAI$NO_N2O - predict(AI_Nfit))^2)     
tss <- sum((shortAI$NO_N2O - mean(shortAI$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(AI_Nfit))
adjuR2<-1-(1-0.0585) * (625-1)/(625-3-1) 




#################################T
shortT<-short[,c(20, 19)] %>% na.omit()

#quadratic model
T_Nlm<-lm(NO_N2O ~ soil_T + I(soil_T^2), shortT) 

T_Nfit<-nls(NO_N2O ~ a*soil_T^2 + b*soil_T +c, shortT,
            start = list(a=-0.002288169, b=-0.056776095, c=5.971550010))

#log quadratic model
T_Nlm<-lm(log10(NO_N2O) ~ soil_T + I(soil_T^2), shortT) 

T_Nfit<-nls(log10(NO_N2O) ~ a*soil_T^2 + b*soil_T +c, shortT,
            start = list(a=0.0002694226, b=-0.0230152154, c=0.0151502671))

#exponential model
T_Nlm<-lm(log(NO_N2O) ~ soil_T , shortT)

T_Nfit<-nls(FN2O ~ a*exp(b*soil_T), shortT,
            start = list(a=0.001409134, b=0.01251)) 

ggplot(shortT, aes(soil_T, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(T_Nfit)))+
  theme_bw()


ggplot(shortT, aes(soil_T, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(T_Nfit)))+
  theme_bw()


rss <- sum((log10(shortT$NO_N2O) - predict(T_Nfit))^2)     
tss <- sum((log10(shortT$NO_N2O) - mean(log10(shortT$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((shortT$NO_N2O - predict(T_Nfit))^2)     
tss <- sum((shortT$NO_N2O - mean(shortT$NO_N2O))^2)  
r_squared <- 1 - rss/tss 

length(coef(T_Nfit))
adjuR2<-1-(1-0.0231) * (92-1)/(92-3-1)




#################################WFPS
shortWFPS<-short[,c(21, 19)] %>% na.omit()

#quadratic model
WFPS_Nlm<-lm(NO_N2O ~ WFPS + I(WFPS^2), shortWFPS) 

WFPS_Nfit<-nls(NO_N2O ~ a*WFPS^2 + b*WFPS +c, shortWFPS,
               start = list(a=0.0007896196, b=-0.1962833579, c=11.4110640716))

#log quadratic model
WFPS_Nlm<-lm(log10(NO_N2O) ~ WFPS + I(WFPS^2), shortWFPS) 

WFPS_Nfit<-nls(log10(NO_N2O) ~ a*WFPS^2 + b*WFPS +c, shortWFPS,
               start = list(a=-2.381994e-05, b=-1.295954e-02, c=1.590317e-01))

#exponential model
WFPS_Nlm<-lm(log(NO_N2O) ~ WFPS, shortWFPS)

WFPS_Nfit<-nls(NO_N2O ~ a*exp(b*WFPS), shortWFPS,
               start = list(a=0.001409134, b=0.01251)) 

ggplot(shortWFPS, aes(WFPS, log10(NO_N2O))) +
  geom_point() +
  geom_line(aes(y=predict(WFPS_Nfit)))+
  theme_bw()


ggplot(shortWFPS, aes(WFPS, NO_N2O)) +
  geom_point() +
  geom_line(aes(y=predict(WFPS_Nfit)))+
  theme_bw()


rss <- sum((log10(shortWFPS$NO_N2O) - predict(WFPS_Nfit))^2)     
tss <- sum((log10(shortWFPS$NO_N2O) - mean(log10(shortWFPS$NO_N2O)))^2)  
r_squared <- 1 - rss/tss 

rss <- sum((shortWFPS$NO_N2O - predict(WFPS_Nfit))^2)     
tss <- sum((shortWFPS$NO_N2O - mean(shortWFPS$NO_N2O))^2)  
r_squared <- 1 - rss/tss


length(coef(WFPS_Nfit))
adjuR2<-1-(1-0.163) * (223-1)/(223-3-1) 






###################################################################DAG
NOxtotal<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data1/NOx_nor.xlsx", sheet = 1)


NOxtotal$N_amouts<-as.numeric(NOxtotal$N_amounts)
NOxtotal$Sand<-as.numeric(NOxtotal$Sand)
NOxtotal$Silt<-as.numeric(NOxtotal$Silt)
NOxtotal$Clay<-as.numeric(NOxtotal$Clay)
NOxtotal$BK<-as.numeric(NOxtotal$BK)
NOxtotal$pH<-as.numeric(NOxtotal$pH)
NOxtotal$CN_ratio<-as.numeric(NOxtotal$CN_ratio)
NOxtotal$AI<-as.numeric(NOxtotal$AI)
NOxtotal$NO_N2O<-as.numeric(NOxtotal$NO_N2O)
NOxtotal$soil_T<-as.numeric(NOxtotal$soil_T)
NOxtotal$WFPS<-as.numeric(NOxtotal$WFPS)

NOxtotal$Continent<-as.factor(NOxtotal$Continent)
NOxtotal$Land_cover<-as.factor(NOxtotal$Land_cover)
NOxtotal$Soil_texture<-as.factor(NOxtotal$Soil_texture)
NOxtotal$Koppen<-as.factor(NOxtotal$Koppen)
NOxtotal$AI_types<-as.factor(NOxtotal$AI_types)



dag <- dagitty("
dag {
    
    NO_N2O <- Continent
    NO_N2O <- Land_cover
    NO_N2O <- N_amounts
    NO_N2O <- Soil_texture
    NO_N2O <- Sand
    NO_N2O <- Silt
    NO_N2O <- Clay
    NO_N2O <- BK
    NO_N2O <- pH
    NO_N2O <- CN_ratio
    NO_N2O <- Koppen
    NO_N2O <- AI
    NO_N2O <- AI_types
    NO_N2O <- soil_T
    NO_N2O <- WFPS
    
    
    Land_cover<- Continent
    Land_cover<-Soil_texture
    Land_cover<-Sand
    Land_cover<-Silt
    Land_cover<-Clay
    Land_cover<-BK
    Land_cover<-pH
    Land_cover<-CN_ratio
    Land_cover<-AI
    Land_cover<-Koppen
    
    N_amounts<- Continent
    N_amounts<-Land_cover
    N_amounts<-CN_ratio
    N_amounts<-Koppen
    N_amounts<-AI
    
    Soil_texture<-Land_cover
    Soil_texture<-Continent
    
    BK<-Continent
    BK<-Land_cover
    BK<-Soil_texture
    BK<-Koppen
    BK<-AI
    BK<-WFPS
    
    pH<-Continent
    pH<-Land_cover
    pH<-N_amounts
    pH<-Soil_texture
    pH<-CN_ratio
    pH<-Koppen
    pH<-AI
    
    CN_ratio<-Continent
    CN_ratio<-Land_cover
    CN_ratio<-N_amounts
    CN_ratio<-Soil_texture
    CN_ratio<-Koppen
    CN_ratio<-AI
    
    Koppen<-Continent
    AI<-Continent
    
    soil_T<-AI
    soil_T<-Koppen
    soil_T<-Land_cover
    soil_T<-Soil_texture
    soil_T<-Continent
    
    WFPS<-AI
    WFPS<-Koppen
    WFPS<-Land_cover
    WFPS<-Soil_texture
    WFPS<-Continent

}
")


##################################plot DAG
ggdag(dag, layout="circle", 
      text_size = 5, text= T, text_col = "black",node = F)+
  geom_dag_label(aes(color = name == "Continent"), size = 5) +
  scale_color_manual(values = c("TRUE" = "red"), guide = "none") +
  theme_dag()+
  theme(plot.margin = unit(c(0,0,0,0), "pt"))


adjustmentSets(dag, exposure = "N_amounts", outcome = "NO_N2O")

ggdag_adjustment_set(dag, exposure = "Continent", outcome = "NO_N2O",
                     node_size = 8, text_size = 2,
                     text_col = "black", shadow = F) +
  theme_dag()+
  theme(legend.position = "none")




## NO/N2O from nit
NOnit<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 2)

NOnit$Sand<-as.numeric(NOnit$Sand)
NOnit$Silt<-as.numeric(NOnit$Silt)
NOnit$Clay<-as.numeric(NOnit$Clay)
NOnit$BK<-as.numeric(NOnit$BK)
NOnit$pH<-as.numeric(NOnit$pH)
NOnit$CN_ratio<-as.numeric(NOnit$CN_ratio)
NOnit$AI<-as.numeric(NOnit$AI)
NOnit$NO_N2O<-as.numeric(NOnit$NO_N2O)

NOnit$Continent<-as.factor(NOnit$Continent)
NOnit$Land_cover<-as.factor(NOnit$Land_cover)
NOnit$Soil_texture<-as.factor(NOnit$Soil_texture)
NOnit$Koppen<-as.factor(NOnit$Koppen)

dag <- dagitty("
dag {
    
    NO_N2O <- Continent
    NO_N2O <- Land_cover
    NO_N2O <- Soil_texture
    NO_N2O <- Sand
    NO_N2O <- Silt
    NO_N2O <- Clay
    NO_N2O <- BK
    NO_N2O <- pH
    NO_N2O <- CN_ratio
    NO_N2O <- Koppen
    NO_N2O <- AI
    
    Land_cover<- Continent
    Land_cover<-Soil_texture
    Land_cover<-Sand
    Land_cover<-Silt
    Land_cover<-Clay
    Land_cover<-BK
    Land_cover<-pH
    Land_cover<-CN_ratio
    Land_cover<-AI
    Land_cover<-Koppen
    
    Soil_texture<-Land_cover
    Soil_texture<-Continent
    
    BK<-Continent
    BK<-Land_cover
    BK<-Soil_texture
    BK<-Koppen
    BK<-AI
    
    pH<-Continent
    pH<-Land_cover
    pH<-Soil_texture
    pH<-CN_ratio
    pH<-Koppen
    pH<-AI
    
    CN_ratio<-Continent
    CN_ratio<-Land_cover
    CN_ratio<-Soil_texture
    CN_ratio<-Koppen
    CN_ratio<-AI
    
    Koppen<-Continent
    AI<-Continent

}
")

##################################plot DAG 
ggdag(dag, layout="circle", 
      text_size = 5, text= T, text_col = "black",node = F)+
  theme_dag()+
  theme(plot.margin = unit(c(0,0,0,0), "pt"))

adjustmentSets(dag, exposure = "Sand", outcome = "NO_N2O")

ggdag_adjustment_set(dag, exposure = "Continent", outcome = "NO_N2O",
                     node_size = 8, text_size = 2,
                     text_col = "black", shadow = F) +
  theme_dag()+
  theme(legend.position = "none")




#########################################NO from denit
NOdenit<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data2/NOx_3.xlsx", sheet = 4)

NOdenit$Sand<-as.numeric(NOdenit$Sand)
NOdenit$Silt<-as.numeric(NOdenit$Silt)
NOdenit$Clay<-as.numeric(NOdenit$Clay)
NOdenit$BK<-as.numeric(NOdenit$BK)
NOdenit$pH<-as.numeric(NOdenit$pH)
NOdenit$CN_ratio<-as.numeric(NOdenit$CN_ratio)
NOdenit$AI<-as.numeric(NOdenit$AI)
NOdenit$NO_N2O<-as.numeric(NOdenit$NO_N2O)
NOdenit$WFPS<-as.numeric(NOdenit$WFPS)

NOdenit$Continent<-as.factor(NOdenit$Continent)
NOdenit$Land_cover<-as.factor(NOdenit$Land_cover)
NOdenit$Soil_texture<-as.factor(NOdenit$Soil_texture)
NOdenit$Koppen<-as.factor(NOdenit$Koppen)

dag <- dagitty("
dag {
    
    NO_N2O <- Continent
    NO_N2O <- Land_cover
    NO_N2O <- Soil_texture
    NO_N2O <- Sand
    NO_N2O <- Silt
    NO_N2O <- Clay
    NO_N2O <- BK
    NO_N2O <- pH
    NO_N2O <- CN_ratio
    NO_N2O <- Koppen
    NO_N2O <- AI
    NO_N2O <- WFPS
    
    Land_cover<- Continent
    Land_cover<-Soil_texture
    Land_cover<-Sand
    Land_cover<-Silt
    Land_cover<-Clay
    Land_cover<-BK
    Land_cover<-pH
    Land_cover<-CN_ratio
    Land_cover<-AI
    Land_cover<-Koppen
    Land_cover<-WFPS
    
    Soil_texture<-Land_cover
    Soil_texture<-Continent
    
    BK<-Continent
    BK<-Land_cover
    BK<-Soil_texture
    BK<-Koppen
    BK<-AI
    
    pH<-Continent
    pH<-Land_cover
    pH<-Soil_texture
    pH<-CN_ratio
    pH<-Koppen
    pH<-AI
    
    CN_ratio<-Continent
    CN_ratio<-Land_cover
    CN_ratio<-Soil_texture
    CN_ratio<-Koppen
    CN_ratio<-AI
    
    Koppen<-Continent
    AI<-Continent
    
    WFPS<-Continent
    WFPS<-Land_cover
    WFPS<-Soil_texture
    WFPS<-Koppen
    WFPS<-AI

}
")


##################################plot DAG 
ggdag(dag, layout="circle", 
      text_size = 5, text= T, text_col = "black",node = F)+
  theme_dag()+
  theme(plot.margin = unit(c(0,0,0,0), "pt"))

adjustmentSets(dag, exposure = "Sand", outcome = "NO_N2O")

ggdag_adjustment_set(dag, exposure = "Continent", outcome = "NO_N2O",
                     node_size = 8, text_size = 2,
                     text_col = "black", shadow = F) +
  theme_dag()+
  theme(legend.position = "none")




###########################################################mixed effect
all<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data4/Mix_effect_To/Data_To.xlsx", sheet =2)
all<-all[, c(3,4,6:8, 10:22)]

all$Sand<-as.numeric(all$Sand)
all$Silt<- as.numeric(all$Silt)
all$Clay<- as.numeric(all$Clay)
all$BK<- as.numeric(all$BK)
all$pH<- as.numeric(all$pH)
all$CN_ratio<- as.numeric(all$CN_ratio)
all$AI<- as.numeric(all$AI)
all$NO_N2O<- as.numeric(all$NO_N2O)
all$soil_T<- as.numeric(all$soil_T)
all$WFPS<- as.numeric(all$WFPS)


##missing values generation
all <- all %>%filter(!if_any(c(Experiment, Duration, Continent, Land_cover,
                               Soil_texture, Koppen),is.na))

sort(colSums(is.na(all)), decreasing = TRUE)

Forimpute1<- all[, c(7:12, 14, 16:18)]

vis_miss(Forimpute1)+
  theme(axis.text.x = element_text(margin = margin(t = 2)),
        axis.title.x = element_text(margin = margin(t = 2)),
        plot.margin = margin(50, 50, 50, 50))

gg_miss_var(Forimpute1, show_pct = TRUE) +
  labs(x = "Variables", y = "Proportion of Missing Values")


#for generation
Forimpute<- all[, c(7:12, 18)]

rfmethod<- Forimpute %>% as.data.frame()

rfdata<-complete(mice(rfmethod, method = "rf"))


###data for mixed effect analysis
rfdata$Experiment<- all$Experiment
rfdata$Duration<- all$Duration
rfdata$Continent<- all$Continent
rfdata$Land_cover<- all$Land_cover
rfdata$Soil_texture<- all$Soil_texture
rfdata$Koppen<- all$Koppen
rfdata$StudyID<- all$StudyID
rfdata$NO_N2O<- all$NO_N2O
rfdata$AI<- all$AI


m_full <- lmer(log10(NO_N2O) ~ Experiment + Duration + Land_cover + Soil_texture+
                 + log10(BK)+ log10(pH) + log10(CN_ratio) +Koppen + log10(AI)+  log10(WFPS)
               +(1 | StudyID), data = rfdata, REML = FALSE)

summary(m_full)
VarCorr(m_full)
performance::r2(m_full)
performance::icc(m_full)
check_collinearity(m_full)



############plot mixed effects results
est <- fixef(m_full)
ci <- confint(m_full, parm = "beta_", method = "Wald")
p_values <- summary(m_full)$coefficients[, "Pr(>|t|)"]

fixed_effects <- data.frame(Term = names(est), estimate = as.numeric(est),
                            conf.low = ci[names(est), 1], conf.high = ci[names(est), 2],
                            p_value = p_values[names(est)])

fixed_effects$Ratio <- fixed_effects$estimate
fixed_effects$Ratio_low <- fixed_effects$conf.low
fixed_effects$Ratio_high <- fixed_effects$conf.high
fixed_effects$Percent_change <- fixed_effects$Ratio - 1
fixed_effects$Percent_low <- fixed_effects$Ratio_low - 1
fixed_effects$Percent_high <- fixed_effects$Ratio_high - 1
print(fixed_effects)

plot_data <- fixed_effects %>%  filter( Term != "(Intercept)", !is.na(Percent_change))%>%
  mutate(Significance = ifelse(p_value < 0.05, "Significant", "Not significant"))

plot_data$Term2<-c("Laboratory", "Short", "Fallow", "Forest", "Grassland", "Clay loam",
                   "Loam", "Loamy sand", "Sand", "Sandy clay", "Sandy clay loam",
                   "Sandy loam", "Silt", "Silt loam", "Silty clay", "Silty clay loam", 
                   "BD", "pH", "CN_ratio", "Cold", "Polar", "Temperate", "Tropical", "AI", "WFPS")

ggplot(plot_data, aes(x = Percent_change,y = reorder(Term2, Percent_change), colour = Significance)) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_errorbar(aes(xmin = Percent_low, xmax = Percent_high), orientation = "y", width = 0.1) +
  geom_point(size = 1) +
  labs(x = expression("Adjusted change in " * Log[10](To[NO/N2O])),y = NULL) +
  scale_color_manual(values = c("Not significant"= "cyan3", "Significant"= "red"))+
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "none",
        axis.title = element_text(size = 9),
        axis.text = element_text(size = 8))







#########################################################################Machine learning
###################################################################Random forest

##########################################Required data
all<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data4/Mix_effect_To/Data_To.xlsx", sheet =2)
all<- all[all$Experiment=="Field",]
all<- all[, c(8, 10:24)]
all<-all[all$NO_N2O<100,]


Soiltex<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_texture.tif")
SoilpH<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_pH.tif")
Soilwater<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_water.tif")
Soilawater<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_awater.tif")
SoilOC<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_OC.tif")
SoilBD<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_BD.tif")
gAI<- rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Global_AI/ai_v3_yr.tif")
Land_cover<- rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Land_cover/Land_cover.tif")
Koppen<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Koppen/Beck_KG_V1_present_0p0083.tif")


allco <- vect(all, geom = c("Longitude", "Latitude"),crs = "EPSG:4326")

pH<-extract(SoilpH, allco, xy=TRUE)
texture<-extract(Soiltex, allco, xy=TRUE)
water<-extract(Soilwater, allco, xy=TRUE)
awater<-extract(Soilawater, allco, xy=TRUE) 
OC<-extract(SoilOC, allco, xy=TRUE)
BD<-extract(SoilBD, allco, xy=TRUE)
AI<-extract(gAI, allco, xy=TRUE)
LC<-extract(Land_cover, allco, xy=TRUE)
Ko<-extract(Koppen, allco, xy=TRUE)

All_vari<-cbind(all, pH, texture, water, awater, AI, LC, OC, BD, Ko)


Traindata<-All_vari[, c(12, 18, 19, 20, 22, 26, 30, 34, 38, 42, 46, 50)]   

names(Traindata)[names(Traindata) == "x"] <- "Longitude"
names(Traindata)[names(Traindata) == "y"] <- "Latitude"
names(Traindata)[names(Traindata) == "awi_pm_sr_yr"] <- "AI"
names(Traindata)[names(Traindata) == "Beck_KG_V1_present_0p0083"] <- "Climate"

Traindata$Soil_texture<-as.factor(Traindata$Soil_texture)
Traindata$Land_cover<-as.factor(Traindata$Land_cover)
Traindata$Climate<-as.factor(Traindata$Climate)
Traindata$Soil_awater<-as.factor(Traindata$Soil_awater)


TD_ml <- Traindata[complete.cases(Traindata[, c("NO_N2O", "Soil_pH", "Soil_texture", "Soil_awater",
                                                "Soil_water","AI", "Land_cover", "Soil_OC", "Soil_BD", "Climate")]),]


##########balanced sampling
TD_ml$TNO_bin <- cut(
  TD_ml$NO_N2O,
  breaks = quantile(
    TD_ml$NO_N2O,
    probs = seq(0, 1, length.out = 6),
    na.rm = TRUE
  ),
  include.lowest = TRUE)

bin_n <- table(TD_ml$TNO_bin)
TD_ml$weight <- 1 / bin_n[TD_ml$TNO_bin]
TD_ml$weight <- TD_ml$weight / mean(TD_ml$weight)


rf_balanced <- ranger(
  NO_N2O ~ Soil_texture + Soil_awater + AI+ Soil_OC + Land_cover,
  data = TD_ml,
  num.trees = 35,
  importance = "permutation",
  case.weights = TD_ml$weight)

TD_ml$NO_rf_balan<- predict(rf_balanced, data = TD_ml)$predictions


rss <- sum((TD_ml$NO_N2O -TD_ml$NO_rf_balan)^2)     
tss <- sum((TD_ml$NO_N2O - mean(TD_ml$NO_N2O))^2)  
r_squared <- 1 - rss/tss

sqrt(mean((TD_ml$NO_N2O - TD_ml$NO_rf_balan)^2, na.rm = TRUE))  

mean(abs(TD_ml$NO_N2O - TD_ml$NO_rf_balan),na.rm = TRUE)  

mean(TD_ml$NO_rf_balan - TD_ml$NO_N2O, na.rm = TRUE) 



#########predict global with random forest: soil pH as template
template <- SoilpH

Soiltex  <- project(Soiltex, template)
Soilwater <- project(Soilwater, template)
Soilawater <-project(Soilawater, template)
gAI      <- project(gAI, template)
Land_cover<- project(Land_cover, template)
SoilOC<- project(SoilOC, template)

SoilpH2 <- resample(SoilpH, template, method = "bilinear")
Soilwater2 <- resample(Soilwater, template, method = "bilinear")
gAI2 <- resample(gAI, template, method = "bilinear")
Soiltex2 <- resample(Soiltex, template, method = "near")
Land_cover2<- resample(Land_cover, template, method = "near")

global_predictors <- c(Soiltex2, Soilawater2, gAI2, Land_cover2, SoilOC2)

names(global_predictors) <- c("Soil_texture", "Soil_awater", "AI", "Land_cover", "Soil_OC")

NO_global <- terra::predict(global_predictors, rf_balanced, overwrite = TRUE, progress=1,
            filename = "C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Global_ToNO_rf_field.tif")






#######################################################################XGBoost
##########################################Required data
all<-read_excel("C:/Users/wang/Desktop/NOx_manu/Data4/Mix_effect_To/Data_To.xlsx", sheet =2)
all<- all[all$Experiment=="Field",]
all<- all[, c(8, 10:24)]
all<-all[all$NO_N2O<100,]

Soiltex<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_texture.tif")
SoilpH<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_pH.tif")
Soilwater<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_water.tif")
Soilawater<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_awater.tif")
SoilOC<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_OC.tif")
SoilBD<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Soil/Soil_BD.tif")
gAI<- rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Global_AI/ai_v3_yr.tif")
Land_cover<- rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Land_cover/Land_cover.tif")
Koppen<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Koppen/Beck_KG_V1_present_0p0083.tif")


allco <- vect(all, geom = c("Longitude", "Latitude"),crs = "EPSG:4326")

pH<-extract(SoilpH, allco, xy=TRUE)
texture<-extract(Soiltex, allco, xy=TRUE)
water<-extract(Soilwater, allco, xy=TRUE)
awater<-extract(Soilawater, allco, xy=TRUE) 
OC<-extract(SoilOC, allco, xy=TRUE)
BD<-extract(SoilBD, allco, xy=TRUE)
AI<-extract(gAI, allco, xy=TRUE)
LC<-extract(Land_cover, allco, xy=TRUE)
Ko<-extract(Koppen, allco, xy=TRUE)

All_vari<-cbind(all, pH, texture, water, awater, AI, LC, OC, BD, Ko)


Traindata<-All_vari[, c(12, 18, 19, 20, 22, 26, 30, 34, 38, 42, 46, 50)]  

names(Traindata)[names(Traindata) == "x"] <- "Longitude"
names(Traindata)[names(Traindata) == "y"] <- "Latitude"
names(Traindata)[names(Traindata) == "awi_pm_sr_yr"] <- "AI"
names(Traindata)[names(Traindata) == "Beck_KG_V1_present_0p0083"] <-"Climate"

TD_ml <- Traindata[complete.cases(Traindata[, c("NO_N2O", "Soil_pH", "Soil_texture", "Soil_awater",
                                                "Soil_water","AI", "Land_cover", "Soil_OC", "Soil_BD", "Climate")]),]


TD_ml$NO_bin <- cut(
  TD_ml$NO_N2O,
  breaks = quantile(
    TD_ml$NO_N2O,
    probs = seq(0, 1, length.out = 6),
    na.rm = TRUE
  ),
  include.lowest = TRUE)

bin_n <- table(TD_ml$NO_bin)
TD_ml$weight <- 1 / bin_n[TD_ml$NO_bin]
TD_ml$weight <- TD_ml$weight / mean(TD_ml$weight)


X <- TD_ml[, c(5, 6, 8, 9, 10)] 
y <- TD_ml$NO_N2O

xgb_model <- xgboost(
  x = X,
  y = y,
  weight = as.numeric(TD_ml$weight),
  nrounds = 1000,
  objective = "reg:squarederror"
)

TD_ml$NO_xg_balan <- predict(xgb_model, X)

rss <- sum((TD_ml$NO_N2O - TD_ml$NO_xg_balan)^2)     
tss <- sum((TD_ml$NO_N2O - mean(TD_ml$NO_N2O))^2)  
r_squared <- 1 - rss/tss      

sqrt(mean((TD_ml$NO_N2O - TD_ml$NO_xg_balan)^2, na.rm = TRUE))

mean(abs(TD_ml$NO_N2O - TD_ml$NO_xg_balan), na.rm = TRUE)

mean(TD_ml$NO_xg_balan - TD_ml$NO_N2O, na.rm = TRUE)



#predict with XGBoost
template <- SoilpH

Soiltex  <- project(Soiltex, template)
Soilwater<-project(Soilwater, template)
Soilawater <- project(Soilawater, template)
gAI      <- project(gAI, template)
Land_cover<- project(Land_cover, template)
SoilOC<- project(SoilOC, template)
SoilBD<- project(SoilBD, template)

SoilpH2 <- resample(SoilpH, template, method = "bilinear")
Soilwater2 <- resample(Soilwater, template, method = "bilinear")
gAI2 <- resample(gAI, template, method = "bilinear")
Soiltex2 <- resample(Soiltex, template, method = "near")
Land_cover2<- resample(Land_cover, template, method = "near")
SoilOC2<-resample(SoilOC, template, method="near")

global_predictors <- c(Soiltex2, Soilwater2, gAI2, Land_cover2, SoilOC2)

names(global_predictors) <- c("Soil_texture", "Soil_water", "AI", "Land_cover", "Soil_OC")


NO_global_xg<-terra::predict(global_predictors, xgb_model, overwrite = TRUE, progress =1,
         filename = "C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Global_NO_xg_field.tif")




##########################################################Global NO emissions
#########################################cropland
N2O_crop<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/N2O_data_1204/Cropland_N2O.tif")
coor_crop <- as.points(N2O_crop, values = TRUE) 
N2O_crop_df<-as.data.frame(N2O_crop, xy = TRUE, na.rm = TRUE) 

ToNO<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Final_To_xg_field.tif")
Continent<-rast("C:/Users/wang/Desktop/Denitrification/Machine_learning/World_Continents/Continent.tif")
Land_cover<- rast("C:/Users/wang/Desktop/Denitrification/Machine_learning/Land_cover/Land_cover.tif")

con_crop<-terra::extract(Continent, coor_crop, xy=TRUE)
ToNO_crop<-terra::extract(ToNO, coor_crop, xy=TRUE)
LC_crop<-terra::extract(Land_cover, coor_crop, xy=TRUE)

crop_N2O<-cbind(N2O_crop_df, con_crop, ToNO_crop, LC_crop)
crop_N2O<-crop_N2O[, c(1,2,3,5,9, 13)] %>% na.omit()
names(crop_N2O)[names(crop_N2O)== "lyr1"]<- "NO_N2O"
names(crop_N2O)[names(crop_N2O)=="Cropland_N2O"]<-"N2O"

crop_N2O<-crop_N2O[crop_N2O$NO_N2O>0,]
crop_N2O$NO<-crop_N2O$N2O *crop_N2O$NO_N2O 
crop_N2O$Continent<- as.character(crop_N2O$Continent)

crop_N2O$Continent[crop_N2O$Continent == 1]<-"Africa"
crop_N2O$Continent[crop_N2O$Continent == 2]<-"Asia"
crop_N2O$Continent[crop_N2O$Continent == 3]<-"Australia"
crop_N2O$Continent[crop_N2O$Continent == 4]<-"Oceania"
crop_N2O$Continent[crop_N2O$Continent == 5]<-"South America"
crop_N2O$Continent[crop_N2O$Continent == 6]<-"Antarctica"
crop_N2O$Continent[crop_N2O$Continent == 7]<-"Europe"
crop_N2O$Continent[crop_N2O$Continent == 8]<-"North America"

crop_N2O$Land_cover<-as.character(crop_N2O$Land_cover)

crop_N2O$Land_cover[crop_N2O$Land_cover %in% c(1,2,3,4,5,6,7)]<-"Forest"
crop_N2O$Land_cover[crop_N2O$Land_cover %in% c(8,9)]<- "Grassland"
crop_N2O$Land_cover[crop_N2O$Land_cover %in% c(11,12,13)]<-"Cropland"
crop_N2O$Land_cover[crop_N2O$Land_cover %in% c(16,17)]<-"Fallow"

crop_N2O_real<-crop_N2O[crop_N2O$Land_cover=="Cropland",]

summary(crop_N2O_real$NO)
sd(crop_N2O_real$NO)



################################################################forest
N2O_forest<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/N2O_data_1204/Forest_N2O.tif")
coor_forest <- as.points(N2O_forest, values = TRUE) 
N2O_forest_df<-as.data.frame(N2O_forest, xy = TRUE, na.rm = TRUE) 

ToNO<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Final_To_xg_field.tif")
Continent<-rast("C:/Users/wang/Desktop/Denitrification/Machine_learning/World_Continents/Continent.tif")
Land_cover<- rast("C:/Users/wang/Desktop/Denitrification/Machine_learning/Land_cover/Land_cover.tif")

con_forest<-terra::extract(Continent, coor_forest, xy=TRUE)
ToNO_forest<-terra::extract(ToNO, coor_forest, xy=TRUE)
LC_forest<-terra::extract(Land_cover, coor_forest, xy=TRUE)

forest_N2O<-cbind(N2O_forest_df, con_forest, ToNO_forest, LC_forest)
forest_N2O<-forest_N2O[, c(1,2,3,5,9,13)] %>% na.omit()
names(forest_N2O)[names(forest_N2O)== "lyr1"]<- "NO_N2O"
names(forest_N2O)[names(forest_N2O)== "Forest_N2O"]<-"N2O"

forest_N2O<-forest_N2O[forest_N2O$NO_N2O>0,]
forest_N2O$NO<-forest_N2O$N2O * forest_N2O$NO_N2O 
forest_N2O$Continent<- as.character(forest_N2O$Continent)

forest_N2O$Continent[forest_N2O$Continent == 1]<-"Africa" 
forest_N2O$Continent[forest_N2O$Continent == 2]<-"Asia"
forest_N2O$Continent[forest_N2O$Continent == 3]<-"Australia"
forest_N2O$Continent[forest_N2O$Continent == 4]<-"Oceania"
forest_N2O$Continent[forest_N2O$Continent == 5]<-"South America"
forest_N2O$Continent[forest_N2O$Continent == 6]<-"Antarctica"
forest_N2O$Continent[forest_N2O$Continent == 7]<-"Europe"
forest_N2O$Continent[forest_N2O$Continent == 8]<-"North America"

forest_N2O$Land_cover<-as.character(forest_N2O$Land_cover)

forest_N2O$Land_cover[forest_N2O$Land_cover %in% c(1,2,3,4,5,6,7)]<-"Forest"
forest_N2O$Land_cover[forest_N2O$Land_cover %in% c(8,9)]<- "Grassland"
forest_N2O$Land_cover[forest_N2O$Land_cover %in% c(11,12,13)]<-"Cropland"
forest_N2O$Land_cover[forest_N2O$Land_cover %in% c(16,17)]<-"Fallow"

forest_N2O_rel<-forest_N2O[forest_N2O$Land_cover=="Forest",]

summary(forest_N2O_rel$NO)
sd(forest_N2O_rel$NO)



###########################################################grassland
N2O_grass<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/N2O_data_1204/Grassland_N2O.tif")
coor_grass <- as.points(N2O_grass, values = TRUE) 
N2O_grass_df<-as.data.frame(N2O_grass, xy = TRUE, na.rm = TRUE) 

ToNO<-rast("C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Final_To_xg_field.tif")
Continent<-rast("C:/Users/wang/Desktop/Denitrification/Machine_learning/World_Continents/Continent.tif")
Land_cover<- rast("C:/Users/wang/Desktop/Denitrification/Machine_learning/Land_cover/Land_cover.tif")

con_grass<-terra::extract(Continent, coor_grass, xy=TRUE)
ToNO_grass<-terra::extract(ToNO, coor_grass, xy=TRUE)
LC_grass<-terra::extract(Land_cover, coor_grass, xy=TRUE)

grass_N2O<-cbind(N2O_grass_df, con_grass, ToNO_grass, LC_grass)
grass_N2O<-grass_N2O[, c(1,2,3,5,9,13)] %>% na.omit()
names(grass_N2O)[names(grass_N2O)== "lyr1"]<- "NO_N2O"
names(grass_N2O)[names(grass_N2O)== "Grassland_N2O"]<-"N2O"


grass_N2O<-grass_N2O[grass_N2O$NO_N2O>0,]
grass_N2O$NO<-grass_N2O$N2O * grass_N2O$NO_N2O 
grass_N2O$Continent<- as.character(grass_N2O$Continent)

grass_N2O$Continent[grass_N2O$Continent == 1]<-"Africa" 
grass_N2O$Continent[grass_N2O$Continent == 2]<-"Asia"
grass_N2O$Continent[grass_N2O$Continent == 3]<-"Australia"
grass_N2O$Continent[grass_N2O$Continent == 4]<-"Oceania"
grass_N2O$Continent[grass_N2O$Continent == 5]<-"South America"
grass_N2O$Continent[grass_N2O$Continent == 6]<-"Antarctica"
grass_N2O$Continent[grass_N2O$Continent == 7]<-"Europe"
grass_N2O$Continent[grass_N2O$Continent == 8]<-"North America"

grass_N2O$Land_cover<-as.character(grass_N2O$Land_cover)

grass_N2O$Land_cover[grass_N2O$Land_cover %in% c(1,2,3,4,5,6,7)]<-"Forest"
grass_N2O$Land_cover[grass_N2O$Land_cover %in% c(8,9)]<- "Grassland"
grass_N2O$Land_cover[grass_N2O$Land_cover %in% c(11,12,13)]<-"Cropland"
grass_N2O$Land_cover[grass_N2O$Land_cover %in% c(16,17)]<-"Fallow"


grass_N2O_rel<-grass_N2O[grass_N2O$Land_cover=="Grassland",] 
summary(grass_N2O_rel$NO)
sd(grass_N2O_rel$NO)



####plot
NO_emission<-rbind(crop_N2O_real, forest_N2O_rel, grass_N2O_rel) 
NO_emission$NOkg<- NO_emission$NO *10 

ggplot(NO_emission, aes(x=Land_cover, y=log10(NOkg), fill = Land_cover))+
  geom_boxplot(outlier.size = 0.6, size=0.3, position = position_dodge(width = 0.8))+
  geom_point(aes(col=Land_cover), size=0.1, 
             position = position_jitterdodge(jitter.width = 0.4,dodge.width = 0.8))+
  scale_fill_brewer(palette = 9)+ 
  scale_color_brewer(palette = 9)+
  labs(x=NULL, y=expression(Log[10](NO~emissions)))+ 
  theme_bw()+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "none",
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 10))



####Plot tif data
Global_NO<-NO_emission[, c(1,2,9)]
names(Global_NO)[names(Global_NO)=="x"]<-"Longitude"
names(Global_NO)[names(Global_NO)=="y"]<-"Latitude"

Global_NO_pts <- vect(Global_NO, geom = c("Longitude", "Latitude"),crs = "EPSG:4326")
Global_NO_r <- rast(xmin = -180,xmax = 180,ymin = -90,ymax = 90,resolution = 0.5,crs = "EPSG:4326")
r_Global_NO <- rasterize(Global_NO_pts, Global_NO_r, field = "NOkg", fun = max, na.rm=TRUE)


writeRaster(r_Global_NO, 
            "C:/Users/wang/Desktop/NOx_manu/NO_global_predict/Global_NO_field.tif",
            overwrite = TRUE)
