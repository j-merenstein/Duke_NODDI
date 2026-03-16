------------ ## LOAD DATA & LIBRARIES ## ------------
library(lmtest)
library(readxl)
library(ggplot2)
library(ppcor)
library(tidyr)
library(tidyverse)
library(car)
library(dplyr)
library(scales)
library(ggprism)
library(lsr)
library(sjstats)
library(RColorBrewer)
library(diffcor)
library(pheatmap)
library(StepReg)
library(ggbreak)
library(diffcor)
library(pheatmap)
library(table1)
library(psych)
library(clipr)
library(sjPlot)
library(ggeffects)
library(interactions)
library(fdrci)
library(DescTools)
library(lm.beta)
library(neuroCombat)

# Module labels (based on Yeo et al., 2011)
# mod1	VIS; mod2	SMN; mod3	DAN; mod4	VAN; mod5	LIMBIC; mod6 FPN; mod7 DMN; mod8 SUB

setwd("/Users/jenna/Library/Mobile Documents/com~apple~CloudDocs/Jenna/utah/manuscripts/Duke_NODDI")
df <- read_excel("MASTER_VA_noddi.xlsx")

------------ ## COGNITION: AGE-RELATED DIFFERENCES # ------------
# Data preparation #
df_cog <- read_excel("/Users/jenna/Library/Mobile Documents/com~apple~CloudDocs/Jenna/utah/manuscripts/Duke_NODDI/psychometric.xlsx")

df_cog_scaled <- scale(df_cog[,2:13]) # Standardize first because we have very different units of measurement

KMO(df_cog_scaled) # The overall MSA value tells us that these data are well-suited for factor analysis, no variable has an MSA < 0.50

cortest.bartlett(df_cog_scaled) # Barlett's test for sphericity: we reject the null! Yay!

# How many factors to extract?
ev <- eigen(cor(df_cog_scaled)) # get eigenvalues
ev$values
scree(df_cog_scaled, pc=FALSE)
fa.parallel(df_cog_scaled, fa="fa") # Two factor solution suggested

# Perform factor analysis #
fa <- fa(r = df_cog_scaled, nfactors = 2, rotate = "varimax")
summary(fa)
print(fa$loadings, digits=3, cutoff=0.6, sort=TRUE)
fa$loadings

load <- fa$loadings[,1:2]
plot(load,type="n") # set up plot
text(load,labels=names((df_cog[,2:13])),cex=.7)

loads <- fa$loadings
fa.diagram(loads)

# Check reliability of individual variables to their respective factor
alpha_value_fluid <- alpha(df_cog_scaled[, c("scaled_rt_digit_symbol", "NIH_card_sorting", "scaled_neutal_rt", "simple_rt_corr", "scaled_choice_rt", "NIH_speed_score")])
print(alpha_value_fluid, digits = 3)

alpha_value_mem <- alpha(df_cog_scaled[, c("CVLT_score", "WAIS_score", "NIH_picture_sequence")])
print(alpha_value_mem, digits = 3)

# Extract factor scores and paste into main df sheet
round(fa$loadings[ 1:12,], 2) # There are 12 variables and two factors
FactorLoadings <- round(fa$loadings[1:12, ], 2)
scores <- (fa$scores)
write.csv(scores, file="/Users/jenna/Library/Mobile Documents/com~apple~CloudDocs/Jenna/utah/manuscripts/Duke_NODDI/scores.csv")
df <- read_excel("MASTER_VA_noddi.xlsx")

# Bivariate correlations
cor.test(df$fluid, df$age)
cor.test(df$mem, df$age)
cor.test(df$mem, df$fluid)
cor.test(df$scaled_rt_digit_symbol, df$age) # p < 0.001
cor.test(df$NIH_card_sorting, df$age) # p < 0.001
cor.test(df$scaled_neutal_rt, df$age) # p < 0.001
cor.test(df$simple_rt_corr, df$age) # p < 0.001
cor.test(df$scaled_choice_rt, df$age) # p < 0.001
cor.test(df$NIH_speed_score, df$age) # p < 0.001
cor.test(df$CVLT_score, df$age) # p < 0.001
cor.test(df$WAIS_score, df$age) # p < 0.001
cor.test(df$NIH_picture_sequence, df$age) # p < 0.001
cor.test(df$flanker_score, df$age) # p < 0.001
cor.test(df$trail_making_score, df$age) # p < 0.001
cor.test(df$scaled_NVWM, df$age) # p < 0.001

# Education residuals to copy/paste into Excel
res <- lm(age ~ education, data=df)
res <- rstandard(res)
write_clip(res)

res <- lm(fluid ~ education, data=df)
res <- rstandard(res)
write_clip(res)

res <- lm(mem ~ education, data=df)
res <- rstandard(res)
write_clip(res)

# Linear vs. nonlinear models for two factors
fluid_lin <- lm(data = df, fluid ~ age + education)
summary(fluid_lin) # SIG
fluid_nonlin <- lm(data = df, fluid ~ age + age_sq + education)
summary(fluid_nonlin) # NS
lrtest(fluid_lin,fluid_nonlin) # NS

mem_lin <- lm(data = df, mem ~ age + education)
summary(mem_lin) # SIG
mem_nonlin <- lm(data = df, mem ~ age + age_sq + education)
summary(mem_nonlin) # NS
lrtest(mem_lin,mem_nonlin) # NS

ps_cog_x_test <- c(0.3941, 0.8852)
p.adjust(ps_cog_x_test,method="fdr")

ggplot(df, aes(x = age,y = fluid)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Fluid Cognition Performance") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(-3,2.3)

ggplot(df, aes(x = age,y = mem)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Episodic Memory Performance") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(-3,2.3)

ggplot(df, aes(x = age,y = national_percentile)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "National Percentile") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0,100)

ggplot(df, aes(x = age,y = state_decile)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "State Decile") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0,10)


# Alternative factor approach that replicates the above
# Nfacs <- 2  # This is for two factors. Change as needed
# fit <- factanal(df_cog_scaled, Nfacs, rotation="varimax")
# print(fit, digits=2, cutoff=0.6, sort=TRUE)


------------ ## NODDI: AGE-RELATED DIFFERENCES # ------------
## FICVF: Intracellular diffusion ##
dan_ficvf_lin <- lm(data = df, dan_ficvf ~ age)
summary(dan_ficvf_lin) # SIG
dan_ficvf_nonlin <- lm(data = df, dan_ficvf ~ age + age_sq)
lrtest(dan_ficvf_lin,dan_ficvf_nonlin) # SIG
summary(dan_ficvf_nonlin) # SIG

dmn_ficvf_lin <- lm(data = df, dmn_ficvf ~ age)
summary(dmn_ficvf_lin) # SIG
dmn_ficvf_nonlin <- lm(data = df, dmn_ficvf ~ age + age_sq)
lrtest(dmn_ficvf_lin,dmn_ficvf_nonlin) # SIG
summary(dmn_ficvf_nonlin) # SIG

fpn_ficvf_lin <- lm(data = df, fpn_ficvf ~ age)
summary(fpn_ficvf_lin) # SIG
fpn_ficvf_nonlin <- lm(data = df, fpn_ficvf ~ age + age_sq)
lrtest(fpn_ficvf_lin,fpn_ficvf_nonlin) # SIG
summary(fpn_ficvf_nonlin) # SIG

lmb_ficvf_lin <- lm(data = df, lmb_ficvf ~ age)
summary(lmb_ficvf_lin) # SIG
lmb_ficvf_nonlin <- lm(data = df, lmb_ficvf ~ age + age_sq)
lrtest(lmb_ficvf_lin,lmb_ficvf_nonlin) # SIG
summary(lmb_ficvf_nonlin) # SIG

smn_ficvf_lin <- lm(data = df, smn_ficvf ~ age)
summary(smn_ficvf_lin) # SIG
smn_ficvf_nonlin <- lm(data = df, smn_ficvf ~ age + age_sq)
lrtest(smn_ficvf_lin,smn_ficvf_nonlin) # NS

sub_ficvf_lin <- lm(data = df, sub_ficvf ~ age)
summary(sub_ficvf_lin) # SIG
sub_ficvf_nonlin <- lm(data = df, sub_ficvf ~ age + age_sq)
lrtest(sub_ficvf_lin,sub_ficvf_nonlin) # SIG
summary(sub_ficvf_nonlin) # SIG

van_ficvf_lin <- lm(data = df, van_ficvf ~ age)
summary(van_ficvf_lin) # SIG
van_ficvf_nonlin <- lm(data = df, van_ficvf ~ age + age_sq)
lrtest(van_ficvf_lin,van_ficvf_nonlin) # NS

vis_ficvf_lin <- lm(data = df, vis_ficvf ~ age)
summary(vis_ficvf_lin) # SIG
vis_ficvf_nonlin <- lm(data = df, vis_ficvf ~ age + age_sq)
lrtest(vis_ficvf_lin,vis_ficvf_nonlin) # NS

ps_ficvf_linear <- c(0.00001, 0.00001, 0.00001, 0.00001, 0.00001, 0.00001, 0.00001, 0.00001)
p.adjust(ps_ficvf_linear,method="fdr")

# DAN, DMN, FPN, LMB, SUB
ps_ficvf_nonlinear <- c(0.01884, 0.034670, 0.04741, 0.03277, 0.010956)
p.adjust(ps_ficvf_nonlinear,method="fdr")

ggplot(df, aes(x = age,y = dan_ficvf)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Dorsal Attention Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.2,0.4)

ggplot(df, aes(x = age,y = dmn_ficvf)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Default Mode Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.2,0.4)

ggplot(df, aes(x = age,y = fpn_ficvf)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Frontoparietal Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.2,0.4)

ggplot(df, aes(x = age,y = lmb_ficvf)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Limbic Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.2,0.6)

ggplot(df, aes(x = age,y = smn_ficvf)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Sensorimotor Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.2,0.5)

ggplot(df, aes(x = age,y = sub_ficvf)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Subcortical Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.3,0.6)

ggplot(df, aes(x = age,y = van_ficvf)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Ventral Attention Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.2,0.5)

ggplot(df, aes(x = age,y = vis_ficvf)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Visual Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.2,0.5)


## ODI ##
dan_odi_lin <- lm(data = df, dan_odi ~ age)
summary(dan_odi_lin) # SIG
dan_odi_nonlin <- lm(data = df, dan_odi ~ age + age_sq)
lrtest(dan_odi_lin,dan_odi_nonlin) # SIG
summary(dan_odi_nonlin) # SIG

dmn_odi_lin <- lm(data = df, dmn_odi ~ age)
summary(dmn_odi_lin) # NS

fpn_odi_lin <- lm(data = df, fpn_odi ~ age)
summary(fpn_odi_lin) # NS

lmb_odi_lin <- lm(data = df, lmb_odi ~ age)
summary(lmb_odi_lin) # SIG
lmb_odi_nonlin <- lm(data = df, lmb_odi ~ age + age_sq)
lrtest(lmb_odi_lin,lmb_odi_nonlin) # SIG
summary(lmb_odi_nonlin) # SIG

smn_odi_lin <- lm(data = df, smn_odi ~ age)
summary(smn_odi_lin) # SIG
smn_odi_nonlin <- lm(data = df, smn_odi ~ age + age_sq)
lrtest(smn_odi_lin,smn_odi_nonlin) # SIG
summary(smn_odi_nonlin) # SIG

sub_odi_lin <- lm(data = df, sub_odi ~ age)
summary(sub_odi_lin) # NS

van_odi_lin <- lm(data = df, van_odi ~ age)
summary(van_odi_lin) # NS

vis_odi_lin <- lm(data = df, vis_odi ~ age)
summary(vis_odi_lin) # SIG
vis_odi_nonlin <- lm(data = df, vis_odi ~ age + age_sq)
lrtest(vis_odi_lin,vis_odi_nonlin) # SIG
summary(vis_odi_nonlin) # SIG

ps_odi_linear <- c(0.020, 0.786, 0.768, 0.0009, 0.025, 0.084, 0.194, 0.0003)
p.adjust(ps_odi_linear,method="fdr")

# DAN, LMB, SMN, VIS
ps_odi_nonlinear <- c(0.000214, 0.01063, 0.0001, 0.004867)
p.adjust(ps_odi_nonlinear,method="fdr")

ggplot(df, aes(x = age,y = dan_odi)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Dorsal Attention Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.25,0.45)

ggplot(df, aes(x = age,y = dmn_odi)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Default Mode Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.25,0.45)

ggplot(df, aes(x = age,y = fpn_odi)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Frontoparietal Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.25,0.45)

ggplot(df, aes(x = age,y = lmb_odi)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Limbic Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.25,0.45)

ggplot(df, aes(x = age,y = smn_odi)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Sensorimotor Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.25,0.45)

ggplot(df, aes(x = age,y = sub_odi)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Subcortical Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.2,0.4)

ggplot(df, aes(x = age,y = van_odi)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Ventral Attention Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.25,0.45)

ggplot(df, aes(x = age,y = vis_odi)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Visual Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black",formula = y ~ poly(x, 2)) + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.25,0.45)


## FISO ##
dan_fiso_lin <- lm(data = df, dan_fiso ~ age)
summary(dan_fiso_lin) # SIG
dan_fiso_nonlin <- lm(data = df, dan_fiso ~ age + age_sq)
lrtest(dan_fiso_lin,dan_fiso_nonlin) # NS

dmn_fiso_lin <- lm(data = df, dmn_fiso ~ age)
summary(dmn_fiso_lin) # SIG
dmn_fiso_nonlin <- lm(data = df, dmn_fiso ~ age + age_sq)
lrtest(dmn_fiso_lin,dmn_fiso_nonlin) # NS

fpn_fiso_lin <- lm(data = df, fpn_fiso ~ age)
summary(fpn_fiso_lin) # SIG
fpn_fiso_nonlin <- lm(data = df, fpn_fiso ~ age + age_sq)
lrtest(fpn_fiso_lin,fpn_fiso_nonlin) # NS

lmb_fiso_lin <- lm(data = df, lmb_fiso ~ age)
summary(lmb_fiso_lin)
lmb_fiso_nonlin <- lm(data = df, lmb_fiso ~ age + age_sq)
lrtest(lmb_fiso_lin,lmb_fiso_nonlin) # SIG

smn_fiso_lin <- lm(data = df, smn_fiso ~ age)
summary(smn_fiso_lin)
smn_fiso_nonlin <- lm(data = df, smn_fiso ~ age + age_sq)
lrtest(smn_fiso_lin,smn_fiso_nonlin) # NS

sub_fiso_lin <- lm(data = df, sub_fiso ~ age)
summary(sub_fiso_lin)
sub_fiso_nonlin <- lm(data = df, sub_fiso ~ age + age_sq)
lrtest(sub_fiso_lin,sub_fiso_nonlin) # SIG

van_fiso_lin <- lm(data = df, van_fiso ~ age)
summary(van_fiso_lin)
van_fiso_nonlin <- lm(data = df, van_fiso ~ age + age_sq)
lrtest(van_fiso_lin,van_fiso_nonlin) # NS

vis_fiso_lin <- lm(data = df, vis_fiso ~ age)
summary(vis_fiso_lin)
vis_fiso_nonlin <- lm(data = df, vis_fiso ~ age + age_sq)
lrtest(vis_fiso_lin,vis_fiso_nonlin) # NS

ps_fiso_linear <- c(0.0001, 0.0001, 0.0001, 0.0001, 0.0001, 0.0001, 0.0001, 0.0001)
p.adjust(ps_fiso_linear,method="fdr")

ggplot(df, aes(x = age,y = dan_fiso)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Dorsal Attention Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.1,0.5)

ggplot(df, aes(x = age,y = dmn_fiso)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Default Mode Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.1,0.5)

ggplot(df, aes(x = age,y = fpn_fiso)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Frontoparietal Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.1,0.5)

ggplot(df, aes(x = age,y = lmb_fiso)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Limbic Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.1,0.5)

ggplot(df, aes(x = age,y = smn_fiso)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Sensorimotor Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.1,0.5)

ggplot(df, aes(x = age,y = sub_fiso)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Subcortical Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.1,0.5)

ggplot(df, aes(x = age,y = van_fiso)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Ventral Attention Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.1,0.5)

ggplot(df, aes(x = age,y = vis_fiso)) + geom_point(size=2,color="black") + labs(x="Age (years)", y = "Visual Network") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5,color="black") + scale_x_continuous(breaks = c(15,30,45,60,75,90)) + ylim(0.1,0.5)


------------ ## NODDI vs.COGNITION: MEDIATIONS # ------------
# Dorsal Attention #
process(data = df, y = "fluid", x = "age", m = c("dan_odi","dan_fiso","dan_ficvf"), cov = "education",model = 4, boot=10000) # NS
process(data = df, y = "mem", x = "age", m = c("dan_odi","dan_fiso","dan_ficvf"), cov = "education", model = 4, boot=10000, total = 1) # DAN ODI

# Default Mode #
process(data = df, y = "fluid", x = "age", m = c("dmn_fiso","dmn_ficvf"), cov = "education",model = 4, boot=10000) # NS
process(data = df, y = "mem", x = "age", m = c("dmn_fiso","dmn_ficvf"), cov = "education",model = 4, boot=10000) # NS

# Frontoparietal #
process(data = df, y = "fluid", x = "age", m = c("fpn_fiso","fpn_ficvf"), cov = "education",model = 4, boot=10000) # NS
process(data = df, y = "mem", x = "age", m = c("fpn_fiso","fpn_ficvf"), cov = "education",model = 4, boot=10000) # NS

# Limbic #
process(data = df, y = "fluid", x = "age", m = c("lmb_odi","lmb_fiso","lmb_ficvf"),  cov = "education",model = 4, boot=10000) # NS
process(data = df, y = "mem", x = "age", m = c("lmb_odi","lmb_fiso","lmb_ficvf"), cov = "education", model = 4, boot=10000) # NS

# Sensorimotor #
process(data = df, y = "fluid", x = "age", m = c("smn_odi","smn_fiso","smn_ficvf"), cov = "education",model = 4, boot=10000) # NS
process(data = df, y = "mem", x = "age", m = c("smn_odi","smn_fiso","smn_ficvf"), cov = "education",model = 4, boot=10000) # NS

# Subcortical #
process(data = df, y = "fluid", x = "age", m = c("sub_fiso","sub_ficvf"), cov = "education",model = 4, boot=10000) # NS
process(data = df, y = "mem", x = "age", m = c("sub_fiso","sub_ficvf"), cov = "education",model = 4, boot=10000) # NS

# Ventral Attention #
process(data = df, y = "fluid", x = "age", m = c("van_fiso","van_ficvf"), cov = "education",model = 4, boot=10000) # NS
process(data = df, y = "mem", x = "age", m = c("van_fiso","van_ficvf"), cov = "education",model = 4, boot=10000) # NS

# Visual #
process(data = df, y = "fluid", x = "age", m = c("vis_odi","vis_fiso","vis_ficvf"), cov = "education",model = 4, boot=10000) # NS
process(data = df, y = "mem", x = "age", m = c("vis_odi","vis_fiso","vis_ficvf"), cov = "education", model = 4, boot=10000) # NS


------------ ## NODDI vs.COGNITION: MODERATIONS # ------------
# Dorsal Attention #
process(data = df, y = "fluid", w = "age", x = "dan_ficvf", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "dan_ficvf", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "dan_fiso", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "dan_fiso", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "dan_odi", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "dan_odi", cov = "education", model = 1, boot=10000) # NS

# Default Mode #
process(data = df, y = "fluid", w = "age", x = "dmn_ficvf", cov = "education", model = 1, boot=10000, jn=1) # SIG
process(data = df, y = "mem", w = "age", x = "dmn_ficvf", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "dmn_fiso", cov = "education", model = 1, boot=10000, jn=1) # SIG
process(data = df, y = "mem", w = "age", x = "dmn_fiso", cov = "education", model = 1, boot=10000) # NS

# Frontoparietal #
process(data = df, y = "fluid", w = "age", x = "fpn_ficvf", cov = "education", model = 1, boot=10000, jn = 1) # NS
process(data = df, y = "mem", w = "age", x = "fpn_ficvf", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "fpn_fiso", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "fpn_fiso", cov = "education", model = 1, boot=10000) # NS

# Limbic #
process(data = df, y = "fluid", w = "age", x = "lmb_ficvf", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "lmb_ficvf", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "lmb_fiso", cov = "education", model = 1, boot=10000, jn=1) # SIG
process(data = df, y = "mem", w = "age", x = "lmb_fiso", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "lmb_odi", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "lmb_odi", cov = "education", model = 1, boot=10000) # NS

# Sensorimotor #
process(data = df, y = "fluid", w = "age", x = "smn_ficvf", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "smn_ficvf", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "smn_fiso", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "smn_fiso", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "smn_odi", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "smn_odi", cov = "education", model = 1, boot=10000) # NS

# Subcortical #
process(data = df, y = "fluid", w = "age", x = "sub_ficvf", cov = "education", model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "sub_ficvf", cov = "education", model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "sub_fiso", cov = "education",model = 1, boot=10000, jn = 1) # NS
process(data = df, y = "mem", w = "age", x = "sub_fiso", cov = "education",model = 1, boot=10000) # NS

# Ventral Attention #
process(data = df, y = "fluid", w = "age", x = "van_ficvf", cov = "education",model = 1, boot=10000, jn=1) # SIG
process(data = df, y = "mem", w = "age", x = "van_ficvf", cov = "education",model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "van_fiso", cov = "education",model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "van_fiso", cov = "education",model = 1, boot=10000) # NS

# Visual #
process(data = df, y = "fluid", w = "age", x = "vis_ficvf", cov = "education",model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "vis_ficvf", cov = "education",model = 1, boot=10000) # NS

process(data = df, y = "fluid", w = "age", x = "vis_fiso", cov = "education",model = 1, boot=10000) # NS
process(data = df, y = "mem", w = "age", x = "vis_fiso", cov = "education",model = 1, boot=10000) # NS

## Separate the data frame by Johnson-Neyman point
y <- split(df, df$age52)
lapply(names(y), function(x){
  write_csv(y[[x]], paste(x, ".csv", sep = ""))
})

df_age52under <- read_csv("no.csv")
df_age52plus <- read_csv("yes.csv")

fluid_age52under_dmn <- lm(data = df_age52under, fluid ~ dmn_ficvf + education)
summary(fluid_age52under_dmn) # NS

fluid_age52plus_dmn <- lm(data = df_age52plus, fluid ~ dmn_ficvf + education)
summary(fluid_age52plus_dmn) # SIG

y <- split(df, df$age51)
lapply(names(y), function(x){
  write_csv(y[[x]], paste(x, ".csv", sep = ""))
})

df_age51under <- read_csv("no.csv")
df_age51plus <- read_csv("yes.csv")

fluid_age51under_van <- lm(data = df_age51under, fluid ~ van_ficvf + education)
summary(fluid_age51under_van) # NS

fluid_age51plus_van <- lm(data = df_age51plus, fluid ~ van_ficvf + education)
summary(fluid_age51plus_van) # SIG

y <- split(df, df$age63)
lapply(names(y), function(x){
  write_csv(y[[x]], paste(x, ".csv", sep = ""))
})

df_age63under <- read_csv("no.csv")
df_age63plus <- read_csv("yes.csv")

fluid_age63under_dmn <- lm(data = df_age63under, fluid ~ dmn_fiso + education)
summary(fluid_age63under_dmn) # NS

fluid_age63plus_dmn <- lm(data = df_age63plus, fluid ~ dmn_fiso)
summary(fluid_age63plus_dmn) # SIG

ggplot(df, aes(x = dmn_ficvf, y = fluid, color = age52)) + geom_point(aes(shape = factor(age51)),size=2) + labs(x="Default Mode Intracellular Diffusion", y = "General Fluid Cognition") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5) + scale_shape_manual(values=c(17, 16)) + scale_color_manual(values = c("#808080","black")) + ylim(-3,2.3) + scale_x_continuous(limits = c(0.22, 0.46), breaks = seq(0.22, 0.46, by = 0.04))

ggplot(df, aes(x = dmn_fiso, y = fluid, color = age63)) + geom_point(aes(shape = factor(age63)),size=2) + labs(x="Default Mode Free Diffusion", y = "General Fluid Cognition") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5) + scale_shape_manual(values=c(17, 16)) + scale_color_manual(values = c("#808080","black")) + ylim(-3,2.3) + scale_x_continuous(limits = c(0.138, 0.35))

ggplot(df, aes(x = van_ficvf, y = fluid, color = age51)) + geom_point(aes(shape = factor(age51)),size=2) + labs(x="Ventral Attention Intracellular Diffusion", y = "General Fluid Cognition") + theme_prism(base_size = 20, base_fontface = "plain") + theme(legend.position = "none",text=element_text(family="Arial"),axis.line = element_line(size = 1)) + geom_smooth(method = "lm",size = .5) + scale_shape_manual(values=c(17, 16)) + scale_color_manual(values = c("#808080","black")) + ylim(-3,2.3) + scale_x_continuous(limits = c(0.22, 0.46), breaks = seq(0.22, 0.46, by = 0.04))
