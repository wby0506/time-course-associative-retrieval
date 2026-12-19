#Load required packages

library(ggplot2)
library(tidyr)
library(ggpubr)
library(Rmisc)
library(dplyr)
library(car)
library(afex)
library(emmeans)
library(lmerTest)
library(multcomp)

##RT DATA----

#data in wide format
retr_data_allRT <- read.csv("retr_speed_RT.csv")
#ID = subject 
#Exp = Experiment
#The remaining columns are the average speed of all responses to each probe 
#-I = Intact, R = Related, U = Unrelated probes
#-F = fast (500ms), M = medium (1000ms), S = slow (2000ms) rates

##Convert data to Tall##
retr_tallRT <- gather(retr_data_allRT, Condition, RT, -ID, -Exp)

#Create a variable Probe
retr_tallRT <- retr_tallRT %>%
  mutate(Probe = case_when(
    substr(Condition, 1, 1) == "I" ~ 1,
    substr(Condition, 1, 1) == "R" ~ 2,
    substr(Condition, 1, 1) == "U" ~ 3
  ))


#Create a variable Speed
retr_tallRT <- retr_tallRT %>%
  mutate(Speed = case_when(
    substr(Condition, 3, 3) == "F" ~ 1,
    substr(Condition, 3, 3) == "M" ~ 2,
    substr(Condition, 3, 3) == "S" ~ 3
  ))


#Code factors
retr_tallRT$ID <- factor(retr_tallRT$ID)
retr_tallRT$Probe <- factor(retr_tallRT$Probe, levels=c(1,2,3),
                            labels=c("Intact", "Related", "Unrelated"))

retr_tallRT$Speed <- factor(retr_tallRT$Speed, levels=c(1,2,3),
                            labels=c("500ms", "1000ms", "2000ms"))


####EXPERIMENT 1####

###RT Analysis----
retr_exp1RT <- subset(retr_tallRT, Exp==1) 

###Mixed effect model on RT
library(lme4)

m0 <- lmer(RT ~ Speed + (1 | ID), data = retr_exp1RT)
summary(m0)
anova(m0)

# Post-hoc tests for the main effect of Speed
emmeans_speedRT <- emmeans(m0, ~ Speed)
pairs(emmeans_speedRT)

m1 <- lmer(RT ~ Speed * Probe + (1 | ID), data = retr_exp1RT)
summary(m1)
anova(m1)

# Post-hoc tests for the main effect of Speed
emmeans_speedRT <- emmeans(m0, ~ Speed)
pairs(emmeans_speedRT)

###Plot RT Exp 1----


#subset the relevant experiment from the tall data file
retr_exp1RT <- subset(retr_tallRT, Exp==1) 

#summarize data
retr_exp1_summaryRT <- summarySE(retr_exp1RT, measurevar="RT", 
                                 groupvars=c("Probe","Speed"))

#positioning individual data points
dodge <- position_dodge(.6)
dodge_ind <- position_jitterdodge(jitter.width=.2, jitter.height=0.02,
                                  dodge.width=0.6)

# Create the plot
g3 <- ggplot() +
  labs(x = "Response Signal Lag", y = "RT (ms)") +
  geom_point(data = retr_exp1RT, aes(y = RT, x = Speed, 
                                     color = Probe, shape = Probe), 
             size = 1.4, show.legend = TRUE, alpha = 0.20, position = dodge_ind) + 
  geom_errorbar(data = retr_exp1_summaryRT, aes(y = RT, x = Speed, 
                                                ymin = RT - ci, ymax = RT + ci, 
                                                width = 0.10, color = Probe), 
                size = 1, show.legend = TRUE, position = dodge) + 
  geom_point(data = retr_exp1_summaryRT, aes(y = RT, x = Speed, 
                                             color = Probe, fill = Probe, shape = Probe), 
             size = 3.5, show.legend = TRUE, position = dodge) + 
  labs(color = "Probe", shape = "Probe", fill = "Probe") +  # Set legend title
  scale_color_manual(values = c("Intact" = "blue", "Related" = "red", "Unrelated" = "purple")) +  
  scale_fill_manual(values = c("Intact" = "blue", "Related" = "red", "Unrelated" = "purple")) +
  scale_shape_manual(values=c("Intact"=18, "Related"=5, "Unrelated"=6)) +
  scale_x_discrete() +
  scale_y_continuous(n.breaks=8,limits=c(200,1000)) +
  #labs(title="Experiment 2", tag="B") +
  theme_bw() +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_blank(),
        axis.line = element_line(size = 0.5, linetype = "solid", color = "black"),
        axis.text = element_text(size = 12), axis.title = element_text(size = 14),
        strip.text.x = element_text(size = 14), 
        #axis.text.x = element_text(angle = -20, hjust = 0.05), 
        axis.text.x = element_text(hjust = 0.05), 
        legend.title=element_text(size=14), legend.text=element_text(size=12),
        legend.position="top",
        plot.title = element_text(size = 16, hjust = 0.5, face = "bold"),
        plot.tag = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 14, hjust = 0.5))


# Display the plot
g3

ggsave("retr_speed_Exp1_RT.png", plot=g3, w=5, h=4, dpi=300, bg="white")


####EXPERIMENT 2####

###RT Analysis----
retr_exp2RT <- subset(retr_tallRT, Exp==2)

#lag only, no probe: average the three probes within each subject and lag first,
#so that each subject has one RT per lag
retr_exp2RT_lag <- aggregate(RT ~ ID + Speed, data = retr_exp2RT, mean)
retr_exp2RT_lag$Speed <- factor(retr_exp2RT_lag$Speed, levels=c("2000ms", "1000ms", "500ms")) #2000 ms as baseline

# Means and SDs
aggregate(RT ~ Speed, retr_exp2RT_lag, function(x) round(c(M = mean(x), SD = sd(x)), 1))

###Mixed effect model on RT (Type III F test with Satterthwaite df)
m2 <- lmer(RT ~ Speed + (1 | ID), data = retr_exp2RT_lag)
anova(m2, type = 3)

# Post-hoc tests for the main effect of Speed (Tukey); shorter - longer, 2000 ms as baseline
pairs(emmeans(m2, ~ Speed), reverse = TRUE, adjust = "tukey")

###Plot RT Exp 2----


#subset the relevant experiment from the tall data file
retr_exp2RT <- subset(retr_tallRT, Exp==2) 

#summarize data
retr_exp2_summaryRT <- summarySE(retr_exp2RT, measurevar="RT", 
                                 groupvars=c("Probe","Speed"))

#positioning individual data points
dodge <- position_dodge(.6)
dodge_ind <- position_jitterdodge(jitter.width=.2, jitter.height=0.02,
                                  dodge.width=0.6)

# Create the plot
g3 <- ggplot() +
  labs(x = "Response Signal Lag", y = "RT (ms)") +
  geom_point(data = retr_exp2RT, aes(y = RT, x = Speed, 
                                     color = Probe, shape = Probe), 
             size = 1.4, show.legend = TRUE, alpha = 0.20, position = dodge_ind) + 
  geom_errorbar(data = retr_exp2_summaryRT, aes(y = RT, x = Speed, 
                                                ymin = RT - ci, ymax = RT + ci, 
                                                width = 0.10, color = Probe), 
                size = 1, show.legend = TRUE, position = dodge) + 
  geom_point(data = retr_exp2_summaryRT, aes(y = RT, x = Speed, 
                                             color = Probe, fill = Probe, shape = Probe), 
             size = 3.5, show.legend = TRUE, position = dodge) + 
  labs(color = "Probe", shape = "Probe", fill = "Probe") +  # Set legend title
  scale_color_manual(values = c("Intact" = "blue", "Related" = "red", "Unrelated" = "purple")) +  
  scale_fill_manual(values = c("Intact" = "blue", "Related" = "red", "Unrelated" = "purple")) +
  scale_shape_manual(values=c("Intact"=18, "Related"=5, "Unrelated"=6)) +
  scale_x_discrete() +
  scale_y_continuous(n.breaks=8,limits=c(200,1000)) +
  #labs(title="Experiment 2", tag="B") +
  theme_bw() +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_blank(),
        axis.line = element_line(size = 0.5, linetype = "solid", color = "black"),
        axis.text = element_text(size = 12), axis.title = element_text(size = 14),
        strip.text.x = element_text(size = 14), 
        #axis.text.x = element_text(angle = -20, hjust = 0.05), 
        axis.text.x = element_text(hjust = 0.05), 
        legend.title=element_text(size=14), legend.text=element_text(size=12),
        legend.position="top",
        plot.title = element_text(size = 16, hjust = 0.5, face = "bold"),
        plot.tag = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 14, hjust = 0.5))


# Display the plot
g3

ggsave("retr_speed_Exp2_RT.png", plot=g3, w=5, h=4, dpi=300, bg="white")
