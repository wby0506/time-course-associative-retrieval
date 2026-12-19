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

####1. LOAD IN DATA###

##RECOGNITION RESPONSE PROPORTIONS####
#data in wide format
retr_data_all <- read.csv("retr_speed_prop.csv")
#ID = subject 
#Exp = Experiment
#The remaining columns are the proportions of LTM recognition responses. 
#-1st letter = Probe; 2nd letter = Response; 3rd letter = Speed
#--I = Intact, R = Related, U = Unrelated (for both Probe and Response); M = missing (response)
#--F = Fast (500ms), M = Medium (1000ms), S = Slow (2000ms)
#---Example: II_F = proportion of "intact" responses to Intact probes in the 500ms condition

#split by experiment#
retr_data_exp1 <- subset(retr_data_all, Exp==1)

missing_stats_exp1 <- retr_data_exp1 %>%
  summarise(
    Mean_UM_M = mean(UM_M, na.rm = TRUE),
    SD_UM_M = sd(UM_M, na.rm = TRUE),
    Mean_UM_S = mean(UM_S, na.rm = TRUE),
    SD_UM_S = sd(UM_S, na.rm = TRUE)
  )

retr_data_exp2 <- subset(retr_data_all, Exp==2)

missing_stats_exp2 <- retr_data_exp2 %>%
  summarise(
    Mean_UM_M = mean(UM_M, na.rm = TRUE),
    SD_UM_M = sd(UM_M, na.rm = TRUE),
    Mean_UM_S = mean(UM_S, na.rm = TRUE),
    SD_UM_S = sd(UM_S, na.rm = TRUE)
  )

##Convert data to Tall##
retr_tall <- gather(retr_data_all, Condition, Proportion, -ID, -Exp)

#Create a variable Probe
retr_tall <- retr_tall %>%
  mutate(Probe = case_when(
    substr(Condition, 1, 1) == "I" ~ 1,
    substr(Condition, 1, 1) == "R" ~ 2,
    substr(Condition, 1, 1) == "U" ~ 3
  ))

#Create a variable Response
retr_tall <- retr_tall %>%
  mutate(Response = case_when(
    substr(Condition, 2, 2) == "I" ~ 1,
    substr(Condition, 2, 2) == "R" ~ 2,
    substr(Condition, 2, 2) == "U" ~ 3,
    substr(Condition, 2, 2) == "M" ~ 4
  ))

#Create a variable Speed
retr_tall <- retr_tall %>%
  mutate(Speed = case_when(
    substr(Condition, 4, 4) == "F" ~ 1,
    substr(Condition, 4, 4) == "M" ~ 2,
    substr(Condition, 4, 4) == "S" ~ 3
  ))


#Code factors
retr_tall$ID <- factor(retr_tall$ID)
retr_tall$Probe <- factor(retr_tall$Probe, levels=c(1,2,3),
                          labels=c("Intact", "Related", "Unrelated"))

retr_tall$Response <- factor(retr_tall$Response, levels=c(1,2,3,4),
                             labels=c("'Int'", "'Rel'", "'Unr'", "Miss"))

retr_tall$Speed <- factor(retr_tall$Speed, levels=c(1,2,3),
                          labels=c("500ms", "1000ms", "2000ms"))

####EXPERIMENT 1####

###Accuracy Analyses####
#subset the relevant experiment from the tall data file for accuracy
retr_exp1 <- subset(retr_tall, Exp==1) 

# Subset the data to correct responses only
subset_data3 <- retr_exp1 %>%
  filter((Probe == "Intact" & Response == "'Int'") |
           (Probe == "Related" & Response == "'Rel'") |
           (Probe == "Unrelated" & Response == "'Unr'"))

# Run the repeated measures ANOVA using aov_ez (from the afex package)
anova_results <- aov_ez("ID", "Proportion", data = subset_data3,
                        within = c("Probe", "Speed"))

# View the results
summary(anova_results)

# Post-hoc tests for the main effect of Probe
emmeans_probe <- emmeans(anova_results, ~ Probe)
pairs(emmeans_probe)

###Run as a mixed-effects model###
library(lme4)

# Mixed-effect model for Exp 1
m2 <- lmer(Proportion ~ Probe * Speed + (1 | ID), data = subset_data3)
summary(m2)
anova(m2)

# Post-hoc tests for the main effect of Probe
emmeans_probe <- emmeans(m2, ~ Probe)
pairs(emmeans_probe)

# Post-hoc tests for the main effect of Lag
emmeans_lag <- emmeans(m2, ~ Speed)
pairs(emmeans_lag)

###Analysis of p("Intact") responses (false alarms)###

# Subset the data to False alamrs
subset_FA2 <- retr_exp1 %>%
  filter((Probe == "Related" & Response == "'Int'") |
           (Probe == "Unrelated" & Response == "'Int'"))

subset_FA2$ID    <- factor(subset_FA2$ID)
subset_FA2$Probe <- factor(subset_FA2$Probe)
subset_FA2$Speed <- factor(subset_FA2$Speed)

m3 <- lmer(Proportion ~ Probe * Speed + (1 | ID), data = subset_FA2)
summary(m3)
anova(m3)

# Post-hoc tests for the interaction effect (effect of probe within each level of lag)
emmeans_interaction3a <- emmeans(m3, ~ Probe | Speed)
pairs(emmeans_interaction3a)

# Post-hoc tests for the interaction effect (effect of lag within each level of Probe)
emmeans_interaction3b <- emmeans(m3, ~ Speed | Probe)
pairs(emmeans_interaction3b)

##Test as a repeated measures ANOVA###

anova_results <- aov_ez("ID", "Proportion", data = subset_FA2,
                        within = c("Probe", "Speed"))

summary(anova_results)

# Post-hoc tests for the interaction effect (effect of probe within each level of lag)
emmeans_interaction3a <- emmeans(anova_results, ~ Probe | Speed)
pairs(emmeans_interaction3a)

# Post-hoc tests for the interaction effect (effect of lag within each level of Probe)
emmeans_interaction3b <- emmeans(anova_results, ~ Speed | Probe)
pairs(emmeans_interaction3b)

###Plot Accuracy----

#summarize data
retr_exp1_summary <- summarySE(retr_exp1, measurevar="Proportion", 
                               groupvars=c("Probe", "Speed","Response"))

#positioning individual data points
dodge <- position_dodge(.6)
dodge_ind <- position_jitterdodge(jitter.width=.2, jitter.height=0.02,
                                  dodge.width=0.6)

# Create the plot with correct responses circled
g <- ggplot() +
  labs(x = "Response", y = "Proportion") +
  geom_point(data = retr_exp1, aes(y = Proportion, x = Response, 
                                   color = Speed, shape = Speed), 
             size = 1.2, show.legend = TRUE, alpha = 0.20, position = dodge_ind) + 
  geom_errorbar(data = retr_exp1_summary, aes(y = Proportion, x = Response, 
                                              ymin = Proportion - ci, ymax = Proportion + ci, 
                                              width = 0.10, color = Speed), 
                size = 1.5, show.legend = TRUE, position = dodge) + 
  geom_point(data = retr_exp1_summary, aes(y = Proportion, x = Response, 
                                           color = Speed, fill = Speed, shape = Speed), 
             size = 3.5, show.legend = TRUE, position = dodge) + 
  ylim(-0.05, 1.05) +
  #labs(title="Proportions of Correct and Error Responses", tag="A") +
  #labs(title="Average Responses Proportions (Exp. 1 and 2)") +
  labs(color = "Response\n Signal Lag", shape = "Response\n Signal Lag", 
       fill = "Response\n Signal Lag") +  # Set legend title
  #facet_wrap(~Probe, ncol = 3) +  # Facet by Probe (Intact, Related, Unrelated)
  facet_wrap(~Probe, ncol = 3, 
             labeller = labeller(Probe = c("Intact" = "Intact Pairs", 
                                           "Related" = "Related Pairs", 
                                           "Unrelated" = "Unrelated Pairs"))) +
  scale_x_discrete() +
  theme_bw() +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_blank(),
        axis.line = element_line(size = 0.5, linetype = "solid", color = "black"),
        axis.text = element_text(size = 14), axis.title = element_text(size = 16),
        strip.text.x = element_text(size = 12), 
        axis.text.x = element_text(angle = -20, hjust = 0.05), 
        legend.title=element_text(size=14, hjust=0.5), legend.text=element_text(size=12),
        plot.title = element_text(size = 16, hjust = 0.5, face = "bold")) +
  
  #add circle around correct responses
  geom_point(
    data = retr_exp1_summary %>%
      filter((Response == "'Int'" & Probe == "Intact") |
               (Response == "'Rel'" & Probe == "Related") |
               (Response == "'Unr'" & Probe == "Unrelated")),
    aes(x = Response, y = Proportion, color = Speed),
    shape = 21,
    fill = NA,
    stroke = 1.5,
    size = 6,
    position = dodge,
    show.legend = FALSE
  )


g
ggsave("retr_speed_exp1_acc.png", plot=g, w=8, h=5, dpi=300)



####EXPERIMENT 2####

###Accuracy Analyses####
#subset the relevant experiment from the tall data file for accuracy
retr_exp2 <- subset(retr_tall, Exp==2) 

# Subset the data to correct responses only
subset_data3 <- retr_exp2 %>%
  filter((Probe == "Intact" & Response == "'Int'") |
           (Probe == "Related" & Response == "'Rel'") |
           (Probe == "Unrelated" & Response == "'Unr'"))

# Run the repeated measures ANOVA using aov_ez (from the afex package)
anova_results <- aov_ez("ID", "Proportion", data = subset_data3,
                        within = c("Probe", "Speed"))

# View the results
summary(anova_results)

# Post-hoc tests for the main effect of Probe
emmeans_probe <- emmeans(anova_results, ~ Probe)
pairs(emmeans_probe)

###Run as a mixed-effects model###
library(lme4)

# Mixed-effect model for Exp 2
m2 <- lmer(Proportion ~ Probe * Speed + (1 | ID), data = subset_data3)
summary(m2)
anova(m2)

# Post-hoc tests for the main effect of Probe
emmeans_probe <- emmeans(m2, ~ Probe)
pairs(emmeans_probe)

# Post-hoc tests for the main effect of Lag
emmeans_lag <- emmeans(m2, ~ Speed)
pairs(emmeans_lag)

###Analysis of p("Intact") responses (false alarms)###

# Subset the data to False alamrs
subset_FA2 <- retr_exp2 %>%
  filter((Probe == "Related" & Response == "'Int'") |
           (Probe == "Unrelated" & Response == "'Int'"))

subset_FA2$ID    <- factor(subset_FA2$ID)
subset_FA2$Probe <- factor(subset_FA2$Probe)
subset_FA2$Speed <- factor(subset_FA2$Speed)

m3 <- lmer(Proportion ~ Probe * Speed + (1 | ID), data = subset_FA2)
summary(m3)
anova(m3)

# Post-hoc tests for the main effect of Probe
emmeans_probe3 <- emmeans(m3, ~ Probe)
pairs(emmeans_probe3)

# Post-hoc tests for the main effect of Lag
emmeans_lag3 <- emmeans(m3, ~ Speed)
pairs(emmeans_lag3)

# Post-hoc tests for the interaction effect (effect of probe within each level of lag)
emmeans_interaction3a <- emmeans(m3, ~ Probe | Speed)
pairs(emmeans_interaction3a)

# Post-hoc tests for the interaction effect (effect of lag within each level of Probe)
emmeans_interaction3b <- emmeans(m3, ~ Speed | Probe)
pairs(emmeans_interaction3b)

##Test as a repeated measures ANOVA###

anova_results <- aov_ez("ID", "Proportion", data = subset_FA2,
                        within = c("Probe", "Speed"))

summary(anova_results)

# Post-hoc tests for the interaction effect (effect of probe within each level of lag)
emmeans_interaction3a <- emmeans(anova_results, ~ Probe | Speed)
pairs(emmeans_interaction3a)

# Post-hoc tests for the interaction effect (effect of lag within each level of Probe)
emmeans_interaction3b <- emmeans(anova_results, ~ Speed | Probe)
pairs(emmeans_interaction3b)

###Plot Accuracy----

#summarize data
retr_exp2_summary <- summarySE(retr_exp2, measurevar="Proportion", 
                               groupvars=c("Probe", "Speed","Response"))

#positioning individual data points
dodge <- position_dodge(.6)
dodge_ind <- position_jitterdodge(jitter.width=.2, jitter.height=0.02,
                                  dodge.width=0.6)

# Create the plot with correct responses circled
g <- ggplot() +
  labs(x = "Response", y = "Proportion") +
  geom_point(data = retr_exp2, aes(y = Proportion, x = Response, 
                                   color = Speed, shape = Speed), 
             size = 1.2, show.legend = TRUE, alpha = 0.20, position = dodge_ind) + 
  geom_errorbar(data = retr_exp2_summary, aes(y = Proportion, x = Response, 
                                              ymin = Proportion - ci, ymax = Proportion + ci, 
                                              width = 0.10, color = Speed), 
                size = 1.5, show.legend = TRUE, position = dodge) + 
  geom_point(data = retr_exp2_summary, aes(y = Proportion, x = Response, 
                                           color = Speed, fill = Speed, shape = Speed), 
             size = 3.5, show.legend = TRUE, position = dodge) + 
  ylim(-0.05, 1.05) +
  #labs(title="Proportions of Correct and Error Responses", tag="A") +
  #labs(title="Average Responses Proportions (Exp. 1 and 2)") +
  labs(color = "Response\n Signal Lag", shape = "Response\n Signal Lag", 
       fill = "Response\n Signal Lag") +  # Set legend title
  #facet_wrap(~Probe, ncol = 3) +  # Facet by Probe (Intact, Related, Unrelated)
  facet_wrap(~Probe, ncol = 3, 
             labeller = labeller(Probe = c("Intact" = "Intact Pairs", 
                                           "Related" = "Related Pairs", 
                                           "Unrelated" = "Unrelated Pairs"))) +
  scale_x_discrete() +
  theme_bw() +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_blank(),
        axis.line = element_line(size = 0.5, linetype = "solid", color = "black"),
        axis.text = element_text(size = 14), axis.title = element_text(size = 16),
        strip.text.x = element_text(size = 12), 
        axis.text.x = element_text(angle = -20, hjust = 0.05), 
        legend.title=element_text(size=14, hjust=0.5), legend.text=element_text(size=12),
        plot.title = element_text(size = 16, hjust = 0.5, face = "bold")) +
  
  #add circle around correct responses
  geom_point(
    data = retr_exp2_summary %>%
      filter((Response == "'Int'" & Probe == "Intact") |
               (Response == "'Rel'" & Probe == "Related") |
               (Response == "'Unr'" & Probe == "Unrelated")),
    aes(x = Response, y = Proportion, color = Speed),
    shape = 21,
    fill = NA,
    stroke = 1.5,
    size = 6,
    position = dodge,
    show.legend = FALSE
  )


g
ggsave("retr_speed_exp2_acc.png", plot=g, w=8, h=5, dpi=300)
