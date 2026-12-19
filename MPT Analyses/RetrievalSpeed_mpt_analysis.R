# Required packages----
rm(list=ls())
library(dplyr)
library(data.table)
library(readxl)
library(openxlsx)
library(stringr)
library(tidyr)
library(ggbeeswarm)
library(gridExtra)
library(extrafont)
library(knitr)
library(kableExtra)
library(bruceR)
library(BayesFactor)
library(TreeBUGS)
library(ggpubr)
library(tidyverse)
library(ggplot2)
library(bayesplot)
library(loo)
library(runjags)
library(ggrepel) 

# Modeling Speed as Within-Subject----
## data structure:
## First I = Intact Probe
## Sceond I = Response category
## Fast/Int/Slow = Speed
filename <- "retrievalspeeds_mpt_SpeedWithin.csv"
rawdata <- import(filename)


## Exp1----
exp1_data <- subset(rawdata, Exp==1, select=-(1:2)) 
exp1_model <- traitMPT(eqnfile = "RetrievalSpeed_missing.eqn", data = exp1_data,
                          modelfilename = "Results/retrievalspeeds_exp1.jags", parEstFile = "Results/retrievalspeeds_exp1.txt",
                          posteriorFile = "Results/retrievalspeeds_exp1.RData", n.iter = 650000, n.chain = 3,
                          n.adapt = 300000, n.burnin=200000, n.thin=10, ppp=1000)

load("Results/retrievalspeeds_exp1.RData")
exp1_model <- fittedModel


## Exp2----
#phantom recollection tree: Pr for related pairs, Vr fixed at 0
exp2_data <- subset(rawdata, Exp==2, select=-(1:2)) 
exp2_model <- traitMPT(eqnfile = "RetrievalSpeed_missing_phantom.eqn", data = exp2_data,
                          modelfilename = "Results/retrievalspeeds_exp2.jags", parEstFile = "Results/retrievalspeeds_exp2.txt",
                          posteriorFile = "Results/retrievalspeeds_exp2.RData", n.iter = 650000, n.chain = 3,
                          n.adapt = 300000, n.burnin=200000, n.thin=10, ppp=1000)

load("Results/retrievalspeeds_exp2.RData")
exp2_model <- fittedModel

# Compare specific and gist memory across retrieval speeds within Experiment----
## Exp1----
params <- c("Vi","Vr","Gi","Gr")

# Create empty data frame to store results
speed_effects <- data.frame(
  parameter = character(),
  Speed1 = character(), 
  Speed2 = character(), 
  diff_mean = numeric(),
  diff_ratio = numeric(),
  diff_lower = numeric(),
  diff_upper = numeric(),
  stringsAsFactors = FALSE
)

# First handle regular parameters
for (param in params) {
  # Create and assign the transformed parameters
  diff <- transformedParameters(exp1_model,
                                list(paste0("diff=", param, "_int", "-", param, "_fast"),
                                     paste0("p=", param, "_int", ">", param, "_fast")),
                                level="group")
  diff_summary <- summary(diff)
  diff_summaryStat <- diff_summary[['statistics']]
  diff_summaryq <- diff_summary[['quantiles']]
  
  # Add row to data frame
  speed_effects <- rbind(speed_effects, data.frame(
    parameter = param,
    Spped1 = "int",
    Speed2 = "fast",
    diff_mean = diff_summaryStat["diff", "Mean"],
    diff_ratio = diff_summaryStat["p", "Mean"], 
    diff_lower = diff_summaryq["diff", "2.5%"],
    diff_upper = diff_summaryq["diff", "97.5%"],
    stringsAsFactors = FALSE
  ))
  
  # Create and assign the transformed parameters
  diff <- transformedParameters(exp1_model,
                                list(paste0("diff=", param, "_slow", "-", param, "_int"),
                                     paste0("p=", param, "_slow", ">", param, "_int")),
                                level="group")
  diff_summary <- summary(diff)
  diff_summaryStat <- diff_summary[['statistics']]
  diff_summaryq <- diff_summary[['quantiles']]
  
  # Add row to data frame
  speed_effects <- rbind(speed_effects, data.frame(
    parameter = param,
    Spped1 = "slow",
    Speed2 = "int",
    diff_mean = diff_summaryStat["diff", "Mean"],
    diff_ratio = diff_summaryStat["p", "Mean"], 
    diff_lower = diff_summaryq["diff", "2.5%"],
    diff_upper = diff_summaryq["diff", "97.5%"],
    stringsAsFactors = FALSE
  ))
  
  # Create and assign the transformed parameters
  diff <- transformedParameters(exp1_model,
                                list(paste0("diff=", param, "_slow", "-", param, "_fast"),
                                     paste0("p=", param, "_slow", ">", param, "_fast")),
                                level="group")
  diff_summary <- summary(diff)
  diff_summaryStat <- diff_summary[['statistics']]
  diff_summaryq <- diff_summary[['quantiles']]
  
  # Add row to data frame
  speed_effects <- rbind(speed_effects, data.frame(
    parameter = param,
    Spped1 = "slow",
    Speed2 = "fast",
    diff_mean = diff_summaryStat["diff", "Mean"],
    diff_ratio = diff_summaryStat["p", "Mean"], 
    diff_lower = diff_summaryq["diff", "2.5%"],
    diff_upper = diff_summaryq["diff", "97.5%"],
    stringsAsFactors = FALSE
  ))
}

## Exp2----
params <- c("Vi","Pr","Gi","Gr")

# Create empty data frame to store results
speed_effects <- data.frame(
  parameter = character(),
  Speed1 = character(), 
  Speed2 = character(), 
  diff_mean = numeric(),
  diff_ratio = numeric(),
  diff_lower = numeric(),
  diff_upper = numeric(),
  stringsAsFactors = FALSE
)

# First handle regular parameters
for (param in params) {
  # Create and assign the transformed parameters
  diff <- transformedParameters(exp2_model,
                                list(paste0("diff=", param, "_int", "-", param, "_fast"),
                                     paste0("p=", param, "_int", ">", param, "_fast")),
                                level="group")
  diff_summary <- summary(diff)
  diff_summaryStat <- diff_summary[['statistics']]
  diff_summaryq <- diff_summary[['quantiles']]
  
  # Add row to data frame
  speed_effects <- rbind(speed_effects, data.frame(
    parameter = param,
    Spped1 = "int",
    Speed2 = "fast",
    diff_mean = diff_summaryStat["diff", "Mean"],
    diff_ratio = diff_summaryStat["p", "Mean"], 
    diff_lower = diff_summaryq["diff", "2.5%"],
    diff_upper = diff_summaryq["diff", "97.5%"],
    stringsAsFactors = FALSE
  ))
  
  # Create and assign the transformed parameters
  diff <- transformedParameters(exp2_model,
                                list(paste0("diff=", param, "_slow", "-", param, "_int"),
                                     paste0("p=", param, "_slow", ">", param, "_int")),
                                level="group")
  diff_summary <- summary(diff)
  diff_summaryStat <- diff_summary[['statistics']]
  diff_summaryq <- diff_summary[['quantiles']]
  
  # Add row to data frame
  speed_effects <- rbind(speed_effects, data.frame(
    parameter = param,
    Spped1 = "slow",
    Speed2 = "int",
    diff_mean = diff_summaryStat["diff", "Mean"],
    diff_ratio = diff_summaryStat["p", "Mean"], 
    diff_lower = diff_summaryq["diff", "2.5%"],
    diff_upper = diff_summaryq["diff", "97.5%"],
    stringsAsFactors = FALSE
  ))
  
  # Create and assign the transformed parameters
  diff <- transformedParameters(exp2_model,
                                list(paste0("diff=", param, "_slow", "-", param, "_fast"),
                                     paste0("p=", param, "_slow", ">", param, "_fast")),
                                level="group")
  diff_summary <- summary(diff)
  diff_summaryStat <- diff_summary[['statistics']]
  diff_summaryq <- diff_summary[['quantiles']]
  
  # Add row to data frame
  speed_effects <- rbind(speed_effects, data.frame(
    parameter = param,
    Spped1 = "slow",
    Speed2 = "fast",
    diff_mean = diff_summaryStat["diff", "Mean"],
    diff_ratio = diff_summaryStat["p", "Mean"], 
    diff_lower = diff_summaryq["diff", "2.5%"],
    diff_upper = diff_summaryq["diff", "97.5%"],
    stringsAsFactors = FALSE
  ))
}


# Plot----
## Exp1----
Vi_500ms <- which(exp1_model$mptInfo$thetaUnique == "Vi_fast")
Vi_1000ms <- which(exp1_model$mptInfo$thetaUnique == "Vi_int")
Vi_2000ms <- which(exp1_model$mptInfo$thetaUnique == "Vi_slow")
Vr_500ms <- which(exp1_model$mptInfo$thetaUnique == "Vr_fast")
Vr_1000ms <- which(exp1_model$mptInfo$thetaUnique == "Vr_int")
Vr_2000ms <- which(exp1_model$mptInfo$thetaUnique == "Vr_slow")
Gi_500ms <- which(exp1_model$mptInfo$thetaUnique == "Gi_fast")
Gi_1000ms <- which(exp1_model$mptInfo$thetaUnique == "Gi_int")
Gi_2000ms <- which(exp1_model$mptInfo$thetaUnique == "Gi_slow")
Gr_500ms <- which(exp1_model$mptInfo$thetaUnique == "Gr_fast")
Gr_1000ms <- which(exp1_model$mptInfo$thetaUnique == "Gr_int")
Gr_2000ms <- which(exp1_model$mptInfo$thetaUnique == "Gr_slow")

#Split parameters for the groups into rows, for display purposes
#Memory parameters
R_500ms <- exp1_model$runjags$mcmc[,paste0("mean[", c(Vi_500ms, Vr_500ms, Gi_500ms, Gr_500ms), "]")]
R_1000ms <- exp1_model$runjags$mcmc[,paste0("mean[", c(Vi_1000ms, Vr_1000ms, Gi_1000ms, Gr_1000ms), "]")]
R_2000ms <- exp1_model$runjags$mcmc[,paste0("mean[", c(Vi_2000ms, Vr_2000ms, Gi_2000ms, Gr_2000ms), "]")]

#Create data frames for each row of parameters for each attention condition
mcmc.500ms <- data.frame(Condition = "1 = 500ms", do.call("rbind", R_500ms))
mcmc.1000ms <- data.frame(Condition = "2 = 1000ms", do.call("rbind", R_1000ms))
mcmc.2000ms <- data.frame(Condition = "3 = 2000ms", do.call("rbind", R_2000ms))
colnames(mcmc.500ms)[2:5] <- colnames(mcmc.1000ms)[2:5] <- colnames(mcmc.2000ms)[2:5] <-
  c("1. Vi", "2. Vr", "3. Gi", "4. Gr")

#Bind at each row the two attention conditions
mcmc.comb_Exp1 <- gather(rbind(mcmc.500ms, mcmc.1000ms, mcmc.2000ms), "Parameter", "Posterior", - Condition)

#Distribution Plot 
plot4 <-ggplot(mcmc.comb_Exp1, aes(x = Posterior, col=Condition, fill=Condition, lty=Condition)) +
  geom_density(alpha = .3) +
  facet_grid(.~Parameter)+
  coord_cartesian(xlim=c(0,1), ylim=c(0,20))+
  #scale_color_grey(start=.2, end=0)+
  #scale_fill_grey(start=.8,end=.1)+
  labs(title="Experiment 1", tag = "D") +
  scale_fill_manual(values=c("red", "blue", "yellow")) +
  ylab("Posterior density")+
  xlab(expression("Group-level parameter"~Phi(mu)~"on probability scale"))+
  theme_bw() + theme(legend.position="bottom") +
  theme(axis.text=element_text(size=16), axis.title=element_text(size=18),
        legend.title=element_text(size=18), legend.text=element_text(size=18), 
        strip.text.x=element_text(size=18))
plot4

## Exp2----
Vi_500ms <- which(exp2_model$mptInfo$thetaUnique == "Vi_fast")
Vi_1000ms <- which(exp2_model$mptInfo$thetaUnique == "Vi_int")
Vi_2000ms <- which(exp2_model$mptInfo$thetaUnique == "Vi_slow")
Pr_500ms <- which(exp2_model$mptInfo$thetaUnique == "Pr_fast")
Pr_1000ms <- which(exp2_model$mptInfo$thetaUnique == "Pr_int")
Pr_2000ms <- which(exp2_model$mptInfo$thetaUnique == "Pr_slow")
Gi_500ms <- which(exp2_model$mptInfo$thetaUnique == "Gi_fast")
Gi_1000ms <- which(exp2_model$mptInfo$thetaUnique == "Gi_int")
Gi_2000ms <- which(exp2_model$mptInfo$thetaUnique == "Gi_slow")
Gr_500ms <- which(exp2_model$mptInfo$thetaUnique == "Gr_fast")
Gr_1000ms <- which(exp2_model$mptInfo$thetaUnique == "Gr_int")
Gr_2000ms <- which(exp2_model$mptInfo$thetaUnique == "Gr_slow")

#Split parameters for the groups into rows, for display purposes
#Memory parameters
R_500ms <- exp2_model$runjags$mcmc[,paste0("mean[", c(Vi_500ms, Pr_500ms, Gi_500ms, Gr_500ms), "]")]
R_1000ms <- exp2_model$runjags$mcmc[,paste0("mean[", c(Vi_1000ms, Pr_1000ms, Gi_1000ms, Gr_1000ms), "]")]
R_2000ms <- exp2_model$runjags$mcmc[,paste0("mean[", c(Vi_2000ms, Pr_2000ms, Gi_2000ms, Gr_2000ms), "]")]

#Create data frames for each row of parameters for each attention condition
mcmc.500ms <- data.frame(Condition = "1 = 500ms", do.call("rbind", R_500ms))
mcmc.1000ms <- data.frame(Condition = "2 = 1000ms", do.call("rbind", R_1000ms))
mcmc.2000ms <- data.frame(Condition = "3 = 2000ms", do.call("rbind", R_2000ms))
colnames(mcmc.500ms)[2:5] <- colnames(mcmc.1000ms)[2:5] <- colnames(mcmc.2000ms)[2:5] <-
  c("1. Vi", "2. Pr", "3. Gi", "4. Gr")

#Bind at each row the two attention conditions
mcmc.comb_Exp2 <- gather(rbind(mcmc.500ms, mcmc.1000ms, mcmc.2000ms), "Parameter", "Posterior", - Condition)

#Distribution Plot 
plot5 <-ggplot(mcmc.comb_Exp2, aes(x = Posterior, col=Condition, fill=Condition, lty=Condition)) +
  geom_density(alpha = .3) +
  facet_wrap(~Parameter, nrow=1, scales="free_y")+ #own y-axis per parameter
  coord_cartesian(xlim=c(0,1))+
  #scale_color_grey(start=.2, end=0)+
  #scale_fill_grey(start=.8,end=.1)+
  labs(title="Experiment 2", tag = "E") +
  scale_fill_manual(values=c("red", "blue", "yellow")) +
  ylab("Posterior density")+
  xlab(expression("Group-level parameter"~Phi(mu)~"on probability scale"))+
  theme_bw() + theme(legend.position="bottom") +
  theme(axis.text=element_text(size=16), axis.title=element_text(size=18),
        legend.title=element_text(size=18), legend.text=element_text(size=18), 
        strip.text.x=element_text(size=18))
plot5
