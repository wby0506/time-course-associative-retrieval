##Code to generate MPT plots###

library(TreeBUGS)
library(ggplot2)
library(tidyr)

data <- read.csv("retrievalspeeds_mpt_SpeedWithin.csv")
exp1_data <- subset(data, Exp==1, select=-(1:2)) 
exp2_data <- subset(data, Exp==2, select=-(1:2)) 


####EXPERIMENT 1####

exp1_model <- traitMPT(eqnfile = "RetrievalSpeed_missing.eqn", data = exp1_data,
                       modelfilename = "Results/retrievalspeeds_exp1.jags", parEstFile = "Results/retrievalspeeds_exp1.txt",
                       posteriorFile = "Results/retrievalspeeds_exp1.RData", n.iter = 650000, n.chain = 3,
                       n.adapt = 300000, n.burnin=200000, n.thin=10, ppp=1000)

load("Results/retrievalspeeds_exp1.RData")
exp1_model <- fittedModel

####Compare specific and gist memory across retrieval speed conditions####

##Vi###

#1000ms-500ms
diff_Vi_int_fast <- transformedParameters(exp1_model, 
                                          transformedParameters = list("diff_Vi=Vi_int-Vi_fast", 
                                                                       "p=Vi_int>Vi_fast"),
                                          level="group")
summary(diff_Vi_int_fast) #M = 0.11 [-0.05, 0.27], p = 0.91

#2000ms-500ms
diff_Vi_slow_fast <- transformedParameters(exp1_model, 
                                           transformedParameters = list("diff_Vi=Vi_slow-Vi_fast", 
                                                                        "p=Vi_slow>Vi_fast"),
                                           level="group")
summary(diff_Vi_slow_fast) #M = 0.21 [0.04, 0.38], p = 0.99

#2000ms-1000ms
diff_Vi_slow_int <- transformedParameters(exp1_model, 
                                          transformedParameters = list("diff_Vi=Vi_slow-Vi_int", 
                                                                       "p=Vi_slow>Vi_int"),
                                          level="group")
summary(diff_Vi_slow_int) #M = 0.10 [-0.06, 0.26], p = 0.89


##Vr###

#1000ms-500ms
diff_Vr_int_fast <- transformedParameters(exp1_model, 
                                          transformedParameters = list("diff_Vr=Vr_int-Vr_fast", 
                                                                       "p=Vr_int>Vr_fast"),
                                          level="group")
summary(diff_Vr_int_fast) #M = 0.14 [-0.03, 0.31], p= 0.94

#2000ms-500ms
diff_Vr_slow_fast <- transformedParameters(exp1_model, 
                                           transformedParameters = list("diff_Vr=Vr_slow-Vr_fast", 
                                                                        "p=Vr_slow>Vr_fast"),
                                           level="group")
summary(diff_Vr_slow_fast) #M = 0.25 [0.06, 0.42], p = 1.00

#2000ms-1000ms
diff_Vr_slow_int <- transformedParameters(exp1_model, 
                                          transformedParameters = list("diff_Vr=Vr_slow-Vr_int", 
                                                                       "p=Vr_slow>Vr_int"),
                                          level="group")
summary(diff_Vr_slow_int) #M = 0.11 [-0.10, 0.32], p = 0.85


##Gi###

#1000ms-500ms
diff_Gi_int_fast <- transformedParameters(exp1_model, 
                                          transformedParameters = list("diff_Gi=Gi_int-Gi_fast", 
                                                                       "p=Gi_int>Gi_fast"),
                                          level="group")
summary(diff_Gi_int_fast) #M = 0.10 [-0.03, 0.25], p = 0.92

#2000ms-500ms
diff_Gi_slow_fast <- transformedParameters(exp1_model, 
                                           transformedParameters = list("diff_Gi=Gi_slow-Gi_fast", 
                                                                        "p=Gi_slow>Gi_fast"),
                                           level="group")
summary(diff_Gi_slow_fast) #M = -0.04 [-0.20, 0.12], p = 0.30

#2000ms-1000ms
diff_Gi_slow_int <- transformedParameters(exp1_model, 
                                          transformedParameters = list("diff_Gi=Gi_slow-Gi_int", 
                                                                       "p=Gi_slow>Gi_int"),
                                          level="group")
summary(diff_Gi_slow_int) #M = -0.14 [-0.29, -0.001], p = 0.02


##Gr###

#1000ms-500ms
diff_Gr_int_fast <- transformedParameters(exp1_model, 
                                          transformedParameters = list("diff_Gr=Gr_int-Gr_fast", 
                                                                       "p=Gr_int>Gr_fast"),
                                          level="group")
summary(diff_Gr_int_fast) #M = 0.19 [-0.01, 0.41], p = 0.97

#2000ms-500ms
diff_Gr_slow_fast <- transformedParameters(exp1_model, 
                                           transformedParameters = list("diff_Gr=Gr_slow-Gr_fast", 
                                                                        "p=Gr_slow>Gr_fast"),
                                           level="group")
summary(diff_Gr_slow_fast) #M = 0.08 [-0.14, 0.31], p = 0.77

#2000ms-1000ms
diff_Gr_slow_int <- transformedParameters(exp1_model, 
                                          transformedParameters = list("diff_Gr=Gr_slow-Gr_int", 
                                                                       "p=Gr_slow>Gr_int"),
                                          level="group")
summary(diff_Gr_slow_int) #M = -0.11 [-0.33, 0.10], p = 0.14

# Plot----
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
mcmc.500ms <- data.frame(Lag = "500ms", do.call("rbind", R_500ms))
mcmc.1000ms <- data.frame(Lag  = "1000ms", do.call("rbind", R_1000ms))
mcmc.2000ms <- data.frame(Lag  = "2000ms", do.call("rbind", R_2000ms))
colnames(mcmc.500ms)[2:5] <- colnames(mcmc.1000ms)[2:5] <- colnames(mcmc.2000ms)[2:5] <-
  c("Vi", "Vr", "Gi", "Gr")

#Bind at each row the two attention conditions
mcmc.comb <- gather(rbind(mcmc.500ms, mcmc.1000ms, mcmc.2000ms), "Parameter", "Posterior", - Lag)
mcmc.comb$Parameter <- factor(mcmc.comb$Parameter,
                              levels=c("Vi", "Vr", "Gi", "Gr"),
                              labels=c("Vi", "Vr", "Gi", "Gr"))
mcmc.comb$Lag <- factor(mcmc.comb$Lag,
                        levels=c("500ms", "1000ms", "2000ms"),
                        labels=c("500ms", "1000ms", "2000ms"))


#Distribution Plot 
plot1 <-ggplot(mcmc.comb, aes(x = Posterior, col=Lag, fill=Lag, lty=Lag)) +
  geom_density(alpha = .3) +
  facet_grid(.~Parameter)+
  coord_cartesian(xlim=c(0,1), ylim=c(0,20))+
  #scale_color_grey(start=.2, end=0)+
  scale_fill_grey(start=.8,end=.1)+
  #labs(title="Experiment 1 (Response Deadline = 1.5s)", tag = "A") +
  #scale_fill_manual(values=c("red", "blue", "yellow")) +
  labs(tag="A")+
  ylab("Posterior density")+
  xlab(expression("Group-level parameter"~Phi(mu)~"on probability scale"))+
  theme_bw() + theme(legend.position="top") +
  theme(axis.text.x=element_text(size=10), axis.title=element_text(size=14),
        axis.text.y=element_text(size=12),
        #axis.text.y=element_blank(),
        plot.tag = element_text(size=16, face="bold"),
        panel.spacing.x = unit(1, "lines"),
        legend.title=element_text(size=14), legend.text=element_text(size=14), 
        strip.text.x=element_text(size=14))
plot1


##Difference contrasts###

#M = 0.19 [-0.01, 0.41]

diff_sum <- data.frame(
  Parameter = rep(c("Vi","Vr","Gi","Gr"), each = 3),
  Contrast  = rep(c("1000-500", "2000-500", "2000-1000"), times = 4),
  mean      = c(0.11, 0.21, 0.10, 0.14, 0.25, 0.11, 0.10, -0.04, -0.14, 0.19, 0.08, -0.11),
  lower     = c(-0.05, 0.04, -0.06, -0.03, 0.06, -0.10, -0.03, -0.20, -0.29, -0.01, -0.14, -0.33),
  upper     = c(0.27, 0.38, 0.26, 0.31, 0.42, 0.32, 0.25, 0.12, -0.001, 0.41, 0.31, 0.10)
)

diff_sum$Parameter <- factor(diff_sum$Parameter, levels=c("Vi","Vr","Gi","Gr"))
diff_sum$Contrast  <- factor(diff_sum$Contrast, levels=c("1000-500","2000-500","2000-1000"))
diff_sum$credible  <- with(diff_sum, !(lower <= 0 & upper >= 0))  # TRUE if CrI excludes 0

library(ggplot2)

plot_diff <- ggplot(diff_sum, aes(x = mean, y = Contrast)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(aes(xmin = lower, xmax = upper, alpha = credible), height = 0.15) +
  geom_point(aes(alpha = credible), size = 2) +
  scale_alpha_manual(values = c(`FALSE` = 0.35, `TRUE` = 1), guide = "none") +
  facet_grid(. ~ Parameter) +
  coord_cartesian(xlim = c(-0.5, 0.5)) +
  labs(x = "Posterior \u0394 (95% CI)", y = "Contrast") +
  labs(tag="B") +
  theme_bw() +
  theme(strip.text.x=element_text(size=14),
        #strip.text.x = element_blank(),       # don’t repeat facet strips (top plot has them)
        plot.tag = element_text(size=16, face="bold"),
        panel.spacing.x = unit(1, "lines"),
        axis.text.x  = element_text(size=10),
        axis.text.y  = element_text(size=12),
        axis.title = element_text(size=14)
  )
plot_diff

# Combine plots
library(patchwork)

combined <- plot1 / plot_diff + plot_layout(heights = c(3, 2))

combined
ggsave("retr_speed_MPT_Exp1_params.png", plot=combined, w=10, h=6, dpi=300)


####EXPERIMENT 2####

exp2_model <- traitMPT(eqnfile = "RetrievalSpeed_missing_phantom.eqn", data = exp2_data,
                       modelfilename = "Results/retrievalspeeds_exp2.jags", parEstFile = "Results/retrievalspeeds_exp2.txt",
                       posteriorFile = "Results/retrievalspeeds_exp2.RData", n.iter = 650000, n.chain = 3,
                       n.adapt = 300000, n.burnin=200000, n.thin=10, ppp=1000)

load("Results/retrievalspeeds_exp2.RData")
exp2_model <- fittedModel

####Compare specific and gist memory across retrieval speed conditions####

##Vi###

#1000ms-500ms
diff_Vi_int_fast <- transformedParameters(exp2_model, 
                                          transformedParameters = list("diff_Vi=Vi_int-Vi_fast", 
                                                                       "p=Vi_int>Vi_fast"),
                                          level="group")
summary(diff_Vi_int_fast)

#2000ms-500ms
diff_Vi_slow_fast <- transformedParameters(exp2_model, 
                                           transformedParameters = list("diff_Vi=Vi_slow-Vi_fast", 
                                                                        "p=Vi_slow>Vi_fast"),
                                           level="group")
summary(diff_Vi_slow_fast)

#2000ms-1000ms
diff_Vi_slow_int <- transformedParameters(exp2_model, 
                                          transformedParameters = list("diff_Vi=Vi_slow-Vi_int", 
                                                                       "p=Vi_slow>Vi_int"),
                                          level="group")
summary(diff_Vi_slow_int)


##Pr###

#1000ms-500ms
diff_Pr_int_fast <- transformedParameters(exp2_model, 
                                          transformedParameters = list("diff_Pr=Pr_int-Pr_fast", 
                                                                       "p=Pr_int>Pr_fast"),
                                          level="group")
summary(diff_Pr_int_fast)

#2000ms-500ms
diff_Pr_slow_fast <- transformedParameters(exp2_model, 
                                           transformedParameters = list("diff_Pr=Pr_slow-Pr_fast", 
                                                                        "p=Pr_slow>Pr_fast"),
                                           level="group")
summary(diff_Pr_slow_fast)

#2000ms-1000ms
diff_Pr_slow_int <- transformedParameters(exp2_model, 
                                          transformedParameters = list("diff_Pr=Pr_slow-Pr_int", 
                                                                       "p=Pr_slow>Pr_int"),
                                          level="group")
summary(diff_Pr_slow_int)


##Gi###

#1000ms-500ms
diff_Gi_int_fast <- transformedParameters(exp2_model, 
                                          transformedParameters = list("diff_Gi=Gi_int-Gi_fast", 
                                                                       "p=Gi_int>Gi_fast"),
                                          level="group")
summary(diff_Gi_int_fast)

#2000ms-500ms
diff_Gi_slow_fast <- transformedParameters(exp2_model, 
                                           transformedParameters = list("diff_Gi=Gi_slow-Gi_fast", 
                                                                        "p=Gi_slow>Gi_fast"),
                                           level="group")
summary(diff_Gi_slow_fast)

#2000ms-1000ms
diff_Gi_slow_int <- transformedParameters(exp2_model, 
                                          transformedParameters = list("diff_Gi=Gi_slow-Gi_int", 
                                                                       "p=Gi_slow>Gi_int"),
                                          level="group")
summary(diff_Gi_slow_int)


##Gr###

#1000ms-500ms
diff_Gr_int_fast <- transformedParameters(exp2_model, 
                                          transformedParameters = list("diff_Gr=Gr_int-Gr_fast", 
                                                                       "p=Gr_int>Gr_fast"),
                                          level="group")
summary(diff_Gr_int_fast)

#2000ms-500ms
diff_Gr_slow_fast <- transformedParameters(exp2_model, 
                                           transformedParameters = list("diff_Gr=Gr_slow-Gr_fast", 
                                                                        "p=Gr_slow>Gr_fast"),
                                           level="group")
summary(diff_Gr_slow_fast)

#2000ms-1000ms
diff_Gr_slow_int <- transformedParameters(exp2_model, 
                                          transformedParameters = list("diff_Gr=Gr_slow-Gr_int", 
                                                                       "p=Gr_slow>Gr_int"),
                                          level="group")
summary(diff_Gr_slow_int)

# Plot----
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
mcmc.500ms <- data.frame(Lag = "500ms", do.call("rbind", R_500ms))
mcmc.1000ms <- data.frame(Lag  = "1000ms", do.call("rbind", R_1000ms))
mcmc.2000ms <- data.frame(Lag  = "2000ms", do.call("rbind", R_2000ms))
colnames(mcmc.500ms)[2:5] <- colnames(mcmc.1000ms)[2:5] <- colnames(mcmc.2000ms)[2:5] <-
  c("Vi", "Pr", "Gi", "Gr")

#Bind at each row the two attention conditions
mcmc.comb <- gather(rbind(mcmc.500ms, mcmc.1000ms, mcmc.2000ms), "Parameter", "Posterior", - Lag)
mcmc.comb$Parameter <- factor(mcmc.comb$Parameter,
                              levels=c("Vi", "Pr", "Gi", "Gr"),
                              labels=c("Vi", "Pr", "Gi", "Gr"))
mcmc.comb$Lag <- factor(mcmc.comb$Lag,
                        levels=c("500ms", "1000ms", "2000ms"),
                        labels=c("500ms", "1000ms", "2000ms"))


#Distribution Plot 
plot1 <-ggplot(mcmc.comb, aes(x = Posterior, col=Lag, fill=Lag, lty=Lag)) +
  geom_density(alpha = .3) +
  facet_wrap(~Parameter, nrow=1, scales="free_y")+ #own y-axis per parameter
  coord_cartesian(xlim=c(0,1))+
  #scale_color_grey(start=.2, end=0)+
  scale_fill_grey(start=.8,end=.1)+
  #labs(title="Experiment 2 (Response Deadline = 1.5s)", tag = "A") +
  #scale_fill_manual(values=c("red", "blue", "yellow")) +
  labs(tag="A")+
  ylab("Posterior density")+
  xlab(expression("Group-level parameter"~Phi(mu)~"on probability scale"))+
  theme_bw() + theme(legend.position="top") +
  theme(axis.text.x=element_text(size=10), axis.title=element_text(size=14),
        axis.text.y=element_text(size=12),
        #axis.text.y=element_blank(),
        plot.tag = element_text(size=16, face="bold"),
        panel.spacing.x = unit(1, "lines"),
        legend.title=element_text(size=14), legend.text=element_text(size=14), 
        strip.text.x=element_text(size=14))
plot1


##Difference contrasts###

#M = 0.19 [-0.01, 0.41]

#posterior mean and 95% interval of each contrast, from the transformed parameters above
ct <- c("1000-500" = "int_fast", "2000-500" = "slow_fast", "2000-1000" = "slow_int")
diff_sum <- do.call(rbind, lapply(c("Vi","Pr","Gi","Gr"), function(p) do.call(rbind, lapply(names(ct), function(k) {
  s <- summary(get(paste0("diff_", p, "_", ct[k])))
  d <- paste0("diff_", p)
  data.frame(Parameter = p, Contrast = k, mean = s$statistics[d, "Mean"],
             lower = s$quantiles[d, "2.5%"], upper = s$quantiles[d, "97.5%"])
}))))

diff_sum$Parameter <- factor(diff_sum$Parameter, levels=c("Vi","Pr","Gi","Gr"))
diff_sum$Contrast  <- factor(diff_sum$Contrast, levels=c("1000-500","2000-500","2000-1000"))
diff_sum$credible  <- with(diff_sum, !(lower <= 0 & upper >= 0))  # TRUE if CrI excludes 0

library(ggplot2)

plot_diff <- ggplot(diff_sum, aes(x = mean, y = Contrast)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(aes(xmin = lower, xmax = upper, alpha = credible), height = 0.15) +
  geom_point(aes(alpha = credible), size = 2) +
  scale_alpha_manual(values = c(`FALSE` = 0.35, `TRUE` = 1), guide = "none") +
  facet_grid(. ~ Parameter) +
  coord_cartesian(xlim = c(-0.5, 0.5)) +
  labs(x = "Posterior \u0394 (95% CI)", y = "Contrast") +
  labs(tag="B") +
  theme_bw() +
  theme(strip.text.x=element_text(size=14),
        #strip.text.x = element_blank(),       # don’t repeat facet strips (top plot has them)
        plot.tag = element_text(size=16, face="bold"),
        panel.spacing.x = unit(1, "lines"),
        axis.text.x  = element_text(size=10),
        axis.text.y  = element_text(size=12),
        axis.title = element_text(size=14)
  )
plot_diff

# Combine plots
library(patchwork)

combined <- plot1 / plot_diff + plot_layout(heights = c(3, 2))

combined
ggsave("retr_speed_MPT_Exp2_params.png", plot=combined, w=10, h=6, dpi=300)
