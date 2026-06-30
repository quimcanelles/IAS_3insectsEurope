#####################################################-
### C2. Models ###

#library
library(ggplot2); library(ggrepel); library(RColorBrewer); library(dplyr); library(tidyverse); library(cluster); library(gridExtra);
library(lme4); library(lmerTest);library(corrplot); library(ggsignif); library(car); library(broom); library(MuMIn)
library(AICcmodavg); library(glmmTMB); library(optimx); library(lme4); library(vegan)

#Sp
isp = "Vespa velutina"; isp.v2 = "VesVel"; FirstCountry = "France"
isp = "Cydalima perspectalis"; isp.v2 = "CydPer"; FirstCountry = "Germany"
isp = "Halyomorpha halys"; isp.v2 = "HalyoHaly"; FirstCountry = c("Switzerland","Liechtenstein")


#load
source("scripts/funcs.R")
data_df <- read.csv(paste0("dades/ModelData/modeldataclean_",isp.v2,".csv"),stringsAsFactor=F)
atemp_df <- read.csv(paste0("dades/ModelData/modeldataatemp_",isp.v2,".csv"),stringsAsFactor=F)


#Arrange df
data_df = filter(data_df, country!=FirstCountry)
# data_df <- data_df %>%  rename(
#     mgmtUSD = MGMT_Raw_cost_estimate_2017_USD_exchange_rate,  mgmtPPP = MGMT_Raw_cost_estimate_2017_USD_PPP,
#     mgmtUSD_peryear = MGMT_Cost_estimate_per_year_2017_USD_exchange_rate,   mgmtPPP_peryear = MGMT_Cost_estimate_per_year_2017_USD_PPP,
#     prevUSD = PREV_Raw_cost_estimate_2017_USD_exchange_rate,  prevPPP = PREV_Raw_cost_estimate_2017_USD_PPP,
#     prevUSD_peryear = PREV_Cost_estimate_per_year_2017_USD_exchange_rate,   prevPPP_peryear = PREV_Cost_estimate_per_year_2017_USD_PPP,
#     mgmtUSD_log = MGMT_Raw_cost_estimate_2017_USD_exchange_rate_log,  mgmtPPP_log = MGMT_Raw_cost_estimate_2017_USD_PPP_log,
#     mgmtUSD_peryear_log = MGMT_Cost_estimate_per_year_2017_USD_exchange_rate_log,   mgmtPPP_peryear_log = MGMT_Cost_estimate_per_year_2017_USD_PPP_log,
#     prevUSD_log = PREV_Raw_cost_estimate_2017_USD_exchange_rate_log,  prevPPP_log = PREV_Raw_cost_estimate_2017_USD_PPP_log,
#     prevUSD_peryear_log = PREV_Cost_estimate_per_year_2017_USD_exchange_rate_log,   prevPPP_peryear_log = PREV_Cost_estimate_per_year_2017_USD_PPP_log)

#Reescale
data_df_scaled <- data_df
cols_to_scale <- setdiff(names(data_df_scaled), c("country", "year", "presence", "min_dist_binomial"))
data_df_scaled[cols_to_scale] <- scale(data_df_scaled[cols_to_scale])
data_df_scaled$presence <- factor(data_df_scaled$presence, levels = c(0, 1))
data_df_scaled$min_dist_binomial <- factor(data_df_scaled$min_dist_binomial, levels = c(0,1))

#weight
# weights <- ifelse(data_df_scaled$presence == 1, 
#                   sum(data_df_scaled$presence == 0)/sum(data_df_scaled$presence == 1),1)
data_df_scaled$obs_id <- 1:nrow(data_df_scaled) #random intercept for obsrvation to control overdispersion

#Function boxplot
create_boxplot <- function(dades, y_var) {
  p <- ggplot(dades, aes(x = factor(presence), y = .data[[y_var]], fill = factor(presence))) +
    geom_boxplot() +
    labs(x = "Presence", y = y_var, title = paste("Boxplot of", y_var, "by Presence")) +
    theme_minimal()
  
  return(p)
}

# Function to calculate contribution
get_logLik <- function(formula) {
  model <- glmer(formula, family = binomial, data = data_df_scaled,
                 control = glmerControl(optimizer = "optimx", optCtrl = list(method = "nlminb")))
  as.numeric(logLik(model))
}



################################-
#### 1. Correlation and VIF ####
#@ For VesVel Habitat is removed
names(data_df)

###Correlation
cor_matrix <- round(cor(na.omit(data_df_scaled[, c("min_dist2_log", "SDMmax_log", "SDMarea_th5_log", #"Habitat",
                                                 "PRE_mgmt_log", "POST_mgmt_log",
                                                 "Survey_log","gdp", "PopDensity_log", "AirTourism_paired_log", "SharedKm_paired_log","nRoads_paired",
                                                 "import_paired_log","TotalImports",
                                                 "b2004_common_log","b2004_direct_log")])),3)
corrplot(cor_matrix, method = "color")

#GDP or TotalImports -> GDP, ja que usarem import_paired en comptes de TotalImports
#Roads or sharedkm -> Sharedkm
#mgmt or prev -> Prev or both

###VIF
model <- glmer(presence ~ min_dist_binomial+SDMarea_th5_log+Habitat+
                 PRE_mgmt_log+ POST_mgmt_log +
                 Survey_log+gdp+PopDensity_log+AirTourism_paired_log+SharedKm_paired_log + import_paired_log + b2004_direct_log + #consider if rm gdp
                 (1 | country) + (1 | year) + (1|obs_id) ,family = binomial, data = data_df_scaled) #weights = weights, 
vif(model)




#### 2. Model GLMER binomial ####
##### Model tot junt 
#Data_df
mod02 <- glmer(presence ~ min_dist_binomial+SDMarea_th5_log+Habitat_log+
                 PRE_mgmt_log+ POST_mgmt_log +
                 Survey_log+gdp+PopDensity_log+AirTourism_paired_log+SharedKm_paired_log + import_paired_log + b2004_direct_log +
                 (1 | country) + (1 | year) +(1|obs_id), family = binomial, data = data_df_scaled,
               control = glmerControl(optimizer = "optimx", optCtrl = list(method = "nlminb"))); summary(mod02)

#bootstrapping
n_boot <- 100
results <- list()
ctrl <- lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))

for (i in 1:n_boot) {
  pos <- data_df_scaled %>% filter(presence == 1)
  neg <- data_df_scaled %>% filter(presence == 0) %>% sample_n(nrow(pos))
  boot_sample <- bind_rows(pos, neg)
  
  fit <- tryCatch({
    glmer(presence ~ min_dist_binomial + SDMarea_th5_log + prevUSD_log + Survey_log + PopDensity_log + Habitat_log + #mgmtUSD_log + 
            gdp + AirTourism_paired_log + SharedKm_paired_log + import_paired_log + b2004_direct_log + (1|country) + (1|year),
          family = binomial, data = boot_sample, control = ctrl)
  }, error = function(e) NULL)
  
  if (!is.null(fit)) {
    results[[length(results) + 1]] <- fixef(fit)
  }
}


## Bootstraping results
coef_matrix <- do.call(rbind, results) #Coefficient
coef_means <- apply(coef_matrix, 2, mean)

coef_pvals <- apply(coef_matrix, 2, function(x) { # p-valor bootstrap (bilateral)
  2 * min(mean(x > 0), mean(x < 0))
})

coef_ci <- apply(coef_matrix, 2, quantile, probs = c(0.025, 0.975)) #CI

summary_df <- data.frame(Coef = coef_means,CI_lower = coef_ci[1, ],CI_upper = coef_ci[2, ],p_boot = coef_pvals,
                         Significant = (coef_ci[1, ] > 0) | (coef_ci[2, ] < 0)); print(round(summary_df, 3))




#Plots
ggplot(data_df_scaled, aes(x = factor(min_dist_binomial), fill = factor(presence))) + geom_bar(position = "fill")
create_boxplot(data_df_scaled, "min_dist2")
create_boxplot(data_df_scaled, "SDMarea_th5_log")
create_boxplot(data_df_scaled, "Habitat_log")
create_boxplot(data_df_scaled, "mgmtUSD_log")
create_boxplot(data_df_scaled, "prevUSD_log")
create_boxplot(data_df_scaled, "Survey_log")
create_boxplot(data_df_scaled, "gdp")
create_boxplot(data_df_scaled, "PopDensity_log")
create_boxplot(data_df_scaled, "AirTourism_paired_log")
create_boxplot(data_df_scaled, "SharedKm_paired_log")
create_boxplot(data_df_scaled, "import_paired_log")






#### 3. Models per grups de variables ####
##### Op2. Variance partitioning ####
#Separate by group of drivers
nat = data_df_scaled %>% dplyr::select(min_dist_binomial,SDMarea_th5_log,Habitat_log) #,Habitat_log
ant = data_df_scaled %>% dplyr::select(Survey_log,gdp,PopDensity_log,AirTourism_paired_log,SharedKm_paired_log, import_paired_log )
ctrl = data_df_scaled %>% dplyr::select(PRE_mgmt_log,POST_mgmt_log)
hist = data_df_scaled %>% dplyr::select(b2004_direct_log)
Y = as.numeric(data_df_scaled$presence)

# Executa el variance partitioning
varp <- varpart(Y, nat, ant, ctrl)
plot(varp, bg = c("lightblue", "orange", "lightgreen"), Xnames = c("Natural", "Anthropogenic", "Control"))
print(varp)

varp <- varpart(Y, nat, ant, ctrl, hist)
plot(varp, bg = c("lightblue", "orange", "lightgreen","red"), Xnames = c("Natural", "Anthropogenic", "Control","Hist"))
print(varp)

#Models
anova.cca(rda(Y, nat), permutations = 9999)  # Natural
anova.cca(rda(Y, ant), permutations = 9999)  # Anthropogenic
anova.cca(rda(Y, ctrl), permutations = 9999) # Control

anova.cca(rda(Y, cbind(nat, ant)), permutations = 9999)  # Nat + Ant
anova.cca(rda(Y, cbind(nat, ant, ctrl)), permutations = 9999)  # FULL: Nat + Ant + Cont

# Comparació directa: Aporta significativament CONTROL?
anova.cca(rda(Y, ctrl, cbind(ant, nat)), permutations = 9999)  # Nat|Ant+Ctrl







#### 4. Variable importance ####
##### Op2. Leave 1 out Dev Analysis ####

predictors <- c("min_dist_binomial", "SDMarea_th5_log", "Habitat_log",
                "PRE_mgmt_log","POST_mgmt_log", "Survey_log", "gdp", "PopDensity_log",
                "AirTourism_paired_log", "SharedKm_paired_log", "import_paired_log")

#Model nul
null_model <- glmer(presence ~ 1 + (1 | country) + (1 | year) + (1 | obs_id),
                    family = binomial, data = data_df_scaled,
                    control = glmerControl(optimizer = "optimx", optCtrl = list(method = "nlminb")))
logLik_null <- as.numeric(logLik(null_model))


# Model full
full_model <- glmer(as.formula(paste("presence ~", paste(predictors, collapse = " + "), 
                                     "+ (1 | country) + (1 | year) + (1 | obs_id)")), family = binomial, data = data_df_scaled,
                    control = glmerControl(optimizer = "optimx", optCtrl = list(method = "nlminb")))
logLik_full <- as.numeric(logLik(full_model))


# Loop for each driver
results <- data.frame(predictor = predictors, independent = NA, conjoint = NA)

for (i in seq_along(predictors)) {
  p <- predictors[i]
  
  # Without predictor (independent contribution)
  formula_minus <- as.formula(paste("presence ~", 
                                    paste(setdiff(predictors, p), collapse = " +"), 
                                    "+ (1 | country) + (1 | year) + (1 | obs_id)"))
  logLik_minus <- get_logLik(formula_minus)
  
  # Only predictor (Conjoint contribution)
  formula_single <- as.formula(paste("presence ~", p, 
                                     "+ (1 | country) + (1 | year) + (1 | obs_id)"))
  logLik_single <- get_logLik(formula_single)
  
  # Contributions
  results$independent[i] <- 100 * (logLik_full - logLik_minus) / (logLik_full - logLik_null)
  results$conjoint[i]    <- 100 * (logLik_single - logLik_null) / (logLik_full - logLik_null)
}

save(results, file=paste0("outputs/models/VarPart_Importance_",isp.v2,".RData"))
load(paste0("C:/Users/quimc/OneDrive - udl.cat/UdG/StudyCases/outputs/models/VarPart_Importance_",isp.v2,".RData"))

#Plot
results_long <- pivot_longer(results, cols = c("independent", "conjoint"), names_to = "type", values_to = "value")

ggplot(results_long, aes(x = reorder(predictor, -value), y = value, fill = type)) +
  geom_col(position = "dodge") +
  labs(x = "Predictor", y = "Contribution to deviance explained (%)",
       title = "Relative importance of predictors") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))





