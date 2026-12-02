rm(list=ls())
library(meta)
library(metafor)
library(ggplot2)
library(readxl)
library(tidyverse)
#install.packages("devtools")
devtools::install_github("MathiasHarrer/dmetar") 
devtools::install_github("MathiasHarrer/dmetar") 
library(devtools)
library(dplyr)
library(clubSandwich)
library(dmetar)

setwd("/Users/ke24664/Library/CloudStorage/OneDrive-UniversityofBristol/PhD Bristol Technical/FSW Review/Stigma Analyses")
sheet_names <- excel_sheets("Analysis stigma data_19Nov2026_final.xlsx")
sheet_names
  

## Stigma_dat <- read_excel("Analysis stigma data_26Feb2026_final.xlsx", sheet = "All data")

Stigma_dat <- read_excel("Analysis stigma data_19Nov2026_final.xlsx", sheet = "All data")


Stigma_dat$best_estimate <- as.numeric(Stigma_dat$best_estimate)
Stigma_dat$best_ci_lower <- as.numeric(Stigma_dat$best_ci_lower)
Stigma_dat$best_ci_upper <- as.numeric(Stigma_dat$best_ci_upper)

class(Stigma_dat$exposed_perc)
class(Stigma_dat$stigma_source)
Stigma_dat$exposed_perc = as.numeric(Stigma_dat$exposed_perc)
Stigma_dat$exposed_percentage = round(Stigma_dat$exposed_perc * 100, digits=2)
Stigma_dat$exposed_num = as.numeric(Stigma_dat$exposed_num)
Stigma_dat$exposed_total_analysed = as.numeric(Stigma_dat$exposed_total_analysed)


Stigma_dat$stigma_source = as.factor(Stigma_dat$stigma_source)
Stigma_dat$stigma_form = as.factor(Stigma_dat$stigma_form)
Stigma_dat$perpetrator = as.factor(Stigma_dat$perpetrator)
Stigma_dat$exposure_tf_bin = as.factor(Stigma_dat$exposure_tf_bin)
Stigma_dat$ES_estimates = as.factor(Stigma_dat$ES_estimates)
#Stigma_dat$study = as.factor(Stigma_dat$study)


Stigma_dat$period <- factor(Stigma_dat$period, levels = c(1,2), labels = c("2010-2017", "2018-2025"))

# Transforming the ORs and CI 
Stigma_dat$log_or = log(Stigma_dat$best_estimate)
Stigma_dat$log_ll = log(Stigma_dat$best_ci_lower)
Stigma_dat$log_ul = log(Stigma_dat$best_ci_upper)

# Generating the variance variable
Stigma_dat$var = (((Stigma_dat$log_ul - Stigma_dat$log_ll)/3.92)^2)
Stigma_dat$var2 = (-(Stigma_dat$best_ci_lower - Stigma_dat$best_estimate)/1.96)^2


Stigma_testing <-subset(Stigma_dat, outcome=="HIV testing")

Stigma_prev <-subset(Stigma_dat, outcome=="HIV status")  

Stigma_ART <-subset(Stigma_dat, outcome=="ART use")

Stigma_vls <-subset(Stigma_dat, outcome=="Viral suppression")   

Stigma_adherence <-subset(Stigma_dat, outcome=="ART adherence")   


## Descriptive statistics
table(Stigma_dat$exposure_tf_bin) 
table(Stigma_dat$exposure_type2, Stigma_dat$outcome)
table(Stigma_dat$perpetrator, Stigma_dat$outcome)
table(Stigma_dat$stigma_type2, Stigma_dat$outcome)
table(Stigma_dat$comparator)

# Estimating median stigma proportion - all estimates

Stigma_prop <- subset(Stigma_dat, exposed_num >0)
median(Stigma_prop$exposed_perc, na.rm = TRUE)
quantile(Stigma_prop$exposed_perc, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)


Stigma_prop %>%
  group_by(exposure_tf_bin) %>%
  summarise(
    median = median(exposed_perc, na.rm = TRUE),
    Q1 = quantile(exposed_perc, 0.25, na.rm = TRUE),
    Q3 = quantile(exposed_perc, 0.75, na.rm = TRUE)
  )

Stigma_prop %>%
  group_by(stigma_form) %>%
  summarise(
    median = median(exposed_perc, na.rm = TRUE),
    Q1 = quantile(exposed_perc, 0.25, na.rm = TRUE),
    Q3 = quantile(exposed_perc, 0.75, na.rm = TRUE)
  )


# Estimating median stigma proportion - single estimate per study
values <- c(
  97.00, 67.40, 79.78, 61.60, 78.97, 12.60, 8.91, 48.58, 14.90,
  58.00, 43.88, 30.23, 55.50, 59.43, 63.24, 47.80, 63.10, 68.92,
  13.49, 33.71, 34.70, 30.60, 11.23, 3.24, 48.36, 33.20, 32.27,
  56.09, 44.53, 29.00
)

quantile(values, probs = c(0.25, 0.5, 0.75))

# Ever

values_ever <- c(
  67.40, 79.78, 61.60, 78.97, 12.60, 8.91, 48.58, 14.90,
  58.00, 30.23, 55.50, 59.43, 47.80, 63.10, 68.92,
  13.49, 33.71, 34.70, 30.60, 11.23, 48.36, 33.20, 32.27,
  56.09, 44.53, 29.00
)

quantile(values_ever, probs = c(0.25, 0.5, 0.75))

# recent

values_recent <- c(
  97.00, 43.88, 63.24, 3.24
)

quantile(values_recent, probs = c(0.25, 0.5, 0.75))
  
# Overall pooled stigma proportions and by subgroups

Stigma_prop <- read_excel("Analysis stigma data_31Mar2025.xlsx", sheet = "Stigma Prop")
Stigma_prop$exposed_num = as.numeric(Stigma_prop$exposed_num)
Stigma_prop$exposed_total_analysed = as.numeric(Stigma_prop$exposed_total_analysed)
stigma_prop <- subset(Stigma_prop, exposed_num != "NA")



m.prop <- metaprop(event = exposed_num,
                   n = exposed_total_analysed,
                   studlab = study,
                   data = stigma_prop,
                   subgroup = stigma_source,
                   subgroup.name = "Stigma types",
                   method = "Inverse",
                   sm = "PRAW",
                   common = FALSE,
                   random = TRUE,
                   method.random.ci = "HK",
                   title = "Stigma Proportion")
summary(m.prop)
forest(m.prop)

Stigma_prop <- subset(Stigma_dat, exposed_num >0)
Stigma_prop <- subset(Stigma_prop, estimate_num !=1)


prop_data <- escalc(
  measure = "PLO",     # logit transformed proportion
  xi = exposed_num,
  ni = exposed_total_analysed,
  data = Stigma_prop
)

prop_model <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/estimate_num,
  data = prop_data,
  method = "REML"
)

summary(prop_model)
predict(prop_model, transf = transf.ilogit)

sigma2 <- prop_model$sigma2
mean_vi <- mean(prop_model$vi)
total_var <- sum(sigma2) + mean_vi
I2 <- 100 * sum(sigma2) / total_var


png(file = "Stigma_prop.png", width = 22000, height = 10000, res = 500, pointsize = 50)

forest(
  prop_model,
  slab = paste(Stigma_prop$study, Stigma_prop$estimate_num),
  transf = transf.ilogit,
  xlab = "Prevalence of Stigma"
)
dev.off()

# Stigma proportions by time frame

m.prop <- metaprop(event = exposed_num,
                   n = exposed_total_analysed,
                   studlab = study,
                   data = stigma_prop,
                   subgroup = exposure_tf_bin,
                   subgroup.name = "Stigma timeframe",
                   method = "Inverse",
                   sm = "PRAW",
                   common = FALSE,
                   random = TRUE,
                   method.random.ci = "HK",
                   title = "Stigma Proportion")
summary(m.prop)
forest(m.prop)


##################################################### VOTE COUNTING - Sign test #######################################

## HIV status
binom.test(x = 9, n = 13, p = 0.5, alternative = "two.sided")
# p-value = 0.02246
# 95% CI: 0.5455 to 0.9808

## HIV testing
binom.test(x = 9, n = 16, p = 0.5, alternative = "two.sided")
# p-value = 0.8036
# 95% CI: 0.299 to 0.802

## ART use
binom.test(x = 4, n = 6, p = 0.5, alternative = "two.sided")
# p-value = 0.6873
# 95% CI: 0.223 to 0.957

## ART adherence
binom.test(x = 4, n = 8, p = 0.5, alternative = "two.sided")
# p-value = 0.6873
# 95% CI: 0.043 to 0.777

## Viral suppression
binom.test(x = 5, n = 9, p = 0.5, alternative = "two.sided")
# p-value = 1
# 95% CI: 0.137 to 0.788


##################################################### VOTE COUNTING - GEE #######################################
# ======================================================================
# GEE sign test for stigma-HIV review
# Dataset: SignTest_prepared_v4.xlsx (estimates_long sheet)
# Design: independence working correlation + cluster-robust SE
#         clustering on paper_id (Hakim/Liang 2022 merged)
#         all estimates used (no aOR/uOR filter)
# ======================================================================

library(readxl)
library(dplyr)
library(geepack)
library(gee)

# ---- 1. Load data ----
# Set path to wherever you saved the file
file_path <- "SignTest_prepared_v4.xlsx"

est <- read_excel(file_path, sheet = "estimates_long")

cat("Loaded", nrow(est), "estimates across",
    length(unique(est$paper_id)), "papers\n\n")

# ---- 2. Prepare for GEE ----
# Keep only estimates with usable direction (drop exact nulls)
# Code y = 1 if favours hypothesis (direction == +1), else 0
est <- est %>%
  filter(direction %in% c(1, -1)) %>%
  mutate(y = as.integer(direction == 1))

# Verify
table(est$outcome)

# ---- 3. GEE sign test function ----
# install.packages("gee")  # if not already
library(gee)

gee_sign_test_v2 <- function(d) {
  d <- d %>% arrange(paper_id)
  
  # Capture gee's verbose output and discard it
  fit <- suppressMessages(suppressWarnings(
    gee(y ~ 1,
        id      = paper_id,
        data    = d,
        family  = binomial(link = "logit"),
        corstr  = "independence")
  ))
  
  beta <- fit$coefficients[1]
  se   <- sqrt(fit$robust.variance[1, 1])   # <- the key: $robust.variance
  
  k   <- length(unique(d$paper_id))
  n_e <- nrow(d)
  
  prop_fav <- plogis(beta)
  z        <- beta / se
  p_z      <- 2 * pnorm(-abs(z))
  p_t      <- 2 * pt(-abs(z), df = k - 1)
  
  t_crit <- qt(0.975, df = k - 1)
  lo <- plogis(beta - t_crit * se)
  hi <- plogis(beta + t_crit * se)
  
  tibble(
    n_clusters  = k,
    n_estimates = n_e,
    beta        = round(beta, 4),
    se_robust   = round(se,   4),
    prop_fav    = round(prop_fav, 3),
    ci_low      = round(lo, 3),
    ci_high     = round(hi, 3),
    p_z         = round(p_z, 4),
    p_t         = round(p_t, 4)
  )
}

outcomes <- c("HIV status", "HIV testing", "ART use",
              "ART adherence", "Viral suppression")

results <- bind_rows(lapply(outcomes, function(o) {
  bind_cols(outcome = o, gee_sign_test_v2(filter(est, outcome == o)))
}))

print(results)

##################################################### HIV Testing ###########################################################


# Binary exposure only


# Overall

Stigma_testing1 <-subset(Stigma_testing, contrast != "Continuous")   #Removing the study with continuous/scale exposure

Stigma_testing1 <- Stigma_testing1 %>% 
  mutate(estimate_n = row_number())                      # Generates estimate number for this outcome

Stigma_testing1 <- Stigma_testing1 %>%                  # Generates estimate number per study
  group_by(study) %>%
  mutate(estimate = row_number()) %>%
  ungroup()

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(Stigma_testing1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = log_or,
  lower = log_ll,
  upper = log_ul,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = TRUE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)

summary(s_overall)




#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


######## Calculating the multilevel I2 

i2 <- var.comp(result)
summary(i2)

######### Copying the multilevel estimates into the overall model
s_overall$TE.random <- result$b
s_overall$lower.random <- result$ci.lb
s_overall$upper.random <- result$ci.ub
s_overall$I2 <- i2$totalI2/100
s_overall$tau2<- result$sigma2
s_overall$pval.Q <- result$QEp.0001


### Comparing the models
### We set the level 3 variance to zero to check if nesting estimates in studies has improved our model using c(level 3, level 2)
result_removed <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML",                      # Restricted maximum likelihood
  sigma2 = c(0, NA)
)

summary(result_removed)
anova(result, result_removed)

## Looks like the AIC shows our reduced model to be better than the full model (multilevel)




# Save forest plot
png(file = "HIVtesting_bin0.png", width = 22000, height = 10000, res = 500, pointsize = 35)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 35,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       forest.weight = FALSE,
       leftcols = c("study", "country", "stigma_source", "exposure_tf_bin", "outcome_defn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma source", "Stigma timeframe", "Testing timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       layout = "meta"
)

dev.off()



# Subgroup 1: By Stigma types (HIV vs Sex work)

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)



round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall1 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_source,
  subgroup.name = "Sources of Stigma",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall1)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall1$TE.random <- result$b
s_overall1$lower.random <- result$ci.lb
s_overall1$upper.random <- result$ci.ub
s_overall1$I2 <- i2$totalI2/100
s_overall1$pval.Q <- result$QEp


# RMA HIV stigma
# Stigma_subgroup1a <- subset(Stigma_testing1, stigma_source == "HIV stigma")
# 
# result1a <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_subgroup1a,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result1a)
# 
# 
# #RMA Sex work stigma
# Stigma_subgroup1b <- subset(Stigma_testing1, stigma_source == "Sex work stigma")
# 
# result1b <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_subgroup1b,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result1b)

# s_overall1$TE.random.w[1] <- result1a$beta
# s_overall1$lower.random.w[1] <- result1a$ci.lb
# s_overall1$upper.random.w[1] <- result1a$ci.ub
# s_overall1$TE.random.w[2] <- result1b$beta
# s_overall1$lower.random.w[2] <- result1b$ci.lb
# s_overall1$upper.random.w[2] <- result1b$ci.ub






for (level in levels(Stigma_testing1$stigma_source)) {
  tmp <- subset(Stigma_testing1,Stigma_testing1$stigma_source == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall1$TE.random.w[level] <- result$beta
    s_overall1$lower.random.w[level] <- result$ci.lb
    s_overall1$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall1$I2.w[level] <- i2$totalI2/100
    s_overall1$pval.Q.w[level] <- result$QEp
    
  }
}
summary(result)

# Save forest plot
png(file = "HIVtesting_bin1.png", width = 29500, height = 13000, res = 500, pointsize = 40)
pdf(file = "HIVtesting_bin1.pdf", width = 60, height = 28, pointsize = 40)




forest(s_overall1, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>2,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin","exposure_definition2",  "outcome_defn3_popn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "Testing timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("HIV Stigma", "Sexwork Stigma"),
       layout = "meta"
)

dev.off()




# Subgroup 2: By stigma forms (Anticipated, perceived, enacted, internalized, mixed)

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)



round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


# Binary exposure only

#General meta-analysis
s_overall2 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_form,
  subgroup.name = "Stigma forms",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall2)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_num,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall2$TE.random <- result$b
s_overall2$lower.random <- result$ci.lb
s_overall2$upper.random <- result$ci.ub
s_overall2$I2 <- i2$totalI2/100
s_overall2$pval.Q <- result$QEp



for (level in levels(Stigma_testing1$stigma_form)) {
  tmp <- subset(Stigma_testing1,Stigma_testing1$stigma_form == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall2$TE.random.w[level] <- result$beta
    s_overall2$lower.random.w[level] <- result$ci.lb
    s_overall2$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall2$I2.w[level] <- i2$totalI2/100
    s_overall2$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVtesting_bin2.png", width = 30000, height = 17000, res = 500, pointsize = 40)
pdf(file = "HIVtesting_bin2.pdf", width = 60, height = 30, pointsize = 40)



forest(s_overall2, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "outcome_defn3_popn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "Testing timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("Antincipated", "Enacted", "Internalized", "Mixed", "Perceived"),
       layout = "meta"
)

dev.off()



# Subgroup 3: By perpetrator (Family, health care, society/any, self)

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)



round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")



#General meta-analysis
s_overall3 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = perpetrator,
  subgroup.name = "Perpetrator",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall3)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall3$TE.random <- result$b
s_overall3$lower.random <- result$ci.lb
s_overall3$upper.random <- result$ci.ub
s_overall3$I2 <- i2$totalI2/100
s_overall3$pval.Q <- result$QEp



for (level in levels(Stigma_testing1$perpetrator)) {
  tmp <- subset(Stigma_testing1,Stigma_testing1$perpetrator == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var2,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall3$TE.random.w[level] <- result$beta
    s_overall3$lower.random.w[level] <- result$ci.lb
    s_overall3$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall3$I2.w[level] <- i2$totalI2/100
    s_overall3$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVtesting_bin3.png", width = 31500, height = 15000, res = 500, pointsize = 40)

pdf(file = "HIVtesting_bin3.pdf", width = 62, height = 33, pointsize = 40)


forest(s_overall3, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "outcome_defn3_popn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Stigma definition", "Testing timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("Family/friends", "Healthcare", "Self", "Society/Any"),
       layout = "meta"
)

dev.off()






# Subgroup 4: By time frame (Ever, Recent)



#General meta-analysis
s_overall4 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = exposure_tf_bin,
  subgroup.name = "Stigma timeframe",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall4)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall4$TE.random <- result$b
s_overall4$lower.random <- result$ci.lb
s_overall4$upper.random <- result$ci.ub
s_overall4$I2 <- i2$totalI2/100
s_overall4$pval.Q <- result$QEp



for (level in levels(Stigma_testing1$exposure_tf_bin)) {
  tmp <- subset(Stigma_testing1,Stigma_testing1$exposure_tf_bin == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall4$TE.random.w[level] <- result$beta
    s_overall4$lower.random.w[level] <- result$ci.lb
    s_overall4$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall4$I2.w[level] <- i2$totalI2/100
    s_overall4$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVtesting_bin4.png", width = 33000, height = 14000, res = 500, pointsize = 40)
pdf(file = "HIVtesting_bin4.pdf", width = 64, height = 30, pointsize = 40)



forest(s_overall4, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "stigma_source", "stigma_form", "exposure_definition2", "outcome_defn3_popn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Types of stigma", "Forms of stigma", "Exposure definition", "Testing timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("Recent", "Ever"),
       layout = "meta"
)

dev.off()



# Subgroup 5: By Adjustment (aOR vs uOR)


#General meta-analysis
s_overall5 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = ES_estimates,
  subgroup.name = "Confounder Adjustment",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall5)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


i2 <- var.comp(result)
summary(i2)

s_overall5$TE.random <- result$b
s_overall5$lower.random <- result$ci.lb
s_overall5$upper.random <- result$ci.ub
s_overall5$I2 <- i2$totalI2/100
s_overall5$pval.Q <- result$QEp



for (level in levels(Stigma_testing1$ES_estimates)) {
  tmp <- subset(Stigma_testing1,Stigma_testing1$ES_estimates == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall5$TE.random.w[level] <- result$beta
    s_overall5$lower.random.w[level] <- result$ci.lb
    s_overall5$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall5$I2.w[level] <- i2$totalI2/100
    s_overall5$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVtesting_bin5.png", width = 33000, height = 13000, res = 500, pointsize = 40)
pdf(file = "HIVtesting_bin5.pdf", width = 64, height = 30, pointsize = 40)



forest(s_overall5, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "stigma_source", "stigma_form", "exposure_tf_bin", "exposure_definition2", "outcome_defn3_popn"),
       leftlabs = c("Study", "Country", "Types of stigma", "Forms of stigma", "Stigma timeframe", "Exposure definition", "Testing timeframe"),
       rightcols = c("effect", "ci"),
       bylab = c("Adjusted", "Unadjusted"),
       layout = "meta"
)

dev.off()






# Subgroup 6: By TESTING time frame (Ever, Recent)


Stigma_testing1$outcome_defn3_popn = as.factor(Stigma_testing1$outcome_defn3_popn)

levels(Stigma_testing1$outcome_defn3_popn)[
  levels(Stigma_testing1$outcome_defn3_popn) == "Ever"
] <- "Ever tested for HIV"

levels(Stigma_testing1$outcome_defn3_popn)[
  levels(Stigma_testing1$outcome_defn3_popn) == "Recent"
] <- "Recently tested for HIV"

#General meta-analysis
s_overall6 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = outcome_defn3_popn,
  subgroup.name = "Testing timeframe",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall6)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall6$TE.random <- result$b
s_overall6$lower.random <- result$ci.lb
s_overall6$upper.random <- result$ci.ub
s_overall6$I2 <- i2$totalI2/100
s_overall6$pval.Q <- result$QEp



for (level in levels(Stigma_testing1$outcome_defn3_popn)) {
  tmp <- subset(Stigma_testing1,Stigma_testing1$outcome_defn3_popn == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML",
      control=list(optimizer="nlminb", rel.tol=1e-8)# Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall6$TE.random.w[level] <- result$beta
    s_overall6$lower.random.w[level] <- result$ci.lb
    s_overall6$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall6$I2.w[level] <- i2$totalI2/100
    s_overall6$pval.Q.w[level] <- result$QEp
    
  }
}




# Save forest plot
png(file = "HIVtesting_bin6.png", width = 32000, height = 13000, res = 500, pointsize = 40)
pdf(file = "HIVtesting_bin6.pdf", width = 64, height = 30, pointsize = 40)



forest(s_overall6, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "stigma_source", "stigma_form", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Types of stigma", "Forms of stigma", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("Recent", "Ever"),
       layout = "meta"
)

dev.off()



### Combining all subgroups

Stigmatesting_all <- metabind(s_overall1, s_overall2, s_overall3, common = FALSE)
Stigmatesting_all
forest(Stigmatesting_all)








################## Sensitivity



# Subgroup 6: By study period



#General meta-analysis
s_overall7 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = period,
  subgroup.name = "Study Period",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall7)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall7$TE.random <- result$b
s_overall7$lower.random <- result$ci.lb
s_overall7$upper.random <- result$ci.ub
s_overall7$I2 <- i2$totalI2/100
s_overall7$pval.Q <- result$QEp



for (level in levels(Stigma_testing1$period)) {
  tmp <- subset(Stigma_testing1,Stigma_testing1$period == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall7$TE.random.w[level] <- result$beta
    s_overall7$lower.random.w[level] <- result$ci.lb
    s_overall7$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall7$I2.w[level] <- i2$totalI2/100
    s_overall7$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVtesting_bin7.png", width = 32000, height = 14000, res = 500, pointsize = 40)
pdf(file = "HIVtesting_bin7.pdf", width = 64, height = 30, pointsize = 40)



forest(s_overall7, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "stigma_source", "stigma_form", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Types of stigma", "Forms of stigma", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("2010-2017", "2018-2025"),
       layout = "meta"
)

dev.off()


############################################################ Sensitivity analysis ####################################################################
# Including only one estimate per study

Stigma_testing2 <-subset(Stigma_testing1, estimate == "1")   #Removing the study with continuous/scale exposure



s_overall0 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Stigma_testing2,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(s_overall0)


# By stigma forms: Combining multiple estimates first for Olakunde and Yi papers then running meta-analysis with the combines single estimate per study
Yi_int <-subset(Stigma_testing1, study == "Yi (2018)" & stigma_type2 == "Internalized")

Yi_int <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Yi_int,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Yi_int)





Stigmatest_sens <- read_excel("Analysis stigma data_31Mar2025.xlsx", sheet = "HIVtest_sens1")

Stigmatest_sens$best_estimate <- as.numeric(Stigmatest_sens$best_estimate)
Stigmatest_sens$best_ci_lower <- as.numeric(Stigmatest_sens$best_ci_lower)
Stigmatest_sens$best_ci_upper <- as.numeric(Stigmatest_sens$best_ci_upper)


Stigmatest_sens$exposed_perc = as.numeric(Stigmatest_sens$exposed_perc)
Stigmatest_sens$exposed_percentage = round(Stigmatest_sens$exposed_perc * 100, digits=2)
Stigmatest_sens$exposed_num = as.numeric(Stigmatest_sens$exposed_num)
Stigmatest_sens$exposed_total_analysed = as.numeric(Stigmatest_sens$exposed_total_analysed)


Stigmatest_sens$stigma_source = as.factor(Stigmatest_sens$stigma_source)
Stigmatest_sens$stigma_type2 = as.factor(Stigmatest_sens$stigma_type2)
Stigmatest_sens$perpetrator = as.factor(Stigmatest_sens$perpetrator)
Stigmatest_sens$exposure_tf_bin = as.factor(Stigmatest_sens$exposure_tf_bin)
Stigmatest_sens$ES_estimates = as.factor(Stigmatest_sens$ES_estimates)


Stigmatest1_sens <-subset(Stigmatest_sens, comparator != "Continuous")   #Removing the study with continuous/scale exposure

HIVtest_sens1 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_type2,
  subgroup.name = "Stigma types",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigmatest1_sens,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(HIVtest_sens1)


png(file = "HIVtesting_sens1.png", width = 22000, height = 17500, res = 500, pointsize = 40)



forest(HIVtest_sens1, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(100, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates"),
       bylab = c("Antincipated", "Enacted", "Internalized", "Mixed", "Perceived"),
       layout = "meta"
)

dev.off()






# By stigma reasons: Combining multiple estimates first for Yi and Thepthien papers then running meta-analysis with the combines single estimate per study
Thep_SW <-subset(Stigma_testing1, study == "Thepthien (2015)" & stigma_source == "Sex work stigma")

Thep_SW <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Thep_SW,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Thep_SW)





Stigmatest_sens <- read_excel("Analysis stigma data_31Mar2025.xlsx", sheet = "HIVtest_sens2")

Stigmatest_sens$best_estimate <- as.numeric(Stigmatest_sens$best_estimate)
Stigmatest_sens$best_ci_lower <- as.numeric(Stigmatest_sens$best_ci_lower)
Stigmatest_sens$best_ci_upper <- as.numeric(Stigmatest_sens$best_ci_upper)


Stigmatest_sens$exposed_perc = as.numeric(Stigmatest_sens$exposed_perc)
Stigmatest_sens$exposed_percentage = round(Stigmatest_sens$exposed_perc * 100, digits=2)
Stigmatest_sens$exposed_num = as.numeric(Stigmatest_sens$exposed_num)
Stigmatest_sens$exposed_total_analysed = as.numeric(Stigmatest_sens$exposed_total_analysed)


Stigmatest_sens$stigma_source = as.factor(Stigmatest_sens$stigma_source)
Stigmatest_sens$stigma_type2 = as.factor(Stigmatest_sens$stigma_type2)
Stigmatest_sens$perpetrator = as.factor(Stigmatest_sens$perpetrator)
Stigmatest_sens$exposure_tf_bin = as.factor(Stigmatest_sens$exposure_tf_bin)
Stigmatest_sens$ES_estimates = as.factor(Stigmatest_sens$ES_estimates)


Stigmatest1_sens <-subset(Stigmatest_sens, comparator != "Continuous")   #Removing the study with continuous/scale exposure

HIVtest_sens2 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_source,
  subgroup.name = "Stigma types",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigmatest1_sens,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(HIVtest_sens2)


png(file = "HIVtesting_sens2.png", width = 26000, height = 14000, res = 500, pointsize = 40)



forest(HIVtest_sens2, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 7),
       plotwidth=unit(40, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates"),
       bylab = c("HIV stigma", "Sex work stigma"),
       layout = "meta"
)

dev.off()


#### Dropping studies with ordinal stigma scales/categories

HIVtest_sens3 <-subset(Stigma_testing1, comparator != "High and Moderate vs low")


result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = HIVtest_sens3,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(HIVtest_sens3$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall_sens <- metagen(
  TE = log_or,
  lower = log_ll,
  upper = log_ul,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = HIVtest_sens3,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = TRUE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)

summary(s_overall_sens)



#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = HIVtest_sens3,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


######## Calculating the multilevel I2 

i2 <- var.comp(result)
summary(i2)

######### Copying the multilevel estimates into the overall model
s_overall_sens$TE.random <- result$b
s_overall_sens$lower.random <- result$ci.lb
s_overall_sens$upper.random <- result$ci.ub
s_overall_sens$I2 <- i2$totalI2/100
s_overall_sens$tau2<- result$sigma2
s_overall_sens$pval.Q <- result$QEp.0001





# Save forest plot
png(file = "HIVtesting_sens3.png", width = 22000, height = 10000, res = 500, pointsize = 35)



forest(s_overall_sens, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 35,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       forest.weight = FALSE,
       leftcols = c("study", "country", "stigma_source", "exposure_tf_bin", "outcome_defn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma sourrce", "Stigma timeframe", "Testing timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       layout = "meta"
)

dev.off()


## Leave one out: Excluding study with most estimates (Olakunde)

StigmaPrev1_NoOlakunde <- subset(Stigma_prev1, study != "Lyons (2020b)")

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = StigmaPrev1_NoLyons,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(StigmaPrev1_NoLyons$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


## Excluding studies that adjusted for mediators

Stigma_testing1 <-subset(Stigma_testing, contrast != "Continuous")   #Removing the study with continuous/scale exposure

Stigma_testing2 <-subset(Stigma_testing1, is.na(adjusted_mediators))   #Removing studies that adjusted for mediators

Stigma_testing2 <- Stigma_testing2 %>% 
  mutate(estimate_n = row_number())                      # Generates estimate number for this outcome

Stigma_testing2 <- Stigma_testing2 %>%                  # Generates estimate number per study
  group_by(study) %>%
  mutate(estimate = row_number()) %>%
  ungroup()



result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing2,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

summary(result)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(Stigma_testing1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = log_or,
  lower = log_ll,
  upper = log_ul,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Stigma_testing1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = TRUE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)

summary(s_overall)




#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


######## Calculating the multilevel I2 

i2 <- var.comp(result)
summary(i2)

######### Copying the multilevel estimates into the overall model
s_overall$TE.random <- result$b
s_overall$lower.random <- result$ci.lb
s_overall$upper.random <- result$ci.ub
s_overall$I2 <- i2$totalI2/100
s_overall$tau2<- result$sigma2
s_overall$pval.Q <- result$QEp.0001


### Comparing the models
### We set the level 3 variance to zero to check if nesting estimates in studies has improved our model using c(level 3, level 2)
result_removed <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_testing1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML",                      # Restricted maximum likelihood
  sigma2 = c(0, NA)
)

summary(result_removed)
anova(result, result_removed)

## Looks like the AIC shows our reduced model to be better than the full model (multilevel)




# Save forest plot
png(file = "HIVtesting_bin0.png", width = 22000, height = 10000, res = 500, pointsize = 35)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 35,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       forest.weight = FALSE,
       leftcols = c("study", "country", "stigma_source", "exposure_tf_bin", "outcome_defn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma source", "Stigma timeframe", "Testing timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       layout = "meta"
)

dev.off()



# # Continuous only
# Stigma_testing2 <-subset(Stigma_testing, comparator == "Continuous")   #Removing the study with continuous/scale exposure
# 
# #General meta-analysis
# s_overall <- metagen(
#   TE = best_estimate,
#   lower = best_ci_lower,
#   upper = best_ci_upper,
#   subgroup = exposure_type2,
#   sm = "OR",
#   studlab = study,
#   data = Stigma_testing2,
#   common = FALSE,
#   random = TRUE,
#   method.tau = "DL",
#   backtransf = TRUE,
#   transf = FALSE
# )
# summary(s_overall)
# 
# #RMA
# 
# result <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_testing2,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result)
# 
# 
# s_overall$TE.random <- result$b
# s_overall$lower.random <- result$ci.lb
# s_overall$upper.random <- result$ci.ub
# 
# for (level in levels(Stigma_testing2$exposure_type2)) {
#   tmp <- subset(Stigma_testing2,Stigma_testing2$exposure_type2 == level)
#   
#   if (nrow(tmp) > 1){
#     result <- rma.mv(
#       yi = log_or,                   # Log-transformed odds ratios
#       V = var2,                    # Variance of log-transformed odds ratios
#       slab = study_num,                        # Study labels
#       data = Stigma_testing2,                  # Data
#       random = ~ 1 | study_num/estimate_num,     # Random effects structure
#       method = "REML"                      # Restricted maximum likelihood
#     )
#     print(paste("Sub_group:", level))
#     print(exp(coef(result)))
#     
#     s_overall$TE.random.w[level] <- result$beta
#     s_overall$lower.random.w[level] <- result$ci.lb
#     s_overall$upper.random.w[level] <- result$ci.ub
#   }
# }
# 
# # Save forest plot
# png(file = "HIVtesting_cont.png", width = 4300, height = 1200, res = 300)
# 
# 
# 
# forest(s_overall, 
#        overall = FALSE,
#        comb.fixed = FALSE,    
#        comb.random = FALSE,    
#        pooled.events = FALSE,
#        subgroup = FALSE,
#        col.subgroup = "navy",
#        col.diamond = "deepskyblue3",
#        col.square = "darkorchid",
#        print.subgroup.name = FALSE,
#        common.subgroup = FALSE,
#        random.subgroup = FALSE,
#        test.overall.random = FALSE,
#        test.overall.common = FALSE,
#        test.subgroup = FALSE,
#        test.effect.subgroup.common = FALSE,
#        test.effect.subgroup.random = FALSE,
#        overall.hetstat = FALSE,
#        print.tau2 = FALSE,
#        print.I2 = FALSE,
#        print.pval.Q = FALSE,
#        xlim = c(0.1, 9),
#        xlab = "",
#        studlab = TRUE,
#        text.random = "Summary (random effects model)",
#        leftcols = c("study", "country", "exposure_definition", "stigma_type", "scale_range", "outcome_definition", "ES_estimates"),
#        leftlabs = c("Study", "Country", "Exposure definition", "Stigma form", "Scale range", "Outcome definition", "ES estimates"),
#        bylab = c("HIV Stigma", "Sexwork Stigma"),
#        layout = "meta"
# )
# 
# dev.off()



  ######################################################## HIV Prevalence #########################################################

# Binary exposure only
Stigma_prev1 <-subset(Stigma_prev, contrast != "Continuous")   #Removing the study with continuous/scale exposure
Stigma_prev1 <- Stigma_prev1 %>% 
  mutate(estimate_n = row_number())

Stigma_prev1$study_n <- as.integer(factor(Stigma_prev1$study))

Stigma_prev1$study_n[Stigma_prev1$study == "Bowring (2018)"] <- 
  unique(Stigma_prev1$study_n[Stigma_prev1$study == "Lyons (2020b)"])

# Re-sequence to remove the gap (preserves grouping)
Stigma_prev1$study_n <- as.integer(factor(Stigma_prev1$study_n))


# Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study_n/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(Stigma_prev1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Stigma_prev1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)

#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study_n/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


######## Calculating the multilevel I2 

i2 <- var.comp(result)
summary(i2)

######### Copying the multilevel estimates into the overall model
s_overall$TE.random <- result$b
s_overall$lower.random <- result$ci.lb
s_overall$upper.random <- result$ci.ub
s_overall$I2 <- i2$totalI2/100
s_overall$tau2<- result$sigma2
s_overall$pval.Q <- result$QEp.0001


### Comparing the models
### We set the level 3 variance to zero to check if nesting estimates in studies has improved our model using c(level 3, level 2)
result_removed <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study_n/estimate_n,     # Random effects structure
  method = "REML",                      # Restricted maximum likelihood
  sigma2 = c(0, NA)
)

summary(result_removed)
anova(result, result_removed)

## Looks like the AIC shows our reduced model to be better than the full model (multilevel)




# Save forest plot
png(file = "HIVprevalence_bin0.png", width = 20000, height = 13000, res = 500, pointsize = 40)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 35,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       forest.weight = FALSE,
       leftcols = c("study", "country", "stigma_form", "exposure_tf_bin", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma forms", "Stigma timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       layout = "meta"
)

dev.off()


# Subgroup 1: By Stigma forms (HIV vs Sex work)


#General meta-analysis
s_overall1 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_source,
  subgroup.name = "Sources of Stigma",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_prev1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall1)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study_n/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall1$TE.random <- result$b
s_overall1$lower.random <- result$ci.lb
s_overall1$upper.random <- result$ci.ub
s_overall1$I2 <- i2$totalI2/100
s_overall1$pval.Q <- result$QEp


# RMA HIV stigma
# Stigma_subgroup1a <- subset(Stigma_prev1, stigma_source == "HIV stigma")
# 
# result1a <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_subgroup1a,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result1a)
# 
# 
# #RMA Sex work stigma
# Stigma_subgroup1b <- subset(Stigma_prev1, stigma_source == "Sex work stigma")
# 
# result1b <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_subgroup1b,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result1b)

# s_overall1$TE.random.w[1] <- result1a$beta
# s_overall1$lower.random.w[1] <- result1a$ci.lb
# s_overall1$upper.random.w[1] <- result1a$ci.ub
# s_overall1$TE.random.w[2] <- result1b$beta
# s_overall1$lower.random.w[2] <- result1b$ci.lb
# s_overall1$upper.random.w[2] <- result1b$ci.ub






for (level in levels(Stigma_prev1$stigma_source)) {
  tmp <- subset(Stigma_prev1,Stigma_prev1$stigma_source == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study_n/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall1$TE.random.w[level] <- result$beta
    s_overall1$lower.random.w[level] <- result$ci.lb
    s_overall1$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall1$I2.w[level] <- i2$totalI2/100
    s_overall1$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVprevalence_bin1.png", width = 25000, height = 14000, res = 500, pointsize = 40)
pdf(file = "HIVprevalence_bin1.pdf", width = 50, height = 28, pointsize = 40)



forest(s_overall1, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>2,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("HIV Stigma", "Sexwork Stigma"),
       layout = "meta"
)

dev.off()





# Subgroup 2: By stigma forms (Anticipated, perceived, enacted, internalized, mixed)

# Binary exposure only

#General meta-analysis
s_overall2 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_form,
  subgroup.name = "Stigma forms",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_prev1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall2)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study_n/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall2$TE.random    <- result$b
s_overall2$lower.random <- result$ci.lb
s_overall2$upper.random <- result$ci.ub
s_overall2$I2           <- i2$totalI2/100
s_overall2$pval.Q       <- result$QEp

# NEW: observation-level weights from the overall three-level model
w_overall <- weights(result, type = "rowsum")
s_overall2$w.random <- 100 * w_overall / sum(w_overall)


for (level in levels(Stigma_prev1$stigma_form)) {
  tmp <- subset(Stigma_prev1,Stigma_prev1$stigma_form == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study_n/estimate_n,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    
    
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall2$TE.random.w[level] <- result$beta
    s_overall2$lower.random.w[level] <- result$ci.lb
    s_overall2$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall2$I2.w[level] <- i2$totalI2/100
    s_overall2$pval.Q.w[level] <- result$QEp
  }
}


# Save forest plot
png(file = "HIVprevalence_bin2.png", width = 27000, height = 18500, res = 500, pointsize = 40)
pdf(file = "HIVprevalence_bin2.pdf", width = 57, height = 35, pointsize = 40)




forest(s_overall2, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>2,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),                        ## Add "w.random" if you want to add weights on the right cols
       bylab = c("Antincipated", "Enacted", "Internalized", "Mixed", "Perceived"),
       layout = "meta"
)

dev.off()




# Subgroup 3: By perpetrator (Family, health care, society/any, self)


#General meta-analysis
s_overall3 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = perpetrator,
  subgroup.name = "Perpetrator",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_prev1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts,                    # Attaching the precalculated weights
  control=list(optimizer="nlminb", rel.tol=1e-8) 
)
summary(s_overall3)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                     # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall3$TE.random <- result$b
s_overall3$lower.random <- result$ci.lb
s_overall3$upper.random <- result$ci.ub
s_overall3$I2 <- i2$totalI2/100
s_overall3$pval.Q <- result$QEp



for (level in levels(Stigma_prev1$perpetrator)) {
  tmp <- subset(Stigma_prev1,Stigma_prev1$perpetrator == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall3$TE.random.w[level] <- result$beta
    s_overall3$lower.random.w[level] <- result$ci.lb
    s_overall3$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall3$I2.w[level] <- i2$totalI2/100
    s_overall3$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVprevalence_bin3.png", width = 28000, height = 17000, res = 500, pointsize = 40)
pdf(file = "HIVprevalence_bin3.pdf", width = 55, height = 30, pointsize = 40)


forest(s_overall3, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>4,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("Family/friends", "Healthcare", "Self", "Society/Any"),
       layout = "meta"
)

dev.off()






# Subgroup 4: By time frame (Ever, Recent)


#General meta-analysis
s_overall4 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = exposure_tf_bin,
  subgroup.name = "Stigma timeframe",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_prev1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall4)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall4$TE.random <- result$b
s_overall4$lower.random <- result$ci.lb
s_overall4$upper.random <- result$ci.ub
s_overall4$I2 <- i2$totalI2/100
s_overall4$pval.Q <- result$QEp



for (level in levels(Stigma_prev1$exposure_tf_bin)) {
  tmp <- subset(Stigma_prev1,Stigma_prev1$exposure_tf_bin == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall4$TE.random.w[level] <- result$beta
    s_overall4$lower.random.w[level] <- result$ci.lb
    s_overall4$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall4$I2.w[level] <- i2$totalI2/100
    s_overall4$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVprevalence_bin4.png", width = 27000, height = 14000, res = 500, pointsize = 40)
pdf(file = "HIVprevalence_bin4.pdf", width = 60, height = 30, pointsize = 40)




forest(s_overall4, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "stigma_source", "stigma_form", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Types of stigma", "Forms of stigma", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("Recent", "Ever"),
       layout = "meta"
)

dev.off()



# Subgroup 5: By Adjustment (aOR vs uOR)



#General meta-analysis
s_overall5 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = ES_estimates,
  subgroup.name = "Confounder Adjustment",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_prev1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall5)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


i2 <- var.comp(result)
summary(i2)

s_overall5$TE.random <- result$b
s_overall5$lower.random <- result$ci.lb
s_overall5$upper.random <- result$ci.ub
s_overall5$I2 <- i2$totalI2/100
s_overall5$pval.Q <- result$QEp



for (level in levels(Stigma_prev1$ES_estimates)) {
  tmp <- subset(Stigma_prev1,Stigma_prev1$ES_estimates == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall5$TE.random.w[level] <- result$beta
    s_overall5$lower.random.w[level] <- result$ci.lb
    s_overall5$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall5$I2.w[level] <- i2$totalI2/100
    s_overall5$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVprevalence_bin5.png", width = 27500, height = 15000, res = 500, pointsize = 40)
pdf(file = "HIVprevalence_bin5.pdf", width = 60, height = 30, pointsize = 40)



forest(s_overall5, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "stigma_source", "stigma_form", "exposure_tf_bin", "exposure_definition2"),
       leftlabs = c("Study", "Country", "Types of stigma", "Forms of stigma", "Stigma timeframe", "Exposure definition"),
       rightcols = c("effect", "ci"),
       bylab = c("Adjusted", "Unadjusted"),
       layout = "meta"
)

dev.off()





# Subgroup 6: By Study period



#General meta-analysis
s_overall7 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = period,
  subgroup.name = "Study period",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_prev1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall7)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


i2 <- var.comp(result)
summary(i2)

s_overall7$TE.random <- result$b
s_overall7$lower.random <- result$ci.lb
s_overall7$upper.random <- result$ci.ub
s_overall7$I2 <- i2$totalI2/100
s_overall7$pval.Q <- result$QEp



for (level in levels(Stigma_prev1$period)) {
  tmp <- subset(Stigma_prev1,Stigma_prev1$period == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall7$TE.random.w[level] <- result$beta
    s_overall7$lower.random.w[level] <- result$ci.lb
    s_overall7$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall7$I2.w[level] <- i2$totalI2/100
    s_overall7$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVprevalence_bin7.png", width = 29500, height = 15000, res = 500, pointsize = 40)
pdf(file = "HIVprevalence_bin7.pdf", width = 60, height = 30, pointsize = 40)



forest(s_overall7, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "stigma_source", "stigma_form", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Types of stigma", "Forms of stigma", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("2010-2017", "2018-2025"),
       layout = "meta"
)

dev.off()




################################ Sensitivity analysis #############################################
# Including only one random estimate per study
# Overall

Witte <-subset(Stigma_prev1, study == "Witte (2022)")

Witte <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Prevalence",
  sm = "OR",
  studlab = study,
  data = Witte,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Witte)


Lyons <-subset(Stigma_prev1, study == "Lyons (2020b)")

Lyons <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Prevalence",
  sm = "OR",
  studlab = study,
  data = Lyons,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Lyons)

Stigma_prev2 <- read_excel("Analysis stigma data_19Nov2026_final.xlsx", sheet = "HIVprev_sens1")

Stigma_prev2$best_estimate <- as.numeric(Stigma_prev2$best_estimate)
Stigma_prev2$best_ci_lower <- as.numeric(Stigma_prev2$best_ci_lower)
Stigma_prev2$best_ci_upper <- as.numeric(Stigma_prev2$best_ci_upper)

Stigma_prev2$exposed_perc = as.numeric(Stigma_prev2$exposed_perc)
Stigma_prev2$exposed_percentage = round(Stigma_prev2$exposed_perc * 100, digits=2)
Stigma_prev2$exposed_num = as.numeric(Stigma_prev2$exposed_num)
Stigma_prev2$exposed_total_analysed = as.numeric(Stigma_prev2$exposed_total_analysed)


Stigma_prev2$stigma_source = as.factor(Stigma_prev2$stigma_source)
Stigma_prev2$stigma_form = as.factor(Stigma_prev2$stigma_form)
Stigma_prev2$perpetrator = as.factor(Stigma_prev2$perpetrator)
Stigma_prev2$exposure_tf_bin = as.factor(Stigma_prev2$exposure_tf_bin)
Stigma_prev2$ES_estimates = as.factor(Stigma_prev2$ES_estimates)


Stigma_prev2$period <- factor(Stigma_prev2$period, levels = c(1,2), labels = c("2010-2017", "2018-2025"))

# Transforming the ORs and CI 
Stigma_prev2$log_or = log(Stigma_prev2$best_estimate)
Stigma_prev2$log_ll = log(Stigma_prev2$best_ci_lower)
Stigma_prev2$log_ul = log(Stigma_prev2$best_ci_upper)

# Generating the variance variable
Stigma_prev2$var = (((Stigma_prev2$log_ul - Stigma_prev2$log_ll)/3.92)^2)
Stigma_prev2$var2 = (-(Stigma_prev2$best_ci_lower - Stigma_prev2$best_estimate)/1.96)^2


Stigmaprev1_sens1 <-subset(Stigma_prev2, comparator != "Continuous")   #Removing the study with continuous/scale exposure

prev_sens1 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  random.subgroup = TRUE,
  sm = "OR",
  studlab = study,
  data = Stigmaprev1_sens1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(prev_sens1)


png(file = "HIVprevalence_sens1.png", width = 19000, height = 12000, res = 500, pointsize = 40)



forest(prev_sens1, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates"),
       bylab = c("HIV stigma", "Sex work stigma"),
       layout = "meta"
)

dev.off()




# By stigma reason: Combining multiple estimates first for Bowring, Lyons, Moazzami, Witte then running meta-analysis with the combined/meta-analysed single estimate per study

Witte_SW <-subset(Stigma_prev1, study == "Witte (2022)" & stigma_source == "Sex work stigma")

Witte_SW <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Prevalence",
  sm = "OR",
  studlab = study,
  data = Witte_SW,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Witte_SW)


Lyons_SW <-subset(Stigma_prev1, study == "Lyons (2020b)" & stigma_source == "Sex work stigma")

Lyons_SW <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Prevalence",
  sm = "OR",
  studlab = study,
  data = Lyons_SW,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Lyons_SW)






Stigma_prev2 <- read_excel("Analysis stigma data_19Nov2026_final.xlsx", sheet = "HIVprev_sens2")

Stigma_prev2$best_estimate <- as.numeric(Stigma_prev2$best_estimate)
Stigma_prev2$best_ci_lower <- as.numeric(Stigma_prev2$best_ci_lower)
Stigma_prev2$best_ci_upper <- as.numeric(Stigma_prev2$best_ci_upper)

Stigma_prev2$exposed_perc = as.numeric(Stigma_prev2$exposed_perc)
Stigma_prev2$exposed_percentage = round(Stigma_prev2$exposed_perc * 100, digits=2)
Stigma_prev2$exposed_num = as.numeric(Stigma_prev2$exposed_num)
Stigma_prev2$exposed_total_analysed = as.numeric(Stigma_prev2$exposed_total_analysed)


Stigma_prev2$stigma_source = as.factor(Stigma_prev2$stigma_source)
Stigma_prev2$stigma_form = as.factor(Stigma_prev2$stigma_form)
Stigma_prev2$perpetrator = as.factor(Stigma_prev2$perpetrator)
Stigma_prev2$exposure_tf_bin = as.factor(Stigma_prev2$exposure_tf_bin)
Stigma_prev2$ES_estimates = as.factor(Stigma_prev2$ES_estimates)


Stigma_prev2$period <- factor(Stigma_prev2$period, levels = c(1,2), labels = c("2010-2017", "2018-2025"))

# Transforming the ORs and CI 
Stigma_prev2$log_or = log(Stigma_prev2$best_estimate)
Stigma_prev2$log_ll = log(Stigma_prev2$best_ci_lower)
Stigma_prev2$log_ul = log(Stigma_prev2$best_ci_upper)

# Generating the variance variable
Stigma_prev2$var = (((Stigma_prev2$log_ul - Stigma_prev2$log_ll)/3.92)^2)
Stigma_prev2$var2 = (-(Stigma_prev2$best_ci_lower - Stigma_prev2$best_estimate)/1.96)^2


Stigmaprev1_sens2 <-subset(Stigma_prev2, comparator != "Continuous")   #Removing the study with continuous/scale exposure

prev_sens2 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_source,
  subgroup.name = "Stigma types",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigmaprev1_sens2,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(prev_sens2)


png(file = "HIVprevalence_sens2.png", width = 19000, height = 12000, res = 500, pointsize = 40)



forest(prev_sens2, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates"),
       bylab = c("HIV stigma", "Sex work stigma"),
       layout = "meta"
)

dev.off()


# By stigma forms: Combining multiple estimates first for Lyons and Witte papers then running meta-analysis with the combines single estimate per study


Witte_antic <-subset(Stigma_prev1, study == "Witte (2022)" & stigma_form == "Anticipated")

Witte_antic <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Witte_antic,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Witte_antic)


Lyons_antic <-subset(Stigma_prev1, study == "Lyons (2020b)" & stigma_form == "Anticipated")

Lyons_antic <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Lyons_antic,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Lyons_antic)

Lyons_enact <-subset(Stigma_prev1, study == "Lyons (2020b)" & stigma_form == "Enacted")

Lyons_enact <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Lyons_enact,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Lyons_enact)


Lyons_perc <-subset(Stigma_prev1, study == "Lyons (2020b)" & stigma_form == "Perceived")

Lyons_perc <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Lyons_perc,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(Lyons_perc)



Stigma_prev2 <- read_excel("Analysis stigma data_19Nov2026_final.xlsx", sheet = "HIVprev_sens3")

Stigma_prev2$best_estimate <- as.numeric(Stigma_prev2$best_estimate)
Stigma_prev2$best_ci_lower <- as.numeric(Stigma_prev2$best_ci_lower)
Stigma_prev2$best_ci_upper <- as.numeric(Stigma_prev2$best_ci_upper)

Stigma_prev2$exposed_perc = as.numeric(Stigma_prev2$exposed_perc)
Stigma_prev2$exposed_percentage = round(Stigma_prev2$exposed_perc * 100, digits=2)
Stigma_prev2$exposed_num = as.numeric(Stigma_prev2$exposed_num)
Stigma_prev2$exposed_total_analysed = as.numeric(Stigma_prev2$exposed_total_analysed)


Stigma_prev2$stigma_source = as.factor(Stigma_prev2$stigma_source)
Stigma_prev2$stigma_form = as.factor(Stigma_prev2$stigma_form)
Stigma_prev2$perpetrator = as.factor(Stigma_prev2$perpetrator)
Stigma_prev2$exposure_tf_bin = as.factor(Stigma_prev2$exposure_tf_bin)
Stigma_prev2$ES_estimates = as.factor(Stigma_prev2$ES_estimates)


Stigma_prev2$period <- factor(Stigma_prev2$period, levels = c(1,2), labels = c("2010-2017", "2018-2025"))

# Transforming the ORs and CI 
Stigma_prev2$log_or = log(Stigma_prev2$best_estimate)
Stigma_prev2$log_ll = log(Stigma_prev2$best_ci_lower)
Stigma_prev2$log_ul = log(Stigma_prev2$best_ci_upper)

# Generating the variance variable
Stigma_prev2$var = (((Stigma_prev2$log_ul - Stigma_prev2$log_ll)/3.92)^2)
Stigma_prev2$var2 = (-(Stigma_prev2$best_ci_lower - Stigma_prev2$best_estimate)/1.96)^2


Stigmaprev1_sens3 <-subset(Stigma_prev2, comparator != "Continuous")   #Removing the study with continuous/scale exposure

prev_sens3 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_form,
  subgroup.name = "Stigma forms",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigmaprev1_sens3,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(prev_sens3)


png(file = "HIVprevalence_sens3.png", width = 20000, height = 17500, res = 500, pointsize = 40)



forest(prev_sens3, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates"),
       bylab = c("Antincipated", "Enacted", "Internalized", "Mixed", "Perceived"),
       layout = "meta"
)

dev.off()







#### Dropping studies with ordinal stigma scales/categories


HIVprev_sens4 <-subset(Stigma_prev1, contrast == "Binary" & outcome== "HIV status")


result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = HIVprev_sens4,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(HIVprev_sens4$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall_sens <- metagen(
  TE = log_or,
  lower = log_ll,
  upper = log_ul,
  name = "HIV Prevalence",
  sm = "OR",
  studlab = study,
  data = HIVprev_sens4,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = TRUE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)

summary(s_overall_sens)



#RMA



# Save forest plot
png(file = "HIVprevalence_sens4.png", width = 22000, height = 10000, res = 500, pointsize = 35)



forest(s_overall_sens, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 35,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.1, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       forest.weight = FALSE,
       leftcols = c("study", "country", "stigma_source", "exposure_tf_bin", "outcome_defn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma type", "Stigma timeframe", "Testing timeframe", "ES estimates"),
       rightcols = c("effect", "ci"),
       layout = "meta"
)

dev.off()














##### Excluding two studies on HIV Stigma (Intersectional stigma)

Stigma_prev3 <-subset(Stigma_prev1, stigma_source == "Sex work stigma")   #Removing the studies with HIV stigma



# Subgroup: By stigma types (Anticipated, perceived, enacted, internalized, mixed)


#General meta-analysis
s_overall2<- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_type2,
  subgroup.name = "Stigma types",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_prev3,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
  #cluster = study, detail.tau = c("study", "study/estimate_num")
  #keeprma = gs("keeprma")
  #weights = wts                    # Attaching the precalculated weights
)

summary(s_overall2)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev3,                  # Data
  random = ~ 1 | study/estimate_num,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)


#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(Stigma_prev3$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


i2 <- var.comp(result)
summary(i2)

s_overall2$TE.random <- result$b
s_overall2$lower.random <- result$ci.lb
s_overall2$upper.random <- result$ci.ub
s_overall2$I2 <- i2$totalI2/100
s_overall2$pval.Q <- result$QEp



for (level in levels(Stigma_prev3$stigma_type2)) {
  tmp <- subset(Stigma_prev3,Stigma_prev3$stigma_type2 == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_num,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    
    
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall2$TE.random.w[level] <- result$beta
    s_overall2$lower.random.w[level] <- result$ci.lb
    s_overall2$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall2$I2.w[level] <- i2$totalI2/100
    s_overall2$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVprevalence_sens2.png", width = 20000, height = 17500, res = 500, pointsize = 40)



forest(s_overall2, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates"),
       bylab = c("Antincipated", "Enacted", "Internalized", "Mixed", "Perceived"),
       layout = "meta"
)

dev.off()







##### Leave one out analysis: Excluding Lyons

StigmaPrev1_NoLyons <- subset(Stigma_prev1, study != "Lyons (2020b)")

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = StigmaPrev1_NoLyons,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(StigmaPrev1_NoLyons$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")



# Subgroup 1: By Stigma forms (HIV vs Sex work)


#General meta-analysis
s_overall1 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_source,
  subgroup.name = "Sources of Stigma",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = StigmaPrev1_NoLyons,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall1)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = StigmaPrev1_NoLyons,                  # Data
  random = ~ 1 | study_n/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall1$TE.random <- result$b
s_overall1$lower.random <- result$ci.lb
s_overall1$upper.random <- result$ci.ub
s_overall1$I2 <- i2$totalI2/100
s_overall1$pval.Q <- result$QEp



for (level in levels(StigmaPrev1_NoLyons$stigma_source)) {
  tmp <- subset(StigmaPrev1_NoLyons,StigmaPrev1_NoLyons$stigma_source == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study_n/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall1$TE.random.w[level] <- result$beta
    s_overall1$lower.random.w[level] <- result$ci.lb
    s_overall1$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall1$I2.w[level] <- i2$totalI2/100
    s_overall1$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVprevalence_bin1_NoLyons.png", width = 25000, height = 14000, res = 500, pointsize = 40)
pdf(file = "HIVprevalence_bin1_NoLyons.pdf", width = 50, height = 28, pointsize = 40)



forest(s_overall1, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>2,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("HIV Stigma", "Sexwork Stigma"),
       layout = "meta"
)

dev.off()




# Subgroup 2: By stigma forms (Anticipated, perceived, enacted, internalized, mixed)

# Binary exposure only

#General meta-analysis
s_overall2 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_form,
  subgroup.name = "Stigma forms",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = StigmaPrev1_NoLyons,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall2)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = StigmaPrev1_NoLyons,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall2$TE.random    <- result$b
s_overall2$lower.random <- result$ci.lb
s_overall2$upper.random <- result$ci.ub
s_overall2$I2           <- i2$totalI2/100
s_overall2$pval.Q       <- result$QEp

# NEW: observation-level weights from the overall three-level model
w_overall <- weights(result, type = "rowsum")
s_overall2$w.random <- 100 * w_overall / sum(w_overall)


for (level in levels(StigmaPrev1_NoLyons$stigma_form)) {
  tmp <- subset(StigmaPrev1_NoLyons,StigmaPrev1_NoLyons$stigma_form == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    
    
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall2$TE.random.w[level] <- result$beta
    s_overall2$lower.random.w[level] <- result$ci.lb
    s_overall2$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall2$I2.w[level] <- i2$totalI2/100
    s_overall2$pval.Q.w[level] <- result$QEp
  }
}


# Save forest plot
png(file = "HIVprevalence_bin2_NoLyons.png", width = 27000, height = 18500, res = 500, pointsize = 40)



forest(s_overall2, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>2,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci", "w.random"),
       rightlabs = c("OR (95% CI)", "95% CI", "Weight"),
       bylab = c("Antincipated", "Enacted", "Internalized", "Mixed", "Perceived"),
       layout = "meta"
)

dev.off()




# Subgroup 3: By perpetrator (Family, health care, society/any, self)


#General meta-analysis
s_overall3 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = perpetrator,
  subgroup.name = "Perpetrator",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = StigmaPrev1_NoLyons,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall3)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = StigmaPrev1_NoLyons,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                     # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall3$TE.random <- result$b
s_overall3$lower.random <- result$ci.lb
s_overall3$upper.random <- result$ci.ub
s_overall3$I2 <- i2$totalI2/100
s_overall3$pval.Q <- result$QEp



for (level in levels(StigmaPrev1_NoLyons$perpetrator)) {
  tmp <- subset(StigmaPrev1_NoLyons, StigmaPrev1_NoLyons$perpetrator == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall3$TE.random.w[level] <- result$beta
    s_overall3$lower.random.w[level] <- result$ci.lb
    s_overall3$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall3$I2.w[level] <- i2$totalI2/100
    s_overall3$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "HIVprevalence_bin3_NoLyons.png", width = 25000, height = 17000, res = 500, pointsize = 40)



forest(s_overall3, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>2,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("Family/friends", "Healthcare", "Self", "Society/Any"),
       layout = "meta"
)

dev.off()


## Exclude studies that adjust for potential mediators

Stigma_prev1 <-subset(Stigma_prev, contrast != "Continuous")   #Removing the study with continuous/scale exposure

Stigma_prev2 <-subset(Stigma_prev1, is.na(adjusted_mediators))


Stigma_prev2 <- Stigma_prev2 %>% 
  mutate(estimate_n = row_number())

Stigma_prev2$study_n <- as.integer(factor(Stigma_prev2$study))

Stigma_prev2$study_n[Stigma_prev2$study == "Bowring (2018)"] <- 
  unique(Stigma_prev2$study_n[Stigma_prev2$study == "Lyons (2020b)"])

# Re-sequence to remove the gap (preserves grouping)
Stigma_prev2$study_n <- as.integer(factor(Stigma_prev2$study_n))


# Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_prev2,                  # Data
  random = ~ 1 | study_n/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)







##################################################### ART Coverage #########################################################


# Binary exposure only

Stigma_ART1 <-subset(Stigma_ART, contrast != "Continuous")   #Removing the study with continous/scale exposure
Stigma_ART1 <- Stigma_ART1 %>% 
  mutate(estimate_n = row_number())

# Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_ART1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(Stigma_ART1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y



round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = Stigma_ART1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)

#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_ART1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


######## Calculating the multilevel I2 

i2 <- var.comp(result)
summary(i2)

######### Copying the multilevel estimates into the overall model
s_overall$TE.random <- result$b
s_overall$lower.random <- result$ci.lb
s_overall$upper.random <- result$ci.ub
s_overall$I2 <- i2$totalI2/100
s_overall$tau2<- result$sigma2
s_overall$pval.Q <- result$QEp.0001


### Comparing the models
### We set the level 3 variance to zero to check if nesting estimates in studies has improved our model using c(level 3, level 2)
result_removed <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_ART1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML",                      # Restricted maximum likelihood
  sigma2 = c(0, NA)
)

summary(result_removed)
anova(result, result_removed)

## Looks like the AIC shows our reduced model to be better than the full model (multilevel)




# Save forest plot
png(file = "ARTcov_bin0.png", width = 30100, height = 7000, res = 500, pointsize = 40)

pdf(file = "ARTcov_bin0.pdf", width = 63, height = 16, pointsize = 40)


forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.2, 7),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "stigma_form", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Stigma forms", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       layout = "meta"
)

dev.off()

 


################################ Sensitivity analysis #############################################

##### Dropping studies with ordinal stigma scales/categories

Stigma_ART1 <-subset(Stigma_ART, contrast != "Continuous")   #Removing the study with continous/scale exposure
Stigma_ART1 <- Stigma_ART1 %>% 
  mutate(estimate_n = row_number())
ARTcov_sens <-subset(Stigma_ART1, contrast != "Ordinal")


# Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = ARTcov_sens,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(ARTcov_sens$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y



round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = ARTcov_sens,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)

#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = ARTcov_sens,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


######## Calculating the multilevel I2 

i2 <- var.comp(result)
summary(i2)

######### Copying the multilevel estimates into the overall model
s_overall$TE.random <- result$b
s_overall$lower.random <- result$ci.lb
s_overall$upper.random <- result$ci.ub
s_overall$I2 <- i2$totalI2/100
s_overall$tau2<- result$sigma2
s_overall$pval.Q <- result$QEp.0001





# Save forest plot
png(file = "ARTcov_sens.png", width = 30100, height = 7000, res = 500, pointsize = 40)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.2, 7),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "stigma_form", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Stigma forms", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       layout = "meta"
)

dev.off()


## Exclude studies that adjust for potential mediators (NONE)

Stigma_ART1 <-subset(Stigma_ART, contrast != "Continuous")   #Removing the study with continous/scale exposure

Stigma_ART2 <-subset(Stigma_ART1, is.na(adjusted_mediators))


Stigma_ART2 <- Stigma_ART2 %>% 
  mutate(estimate_n = row_number())

# Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_ART2,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

summary(result)

################################################# ART adherence ############################################################

# Binary exposure only

Stigma_adherence1 <-subset(Stigma_adherence, contrast != "Continuous")   #Removing the study with continuous/scale exposure
Stigma_adherence1 <- Stigma_adherence1 %>% 
  mutate(estimate_n = row_number())
# Stigma_adherence1 <-subset(Stigma_adherence1, estimate_n != 1)   #Removing Allam study with composite exposure

# Overall
result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_adherence1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(Stigma_adherence1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")

#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "ART adherence",
  sm = "OR",
  studlab = study,
  data = Stigma_adherence1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)

#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_adherence1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


######## Calculating the multilevel I2 

i2 <- var.comp(result)
summary(i2)

######### Copying the multilevel estimates into the overall model
s_overall$TE.random <- result$b
s_overall$lower.random <- result$ci.lb
s_overall$upper.random <- result$ci.ub
s_overall$I2 <- i2$totalI2/100
s_overall$tau2<- result$sigma2
s_overall$pval.Q <- result$QEp


### Comparing the models
### We set the level 3 variance to zero to check if nesting estimates in studies has improved our model using c(level 3, level 2)
result_removed <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_adherence1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML",                      # Restricted maximum likelihood
  sigma2 = c(0, NA)
)

summary(result_removed)
anova(result, result_removed)

## Looks like the AIC shows our reduced model to be better than the full model (multilevel)




# Save forest plot
png(file = "ARTadhere_bin0.png", width = 30500, height = 7000, res = 500, pointsize = 40)
pdf(file = "ARTadhere_bin0.pdf", width = 63, height = 14, pointsize = 40)


forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.2, 7),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "outcome_defn", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Outcome definition", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       layout = "meta"
)

dev.off()


## Exclude studies that adjust for potential mediators (NONE)


Stigma_adherence1 <-subset(Stigma_adherence, contrast != "Continuous")   #Removing the study with continuous/scale exposure

Stigma_adherence2 <-subset(Stigma_adherence1, is.na(adjusted_mediators))


Stigma_adherence2 <- Stigma_adherence2 %>% 
  mutate(estimate_n = row_number())
# Stigma_adherence1 <-subset(Stigma_adherence1, estimate_n != 1)   #Removing Allam study with composite exposure

# Overall
result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_adherence2,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)







# # Subgroup 1: By stigma types (HIV and sex work stigma)
# 
# 
# Stigma_adherence1 <-subset(Stigma_adherence, comparator != "Continuous")   #Removing the study with continuous/scale exposure
# 
# 
# #General meta-analysis
# s_overall <- metagen(
#   TE = best_estimate,
#   lower = best_ci_lower,
#   upper = best_ci_upper,
#   subgroup = exposure_type2,
#   sm = "OR",
#   studlab = study,
#   data = Stigma_adherence1,
#   common = FALSE,
#   random = TRUE,
#   method.tau = "DL",
#   backtransf = TRUE,
#   transf = FALSE
# )
# summary(s_overall)
# 
# #RMA
# 
# result <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_adherence1,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result)
# 
# 
# s_overall$TE.random <- result$b
# s_overall$lower.random <- result$ci.lb
# s_overall$upper.random <- result$ci.ub
# 
# for (level in levels(Stigma_adherence1$exposure_type2)) {
#   tmp <- subset(Stigma_adherence1,Stigma_adherence1$exposure_type2 == level)
#   
#   if (nrow(tmp) > 1){
#     result <- rma.mv(
#       yi = log_or,                   # Log-transformed odds ratios
#       V = var2,                    # Variance of log-transformed odds ratios
#       slab = study_num,                        # Study labels
#       data = Stigma_adherence1,                  # Data
#       random = ~ 1 | study_num/estimate_num,     # Random effects structure
#       method = "REML"                      # Restricted maximum likelihood
#     )
#     print(paste("Sub_group:", level))
#     print(exp(coef(result)))
#     
#     s_overall$TE.random.w[level] <- result$beta
#     s_overall$lower.random.w[level] <- result$ci.lb
#     s_overall$upper.random.w[level] <- result$ci.ub
#   }
# }
# 
# # Save forest plot
# png(file = "ARTadhere_bin.png", width = 8500, height = 2000, res = 300)
# 
# 
# 
# forest(s_overall, 
#        overall = TRUE,
#        comb.fixed = FALSE,    
#        comb.random = TRUE,    
#        pooled.events = FALSE,
#        subgroup = TRUE,
#        col.subgroup = "navy",
#        col.diamond = "deepskyblue3",
#        col.square = "darkorchid",
#        print.subgroup.name = FALSE,
#        common.subgroup = FALSE,
#        random.subgroup = TRUE,
#        test.overall.random = FALSE,
#        test.overall.common = FALSE,
#        test.subgroup = FALSE,
#        test.effect.subgroup.common = FALSE,
#        test.effect.subgroup.random = FALSE,
#        overall.hetstat = TRUE,
#        print.tau2 = TRUE,
#        print.I2 = TRUE,
#        print.pval.Q = TRUE,
#        xlim = c(0.1, 9),
#        xlab = "",
#        studlab = TRUE,
#        text.random = "Summary (random effects model)",
#        leftcols = c("study", "country", "exposure_definition", "stigma_type", "exposed_percentage", "outcome_definition", "ES_estimates"),
#        leftlabs = c("Study", "Country", "Exposure definition", "Stigma form", "% Exposed", "Outcome definition", "ES estimates"),
#        bylab = c("HIV Stigma", "Sexwork Stigma"),
#        layout = "meta"
# )
# 
# dev.off()
# 
# 
# 
# ## Subgroup 2: Stigma forms
# 
# Stigma_adherence1 <-subset(Stigma_adherence, comparator != "Continuous")   #Removing the study with continuous/scale exposure
# 
# 
# #General meta-analysis
# s_overall <- metagen(
#   TE = best_estimate,
#   lower = best_ci_lower,
#   upper = best_ci_upper,
#   subgroup = stigma_type,
#   sm = "OR",
#   studlab = study,
#   data = Stigma_adherence1,
#   common = FALSE,
#   random = TRUE,
#   method.tau = "DL",
#   backtransf = TRUE,
#   transf = FALSE
# )
# summary(s_overall)
# 
# #RMA
# 
# result <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_adherence1,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result)
# 
# 
# s_overall$TE.random <- result$b
# s_overall$lower.random <- result$ci.lb
# s_overall$upper.random <- result$ci.ub
# 
# for (level in levels(Stigma_adherence1$stigma_type)) {
#   tmp <- subset(Stigma_adherence1,Stigma_adherence1$stigma_type == level)
#   
#   if (nrow(tmp) > 1){
#     result <- rma.mv(
#       yi = log_or,                   # Log-transformed odds ratios
#       V = var2,                    # Variance of log-transformed odds ratios
#       slab = study_num,                        # Study labels
#       data = Stigma_adherence1,                  # Data
#       random = ~ 1 | study_num/estimate_num,     # Random effects structure
#       method = "REML"                      # Restricted maximum likelihood
#     )
#     print(paste("Sub_group:", level))
#     print(exp(coef(result)))
#     
#     s_overall$TE.random.w[level] <- result$beta
#     s_overall$lower.random.w[level] <- result$ci.lb
#     s_overall$upper.random.w[level] <- result$ci.ub
#   }
# }
# 
# # Save forest plot
# png(file = "ARTadhere_bin2.png", width = 8500, height = 2000, res = 300)
# 
# 
# 
# forest(s_overall, 
#        overall = TRUE,
#        comb.fixed = FALSE,    
#        comb.random = TRUE,    
#        pooled.events = FALSE,
#        subgroup = TRUE,
#        col.subgroup = "navy",
#        col.diamond = "deepskyblue3",
#        col.square = "darkorchid",
#        print.subgroup.name = FALSE,
#        common.subgroup = FALSE,
#        random.subgroup = TRUE,
#        test.overall.random = FALSE,
#        test.overall.common = FALSE,
#        test.subgroup = FALSE,
#        test.effect.subgroup.common = FALSE,
#        test.effect.subgroup.random = FALSE,
#        overall.hetstat = TRUE,
#        print.tau2 = TRUE,
#        print.I2 = TRUE,
#        print.pval.Q = TRUE,
#        xlim = c(0.1, 9),
#        xlab = "",
#        studlab = TRUE,
#        text.random = "Summary (random effects model)",
#        leftcols = c("study", "country", "exposure_definition", "exposure_type2", "exposed_percentage", "outcome_definition", "ES_estimates"),
#        leftlabs = c("Study", "Country", "Exposure definition", "Stigma type", "% Exposed", "Outcome definition", "ES estimates"),
#        bylab = c("Antincipated", "Enacted", "Internalized", "Mixed", "Perceived"),
#        layout = "meta"
# )
# 
# dev.off()
# 
# 
# 
# 
# ## Subgroup 3: Perpetrator
# 
# Stigma_adherence1 <-subset(Stigma_adherence, comparator != "Continuous")   #Removing the study with continuous/scale exposure
# 
# 
# #General meta-analysis
# s_overall <- metagen(
#   TE = best_estimate,
#   lower = best_ci_lower,
#   upper = best_ci_upper,
#   subgroup = perpetrator,
#   sm = "OR",
#   studlab = study,
#   data = Stigma_adherence1,
#   common = FALSE,
#   random = TRUE,
#   method.tau = "DL",
#   backtransf = TRUE,
#   transf = FALSE
# )
# summary(s_overall)
# 
# #RMA
# 
# result <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_adherence1,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result)
# 
# 
# s_overall$TE.random <- result$b
# s_overall$lower.random <- result$ci.lb
# s_overall$upper.random <- result$ci.ub
# 
# for (level in levels(Stigma_adherence1$perpetrator)) {
#   tmp <- subset(Stigma_adherence1,Stigma_adherence1$perpetrator == level)
#   
#   if (nrow(tmp) > 1){
#     result <- rma.mv(
#       yi = log_or,                   # Log-transformed odds ratios
#       V = var2,                    # Variance of log-transformed odds ratios
#       slab = study_num,                        # Study labels
#       data = Stigma_adherence1,                  # Data
#       random = ~ 1 | study_num/estimate_num,     # Random effects structure
#       method = "REML"                      # Restricted maximum likelihood
#     )
#     print(paste("Sub_group:", level))
#     print(exp(coef(result)))
#     
#     s_overall$TE.random.w[level] <- result$beta
#     s_overall$lower.random.w[level] <- result$ci.lb
#     s_overall$upper.random.w[level] <- result$ci.ub
#   }
# }
# 
# # Save forest plot
# png(file = "ARTadhere_bin3.png", width = 8500, height = 2000, res = 300)
# 
# 
# 
# forest(s_overall, 
#        overall = TRUE,
#        comb.fixed = FALSE,    
#        comb.random = TRUE,    
#        pooled.events = FALSE,
#        subgroup = TRUE,
#        col.subgroup = "navy",
#        col.diamond = "deepskyblue3",
#        col.square = "darkorchid",
#        print.subgroup.name = FALSE,
#        common.subgroup = FALSE,
#        random.subgroup = TRUE,
#        test.overall.random = FALSE,
#        test.overall.common = FALSE,
#        test.subgroup = FALSE,
#        test.effect.subgroup.common = FALSE,
#        test.effect.subgroup.random = FALSE,
#        overall.hetstat = TRUE,
#        print.tau2 = TRUE,
#        print.I2 = TRUE,
#        print.pval.Q = TRUE,
#        xlim = c(0.1, 9),
#        xlab = "",
#        studlab = TRUE,
#        text.random = "Summary (random effects model)",
#        leftcols = c("study", "country", "exposure_definition", "exposure_type2", "exposed_percentage", "outcome_definition", "ES_estimates"),
#        leftlabs = c("Study", "Country", "Exposure definition", "Stigma type", "% Exposed", "Outcome definition", "ES estimates"),
#        bylab = c("Family/friends", "Healthcare", "Self", "Society/Any"),
#        layout = "meta"
# )
# 
# dev.off()
# 
# 
# 
# 
# 
# 
# 
# 
# # Subgroup 4: By Time frame (Ever and Recent)
# 
# 
# Stigma_adherence1 <-subset(Stigma_adherence, comparator != "Continuous")   #Removing the study with continuous/scale exposure
# 
# 
# #General meta-analysis
# s_overall <- metagen(
#   TE = best_estimate,
#   lower = best_ci_lower,
#   upper = best_ci_upper,
#   subgroup = exposure_tf_bin,
#   subgroup.name = "Time frame",
#   sm = "OR",
#   studlab = study,
#   data = Stigma_adherence1,
#   common = FALSE,
#   random = TRUE,
#   method.tau = "DL",
#   backtransf = TRUE,
#   transf = FALSE
# )
# summary(s_overall)
# 
# #RMA
# 
# result <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_adherence1,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result)
# 
# 
# s_overall$TE.random <- result$b
# s_overall$lower.random <- result$ci.lb
# s_overall$upper.random <- result$ci.ub
# 
# for (level in levels(Stigma_adherence1$exposure_tf_bin)) {
#   tmp <- subset(Stigma_adherence1,Stigma_adherence1$exposure_tf_bin == level)
#   
#   if (nrow(tmp) > 1){
#     result <- rma.mv(
#       yi = log_or,                   # Log-transformed odds ratios
#       V = var2,                    # Variance of log-transformed odds ratios
#       slab = study_num,                        # Study labels
#       data = Stigma_adherence1,                  # Data
#       random = ~ 1 | study_num/estimate_num,     # Random effects structure
#       method = "REML"                      # Restricted maximum likelihood
#     )
#     print(paste("Sub_group:", level))
#     print(exp(coef(result)))
#     
#     s_overall$TE.random.w[level] <- result$beta
#     s_overall$lower.random.w[level] <- result$ci.lb
#     s_overall$upper.random.w[level] <- result$ci.ub
#   }
# }
# 
# # Save forest plot
# png(file = "ARTadhere_bin4.png", width = 8500, height = 2000, res = 300)
# 
# 
# 
# forest(s_overall, 
#        overall = TRUE,
#        comb.fixed = FALSE,    
#        comb.random = TRUE,    
#        pooled.events = FALSE,
#        subgroup = TRUE,
#        col.subgroup = "navy",
#        col.diamond = "deepskyblue3",
#        col.square = "darkorchid",
#        print.subgroup.name = FALSE,
#        common.subgroup = FALSE,
#        random.subgroup = TRUE,
#        test.overall.random = FALSE,
#        test.overall.common = FALSE,
#        test.subgroup = FALSE,
#        test.effect.subgroup.common = FALSE,
#        test.effect.subgroup.random = FALSE,
#        overall.hetstat = TRUE,
#        print.tau2 = TRUE,
#        print.I2 = TRUE,
#        print.pval.Q = TRUE,
#        xlim = c(0.1, 9),
#        xlab = "",
#        studlab = TRUE,
#        text.random = "Summary (random effects model)",
#        leftcols = c("study", "country", "exposure_definition", "stigma_type", "exposed_percentage", "outcome_definition", "ES_estimates"),
#        leftlabs = c("Study", "Country", "Exposure definition", "Stigma form", "% Exposed", "Outcome definition", "ES estimates"),
#        bylab = c("Ever", "Recent"),
#        layout = "meta"
# )
# 
# dev.off()
# 
# 



# # Continuous exposure only
# Stigma_adherence2 <-subset(Stigma_adherence, comparator == "Continuous")   #Removing the study with continuous/scale exposure
# 
# 
# #General meta-analysis
# s_overall <- metagen(
#   TE = best_estimate,
#   lower = best_ci_lower,
#   upper = best_ci_upper,
#   subgroup = exposure_type2,
#   sm = "OR",
#   studlab = study,
#   data = Stigma_adherence2,
#   common = FALSE,
#   random = TRUE,
#   method.tau = "DL",
#   backtransf = TRUE,
#   transf = FALSE
# )
# summary(s_overall)
# 
# #RMA
# 
# result <- rma.mv(
#   yi = log_or,                   # Log-transformed odds ratios
#   V = var2,                    # Variance of log-transformed odds ratios
#   slab = study_num,                        # Study labels
#   data = Stigma_adherence2,                  # Data
#   random = ~ 1 | study_num/estimate_num,     # Random effects structure
#   method = "REML"                      # Restricted maximum likelihood
# )
# summary(result)
# 
# 
# s_overall$TE.random <- result$b
# s_overall$lower.random <- result$ci.lb
# s_overall$upper.random <- result$ci.ub
# 
# for (level in levels(Stigma_adherence2$exposure_type2)) {
#   tmp <- subset(Stigma_adherence2,Stigma_adherence2$exposure_type2 == level)
#   
#   if (nrow(tmp) > 1){
#     result <- rma.mv(
#       yi = log_or,                   # Log-transformed odds ratios
#       V = var2,                    # Variance of log-transformed odds ratios
#       slab = study_num,                        # Study labels
#       data = Stigma_adherence2,                  # Data
#       random = ~ 1 | study_num/estimate_num,     # Random effects structure
#       method = "REML"                      # Restricted maximum likelihood
#     )
#     print(paste("Sub_group:", level))
#     print(exp(coef(result)))
#     
#     s_overall$TE.random.w[level] <- result$beta
#     s_overall$lower.random.w[level] <- result$ci.lb
#     s_overall$upper.random.w[level] <- result$ci.ub
#   }
# }
# 
# # Save forest plot
# png(file = "ARTadhere_cont.png", width = 7500, height = 1300, res = 300)
# 
# 
# 
# forest(s_overall, 
#        overall = FALSE,
#        comb.fixed = FALSE,    
#        comb.random = FALSE,    
#        pooled.events = FALSE,
#        subgroup = FALSE,
#        col.subgroup = "navy",
#        col.diamond = "deepskyblue3",
#        col.square = "darkorchid",
#        print.subgroup.name = FALSE,
#        common.subgroup = FALSE,
#        random.subgroup = FALSE,
#        test.overall.random = FALSE,
#        test.overall.common = FALSE,
#        test.subgroup = FALSE,
#        test.effect.subgroup.common = FALSE,
#        test.effect.subgroup.random = FALSE,
#        overall.hetstat = FALSE,
#        print.tau2 = FALSE,
#        print.I2 = FALSE,
#        print.pval.Q = FALSE,
#        xlim = c(0.1, 9),
#        xlab = "",
#        studlab = TRUE,
#        text.random = "Summary (random effects model)",
#        leftcols = c("study", "country", "exposure_definition", "stigma_type", "scale_range", "outcome_definition", "ES_estimates"),
#        leftlabs = c("Study", "Country", "Exposure definition", "Stigma form", "Scale range", "Outcome definition", "ES estimates"),
#        bylab = c("HIV Stigma", "Sexwork Stigma"),
#        layout = "meta"
# )
# 
# dev.off()
# 
# 
# 
# 
# 
# 
# 
# 
# 




###################################################### VL suppression #####################################################

# Binary exposure only

Stigma_vls1 <-subset(Stigma_vls, contrast != "Continuous")   #Removing the study with continuous/scale exposure
Stigma_vls1 <- Stigma_vls1 %>% 
  mutate(estimate_n = row_number())
Stigma_vls1 <- Stigma_vls1 %>%
  group_by(study) %>%
  mutate(estimate = row_number()) %>%
  ungroup()

# Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(Stigma_vls1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "Viral suppression",
  sm = "OR",
  studlab = study,
  data = Stigma_vls1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)

#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


######## Calculating the multilevel I2 

i2 <- var.comp(result)
summary(i2)

######### Copying the multilevel estimates into the overall model
s_overall$TE.random <- result$b
s_overall$lower.random <- result$ci.lb
s_overall$upper.random <- result$ci.ub
s_overall$I2 <- i2$totalI2/100
s_overall$tau2<- result$sigma2
s_overall$pval.Q <- result$QEp


### Comparing the models
### We set the level 3 variance to zero to check if nesting estimates in studies has improved our model using c(level 3, level 2)
result_removed <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML",                      # Restricted maximum likelihood
  sigma2 = c(0, NA)
)

summary(result_removed)
anova(result, result_removed)

## Looks like the AIC shows our reduced model to be better than the full model (multilevel)




# Save forest plot
png(file = "VLS_bin0.png", width = 24000, height = 9300, res = 500, pointsize = 45)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "",
       ylab = "",
       studlab = TRUE,
       forest.weight = FALSE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "VLS_cutoff", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Outcome definition", "ES estimates"),
       layout = "meta"
)

dev.off()

# Subgroup 1: By Stigma forms (HIV vs Sex work)


s_overall1 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower, 
  upper = best_ci_upper,
  subgroup = stigma_source,
  subgroup.name = "Sources of Stigma",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_vls1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall1)



#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall1$TE.random <- result$b
s_overall1$lower.random <- result$ci.lb
s_overall1$upper.random <- result$ci.ub
s_overall1$I2 <- i2$totalI2/100
s_overall1$pval.Q <- result$QEp



for (level in levels(Stigma_vls1$stigma_source)) {
  tmp <- subset(Stigma_vls1,Stigma_vls1$stigma_source == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall1$TE.random.w[level] <- result$beta
    s_overall1$lower.random.w[level] <- result$ci.lb
    s_overall1$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall1$I2.w[level] <- i2$totalI2/100
    s_overall1$pval.Q.w[level] <- result$QEp
    
  }
}

png(file = "VLS_bin1.png", width = 28000, height = 12500, res = 500, pointsize = 45)
pdf(file = "VLS_bin1.pdf", width = 57, height = 25, pointsize = 40)



forest(s_overall1, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.2, 7),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "outcome_defn3_popn"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "Outcome definition"),
       rightcols = c("effect", "ci"),
       bylab = c("HIV Stigma", "Sexwork Stigma"),
       layout = "meta"
)

dev.off()



# Subgroup 2: By stigma types (Anticipated, perceived, enacted, internalized, mixed)

# Binary exposure only

#General meta-analysis
s_overall2 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = stigma_type2,
  subgroup.name = "Stigma types",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_vls1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts,                    # Attaching the precalculated weights
  control=list(optimizer="nlminb", rel.tol=1e-8) 
)
summary(s_overall2)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall2$TE.random <- result$b
s_overall2$lower.random <- result$ci.lb
s_overall2$upper.random <- result$ci.ub
s_overall2$I2 <- i2$totalI2/100
s_overall2$pval.Q <- result$QEp



for (level in levels(Stigma_vls1$stigma_type2)) {
  tmp <- subset(Stigma_vls1,Stigma_vls1$stigma_type2 == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    
    
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall2$TE.random.w[level] <- result$beta
    s_overall2$lower.random.w[level] <- result$ci.lb
    s_overall2$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall2$I2.w[level] <- i2$totalI2/100
    s_overall2$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "VLS_bin2.png", width = 23000, height = 15500, res = 500, pointsize = 40)



forest(s_overall2, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>5,       # Enable subgroup display - all subgroups have <3 estimates,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.4, 5),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates", "outcome_defn"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates", "Outcome definition"),
       rightcols = c("effect", "ci"),
       bylab = c("Antincipated", "Enacted", "Internalized", "Mixed", "Perceived"),
       layout = "meta"
)

dev.off()



# Subgroup 3: By perpetrator (Family, health care, society/any, self)


#General meta-analysis
s_overall3 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = perpetrator,
  subgroup.name = "Perpetrator",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_vls1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall3)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall3$TE.random <- result$b
s_overall3$lower.random <- result$ci.lb
s_overall3$upper.random <- result$ci.ub
s_overall3$I2 <- i2$totalI2/100
s_overall3$pval.Q <- result$QEp



for (level in levels(Stigma_vls1$perpetrator)) {
  tmp <- subset(Stigma_vls1,Stigma_vls1$perpetrator == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall3$TE.random.w[level] <- result$beta
    s_overall3$lower.random.w[level] <- result$ci.lb
    s_overall3$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall3$I2.w[level] <- i2$totalI2/100
    s_overall3$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "VLS_bin3.png", width = 24000, height = 15000, res = 500, pointsize = 40)



forest(s_overall3, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates", "outcome_defn"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates", "Outcome definition"),
       bylab = c("Family/friends", "Healthcare", "Self", "Society/Any"),
       layout = "meta"
)

dev.off()






# Subgroup 4: By time frame (Ever, Recent)


#General meta-analysis
s_overall4 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = exposure_tf_bin,
  subgroup.name = "Stigma timeframe",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_vls1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall4)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)

i2 <- var.comp(result)
summary(i2)

s_overall4$TE.random <- result$b
s_overall4$lower.random <- result$ci.lb
s_overall4$upper.random <- result$ci.ub
s_overall4$I2 <- i2$totalI2/100
s_overall4$pval.Q <- result$QEp



for (level in levels(Stigma_vls1$exposure_tf_bin)) {
  tmp <- subset(Stigma_vls1,Stigma_vls1$exposure_tf_bin == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML"                           # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall4$TE.random.w[level] <- result$beta
    s_overall4$lower.random.w[level] <- result$ci.lb
    s_overall4$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall4$I2.w[level] <- i2$totalI2/100
    s_overall4$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "VLS_bin4.png", width = 24000, height = 14000, res = 500, pointsize = 40)



forest(s_overall4, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "stigma_source", "stigma_type2", "ES_estimates", "outcome_defn"),
       leftlabs = c("Study", "Country", "Types of stigma", "Forms of stigma", "ES estimates", "Outcome definition"),
       bylab = c("Recent", "Ever"),
       layout = "meta"
)

dev.off()




# Subgroup 5: By Adjustment (aOR vs uOR)



#General meta-analysis
s_overall5 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower, 
  upper = best_ci_upper,
  subgroup = ES_estimates,
  subgroup.name = "Confounder Adjustment",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_vls1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall5)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


i2 <- var.comp(result)
summary(i2)

s_overall5$TE.random <- result$b
s_overall5$lower.random <- result$ci.lb
s_overall5$upper.random <- result$ci.ub
s_overall5$I2 <- i2$totalI2/100
s_overall5$pval.Q <- result$QEp



for (level in levels(Stigma_vls1$ES_estimates)) {
  tmp <- subset(Stigma_vls1,Stigma_vls1$ES_estimates == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall5$TE.random.w[level] <- result$beta
    s_overall5$lower.random.w[level] <- result$ci.lb
    s_overall5$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall5$I2.w[level] <- i2$totalI2/100
    s_overall5$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "VLS_bin5.png", width = 27000, height = 12000, res = 500, pointsize = 40)
pdf(file = "VLS_bin5.pdf", width = 60, height = 24, pointsize = 40)



forest(s_overall5, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 40,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.2, 7),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "VLS_cutoff"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "Outcome definition"),
       rightcols = c("effect", "ci"),
       bylab = c("Adjusted", "Unadjusted"),
       layout = "meta"
)

dev.off()




# Subgroup 5: By Outcome definition 1



#General meta-analysis
s_overall6 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower, 
  upper = best_ci_upper,
  subgroup = outcome_defn3_popn,
  subgroup.name = "Outcome definition",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_vls1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall6)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


i2 <- var.comp(result)
summary(i2)

s_overall6$TE.random <- result$b
s_overall6$lower.random <- result$ci.lb
s_overall6$upper.random <- result$ci.ub
s_overall6$I2 <- i2$totalI2/100
s_overall6$pval.Q <- result$QEp



for (level in levels(Stigma_vls1$outcome_defn)) {
  tmp <- subset(Stigma_vls1,Stigma_vls1$outcome_defn == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_n,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall6$TE.random.w[level] <- result$beta
    s_overall6$lower.random.w[level] <- result$ci.lb
    s_overall6$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall6$I2.w[level] <- i2$totalI2/100
    s_overall6$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "VLS_bin6.png", width = 28200, height = 12700, res = 500, pointsize = 45)
pdf(file = "VLS_bin6.pdf", width = 60, height = 24, pointsize = 40)



forest(s_overall6, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       subgroup = k.w>3,       # Enable subgroup display,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       text.subgroup.nohet = TRUE,
       xlim = c(0.2, 7),
       plotwidth=unit(20, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(20, "mm"),
       xlab = "Odds ratio",
       smlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "exposure_definition2", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Exposure definition", "ES estimates"),
       rightcols = c("effect", "ci"),
       bylab = c("Among HIV+", "On ART"),
       layout = "meta"
)

dev.off()








# Subgroup 7: By Outcome definition 2


Stigma_vls1 <- Stigma_vls1 %>%
  mutate(
    vls_group = factor(
      ifelse(grepl("[<≤]\\s*1000", outcome_definition), "<1000", "Other"),
      levels = c("<1000", "Other")
    )
  )

# Verify
table(Stigma_vls1$vls_group)
table(Stigma_vls1$vls_group, Stigma_vls1$outcome_definition)

#General meta-analysis
s_overall7 <- metagen(
  TE = best_estimate,
  lower = best_ci_lower, 
  upper = best_ci_upper,
  subgroup = vls_group,
  subgroup.name = "Outcome definition",
  random.subgroup = TRUE,
  test.subgroup = gs("test.subgroup"),
  sm = "OR",
  studlab = study,
  data = Stigma_vls1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
)
summary(s_overall7)

#RMA Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls1,                  # Data
  random = ~ 1 | study/estimate_num,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


i2 <- var.comp(result)
summary(i2)

s_overall7$TE.random <- result$b
s_overall7$lower.random <- result$ci.lb
s_overall7$upper.random <- result$ci.ub
s_overall7$I2 <- i2$totalI2/100
s_overall7$pval.Q <- result$QEp



for (level in levels(Stigma_vls1$vls_group)) {
  tmp <- subset(Stigma_vls1,Stigma_vls1$vls_group == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var,                    # Variance of log-transformed odds ratios
      slab = study,                        # Study labels
      data = tmp,                  # Data
      random = ~ 1 | study/estimate_num,     # Random effects structure
      method = "REML",                           # Restricted maximum likelihood
      control=list(optimizer="nlminb", rel.tol=1e-8)           # Fixing the optimization issue and adjusting the log likelihood to a small number that convergence can occur "https://www.metafor-project.org/doku.php/tips:convergence_problems_rma_mv"    
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall7$TE.random.w[level] <- result$beta
    s_overall7$lower.random.w[level] <- result$ci.lb
    s_overall7$upper.random.w[level] <- result$ci.ub
    
    i2 <- var.comp(result)
    s_overall7$I2.w[level] <- i2$totalI2/100
    s_overall7$pval.Q.w[level] <- result$QEp
    
  }
}


# Save forest plot
png(file = "VLS_bin7.png", width = 25000, height = 15000, res = 500, pointsize = 45)
pdf(file = "VLS_bin7.pdf", width = 55, height = 26, pointsize = 45)





forest(s_overall7, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       subgroup = TRUE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = TRUE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = FALSE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(30, "mm"),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "ES_estimates", "outcome_definition"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "ES estimates", "Outcome definition"),
       layout = "meta"
)

dev.off()




## Exclude studies that adjust for potential mediators (NONE)


Stigma_vls1 <-subset(Stigma_vls, contrast != "Continuous")   #Removing the study with continuous/scale exposure

Stigma_vls2 <-subset(Stigma_vls1, is.na(adjusted_mediators))


Stigma_vls2 <- Stigma_vls2 %>% 
  mutate(estimate_n = row_number())
Stigma_vls2 <- Stigma_vls2 %>%
  group_by(study) %>%
  mutate(estimate = row_number()) %>%
  ungroup()

# Overall

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = Stigma_vls2,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


################################ Sensitivity analysis #############################################
# Excluding ordinal stigma measures


## HIV Testing

Stigma_testing1 <-subset(Stigma_testing, contrast != "Continuous")   #Removing the study with continuous/scale exposure
Stigma_testing1 <- Stigma_testing1 %>% 
  mutate(estimate_n = row_number())
Stigma_testing1 <- Stigma_testing1 %>%
  group_by(study) %>%
  mutate(estimate = row_number()) %>%
  ungroup()


HIVtesting_sens1 <-subset(Stigma_testing1, contrast != "Ordinal" & outcome== "HIV testing")


result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = HIVtesting_sens1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(HIVtesting_sens1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = HIVtesting_sens1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)




# Save forest plot
png(file = "HIVtesting_sens.png", width = 23000, height = 11000, res = 500, pointsize = 45)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(16, "mm"),
       xlab = "",
       ylab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "outcome_defn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Outcome definition", "ES estimates"),
       layout = "meta"
)

dev.off()


## HIV Prevalence

Stigma_prev1 <-subset(Stigma_prev, contrast != "Continuous")   #Removing the study with continuous/scale exposure
Stigma_prev1 <- Stigma_prev1 %>% 
  mutate(estimate_n = row_number())
Stigma_prev1 <- Stigma_prev1 %>%
  group_by(study) %>%
  mutate(estimate = row_number()) %>%
  ungroup()


HIVprev_sens1 <-subset(Stigma_prev1, contrast != "Ordinal" & outcome== "HIV status")


result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = HIVprev_sens1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(HIVprev_sens1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Prevalence",
  sm = "OR",
  studlab = study,
  data = HIVprev_sens1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)




# Save forest plot
png(file = "HIVprevalence_sens.png", width = 23000, height = 11000, res = 500, pointsize = 45)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(16, "mm"),
       xlab = "",
       ylab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "outcome_defn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Outcome definition", "ES estimates"),
       layout = "meta"
)

dev.off()



## ART Use

Stigma_ART1 <-subset(Stigma_testing, contrast != "Continuous")   #Removing the study with continuous/scale exposure
Stigma_testing1 <- Stigma_testing1 %>% 
  mutate(estimate_n = row_number())
Stigma_testing1 <- Stigma_testing1 %>%
  group_by(study) %>%
  mutate(estimate = row_number()) %>%
  ungroup()


HIVtesting_sens1 <-subset(Stigma_testing1, contrast != "Ordinal" & outcome== "HIV testing")


result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = HIVtesting_sens1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(HIVtesting_sens1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "HIV Testing",
  sm = "OR",
  studlab = study,
  data = HIVtesting_sens1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)




# Save forest plot
png(file = "HIVtesting_sens.png", width = 23000, height = 11000, res = 500, pointsize = 45)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(16, "mm"),
       xlab = "",
       ylab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "outcome_defn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Outcome definition", "ES estimates"),
       layout = "meta"
)

dev.off()

## Viral suppression
Stigma_vls1 <-subset(Stigma_vls, comparator != "Continuous")   #Removing the study with continuous/scale exposure
Stigma_vls1 <- Stigma_vls1 %>% 
  mutate(estimate_n = row_number())
Stigma_vls1 <- Stigma_vls1 %>%
  group_by(study) %>%
  mutate(estimate = row_number()) %>%
  ungroup()


vls_sens1 <-subset(Stigma_vls1, contrast != "Ordinal" & outcome== "Viral suppression")


result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var,                    # Variance of log-transformed odds ratios
  slab = study,                        # Study labels
  data = vls_sens1,                  # Data
  random = ~ 1 | study/estimate_n,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)

#### Calculating Multi-level Weights manually
W <- weights(result, type="matrix")
X <- model.matrix(result)
y <- cbind(vls_sens1$log_or)
solve(t(X) %*% W %*% X) %*% t(X) %*% W %*% y


round(weights(result, type="matrix"), 4)
wts <- weights(result, type="rowsum")


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  name = "Viral suppression",
  sm = "OR",
  studlab = study,
  data = vls_sens1,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE,
  cluster = study, detail.tau = c("study", "study/estimate_n"),
  keeprma = gs("keeprma"),
  weights = wts                    # Attaching the precalculated weights
)
summary(s_overall)




# Save forest plot
png(file = "VLS_sens.png", width = 23000, height = 9000, res = 500, pointsize = 45)



forest(s_overall, 
       overall = TRUE,
       comb.fixed = FALSE,    
       comb.random = TRUE,    
       pooled.events = FALSE,
       fontsize = 45,
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       overall.hetstat = TRUE,
       print.tau2 = TRUE,
       print.I2 = TRUE,
       print.pval.Q = TRUE,
       xlim = c(0.1, 3),
       plotwidth=unit(6, "cm"),
       colgap=unit(12, "mm"),
       colgap.left=unit(12, "mm"), colgap.right=unit(12, "mm"),
       colgap.forest=unit(16, "mm"),
       xlab = "",
       ylab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_tf_bin", "outcome_defn", "ES_estimates"),
       leftlabs = c("Study", "Country", "Stigma timeframe", "Outcome definition", "ES estimates"),
       layout = "meta"
)

dev.off()






# Continuous exposure only
Stigma_vls2 <-subset(Stigma_vls, comparator == "Continuous")   #Removing the study with continuous/scale exposure


#General meta-analysis
s_overall <- metagen(
  TE = best_estimate,
  lower = best_ci_lower,
  upper = best_ci_upper,
  subgroup = exposure_type2,
  sm = "OR",
  studlab = study,
  data = Stigma_vls2,
  common = FALSE,
  random = TRUE,
  method.tau = "DL",
  backtransf = TRUE,
  transf = FALSE
)
summary(s_overall)

#RMA

result <- rma.mv(
  yi = log_or,                   # Log-transformed odds ratios
  V = var2,                    # Variance of log-transformed odds ratios
  slab = study_num,                        # Study labels
  data = Stigma_vls2,                  # Data
  random = ~ 1 | study_num/estimate_num,     # Random effects structure
  method = "REML"                      # Restricted maximum likelihood
)
summary(result)


s_overall$TE.random <- result$b
s_overall$lower.random <- result$ci.lb
s_overall$upper.random <- result$ci.ub

for (level in levels(Stigma_vls2$exposure_type2)) {
  tmp <- subset(Stigma_vls,Stigma_vls2$exposure_type2 == level)
  
  if (nrow(tmp) > 1){
    result <- rma.mv(
      yi = log_or,                   # Log-transformed odds ratios
      V = var2,                    # Variance of log-transformed odds ratios
      slab = study_num,                        # Study labels
      data = Stigma_vls2,                  # Data
      random = ~ 1 | study_num/estimate_num,     # Random effects structure
      method = "REML"                      # Restricted maximum likelihood
    )
    print(paste("Sub_group:", level))
    print(exp(coef(result)))
    
    s_overall$TE.random.w[level] <- result$beta
    s_overall$lower.random.w[level] <- result$ci.lb
    s_overall$upper.random.w[level] <- result$ci.ub
  }
}

# Save forest plot
png(file = "VLS_cont.png", width = 7600, height = 1500, res = 300)



forest(s_overall, 
       overall = FALSE,
       comb.fixed = FALSE,    
       comb.random = FALSE,    
       pooled.events = FALSE,
       subgroup = FALSE,
       col.subgroup = "navy",
       col.diamond = "deepskyblue3",
       col.square = "darkorchid",
       print.subgroup.name = FALSE,
       common.subgroup = FALSE,
       random.subgroup = FALSE,
       test.overall.random = FALSE,
       test.overall.common = FALSE,
       test.subgroup = FALSE,
       test.effect.subgroup.common = FALSE,
       test.effect.subgroup.random = FALSE,
       overall.hetstat = FALSE,
       print.tau2 = FALSE,
       print.I2 = FALSE,
       print.pval.Q = FALSE,
       xlim = c(0.1, 9),
       xlab = "",
       studlab = TRUE,
       text.random = "Summary (random effects model)",
       leftcols = c("study", "country", "exposure_definition", "stigma_type", "scale_range", "outcome_definition", "ES_estimates"),
       leftlabs = c("Study", "Country", "Exposure definition", "Stigma form", "Scale range", "Outcome definition", "ES estimates"),
       bylab = c("HIV Stigma", "Sexwork Stigma"),
       layout = "meta"
)

dev.off()





######################################################### Robust Variance Estimation #########################################################
######################################################### Correlated and Hierarchical Effects (CHE)


# constant sampling correlation assumption
rho <- 0.6


# constant sampling correlation working model
V <- with(Stigma_testing1, 
          impute_covariance_matrix(vi = var,
                                   cluster = study,
                                   r = rho))

che.model <- rma.mv(log_or ~ 1,
                    V = V,
                    random = ~ 1 | study/estimate_num,
                    data = Stigma_testing1)

summary(che.model)

conf_int(che.model, 
         vcov = "CR2")


i2 <- var.comp(che.model)
summary(i2)


# constant sampling correlation working model
V <- with(Stigma_prev1, 
          impute_covariance_matrix(vi = var,
                                   cluster = study,
                                   r = rho))

che.model <- rma.mv(log_or ~ 1,
                    V = V,
                    random = ~ 1 | study/estimate_num,
                    data = Stigma_prev1)

summary(che.model)

conf_int(che.model, 
         vcov = "CR2")





# constant sampling correlation working model
V <- with(Stigma_ART1, 
          impute_covariance_matrix(vi = var,
                                   cluster = study,
                                   r = rho))

che.model <- rma.mv(log_or ~ 1,
                    V = V,
                    random = ~ 1 | study/estimate_num,
                    data = Stigma_ART1,
                    sparse = TRUE)

summary(che.model)

conf_int(che.model, 
         vcov = "CR2")





# constant sampling correlation working model
V <- with(Stigma_adherence1, 
          impute_covariance_matrix(vi = var,
                                   cluster = study,
                                   r = rho))

che.model <- rma.mv(log_or ~ 1,
                    V = V,
                    random = ~ 1 | study/estimate_num,
                    data = Stigma_adherence1,
                    sparse = TRUE)

summary(che.model)

conf_int(che.model, 
         vcov = "CR2")




# constant sampling correlation working model

V <- with(Stigma_vls1, 
          impute_covariance_matrix(vi = var,
                                   cluster = study,
                                   r = rho))

che.model <- rma.mv(log_or ~ 1,
                    V = V,
                    random = ~ 1 | study/estimate_num,
                    data = Stigma_vls1,
                    sparse = TRUE)

summary(che.model)
conf_int(che.model, 
         vcov = "CR2")


