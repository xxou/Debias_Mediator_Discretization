# ********************************************
#        B-PROUD data
# ********************************************
# Check distribution
# Categorize
# ********************************************


pacman::p_load(tidyverse, gtsummary, mice)

# Load data

# ********************
#  1. Data Check  ----
# ********************
# Exposure: STEMO; The MSU reached the emergency scene after dispatch
# Mediator: mds_alarm_to_needle
# Outcome: mrs; Ordinal (seven categories)
# Covariates: systolic_before, nihss_before

B_PROUD <- read.csv("real_data/data/B_PROUD/export_continuousM.csv") 
head(B_PROUD)
B_PROUD <- B_PROUD |> 
  mutate(mds_alarm_to_needle = ifelse(mds_tpa == 0, 0, mds_alarm_to_needle),
         STEMO = as.numeric(STEMO)) |> 
  rename(A = STEMO, 
         M = mds_alarm_to_needle, 
         X1 = systolic_before, 
         X2 = nihss_before,
         Y = mrs)



# .............................
## (1) impute missing data ----
set.seed(617)
md.pattern(B_PROUD)

imp <- mice(B_PROUD, m = 5, method = 'pmm', seed = 617)
summary(imp)

densityplot(imp, ~ X1 + X2 + M + Y | .imp)

B_PROUD_imp <- complete(imp, 1)

save(B_PROUD_imp, file = "real_data/data/B_PROUD_imp.Rdata")



# .............................
# (2) check distribution   ----

load("real_data/data/B_PROUD_imp.Rdata")


par(mfrow = c(2, 1))
hist(B_PROUD_imp[B_PROUD_imp$A==1, ]$M, breaks = 30)
hist(B_PROUD_imp[B_PROUD_imp$A==0, ]$M, breaks = 30)

tbl_summary(B_PROUD_imp, by = A)


# **********************
#  2. categorize M  ----
# **********************
min(B_PROUD_imp[B_PROUD_imp$M>0, "M"])
summary(B_PROUD_imp$M)
quantile(B_PROUD_imp$M, seq(0.1, 1, 0.1))
quantile(B_PROUD_imp[B_PROUD$A == 1, ]$M, seq(0.1, 1, 0.1))
quantile(B_PROUD_imp[B_PROUD$A == 0, ]$M, seq(0.1, 1, 0.1))

B_PROUD_used <- B_PROUD_imp |> mutate(
  M_K2 = factor(case_when(M <= 40 ~ "1", T ~ "2")),
  M_K3 = factor(case_when(M <= 36 ~ "1", M <= 60 ~ "2", T ~ "3")),
  M_K4 = factor(case_when(M <= 28 ~ "1", M <= 56 ~ "2", M <= 68 ~ "3", T ~ "4")),
  M_K5 = factor(case_when(M <= 23 ~ "1", M <= 50 ~ "2", M <= 62 ~ "3", M <= 72 ~ "4",  T ~ "5")),
  
  Y_01 = if_else(Y == 0, 0, 1)
) |> arrange(M) |> mutate(index = 1:n())

tbl_summary(B_PROUD_used, by = A)


save(B_PROUD_used, file = "real_data/data/B_PROUD_used.Rdata")


