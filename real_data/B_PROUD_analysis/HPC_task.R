# ******************************************************
#          HPC: run job                    -------------
# ******************************************************


args     = commandArgs(trailingOnly=T)
K        = as.numeric(args[1])
y.family = as.character(args[2])


# K = 3; y.family = "binomial"
# K = 2; y.family = "gaussian"

source(here::here("real_data/B_PROUD_analysis/SL_modeling.R"))
source(here::here("real_data/B_PROUD_analysis/SL.learner.R"))

load(here::here("real_data/data/B_PROUD_used.Rdata"))
data = B_PROUD_used

if(y.family == "binomial"){data$Y = data$Y_01}


pacman::p_load(
  SuperLearner,
  glmnet,
  mgcv,
  ranger,
  xgboost
)


PS.SL = OUT.SL = c("SL.glm.interaction", "SL.glmnet", "SL.gam", "SL.ranger.1000", "SL.xgboost", "SL.dbarts")
# PS.SL = OUT.SL = "SL.glm.interaction"
# PS.SL = OUT.SL = "SL.dbarts"
set.seed(1617)
est = SL_estimator(data, K = K, y.family = y.family, 
                   PS.SL = PS.SL,
                   OUT.SL = OUT.SL
)

save(est, file = paste0(here::here("real_data/output/"), "K", K, "_", y.family, ".Rdata"))
