# ******************************************************
#          HPC: run job                    -------------
# ******************************************************


args     = commandArgs(trailingOnly=T)
boots    = as.numeric(args[1])
K        = as.numeric(args[2])
y.family = as.character(args[3])

# boots = 1
# K = 3; y.family = "binomial"
# K = 2; y.family = "gaussian"



source(here::here("real_data/B_PROUD_analysis/SL_modeling.R"))
source(here::here("real_data/B_PROUD_analysis/SL.learner.R"))


# Bootstrap samples
load(here::here("real_data/data/B_PROUD_used.Rdata"))

set.seed(boots)

n = nrow(B_PROUD_used)
data = B_PROUD_used[sample(1:n, n, replace = T) , ] |> 
  arrange(M) |> mutate(index = 1:n)

if(y.family == "binomial"){data$Y = data$Y_01}


# Learner settings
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

# Run task
est = SL_estimator(data, K = K, y.family = y.family, 
                   PS.SL = PS.SL,
                   OUT.SL = OUT.SL
)

est = est$out
save(est, file = paste0(here::here("real_data/output/"), "boots", boots, "_K", K, "_", y.family, ".Rdata"))
