# ******************************************************
#          HPC: Rscript 1_joblists.R         ---------
# ******************************************************
# - Generates .txt files containing all bash tasks  
# - Creates corresponding .sh files for job submission  
# Job settings
param_grid <- expand.grid(taskfile = "Rscript HPC_task.R",
                          K = c(2, 3, 4, 5),
                          y.family = c("gaussian", "binomial")
)


param_grid$joblist<-paste(param_grid$taskfile,
                          param_grid$K,
                          param_grid$y.family
                          )


# Write the chunk to a text file
write.table(param_grid[ , 'joblist'], 
            file = paste0(here::here("real_data/B_PROUD_analysis/"),"joblist_n1.txt"), 
            row.names = FALSE, col.names = FALSE, quote = F)


