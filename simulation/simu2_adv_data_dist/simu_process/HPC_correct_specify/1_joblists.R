# ******************************************************
#          HPC: Rscript 1_joblists.R         ---------
# ******************************************************
# - Generates .txt files containing all bash tasks  
# - Creates corresponding .sh files for job submission 
# ******************************************************
# For Figure 3 in the paper, 
# Compares the performance of the two estimators under correct specification 
# - When sample size increases.
# - When K increases

unit_n = 1000
# Job settings
param_grid <- expand.grid(seed = 1:unit_n,
                          n = c(500, 1000, 2000, 5000, 50000),
                          equal = c("freq", "width")
                          )


param_grid$joblist<-paste("Rscript 2_simu_process.R",
                          param_grid$seed,
                          param_grid$n,
                          param_grid$equal)


n_list <- nrow(param_grid) / unit_n  # Write each chunk of simu_n rows to a separate text file

for (i in 1:n_list) {
  # Calculate the row indices for the ith chunk
  start_row <- ((i - 1) * unit_n) + 1
  end_row <- i * unit_n
  
  # Write the chunk to a text file
  write.table(param_grid[start_row:end_row, 'joblist'], 
              file = paste0(here::here("simulation/simu2_adv_data_dist/simu_process/HPC_correct_specify/"), "joblist_n", i, ".txt"), 
              row.names = FALSE, col.names = FALSE, quote = F)
}


