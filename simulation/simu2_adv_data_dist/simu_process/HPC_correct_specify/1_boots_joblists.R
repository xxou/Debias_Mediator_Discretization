# ****************************************************************************
#                  HPC: Rscript 1_boots_joblists.R                    -------
# ****************************************************************************
# - Generates .txt files containing all bash tasks  
# - Creates corresponding .sh files for job submission 
# ****************************************************************************
# For Figure 4 in the paper, 
# Compares the performance of the two estimators under correct specification 
# - When K increases
# ****************************************************************************

unit_n = 1000
# Job settings
param_grid <- expand.grid(taskfile = "Rscript 2_boots_simu_process.R",
                          seed = 1:unit_n,
                          K = c(2:24, seq(from = 25, to = 50, by = 5), seq(from = 55, to = 105, by = 10)),
                          n_equal = c("500 freq", "5000 freq", "5000 width")
                          )
 

param_grid$joblist<-paste(param_grid$taskfile,
                          param_grid$seed,
                          param_grid$K,
                          param_grid$n_equal)


n_list <- nrow(param_grid) / unit_n  # Write each chunk of simu_n rows to a separate text file

for (i in 1:n_list) {
  # Calculate the row indices for the ith chunk
  start_row <- ((i - 1) * unit_n) + 1
  end_row <- i * unit_n
  
  # Write the chunk to a text file
  write.table(param_grid[start_row:end_row, 'joblist'], 
              file = paste0(here::here("simulation/simu2_adv_data_dist/simu_process/HPC_correct_specify/boots_jobn"),i,".txt"), 
              row.names = FALSE, col.names = FALSE, quote = F)
}


