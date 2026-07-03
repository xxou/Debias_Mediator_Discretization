# ******************************************************
#          HPC: Rscript 1_boots_joblists.R       -------
# ******************************************************
# - Generates .txt files containing all bash tasks  
# - Creates corresponding .sh files for job submission  
# ******************************************************
# For predefined fixed-width discretization 
# Compares the performance of estimators under misspecification 
# - n = 5000
# - equal = "custom"
# - fixed cutoffs from HPC_fixed_width/define_fixed_points.R
# ******************************************************


unit_n = 1000
K_list = c(2:24, seq(from = 25, to = 50, by = 5), seq(from = 55, to = 105, by = 10))

# Job settings
param_grid <- expand.grid(taskfile = "Rscript 2_boots_simu_process.R",
                          seed = 1:unit_n,
                          K = K_list
)


param_grid$joblist<-paste(param_grid$taskfile,
                          param_grid$seed,
                          param_grid$K)


n_list <- nrow(param_grid) / unit_n  # Write each chunk of simu_n rows to a separate text file

for (i in 1:n_list) {
  # Calculate the row indices for the ith chunk
  start_row <- ((i - 1) * unit_n) + 1
  end_row <- i * unit_n
  
  # Write the chunk to a text file
  write.table(param_grid[start_row:end_row, 'joblist'], 
              file = paste0(here::here("simulation/simu2_adv_data_dist/simu_process/HPC_fixed_width/HPC_misspecified_fixed/boots_jobn"),i,".txt"), 
              row.names = FALSE, col.names = FALSE, quote = F)
}


