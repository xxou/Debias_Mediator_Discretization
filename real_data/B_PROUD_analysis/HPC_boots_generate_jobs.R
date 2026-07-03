# ******************************************************
#          HPC: Rscript 1_boots_joblists.R         ---------
# ******************************************************
# - Generates .txt files containing all bash tasks  
# - Creates corresponding .sh files for job submission  

unit_n = 1000
# Job settings
param_grid <- expand.grid(taskfile = "Rscript HPC_boots_task.R",
                          boots = 1:1000,
                          K = c(2, 3, 4, 5),
                          y.family = c("gaussian", "binomial")
)


param_grid$joblist<-paste(param_grid$taskfile,
                          param_grid$boots,
                          param_grid$K,
                          param_grid$y.family)


n_list <- nrow(param_grid) / unit_n  # Write each chunk of simu_n rows to a separate text file

for (i in 1:n_list) {
  # Calculate the row indices for the ith chunk
  start_row <- ((i - 1) * unit_n) + 1
  end_row <- i * unit_n
  
  # Write the chunk to a text file
  write.table(param_grid[start_row:end_row, 'joblist'], 
              file = paste0(here::here("real_data/B_PROUD_analysis/boots_jobn"),i,".txt"), 
              row.names = FALSE, col.names = FALSE, quote = F)
}


