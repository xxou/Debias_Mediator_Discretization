# ***************************************************
#          HPC: get results                    -----
# ***************************************************
# vim 3_get_boots_results.R
# Rscript 3_get_boots_results.R 
# ........................................
# For predefined fixed-width discretization 
# Compares the performance of estimators under misspecification 
# - n = 5000
# - equal = "custom"
# ***************************************************

equal = "custom"
n = 5000
unit_n = 1000
K_list = c(2:24, seq(from = 25, to = 50, by = 5), seq(from = 55, to = 105, by = 10))

# Job settings
param_grid <- expand.grid(seed = 1:unit_n,
                          K = K_list)


param_grid$file_name <- paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_misspecification_fixed_width/boot_mis_fixed_width_"),
                               param_grid$seed, 
                               "_n", n, 
                               "_K", param_grid$K, 
                               ".Rdata") 

param_grid$joblist <- paste(
  "Rscript 2_boots_simu_process.R",
  param_grid$seed,
  param_grid$K
)


boots.mis.fixed.simu.results <- list()
fail_idx <- c()

for (i in 1:dim(param_grid)[1]) {
  # Use the same task identifiers as in task.R             
  file_name=param_grid$file_name[i]           
  
  # Attempt to load each result file      
  load_status <- tryCatch({        
    load(file_name)        
    TRUE       
  }, error = function(e) {
    FALSE     
  }) 
  
  if (load_status) {
    boots.mis.fixed.simu.results[[i]] = out
  }else{fail_idx <- c(fail_idx, i)}
  
} 


# Rerun failed jobs
if(!is.null(fail_idx)){
  failed_jobs <- param_grid[fail_idx, "joblist"]
  
  n_fail <- length(failed_jobs)
  n_files <- ceiling(n_fail / unit_n)
  
  for (i in seq_len(n_files)) {
    start_row <- (i - 1) * unit_n + 1
    end_row   <- min(i * unit_n, n_fail)
    
    write.table(
      failed_jobs[start_row:end_row],
      file = here::here(paste0("simulation/simu2_adv_data_dist/simu_process/HPC_fixed_width/HPC_misspecified_fixed/rerun", i, ".txt")),
      row.names = FALSE,
      col.names = FALSE,
      quote = FALSE
    )}
}


boots.mis.fixed.simu.results <- boots.mis.fixed.simu.results |> purrr::map_df(~ .x)
rownames(boots.mis.fixed.simu.results) = NULL

out_dir <- here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_misspecification_fixed_width")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

save(boots.mis.fixed.simu.results, 
     file = paste0(out_dir, "/boots.mis.fixed.simu.results.",
                   "n", n, ".", equal, ".Rdata")
)


