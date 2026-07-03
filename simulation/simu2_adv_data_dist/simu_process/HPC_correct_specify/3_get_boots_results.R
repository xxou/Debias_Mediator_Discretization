# ***************************************************
#          HPC: get results                    -----
# ***************************************************
# correct specification
# Plug-in estimator
# vim 3_get_boots_results.R
# Rscript 3_get_boots_results.R n equal 
# ........................................
# For Figure 4 in the paper, 
# Compares the performance of the two estimators under correct specification 
# - When K increases
# ****************************************************************************


args = commandArgs(trailingOnly=T)
n         = as.numeric(args[1])
equal     = as.character(args[2])

# n = 500; equal = "freq"

unit_n = 1000
# Job settings
param_grid <- expand.grid(seed = 1:unit_n,
                          K = c(2:24, seq(from = 25, to = 50, by = 5), seq(from = 55, to = 105, by = 10)),
                          n = n,
                          equal = equal
                          )


param_grid$file_name <- paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_correct_specification/boot_est_"),
                               param_grid$seed, 
                               "_n", param_grid$n, 
                               "_K", param_grid$K, 
                               "_",  param_grid$equal,
                               ".Rdata") 

param_grid$joblist <- paste(
  "Rscript 2_boots_simu_process.R",
  param_grid$seed,
  param_grid$K,
  param_grid$n,
  param_grid$equal
  )


boots.simu.results.i <- list()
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
    boots.simu.results.i[[i]] = out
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
      file = here::here(paste0("simulation/simu2_adv_data_dist/simu_process/HPC_correct_specify/rerun", i, ".txt")),
      row.names = FALSE,
      col.names = FALSE,
      quote = FALSE)
  }
}

boots.simu.results <- boots.simu.results.i |> purrr::map_df(~ .x)
rownames(boots.simu.results) = NULL

save(boots.simu.results, 
     file = paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_correct_specification/boots.simu.results."),
                   "n", n, ".", equal, ".Rdata")
                   )
