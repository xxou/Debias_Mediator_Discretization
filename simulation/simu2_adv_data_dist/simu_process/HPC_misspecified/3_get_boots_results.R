# ***************************************************
#          HPC: get results                    -----
# ***************************************************
# vim 3_get_boots_results.R
# Rscript 3_get_boots_results.R 
# For Figure 5 in the paper, 
# Compares the performance of the two estimators under misspecification 
# - When K increases
# ***************************************************

args = commandArgs(trailingOnly=T)
n         = as.numeric(args[1])
equal     = as.character(args[2])

# n = 500; equal = "freq"

unit_n = 1000
# Job settings
param_grid <- expand.grid(seed = 1:unit_n,
                          K = c(2:25),
                          n = n,
                          equal = equal
                          )


param_grid$file_name <- paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_misspecification/boot_mis.est_"),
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


boots.mis.simu.results <- list()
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
    boots.mis.simu.results[[i]] = out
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
    file = here::here(paste0("simulation/simu2_adv_data_dist/simu_process/HPC_misspecified/rerun", i, ".txt")),
    row.names = FALSE,
    col.names = FALSE,
    quote = FALSE
  )}
}


boots.mis.simu.results <- boots.mis.simu.results |> purrr::map_df(~ .x)
rownames(boots.mis.simu.results) = NULL

save(boots.mis.simu.results, 
     file = paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_misspecification/boots.mis.simu.results."),
                                           "n", n, ".", equal, ".Rdata")
)