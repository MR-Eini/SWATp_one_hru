## Functions to setup a One-HRU SWAT+ model
#
# Author: Michael Strauch (michael.strauch@ufz.de), September 2025
#
################################################################################

# Function to change SWAT+ input files
change_files_to_OneHRU <- function(model_path){
  # modify SWAT+ files to OneHRU setup
  ## (a) object.cnt
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/object.cnt.bkp0'))) {
    copy_file_version(model_path, 'object.cnt', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/object.cnt.bkp0'), paste0(model_path, '/object.cnt'), overwrite=T)
  file_cnt <- read_swat(paste0(model_path, '/object.cnt'))
  
  # change it to OneHRU setup
  file_cnt$obj <- length(hru_run)
  file_cnt$hru <- length(hru_run)
  file_cnt[,c(6:21)] <- 0
  
  # and save it
  write_swat(file_cnt, paste0(model_path, '/object.cnt'), overwrite = T)
  print("object.cnt changed to OneHRU setup")
  
  ## (b) setup file.cio
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/file.cio.bkp0'))) {
    copy_file_version(model_path, 'file.cio', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  file_cio <- readLines(paste0(model_path, '/file.cio.bkp0'))
  
  # change it to OneHRU setup
  file_cio[2] <- "simulation        time.sim          print.prt         null              object.cnt        null              " 
  file_cio[8] <- "routing_unit      null              null              null              null              "
  file_cio[26] <- "regions           ls_unit.ele       null              null              null              null              null              null              null              aqu_catunit.ele   null              null              null              null              null              null              null              null              "
  
  # and save it
  writeLines(file_cio, paste0(model_path, '/file.cio'))
  print("file.cio changed to OneHRU setup")
  
  ## (c) hru-data.hru
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/hru-data.hru.bkp0'))) {
    copy_file_version(model_path, 'hru-data.hru', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/hru-data.hru.bkp0'), paste0(model_path, '/hru-data.hru'), overwrite=T)
  file_hru <- read_swat(paste0(model_path, '/hru-data.hru'))
  
  # change it to OneHRU setup
  file_hru <- rbind.data.frame(file_hru[hru_run,], file_hru[-hru_run,])
  file_hru$id[c(1:length(hru_run))] <- c(1:length(hru_run))
  
  # and save it
  write_swat(file_hru, paste0(model_path, '/hru-data.hru'), overwrite = T)
  print("hru-data.hru changed to OneHRU setup")
  
  ## (d) hru.con
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/hru.con.bkp0'))) {
    copy_file_version(model_path, 'hru.con', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/hru.con.bkp0'), paste0(model_path, '/hru.con'), overwrite=T)
  file_con <- read_swat(paste0(model_path, '/hru.con'))
  
  # get weather stations of selected hrus
  wstat <- file_con$wst[hru_run]
  
  # change it to OneHRU setup
  file_con <- rbind.data.frame(file_con[hru_run,], file_con[-hru_run,])
  file_con$id[c(1:length(hru_run))] <- c(1:length(hru_run))
  file_con$obj_id[c(1:length(hru_run))] <- c(1:length(hru_run))
  
  # reduce the number of weather stations (there is no need to read in all!)
  file_con$wst[c((length(hru_run)+1):length(file_con$wst))] <- file_con$wst[length(hru_run)]
  
  # and save it
  write_swat(file_con, paste0(model_path, '/hru.con'), overwrite = T)
  print("hru.con changed to OneHRU setup")
  
  ## (e) calibration.cal
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/calibration.cal.bkp0'))) {
    copy_file_version(model_path, 'calibration.cal', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  cal_file <- readLines(paste0(model_path, '/calibration.cal.bkp0'))
  
  # extract the lines starting from the fourth line
  parameter_lines <- cal_file[4:length(cal_file)]
  
  # process each line to extract parameter names
  # Assuming parameter names are the first part of each line before a space, tab, or other delimiter
  parameter_names <- sapply(parameter_lines, function(line) {
    strsplit(line, "\\s+")[[1]][1] # Split by whitespace and take the first part
  })
  
  # get position of duplicated parameter names (this indicates that HRU ids are specified)
  pos <- which(duplicated(parameter_names)==T)
  if(!is.integer0(pos)){
    par_dupl <- unique(parameter_names[pos])
    pos_par <- grep(par_dupl[1] , parameter_names)
    if(length(par_dupl) > 1){
      for(k in 2:length(par_dupl)){
        pos_par_k <- grep(par_dupl[k] , parameter_names)
        pos_par <- c(pos_par, pos_par_k)
      }
      pos_par <- sort(pos_par)
    }
    n <- length(pos_par)
    pos_par_ <- pos_par
    
    # define hru id
    id_run <- c(1:length(hru_run))
    
    for(i in 1:n){
      # get HRU ids for first pos_parition
      hru_ids_pars <- unlist(strsplit(parameter_lines[pos_par_[i]], "\\s+"))[-c(1:11)]
      
      # convert the character vector to a numeric vector
      hru_ids_pars_num <- expand_ranges(hru_ids_pars)
      
      if(!any(hru_run %in% hru_ids_pars_num)){
        cal_file <- cal_file[-(pos_par[1]+3)]
        pos_par <- pos_par-1
      }else{
        idx <- which(hru_run %in% hru_ids_pars_num)
        cal_file[pos_par[1]+3] <- paste0(substr(cal_file[pos_par[1]+3], 1, 101), sprintf("%8d", length(idx)), paste(sprintf("%8d", id_run[idx]), collapse=""))
      }
      pos_par <- pos_par[-1]
    }
    
    # change number of parameters
    cal_file[2] <- as.character(length(cal_file)-3)
    
    writeLines(cal_file, paste0(model_path, '/calibration.cal'))
    print("calibration.cal changed to OneHRU setup")
  }else{
    print("no need to change calibration.cal in OneHRU setup")
  }
  
  ## reduce climate inputs (to those required)
  ## (f) weather-sta.cli
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/weather-sta.cli.bkp0'))) {
    copy_file_version(model_path, 'weather-sta.cli', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/weather-sta.cli.bkp0'), paste0(model_path, '/weather-sta.cli'), overwrite=T)
  file_sta <- read_swat(paste0(model_path, '/weather-sta.cli'))
  
  # change it to OneHRU setup
  file_sta <- file_sta[which(file_sta$name %in% wstat),]
  
  # and save it
  write_swat(file_sta, paste0(model_path, '/weather-sta.cli'), overwrite = T)
  print("weather-sta.cli changed to OneHRU setup")
  
  ## (g) pcp.cli
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/pcp.cli.bkp0'))) {
    copy_file_version(model_path, 'pcp.cli', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/pcp.cli.bkp0'), paste0(model_path, '/pcp.cli'), overwrite=T)
  file_pcp <- read_swat(paste0(model_path, '/pcp.cli'))
  
  # change it to OneHRU setup
  file_pcp <- file_pcp[which(substr(file_pcp$filename,1,6) %in% wstat),]
  
  # and save it
  write_swat(file_pcp, paste0(model_path, '/pcp.cli'), overwrite = T)
  print("pcp.cli changed to OneHRU setup")
  
  ## (h) tmp.cli
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/tmp.cli.bkp0'))) {
    copy_file_version(model_path, 'tmp.cli', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/tmp.cli.bkp0'), paste0(model_path, '/tmp.cli'), overwrite=T)
  file_tmp <- read_swat(paste0(model_path, '/tmp.cli'))
  
  # change it to OneHRU setup
  file_tmp <- file_tmp[which(substr(file_tmp$filename,1,6) %in% wstat),]
  
  # and save it
  write_swat(file_tmp, paste0(model_path, '/tmp.cli'), overwrite = T)
  print("tmp.cli changed to OneHRU setup")
  
  ## (i) slr.cli
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/slr.cli.bkp0'))) {
    copy_file_version(model_path, 'slr.cli', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/slr.cli.bkp0'), paste0(model_path, '/slr.cli'), overwrite=T)
  file_slr <- read_swat(paste0(model_path, '/slr.cli'))
  
  # change it to OneHRU setup
  file_slr <- file_slr[which(substr(file_slr$filename,1,6) %in% wstat),]
  
  # and save it
  write_swat(file_slr, paste0(model_path, '/slr.cli'), overwrite = T)
  print("slr.cli changed to OneHRU setup")
  
  ## (j) hmd.cli
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/hmd.cli.bkp0'))) {
    copy_file_version(model_path, 'hmd.cli', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/hmd.cli.bkp0'), paste0(model_path, '/hmd.cli'), overwrite=T)
  file_hmd <- read_swat(paste0(model_path, '/hmd.cli'))
  
  # change it to OneHRU setup
  file_hmd <- file_hmd[which(substr(file_hmd$filename,1,6) %in% wstat),]
  
  # and save it
  write_swat(file_hmd, paste0(model_path, '/hmd.cli'), overwrite = T)
  print("hmd.cli changed to OneHRU setup")
  
  ## (k) wnd.cli
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/wnd.cli.bkp0'))) {
    copy_file_version(model_path, 'wnd.cli', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/wnd.cli.bkp0'), paste0(model_path, '/wnd.cli'), overwrite=T)
  file_wnd <- read_swat(paste0(model_path, '/wnd.cli'))
  
  # change it to OneHRU setup
  file_wnd <- file_wnd[which(substr(file_wnd$filename,1,6) %in% wstat),]
  
  # and save it
  write_swat(file_wnd, paste0(model_path, '/wnd.cli'), overwrite = T)
  print("wnd.cli changed to OneHRU setup")
  
  ## (l) weather-wgn.cli
  # create a backup if not existing
  if(!file.exists(paste0(model_path, '/weather-wgn.cli.bkp0'))) {
    copy_file_version(model_path, 'weather-wgn.cli', file_version = 0)
  }
  
  # read the initial (unchanged) backup file
  copyFile(paste0(model_path, '/weather-wgn.cli.bkp0'), paste0(model_path, '/weather-wgn.cli'), overwrite=T)
  file_wgn <- readLines(paste0(model_path, '/weather-wgn.cli'))
  
  # change it to OneHRU setup
  wstat_pos <- grep(paste(wstat, collapse="|"), file_wgn)
  wstat_pos_all <- unique(unlist(lapply(wstat_pos, function(i) i:(i+13))))
  file_wgn <- file_wgn[c(1,wstat_pos_all)]
  
  # and save it
  writeLines(file_wgn, paste0(model_path, '/weather-wgn.cli'))
  print("weather-wgn.cli changed to OneHRU setup")
  
}

# Function to process the vector and expand ranges
expand_ranges <- function(vec) {
  result <- c() # Initialize an empty vector
  for (i in seq_along(vec)) {
    if (startsWith(vec[i], "-")) {
      # Expand the range from the previous number to the current one
      last_num <- as.numeric(result[length(result)])
      end_num <- as.numeric(gsub("-", "", vec[i])) # Remove the "-"
      result <- c(result, (last_num + 1):end_num)
    } else {
      # Simply add the number to the result
      result <- c(result, as.numeric(vec[i]))
    }
  }
  return(result)
}

is.integer0 <- function(x){
  is.integer(x) && length(x) == 0L
}