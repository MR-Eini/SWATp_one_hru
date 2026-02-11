## Run this script to setup a One-HRU SWAT+ model
#
# Author: Michael Strauch (michael.strauch@ufz.de), September 2025
#
################################################################################

# remotes::install_github("chrisschuerz/SWATreadR")
# remotes::install_github("biopsichas/SWATtunR")

library(R.utils)
library(SWATreadR)
library(SWATtunR)
library(tidyverse)
library(data.table)

setwd("E:/Paulo")
source('E:/Paulo/00_functions_onehru.R')

# define HRUs (id) to be simulated
hru_run <- c(1, 2, 3, 4, 5, 6, 7) # define manually

# create a copy of your SWAT project which will be used for the OneHRU simulations
onehru_path <- 'E:/Paulo/TxtInOut/TxtInOut_copy'

if(!file.exists(onehru_path)) {
  copyDirectory('./txt', onehru_path)
}

# change SWAT+ files to One-HRU setup
# To Do: Include update of climate inputs (see Mamad Emails)
change_files_to_OneHRU(onehru_path)

# test if the model runs
processx::run('Rev_61_0_64rel.exe', wd = onehru_path, echo = TRUE)
