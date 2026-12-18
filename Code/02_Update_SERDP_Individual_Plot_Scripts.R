# This script updates the R script within each SERDP project directory (e.g. "SERDP_ID_203_C_Allom_01.R")
# to match the most up-to-date "master" script file found within .../Drylands_SfM/Code ("Individual_Plot_Script_MASTER.R")

library(stringr)

# Get filepath to "master" script to be copied into individual SERDP plot directories
setwd('../')
git.fp = getwd()
master.script = paste(git.fp, 'Code', '01_Individual_Plot_Script_MASTER.R', sep = '/')

# Navigate to SERDP plot directories and list the Metashape project filenames/paths
setwd('../../')
root.fp = getwd()
#serdp.fp = paste0(root.fp, '/SERDP')

metashape.files = list.files(root.fp, pattern = '.psx$', recursive = TRUE, full.names = TRUE)
metashape.files = metashape.files[str_detect(metashape.files, '_test', negate = TRUE)] # exclude any "test" project filenames

# Repeat filepath of "master" script to match the number of individual Metashape project filenames
source.filepaths = rep(master.script, length(metashape.files))

# Create list of destination filenames/paths to copy the "master" script to
dest.filepaths = gsub('.psx', '.R', metashape.files)

# Copy the "master" script into each SERDP plot directory
file.copy(from = source.filepaths, to = dest.filepaths, overwrite = TRUE)