# This script is copied from "../Drylands_SfM/Code" into the project directories of individual SERDP plots.
# When copied, this "master" file is renamed to match the Metashape .psx project filename.
# Ex: For SERDP OCTC Plot #206 (first allom. collection), this file would be renamed "SERDP_ID_206_C_Allom_01.R"

# If this "master" script is edited at any point in the future, be sure to run "Update_SERDP_Individual_Plot_Scripts.R" before
# executing the copied script for individual SERDP plots.

fp = getwd()

# Get plot name from script filename
plot.name = gsub('.files', '', list.files(fp, pattern = '.files'))

# Load the "master" focal shrub SfM processing script 
# The "sfm.quant.fun" function requires filepath input from this script
source('\\\\GAEA/projects/SERDP_SfM/Github/Drylands_SfM/Code/00_SERDP_SfM.R')

sfm.quant.fun(fp)