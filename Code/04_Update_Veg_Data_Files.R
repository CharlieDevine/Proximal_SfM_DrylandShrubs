# Run this script to copy/paste vegetation summary .csv files from their project folders into Github Data subdirectories

setwd('../../../')
root.fp = getwd()

# -------- Set site-specific directory filepaths
jorn.projfiles.fp = paste0(root.fp, '/JORN')
octc.projfiles.fp = paste0(root.fp, '/OCTC')
nnss.projfiles.fp = paste0(root.fp, '/NNSS')

# -------- Set destination directory filepaths 
git.csv.fp = paste0(root.fp, '/Github/Drylands_SfM/Data/VegCSVs')
git.tif.fp = paste0(root.fp, '/Github/Drylands_SfM/Data/VegHeightTIFFs')

# -------- Get .csv and .tif filepaths for each site
# JORN
jorn.csv.files = list.files(jorn.projfiles.fp, pattern = 'VegInfo.csv', recursive = TRUE, full.names = TRUE)
jorn.tif.files = list.files(jorn.projfiles.fp, pattern = 'VegHeightMap.tif', recursive = TRUE, full.names = TRUE)
# OCTC
octc.csv.files = list.files(octc.projfiles.fp, pattern = 'VegInfo.csv', recursive = TRUE, full.names = TRUE)
octc.tif.files = list.files(octc.projfiles.fp, pattern = 'VegHeightMap.tif', recursive = TRUE, full.names = TRUE)
# NNSS
nnss.csv.files = list.files(nnss.projfiles.fp, pattern = 'VegInfo.csv', recursive = TRUE, full.names = TRUE)
nnss.tif.files = list.files(nnss.projfiles.fp, pattern = 'VegHeightMap.tif', recursive = TRUE, full.names = TRUE)

# -------- Copy/paste .csv and .tif files from their individual project directories into site-specific data folders within the Github directory
# JORN
file.copy(jorn.csv.files, paste0(git.csv.fp, '/JORN'), overwrite = TRUE)
file.copy(jorn.tif.files, paste0(git.tif.fp, '/JORN'), overwrite = TRUE)
# OCTC
file.copy(octc.csv.files, paste0(git.csv.fp, '/OCTC'), overwrite = TRUE)
file.copy(octc.tif.files, paste0(git.tif.fp, '/OCTC'), overwrite = TRUE)
# NNSS
file.copy(nnss.csv.files, paste0(git.csv.fp, '/NNSS'), overwrite = TRUE)
file.copy(nnss.tif.files, paste0(git.tif.fp, '/NNSS'), overwrite = TRUE)