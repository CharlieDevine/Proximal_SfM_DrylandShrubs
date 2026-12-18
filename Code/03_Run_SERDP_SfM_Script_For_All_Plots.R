# Loop through and run all R scripts that have been created for individual plots
library(stringr)

setwd('../../../')
root.fp = getwd()

# -------- Set site-specific directory filepaths
jorn.projfiles.fp = paste0(root.fp, '/JORN')
octc.projfiles.fp = paste0(root.fp, '/OCTC')
nnss.projfiles.fp = paste0(root.fp, '/NNSS')

jorn.rfiles = list.files(jorn.projfiles.fp, pattern = '.R$', full.names = TRUE, recursive = TRUE)
octc.rfiles = list.files(octc.projfiles.fp, pattern = '.R$', full.names = TRUE, recursive = TRUE)
nnss.rfiles = list.files(nnss.projfiles.fp, pattern = '.R$', full.names = TRUE, recursive = TRUE)

run.scripts = function(site) {
  
  if (site == 'JORN'){files = jorn.rfiles}
  if (site == 'OCTC'){files = octc.rfiles}
  if (site == 'NNSS'){files = nnss.rfiles}
  
  for (i in 1 : length(files)) {
    
    r.file = files[i]
    fp.split = unlist(strsplit(r.file, split = '/'))
    dir = paste(fp.split[1:length(fp.split)-1], collapse = '/')
    las.file = list.files(dir, pattern = 'VegOnly.las', full.names = TRUE, recursive = FALSE)
    
    if (file.exists(las.file) == 'TRUE') {
      setwd(dir)
      source(r.file)
    }
  }
}

run.scripts('JORN')
run.scripts('OCTC')
run.scripts('NNSS')