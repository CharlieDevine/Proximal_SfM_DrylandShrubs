library(ggplot2)
library(gridExtra)
library(ggpubr)

setwd('../')
root.fp = getwd()
data.fp = paste(root.fp, 'Data', sep = '/')

# ------- Get harvested/dried/weighed AGB data for each site
# JORN
jorn.agb = read.csv(list.files(paste(data.fp,'DryAGB',sep = '/'), pattern = '_JORN_', full.names = TRUE), header = TRUE)
jorn.agb = jorn.agb[rep(1:10, 2),]
jorn.agb = jorn.agb[order(jorn.agb$Plot),]
# OCTC
octc.agb = read.csv(list.files(paste(data.fp,'DryAGB',sep = '/'), pattern = '_OCTC_', full.names = TRUE), header = TRUE)
octc.agb = octc.agb[rep(1:10, 2),]
octc.agb = octc.agb[order(octc.agb$Plot),]
# NNSS
nnss.agb = read.csv(list.files(paste(data.fp,'DryAGB',sep = '/'), pattern = '_NNSS_', full.names = TRUE), header = TRUE)
nnss.agb = nnss.agb[rep(1:10, 2),]
nnss.agb = nnss.agb[order(nnss.agb$Plot),]


# ------- Get SfM-derived vegetation info for each site
# JORN
jorn.veg.info = list.files(paste0(data.fp,'/VegCSVs/JORN'), pattern = 'VegInfo.csv', recursive = TRUE, full.names = TRUE)
# OCTC
octc.veg.info = list.files(paste0(data.fp,'/VegCSVs/OCTC'), pattern = 'VegInfo.csv', recursive = TRUE, full.names = TRUE)
# NNSS
nnss.veg.info = list.files(paste0(data.fp,'/VegCSVs/NNSS'), pattern = 'VegInfo.csv', recursive = TRUE, full.names = TRUE)


# ------- Create function to create single data frame from individual plot-specific SfM-derived veg. info files
combine.veg.info = function(site.veg.info) {
  
  out.table = read.csv(site.veg.info[1])
  
  for (i in 2 : length(site.veg.info)) {
    temp.table = read.csv(site.veg.info[i])
    out.table = rbind(out.table, temp.table)
  }
  
  return(out.table)
}

# ------- Run function to combine info for each site
# JORN
jorn.allom.veg = combine.veg.info(jorn.veg.info)
jorn.allom.veg$ImageSet = as.character(jorn.allom.veg$ImageSet)
jorn.veg = jorn.allom.veg
jorn.veg$AGB_g = jorn.agb$AGB_g # Assign column values to actual harvest/dried/weight AGB
# OCTC
octc.allom.veg = combine.veg.info(octc.veg.info)
octc.allom.veg$ImageSet = as.character(octc.allom.veg$ImageSet)
octc.veg = octc.allom.veg
octc.veg$AGB_g = octc.agb$AGB_g # Assign column values to actual harvest/dried/weight AGB
# NNSS
nnss.allom.veg = combine.veg.info(nnss.veg.info)
nnss.allom.veg$ImageSet = as.character(nnss.allom.veg$ImageSet)
nnss.veg = nnss.allom.veg
nnss.veg$AGB_g = nnss.agb$AGB_g # Assign column values to actual harvest/dried/weight AGB

# ------- Combine all sites into a single data frame
allsites = rbind(jorn.veg, octc.veg, nnss.veg)

write.csv(allsites,
          file = paste(data.fp, 'VegCSVs', 'VegInfo_AllSites.csv', sep = '/'),
          row.names = FALSE)