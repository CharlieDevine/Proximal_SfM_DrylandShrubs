library(flextable)
library(ftExtra)
library(dplyr)
library(stringr)
library(purrr)
library(ggpubr)
library(cowplot)

setwd('../')
root.fp = getwd()
metadata.fp = paste(root.fp, 'Data', 'Metashape_Project_Metadata', sep = '/')
figs.fp = paste(root.fp, 'Figures', sep = '/')

jorn.proj.metadata = list.files(paste(metadata.fp, 'JORN', sep = '/'), full.names = TRUE)
nnss.proj.metadata = list.files(paste(metadata.fp, 'NNSS', sep = '/'), full.names = TRUE)
octc.proj.metadata = list.files(paste(metadata.fp, 'OCTC', sep = '/'), full.names = TRUE)

# Create function to combine individual plot/site metadata files into data frames
combine.metadata.info = function(site.metadata) {
  
  # Get plot info from filename
  plot.info = unlist(str_split(unlist(strsplit(site.metadata[1], '/'))[length(unlist(strsplit(site.metadata[1], '/')))], '_'))
  site.name = plot.info[1]
  plot.id = plot.info[2]
  plot.treatment = plot.info[3]
  image.set = plot.info[5]
  
  # Open first file, assign plot info as additional columns
  out.table = read.csv(site.metadata[1])
  out.table$Site = site.name
  out.table$Plot = plot.id
  if (plot.treatment == 'C') { out.table$Treatment = 'Control' }
  if (plot.treatment == 'DIST') { out.table$Treatment = 'Disturbance' }
  out.table$ImageSet = image.set
  
  # Loop through remaining files and append to first file
  for (i in 2 : length(site.metadata)) {
    
    # Get plot info from filename
    plot.info = unlist(str_split(unlist(strsplit(site.metadata[i], '/'))[length(unlist(strsplit(site.metadata[i], '/')))], '_'))
    site.name = plot.info[1]
    plot.id = plot.info[2]
    plot.treatment = plot.info[3]
    image.set = plot.info[5]
    
    # Open each file, assign plot info as additional columns
    temp.table = read.csv(site.metadata[i])
    temp.table$Site = site.name
    temp.table$Plot = plot.id
    if (plot.treatment == 'C') { temp.table$Treatment = 'Control' }
    if (plot.treatment == 'DIST') { temp.table$Treatment = 'Disturbance' }
    temp.table$ImageSet = image.set
    
    # Append
    out.table = rbind(out.table, temp.table)
    
  }
  return(out.table)
}

# General info
jorn.general = combine.metadata.info(list.files(paste(metadata.fp, 'JORN', sep = '/'), pattern = 'General', full.names = TRUE))
nnss.general = combine.metadata.info(list.files(paste(metadata.fp, 'NNSS', sep = '/'), pattern = 'General', full.names = TRUE))
octc.general = combine.metadata.info(list.files(paste(metadata.fp, 'OCTC', sep = '/'), pattern = 'General', full.names = TRUE))
allsites.general = rbind(jorn.general, nnss.general, octc.general)

# Survey data
jorn.survey.data = combine.metadata.info(list.files(paste(metadata.fp, 'JORN', sep = '/'), pattern = 'SurveyData', full.names = TRUE))
nnss.survey.data = combine.metadata.info(list.files(paste(metadata.fp, 'NNSS', sep = '/'), pattern = 'SurveyData', full.names = TRUE))
octc.survey.data = combine.metadata.info(list.files(paste(metadata.fp, 'OCTC', sep = '/'), pattern = 'SurveyData', full.names = TRUE))
allsites.survey.data = rbind(jorn.survey.data, nnss.survey.data, octc.survey.data)
allsites.survey.data$ParName = gsub(':', '', allsites.survey.data$ParName)

# Sparse cloud
jorn.sparse.cloud = combine.metadata.info(list.files(paste(metadata.fp, 'JORN', sep = '/'), pattern = 'SparseCloud', full.names = TRUE))
nnss.sparse.cloud = combine.metadata.info(list.files(paste(metadata.fp, 'NNSS', sep = '/'), pattern = 'SparseCloud', full.names = TRUE))
octc.sparse.cloud = combine.metadata.info(list.files(paste(metadata.fp, 'OCTC', sep = '/'), pattern = 'SparseCloud', full.names = TRUE))
allsites.sparse.cloud = rbind(jorn.sparse.cloud, nnss.sparse.cloud, octc.sparse.cloud)
allsites.rms.reproj.error = allsites.sparse.cloud[allsites.sparse.cloud$ParName == 'RMS reprojection error',][['ParValue']]
allsites.rms.reproj.error = as.numeric(data.frame(t(sapply(str_split(allsites.rms.reproj.error, ' '),c)))[,1])
allsites.sparse.cloud[allsites.sparse.cloud$ParName == 'RMS reprojection error',][['ParValue']] = allsites.rms.reproj.error

# Depth maps
jorn.depth.maps = combine.metadata.info(list.files(paste(metadata.fp, 'JORN', sep = '/'), pattern = 'DepthMaps', full.names = TRUE))
nnss.depth.maps = combine.metadata.info(list.files(paste(metadata.fp, 'NNSS', sep = '/'), pattern = 'DepthMaps', full.names = TRUE))
octc.depth.maps = combine.metadata.info(list.files(paste(metadata.fp, 'OCTC', sep = '/'), pattern = 'DepthMaps', full.names = TRUE))
allsites.depth.maps = rbind(jorn.depth.maps, nnss.depth.maps, octc.depth.maps)
allsites.dm.processing.time = allsites.depth.maps[allsites.depth.maps$ParName == 'Processing time',][['ParValue']]
allsites.dm.processing.time = map_df(str_split(allsites.dm.processing.time, ' '), ~as.data.frame(t(.)))
allsites.dm.processing.time = (as.numeric(allsites.dm.processing.time[,1]) * 60) + as.numeric(allsites.dm.processing.time[,3])
allsites.depth.maps[allsites.depth.maps$ParName == 'Processing time',][['ParValue']] = allsites.dm.processing.time

# Dense cloud
jorn.dense.cloud = combine.metadata.info(list.files(paste(metadata.fp, 'JORN', sep = '/'), pattern = 'DenseCloud', full.names = TRUE))
nnss.dense.cloud = combine.metadata.info(list.files(paste(metadata.fp, 'NNSS', sep = '/'), pattern = 'DenseCloud', full.names = TRUE))
octc.dense.cloud = combine.metadata.info(list.files(paste(metadata.fp, 'OCTC', sep = '/'), pattern = 'DenseCloud', full.names = TRUE))
allsites.dense.cloud = rbind(jorn.dense.cloud, nnss.dense.cloud, octc.dense.cloud)
allsites.dc.processing.time = allsites.dense.cloud[allsites.dense.cloud$ParName == 'Processing time',][['ParValue']]
allsites.dc.processing.time = map_df(str_split(allsites.dc.processing.time, ' '), ~as.data.frame(t(.)))
allsites.dc.processing.time = (as.numeric(allsites.dc.processing.time[,1]) * 60) + as.numeric(allsites.dc.processing.time[,3])
allsites.dense.cloud[allsites.dense.cloud$ParName == 'Processing time',][['ParValue']] = allsites.dc.processing.time

# Scalebar error
jorn.scalebar.error = combine.metadata.info(list.files(paste(metadata.fp, 'JORN', sep = '/'), pattern = 'ScalebarError', full.names = TRUE))
nnss.scalebar.error = combine.metadata.info(list.files(paste(metadata.fp, 'NNSS', sep = '/'), pattern = 'ScalebarError', full.names = TRUE))
octc.scalebar.error = combine.metadata.info(list.files(paste(metadata.fp, 'OCTC', sep = '/'), pattern = 'ScalebarError', full.names = TRUE))
allsites.scalebar.error = rbind(jorn.scalebar.error, nnss.scalebar.error, octc.scalebar.error)


# -------------- Create data frame containing all relevant metadata for each project site

# ---------------------------------------------------------
# Key metadata variables:
# 01) Total processing time (depth maps + dense cloud) [hr]
# 02) Images per plot
# 03) Camera height (flying altitude) [m]
# 04) Coverage area [m2]
# 05) Ground resolution [mm/pix]
# 06) Total scale bar error [m]
# 07) RMS reprojection error [pix]
# ---------------------------------------------------------

# 01) Compute total processing time (depth maps + dense cloud) [hr]
allsites.tot.processing.time = allsites.depth.maps[allsites.depth.maps$ParName == 'Processing time',]
allsites.tot.processing.time$ParValue = round(((as.numeric(allsites.depth.maps[allsites.depth.maps$ParName == 'Processing time',][['ParValue']]) + as.numeric(allsites.dense.cloud[allsites.dense.cloud$ParName == 'Processing time',][['ParValue']])) / 60), 1)
allsites.tot.processing.time$ParName = 'Processing time [hr]'

# aggregate(ParValue ~ Site, allsites.tot.processing.time, sum)

# 02) Total images per plot
allsites.tot.images.per.plot = allsites.survey.data[allsites.survey.data$ParName == 'Number of images',]
allsites.tot.images.per.plot$ParValue = as.numeric(allsites.tot.images.per.plot$ParValue)

# 03) Camera height (flying altitude) [m]
allsites.camera.height = allsites.survey.data[allsites.survey.data$ParName == 'Flying altitude',]
allsites.camera.height$ParValue = as.numeric(map_df(str_split(allsites.camera.height$ParValue, ' '), ~as.data.frame(t(.)))[,1])
allsites.camera.height$ParName = 'Camera height [m]'

# 04) Coverage area [m2]
allsites.coverage.area = allsites.survey.data[allsites.survey.data$ParName == 'Coverage area',]
allsites.coverage.area$ParValue = as.numeric(map_df(str_split(allsites.coverage.area$ParValue, ' '), ~as.data.frame(t(.)))[,1])
allsites.coverage.area$ParName = 'Coverage area [m2]'

# 05) Ground resolution [mm/pix]
allsites.ground.res = allsites.survey.data[allsites.survey.data$ParName == 'Ground resolution',]
allsites.ground.res$ParValue = as.numeric(map_df(str_split(allsites.ground.res$ParValue, ' '), ~as.data.frame(t(.)))[,1])
allsites.ground.res$ParName = 'Resolution [mm/pixel]'

# 06) Total scale bar error [m]
allsites.tot.scalebar.error = allsites.scalebar.error[allsites.scalebar.error$ScalebarID == 'Total',][,c(1,3,4,5,6,7)]
colnames(allsites.tot.scalebar.error) = c('ParName','ParValue','Site','Plot','Treatment','ImageSet')
allsites.tot.scalebar.error$ParName = 'Scale bar error [m]'

# 07) RMS reprojection error [pix]
allsites.rms.reproj.error = allsites.sparse.cloud[allsites.sparse.cloud$ParName == 'RMS reprojection error',]
allsites.rms.reproj.error$ParName = 'RMS reproj. error [pix]'

# Combine key variables into single data frame
allsites.metadata.table.df = rbind(allsites.tot.processing.time,
                                   allsites.tot.images.per.plot,
                                   allsites.camera.height,
                                   allsites.coverage.area,
                                   allsites.ground.res,
                                   allsites.tot.scalebar.error,
                                   allsites.rms.reproj.error)

# Reorder data frame columns
allsites.metadata.table.df = allsites.metadata.table.df[,c(5,4,6,3,1,2)]

# --------- Tables

# Individual site metadata info
site.metadata.table.fun = function(site.name, title) {
  
  site.metadata.df = allsites.metadata.table.df[allsites.metadata.table.df$Site == site.name,]
  site.metadata.df = reshape2::dcast(site.metadata.df, Treatment+Plot+ImageSet+Site~...)
  site.metadata.df = site.metadata.df[,c(1:4,7,5,6,10,9,11,8)]
  
  
  site.table = flextable(site.metadata.df[,c(1:3,5:11)]) %>%
    theme_vanilla() %>%
    merge_v(j = c('Plot','Treatment')) %>%
    align_text_col(align = 'center') %>%
    set_table_properties(layout = 'autofit') %>%
    add_header_lines(title) %>%
    bg(bg = 'white', part = 'all')
  
  # site.table
  
  save_as_image(site.table,
                path = paste0(figs.fp, '/Metadata_Tables/', site.name, '_Metadata_Table.png'))
  
}

site.metadata.table.fun('JORN', 'Jornada Exeremental Range (JORN)\nLas Cruces, NM\nProsopis glandulosa (Honey mesquite)')
site.metadata.table.fun('OCTC', 'Orchard Combat Training Center (OCTC)\nBoise, ID\nArtemisia tridentata (Big sagebrush)')
site.metadata.table.fun('NNSS', 'Nevada National Security Site (NNSS)\nMercury, NV\nLarrea tridentata (Creosote bush)')

# Aggregate metadata info
agg.metadata.table.fun = function() {
  
  metadata.df = allsites.metadata.table.df
  metadata.df = reshape2::dcast(metadata.df, Treatment+Plot+ImageSet+Site~...)
  
  cont.df = metadata.df[metadata.df$Treatment == 'Control',]
  dist.df = metadata.df[metadata.df$Treatment == 'Disturbance',]

  octc.df = metadata.df[metadata.df$Site == 'OCTC',]
  jorn.df = metadata.df[metadata.df$Site == 'JORN',]
  nnss.df = metadata.df[metadata.df$Site == 'NNSS',]
  
  # ---- Site means
  sites.means.df = as.data.frame(matrix(nrow = 4, ncol = 7))
  colnames(sites.means.df) = c('Site','ShrubName','nPlots',colnames(metadata.df)[6:9])
  sites.means.df$Site = c('OCTC','JORN','NNSS','All')
  sites.means.df$ShrubName = c('Big\nsagebrush','Honey\nmesquite','Creosote\nbush','All')
  sites.means.df$nPlots = c(20,20,20,60)
  
  # OCTC
  octc.means.df = as.data.frame(matrix(nrow = 1, ncol = 8))
  colnames(octc.means.df) = colnames(octc.df)[4:11]
  octc.means.df[1,1] = 'OCTC'
  octc.means.df[1,2] = mean(as.numeric(octc.df$`Camera height [m]`))
  octc.means.df[1,3] = mean(as.numeric(octc.df$`Coverage area [m2]`))
  octc.means.df[1,4] = round(mean(as.numeric(octc.df$`Number of images`)), 0)
  octc.means.df[1,5] = mean(as.numeric(octc.df$`Processing time [hr]`))
  octc.means.df[1,6] = mean(as.numeric(octc.df$`Resolution [mm/pixel]`))
  octc.means.df[1,7] = mean(as.numeric(octc.df$`RMS reproj. error [pix]`))
  octc.means.df[1,8] = mean(as.numeric(octc.df$`Scale bar error [m]`))
  
  # JORN
  jorn.means.df = as.data.frame(matrix(nrow = 1, ncol = 8))
  colnames(jorn.means.df) = colnames(jorn.df)[4:11]
  jorn.means.df[1,1] = 'JORN'
  jorn.means.df[1,2] = mean(as.numeric(jorn.df$`Camera height [m]`))
  jorn.means.df[1,3] = mean(as.numeric(jorn.df$`Coverage area [m2]`))
  jorn.means.df[1,4] = round(mean(as.numeric(jorn.df$`Number of images`)), 0)
  jorn.means.df[1,5] = mean(as.numeric(jorn.df$`Processing time [hr]`))
  jorn.means.df[1,6] = mean(as.numeric(jorn.df$`Resolution [mm/pixel]`))
  jorn.means.df[1,7] = mean(as.numeric(jorn.df$`RMS reproj. error [pix]`))
  jorn.means.df[1,8] = mean(as.numeric(jorn.df$`Scale bar error [m]`))
  
  # NNSS
  nnss.means.df = as.data.frame(matrix(nrow = 1, ncol = 8))
  colnames(nnss.means.df) = colnames(nnss.df)[4:11]
  nnss.means.df[1,1] = 'NNSS'
  nnss.means.df[1,2] = mean(as.numeric(nnss.df$`Camera height [m]`))
  nnss.means.df[1,3] = mean(as.numeric(nnss.df$`Coverage area [m2]`))
  nnss.means.df[1,4] = round(mean(as.numeric(nnss.df$`Number of images`)), 0)
  nnss.means.df[1,5] = mean(as.numeric(nnss.df$`Processing time [hr]`))
  nnss.means.df[1,6] = mean(as.numeric(nnss.df$`Resolution [mm/pixel]`))
  nnss.means.df[1,7] = mean(as.numeric(nnss.df$`RMS reproj. error [pix]`))
  nnss.means.df[1,8] = mean(as.numeric(nnss.df$`Scale bar error [m]`))
  
  # Mean coverage area per plot / site
  sites.means.df[sites.means.df$Site == 'OCTC',4] = octc.means.df$`Coverage area [m2]`
  sites.means.df[sites.means.df$Site == 'JORN',4] = jorn.means.df$`Coverage area [m2]`
  sites.means.df[sites.means.df$Site == 'NNSS',4] = nnss.means.df$`Coverage area [m2]`
  sites.means.df[sites.means.df$Site == 'All',4] = mean(as.numeric(metadata.df$`Coverage area [m2]`))
  
  # Mean number of images per plot / site
  sites.means.df[sites.means.df$Site == 'OCTC',5] = octc.means.df$`Number of images`
  sites.means.df[sites.means.df$Site == 'JORN',5] = jorn.means.df$`Number of images`
  sites.means.df[sites.means.df$Site == 'NNSS',5] = nnss.means.df$`Number of images`
  sites.means.df[sites.means.df$Site == 'All',5] = round(mean(as.numeric(metadata.df$`Number of images`)), 0)
  
  # Mean processing time per plot / site
  sites.means.df[sites.means.df$Site == 'OCTC',6] = octc.means.df$`Processing time [hr]`
  sites.means.df[sites.means.df$Site == 'JORN',6] = jorn.means.df$`Processing time [hr]`
  sites.means.df[sites.means.df$Site == 'NNSS',6] = nnss.means.df$`Processing time [hr]`
  sites.means.df[sites.means.df$Site == 'All',6] = mean(as.numeric(metadata.df$`Processing time [hr]`))
  
  # Mean resolution per plot / site
  sites.means.df[sites.means.df$Site == 'OCTC',7] = octc.means.df$`Resolution [mm/pixel]`
  sites.means.df[sites.means.df$Site == 'JORN',7] = jorn.means.df$`Resolution [mm/pixel]`
  sites.means.df[sites.means.df$Site == 'NNSS',7] = nnss.means.df$`Resolution [mm/pixel]`
  sites.means.df[sites.means.df$Site == 'All',7] = mean(as.numeric(metadata.df$`Resolution [mm/pixel]`))
  
  sites.means.df[,4:7] = round(sites.means.df[,4:7],2)
  
  # ---- Site totals
  sites.tots.df = as.data.frame(matrix(nrow = 4, ncol = 6))
  colnames(sites.tots.df) = c('Site', 'ShrubName', 'nPlots',colnames(metadata.df)[6:8])
  sites.tots.df$Site = c('OCTC','JORN','NNSS','All')
  sites.tots.df$ShrubName = c('Big\nsagebrush','Honey\nmesquite','Creosote\nbush','All')
  sites.tots.df$nPlots = c(20,20,20,60)
  
  # Total coverage area per site
  sites.tots.df[sites.tots.df$Site == 'OCTC',4] = sum(as.numeric(octc.df$`Coverage area [m2]`))
  sites.tots.df[sites.tots.df$Site == 'JORN',4] = sum(as.numeric(jorn.df$`Coverage area [m2]`))
  sites.tots.df[sites.tots.df$Site == 'NNSS',4] = sum(as.numeric(nnss.df$`Coverage area [m2]`))
  sites.tots.df[sites.tots.df$Site == 'All',4] = sum(sites.tots.df[1:3,4])
  
  # Total numer of images per site
  sites.tots.df[sites.tots.df$Site == 'OCTC',5] = sum(as.numeric(octc.df$`Number of images`))
  sites.tots.df[sites.tots.df$Site == 'JORN',5] = sum(as.numeric(jorn.df$`Number of images`))
  sites.tots.df[sites.tots.df$Site == 'NNSS',5] = sum(as.numeric(nnss.df$`Number of images`))
  sites.tots.df[sites.tots.df$Site == 'All',5] = sum(sites.tots.df[1:3,5])
  
  # Total processing time per site
  sites.tots.df[sites.tots.df$Site == 'OCTC',6] = sum(as.numeric(octc.df$`Processing time [hr]`))
  sites.tots.df[sites.tots.df$Site == 'JORN',6] = sum(as.numeric(jorn.df$`Processing time [hr]`))
  sites.tots.df[sites.tots.df$Site == 'NNSS',6] = sum(as.numeric(nnss.df$`Processing time [hr]`))
  sites.tots.df[sites.tots.df$Site == 'All',6] = sum(sites.tots.df[1:3,6])
  
  
  # ---- Plot tables
  
  # Means
  means.table = flextable(sites.means.df) %>%
    add_header_lines('Plot-level means for each site/species and across all sites/species') %>%
    fontsize(i = 1, part = 'header', size = 13) %>%
    set_header_labels(values = c('Site', 'Shrub Name', '# Plots', 'Coverage Area\n', '# Images', 'Processing Time\n[hr]', 'Resolution\n[mm/pixel]')) %>%
    append_chunks(i = 2, j = 4, as_chunk('[m'), as_sup('2'), as_chunk(']'), part = 'header') %>%
    merge_at(i = 4, j = 1:2, part = 'body') %>%
    width(j = 3, width = 1) %>%
    theme_vanilla() %>%
    align_text_col(align = 'center') %>%
    align_nottext_col(align = 'center') %>%
    set_table_properties(layout = 'autofit') %>%
    bold(i = 4, bold = TRUE, part = "body") %>%
    bg(bg = 'white', part = 'all') %>%
    hline_top(border = fp_border_default(width = 0), part = 'header') %>%
    hline(i = 1, border = fp_border_default(width = 0), part = 'header')
  
    
  
  # Totals
  tots.table = flextable(sites.tots.df) %>%
    add_header_lines('Plot-level totals for each site/species and across all sites/species') %>%
    fontsize(i = 1, part = 'header', size = 13) %>%
    set_header_labels(values = c('Site', 'Shrub Name', '# Plots', 'Coverage Area\n', '# Images', 'Processing Time\n[hr]')) %>%
    append_chunks(i = 2, j = 4, as_chunk('[m'), as_sup('2'), as_chunk(']'), part = 'header') %>%
    merge_at(i = 4, j = 1:2, part = 'body') %>%
    width(j = 3, width = 1) %>%
    theme_vanilla() %>%
    align_text_col(align = 'center') %>%
    align_nottext_col(align = 'center') %>%
    set_table_properties(layout = 'autofit') %>%
    bold(i = 4, bold = TRUE, part = "body") %>%
    bg(bg = 'white', part = 'all') %>%
    hline_top(border = fp_border_default(width = 0), part = 'header') %>%
    hline(i = 1, border = fp_border_default(width = 0), part = 'header')
  
  # Combine tables on single plot
  sites.means.tots.table = plot_grid(gen_grob(means.table),
                                     gen_grob(tots.table),
                                     ncol = 1, 
                                     labels = c('a)','b)'))
  
  
  ggplot2::ggsave(filename = paste0(figs.fp, '/Metadata_Tables/', 'AllSites_Means_Tots_Metadata_Table.png'),
                  sites.means.tots.table,
                  width = 10, height = 5, units = 'in')
  
}

# Run function to plot aggregated metadata statistics
agg.metadata.table.fun()



# --------- Plots


plot(x = allsites.metadata.table.df[allsites.metadata.table.df$ParName == 'Number of images',][['ParValue']],
     y = allsites.metadata.table.df[allsites.metadata.table.df$ParName == 'Processing time [hr]',][['ParValue']],
     xlab = 'Tot. images per plot',
     ylab = 'Tot. processing time [hr]',
     pch = 19)

plot(x = allsites.metadata.table.df[allsites.metadata.table.df$ParName == 'Camera height [m]',][['ParValue']],
     y = allsites.metadata.table.df[allsites.metadata.table.df$ParName == 'Resolution [mm/pixel]',][['ParValue']],
     xlab = 'Camera height',
     ylab = 'Res. [mm/pixel]',
     pch = 19)





# Scalebar error
total.scalebar.error = ggplot(allsites.scalebar.error[allsites.scalebar.error$ScalebarID == 'Total',],
                              aes(x = ImageSet, y = Error_m*1000, fill = ImageSet)) +
  geom_boxplot() +
  theme_bw() +
  ylab('Total Scalebar Error [ mm ]') +
  facet_grid(.~Site)

# RMS reprojection error
rms.reproj.error = ggplot(allsites.sparse.cloud[allsites.sparse.cloud$ParName == 'RMS reprojection error',],
                          aes(x = ImageSet, y = as.numeric(ParValue), fill = ImageSet)) +
  geom_boxplot() +
  theme_bw() +
  ylab('RMS reprojection error (pixels)') +
  facet_grid(.~Site)

# Total images used
total.images = ggplot(allsites.general[allsites.general$ParName == 'Cameras',],
                      aes(x = ImageSet, y = as.numeric(ParValue), fill = ImageSet)) +
  geom_boxplot() +
  theme_bw() +
  ylab('Total images per plot') +
  facet_grid(.~Site)
