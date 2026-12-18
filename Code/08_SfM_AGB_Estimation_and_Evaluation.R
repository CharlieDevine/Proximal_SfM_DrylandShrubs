library(ggplot2)
library(gridExtra)
library(grid)
library(ggpubr)
library(flextable)
library(ftExtra)
library(AICcmodavg)
library(ggpmisc)
library(png)
library(magick)

# Set filepaths
setwd('../')
root.fp = getwd()
data.fp = paste(root.fp, 'Data', sep = '/')
figs.fp = paste(root.fp, 'Figures', sep = '/')
metadata.fp = paste(root.fp, 'Data', 'Metashape_Project_Metadata', sep = '/')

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
jorn.veg$Species = 'Prosopis glandulosa'
jorn.veg$ShrubName = 'Honey mesquite'
# OCTC
octc.allom.veg = combine.veg.info(octc.veg.info)
octc.allom.veg$ImageSet = as.character(octc.allom.veg$ImageSet)
octc.veg = octc.allom.veg
octc.veg$AGB_g = octc.agb$AGB_g # Assign column values to actual harvest/dried/weight AGB
octc.veg$Species = 'Artemisia tridentata'
octc.veg$ShrubName = 'Big sagebrush'
# NNSS
nnss.allom.veg = combine.veg.info(nnss.veg.info)
nnss.allom.veg$ImageSet = as.character(nnss.allom.veg$ImageSet)
nnss.veg = nnss.allom.veg
nnss.veg$AGB_g = nnss.agb$AGB_g # Assign column values to actual harvest/dried/weight AGB
# nnss.veg = nnss.veg[!nnss.veg$Plot == '109',] # Remove outlier plot 109
nnss.veg$Species = 'Larrea tridentata'
nnss.veg$ShrubName = 'Creosote bush'

# Combine into single data frame (for later)
allsites.veg = rbind(jorn.veg, octc.veg, nnss.veg)



# ------- Generate plots for SfM-derived info (vol, hieght mean, height max) to AGB

# Create ploting function
sp.pp.plots.fun = function(site.veg.data, site.name, sfm.var) {
  
  if (sfm.var == 'VoxVol') {
    sfm.varname = 'VoxVol_cm3'
    sfm.agb.lm = lm(site.veg.data$AGB_g ~ site.veg.data[[sfm.varname]]) 
    x.lab = bquote('Voxel Volume '~'['~cm^3~']')
  }
  
  if (sfm.var == 'HullVol') {
    sfm.varname = 'HullVol_m3'
    sfm.agb.lm = lm(site.veg.data$AGB_g ~ site.veg.data[[sfm.varname]])
    x.lab = bquote('Hull Volume '~'['~m^3~']')
  }
  
  if (sfm.var == 'height_mean') {
    sfm.varname = 'HeightMean_m'
    sfm.agb.lm = lm(site.veg.data$AGB_g ~ site.veg.data[[sfm.varname]])
    x.lab = 'Mean height [ m ]'
  }
  
  if (sfm.var == 'height_max') {
    sfm.varname = 'HeightMax_m'
    sfm.agb.lm = lm(site.veg.data$AGB_g ~ site.veg.data[[sfm.varname]])
    x.lab = 'Max. height [ m ]' 
  }
  
  if (sfm.var == 'height_std') {
    sfm.varname = 'HeightSTD_m'
    sfm.agb.lm = lm(site.veg.data$AGB_g ~ site.veg.data[[sfm.varname]])
    x.lab = 'Height STD [ m ]' 
  }
  
  
  if (sfm.var == 'Canopy_Area') {
    sfm.varname = 'CanopyArea_cm2'
    sfm.agb.lm = lm(site.veg.data$AGB_g ~ site.veg.data[[sfm.varname]])
    x.lab = bquote('Canopy Area '~'['~cm^2~']')
  }
  
  # Control vs. disturbance plots
  control.plots = site.veg.data[site.veg.data$Treatment == 'Control',]
  disturbance.plots = site.veg.data[site.veg.data$Treatment == 'Disturbance',]
  
  control.lm = lm(control.plots$AGB_g ~ control.plots[[sfm.varname]])
  disturbance.lm = lm(disturbance.plots$AGB_g ~ disturbance.plots[[sfm.varname]])
  
  # Generate scatterplot
  sp = ggplot(site.veg.data, aes(x = .data[[sfm.varname]], y = AGB_g, shape = ImageSet, color = Treatment)) +
    theme_bw() +
    geom_point(size = 3, stroke = 1.5) +
    scale_shape_manual(values = c('1' = 1, '2' = 4)) +
    scale_color_manual(values = c('Control' = 'steelblue', 'Disturbance' = 'orange')) +
    geom_abline(slope = coef(sfm.agb.lm)[2],
                intercept = coef(sfm.agb.lm)[['(Intercept)']],
                linetype = 'dashed', size = 2) +
    geom_abline(slope = coef(control.lm)[2],
                intercept = coef(control.lm)[['(Intercept)']],
                linetype = 'dashed', size = 1, col = 'steelblue') +
    geom_abline(slope = coef(disturbance.lm)[2],
                intercept = coef(disturbance.lm)[['(Intercept)']],
                linetype = 'dashed', size = 1, col = 'orange') +
    ylab('AGB [g]') +
    xlab(x.lab) +
    ggtitle(bquote(R^2: ~ .(round(summary(sfm.agb.lm)$r.squared,2)) ~ '(All plots)' ~ .(round(summary(control.lm)$r.squared,2)) ~ '(Control)' ~ .(round(summary(disturbance.lm)$r.squared,2)) ~ '(Dist.)')) +
    theme(legend.position = 'bottom',
          legend.box = 'vertical',
          legend.title = element_text(face = 'bold'),
          legend.margin = margin())
  
  # Generate panel plots
  pp = ggplot(data = site.veg.data, 
              aes(x = 1, y = .data[[sfm.varname]], group = ImageSet, shape = ImageSet, color = Treatment)) +
    theme_bw() +
    ggtitle(site.name) +
    geom_point(size = 3, stroke = 2) +
    scale_shape_manual(values = c('1' = 1, '2' = 4)) +
    scale_color_manual(values = c('Control' = 'steelblue', 'Disturbance' = 'orange')) +
    facet_wrap(Treatment ~ Plot, nrow = 2) +
    ylab(x.lab) +
    theme(axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          axis.title.x = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.minor.x = element_blank(),
          legend.position = 'none')
  
  grid.arrange(arrangeGrob(sp, pp, ncol = 2, widths = c(2,2.5)))
}


# Run for JORN
jorn.voxvol.pp = sp.pp.plots.fun(jorn.veg, 'JORN', 'VoxVol')
jorn.hullvol.pp = sp.pp.plots.fun(jorn.veg, 'JORN', 'HullVol')
jorn.hmean.pp = sp.pp.plots.fun(jorn.veg, 'JORN', 'height_mean')
jorn.hmax.pp = sp.pp.plots.fun(jorn.veg, 'JORN', 'height_max')
jorn.hstd.pp = sp.pp.plots.fun(jorn.veg, 'JORN', 'height_std')
jorn.canopyarea.pp = sp.pp.plots.fun(jorn.veg, 'JORN', 'Canopy_Area')
# Run for OCTC
octc.voxvol.pp = sp.pp.plots.fun(octc.veg, 'OCTC', 'VoxVol')
octc.hullvol.pp = sp.pp.plots.fun(octc.veg, 'OCTC', 'HullVol')
octc.hmean.pp = sp.pp.plots.fun(octc.veg, 'OCTC', 'height_mean')
octc.hmax.pp = sp.pp.plots.fun(octc.veg, 'OCTC', 'height_max')
octc.hstd.pp = sp.pp.plots.fun(octc.veg, 'OCTC', 'height_std')
octc.canopyarea.pp = sp.pp.plots.fun(octc.veg, 'OCTC', 'Canopy_Area')
# Run for NNSS
nnss.voxvol.pp = sp.pp.plots.fun(nnss.veg, 'NNSS', 'VoxVol')
nnss.hullvol.pp = sp.pp.plots.fun(nnss.veg, 'NNSS', 'HullVol')
nnss.hmean.pp = sp.pp.plots.fun(nnss.veg, 'NNSS', 'height_mean')
nnss.hmax.pp = sp.pp.plots.fun(nnss.veg, 'NNSS', 'height_max')
nnss.hstd.pp = sp.pp.plots.fun(nnss.veg, 'NNSS', 'height_std')
nnss.canopyarea.pp = sp.pp.plots.fun(nnss.veg, 'NNSS', 'Canopy_Area')

# ---- Save panel plot figures
# # JORN
# ggsave(paste(figs.fp, 'JORN_VoxelVol_to_AGB_SP_PP.png', sep = '/'),
#        jorn.voxvol.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'JORN_HullVol_to_AGB_SP_PP.png', sep = '/'),
#        jorn.hullvol.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'JORN_HeightMean_to_AGB_SP_PP.png', sep = '/'),
#        jorn.hmean.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'JORN_HeightMax_to_AGB_SP_PP.png', sep = '/'),
#        jorn.hmax.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'JORN_HeightSTD_to_AGB_SP_PP.png', sep = '/'),
#        jorn.hstd.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'JORN_CanopyArea_to_AGB_SP_PP.png', sep = '/'),
#        jorn.canopyarea.pp,
#        width = 10, height = 5, units = 'in')
# # OCTC
# ggsave(paste(figs.fp, 'OCTC_VoxelVol_to_AGB_SP_PP.png', sep = '/'),
#        octc.voxvol.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'OCTC_HullVol_to_AGB_SP_PP.png', sep = '/'),
#        octc.hullvol.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'OCTC_HeightMean_to_AGB_SP_PP.png', sep = '/'),
#        octc.hmean.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'OCTC_HeightMax_to_AGB_SP_PP.png', sep = '/'),
#        octc.hmax.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'OCTC_HeightSTD_to_AGB_SP_PP.png', sep = '/'),
#        octc.hstd.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'OCTC_CanopyArea_to_AGB_SP_PP.png', sep = '/'),
#        octc.canopyarea.pp,
#        width = 10, height = 5, units = 'in')
# # NNSS
# ggsave(paste(figs.fp, 'NNSS_VoxelVol_to_AGB_SP_PP.png', sep = '/'),
#        nnss.voxvol.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'NNSS_HullVol_to_AGB_SP_PP.png', sep = '/'),
#        nnss.hullvol.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'NNSS_HeightMean_to_AGB_SP_PP.png', sep = '/'),
#        nnss.hmean.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'NNSS_HeightMax_to_AGB_SP_PP.png', sep = '/'),
#        nnss.hmax.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'NNSS_HeightSTD_to_AGB_SP_PP.png', sep = '/'),
#        nnss.hstd.pp,
#        width = 10, height = 5, units = 'in')
# ggsave(paste(figs.fp, 'NNSS_CanopyArea_to_AGB_SP_PP.png', sep = '/'),
#        nnss.canopyarea.pp,
#        width = 10, height = 5, units = 'in')


# ---------------------------------------------------- Reproducibility figures

# ----- Create functions to compute error/accuracy metrics  

# Root mean squared error (RMSE) function
rmse.fun = function(obs, est) {
  diff = obs - est
  diff.square = diff^2
  mean.diff.square = mean(diff.square, na.rm = TRUE)
  rmse = sqrt(mean.diff.square)
  return(rmse)
}

# Mean absolute percentage error (MAPE) function
mape.fun = function(obs, est) {
  mape = mean(abs((est - obs)/ obs), na.rm = TRUE) * 100
  return(mape)
}

# Mean biass error (MBE) function
mbe.fun = function(obs, est) {
  mbe = mean(est - obs, na.rm = TRUE)
  return(mbe)
}

# Create data frame subset to evaluate reproducibility
allsites.repro.df = allsites.veg[,c(1:5,7:12)]
allsites.repro.df$CanopyAreaxHeightMax = allsites.veg$CanopyArea_cm2 * (allsites.veg$HeightMax_m * 100)

allsites.repro.df = reshape2::melt(allsites.repro.df, 
                                   id.vars = c('Site','Plot','Treatment','Harvest','ImageSet'),
                                   variable.name = 'SfM_Structural_Metrics')

allsites.repro.df$SfM_Structural_Metrics = factor(allsites.repro.df$SfM_Structural_Metrics,
                                                  levels = c('HeightMax_m',
                                                             'HeightMean_m',
                                                             'HeightSTD_m',
                                                             'CanopyArea_cm2',
                                                             'VoxVol_cm3',
                                                             'HullVol_m3',
                                                             'CanopyAreaxHeightMax'))

# Create function to compute MAPE (relating image set 02 to image set 01) for each metric and for each site
repro.mape.fun = function(site.name) {
  
  set01 = allsites.repro.df[allsites.repro.df$ImageSet == '1',]
  set02 = allsites.repro.df[allsites.repro.df$ImageSet == '2',]
  
  heightmax.mape = mape.fun(set01[set01$Site == site.name & set01$SfM_Structural_Metrics == 'HeightMax_m',7],
                            set02[set02$Site == site.name & set02$SfM_Structural_Metrics == 'HeightMax_m',7])
  
  heightmean.mape = mape.fun(set01[set01$Site == site.name & set01$SfM_Structural_Metrics == 'HeightMean_m',7],
                             set02[set02$Site == site.name & set02$SfM_Structural_Metrics == 'HeightMean_m',7])
  
  heightSTD.mape = mape.fun(set01[set01$Site == site.name & set01$SfM_Structural_Metrics == 'HeightSTD_m',7],
                            set02[set02$Site == site.name & set02$SfM_Structural_Metrics == 'HeightSTD_m',7])
  
  voxvol.mape = mape.fun(set01[set01$Site == site.name & set01$SfM_Structural_Metrics == 'VoxVol_cm3',7],
                         set02[set02$Site == site.name & set02$SfM_Structural_Metrics == 'VoxVol_cm3',7])
  
  hullvol.mape = mape.fun(set01[set01$Site == site.name & set01$SfM_Structural_Metrics == 'HullVol_m3',7],
                          set02[set02$Site == site.name & set02$SfM_Structural_Metrics == 'HullVol_m3',7])
  
  canopyarea.mape = mape.fun(set01[set01$Site == site.name & set01$SfM_Structural_Metrics == 'CanopyArea_cm2',7],
                             set02[set02$Site == site.name & set02$SfM_Structural_Metrics == 'CanopyArea_cm2',7])
  
  canopy.x.heightmax.mape = mape.fun(set01[set01$Site == site.name & set01$SfM_Structural_Metrics == 'CanopyAreaxHeightMax',7],
                                     set02[set02$Site == site.name & set02$SfM_Structural_Metrics == 'CanopyAreaxHeightMax',7])
  
  out.df1 = data.frame('Site' = site.name,
                       'SfM_Structural_Metrics' = c('HeightMax_m','HeightMean_m','HeightSTD_m','VoxVol_cm3','HullVol_m3','CanopyArea_cm2','CanopyAreaxHeightMax'),
                       'value' = paste('MAPE =', round(c(heightmax.mape,heightmean.mape,heightSTD.mape,voxvol.mape,hullvol.mape,canopyarea.mape,canopy.x.heightmax.mape),2),'%'))
  
  out.df2 = data.frame('Site' = site.name,
                       'SfM_Structural_Metrics' = c('HeightMax_m','HeightMean_m','HeightSTD_m','VoxVol_cm3','HullVol_m3','CanopyArea_cm2','CanopyAreaxHeightMax'),
                       'MAPE' = round(c(heightmax.mape,heightmean.mape,heightSTD.mape,voxvol.mape,hullvol.mape,canopyarea.mape,canopy.x.heightmax.mape),2))
  
  return(list(out.df1, out.df2))
}

jorn.repro.mape = repro.mape.fun('JORN')
octc.repro.mape = repro.mape.fun('OCTC')
nnss.repro.mape = repro.mape.fun('NNSS')
repro.mape.df = rbind(jorn.repro.mape[[1]], octc.repro.mape[[1]], nnss.repro.mape[[1]])
repro.mape.df$SfM_Structural_Metrics = factor(repro.mape.df$SfM_Structural_Metrics,
                                              levels = c('HeightMax_m',
                                                         'HeightMean_m',
                                                         'HeightSTD_m',
                                                         'CanopyArea_cm2',
                                                         'VoxVol_cm3',
                                                         'HullVol_m3',
                                                         'CanopyAreaxHeightMax'))

# Create box and whisker plot showing structural metrics for image sets 1 and 2 at each site
repro.plot = ggplot(data = allsites.repro.df, aes(x = ImageSet, y = value)) +
  geom_boxplot() +
  theme_bw() +
  xlab('Independently collected and processed model sets') +
  facet_grid(SfM_Structural_Metrics~Site,
             scales = 'free',
             labeller = as_labeller(c(JORN = 'JORN (Honey mesquite)',
                                      NNSS = 'NNSS (Creosote bush)',
                                      OCTC = 'OCTC (Big sagebrush)',
                                      HeightMax_m = 'Height Max [m]',
                                      HeightMean_m = 'Height Mean [m]',
                                      HeightSTD_m = 'Height STD [m]',
                                      CanopyArea_cm2 = 'Canopy Area [cm2]',
                                      VoxVol_cm3 = 'Voxel Vol. [cm3]',
                                      HullVol_m3 = 'Hull Vol. [m3]',
                                      CanopyAreaxHeightMax = 'Canopy x H. Max [cm3]')),
             ) +
  geom_text(data = repro.mape.df,
            aes(x = 1.5, y = Inf, label = value), 
            inherit.aes = FALSE, parse = FALSE, vjust = 1.5) +
  theme(strip.text = element_text(size = 10),
        axis.title.y = element_blank(),
        axis.title.x = element_text(size = 15),
        axis.text.x = element_text(size = 15))


ggsave(filename = 'SfM_Metrics_Reproducibility.png',
       plot = repro.plot,
       path = figs.fp,
       width = 7, height = 12, units = 'in')


# Summary table
repro.summary.df = as.data.frame(matrix(nrow = 5, ncol = 8))
colnames(repro.summary.df) = c('Site',
                               'Height Max [m]',
                               'Height Mean [m]',
                               'Height STD [m]',
                               'Canopy Area [cm2]',
                               'Voxel Vol. [cm3]',
                               'Hull Vol. [m3]',
                               'Canopy x H. Max [cm3]')
repro.summary.df$Site = c('JORN\n(Honey mesquite)','OCTC\n(Big sagebrush)','NNSS\n(Creosote bush)','mean (per metric)', 'mean (overall)')
repro.summary.df[1,2:8] = t(jorn.repro.mape[[2]]['MAPE'])
repro.summary.df[2,2:8] = t(octc.repro.mape[[2]]['MAPE'])
repro.summary.df[3,2:8] = t(nnss.repro.mape[[2]]['MAPE'])
repro.summary.df[4,2] = mean(repro.summary.df$`Height Max [m]`, na.rm = TRUE)
repro.summary.df[4,3] = mean(repro.summary.df$`Height Mean [m]`, na.rm = TRUE)
repro.summary.df[4,4] = mean(repro.summary.df$`Height STD [m]`, na.rm = TRUE)
repro.summary.df[4,5] = mean(repro.summary.df$`Canopy Area [cm2]`, na.rm = TRUE)
repro.summary.df[4,6] = mean(repro.summary.df$`Voxel Vol. [cm3]`, na.rm = TRUE)
repro.summary.df[4,7] = mean(repro.summary.df$`Hull Vol. [m3]`, na.rm = TRUE)
repro.summary.df[4,8] = mean(repro.summary.df$`Canopy x H. Max [cm3]`, na.rm = TRUE)
repro.summary.df[,2:8] = round(repro.summary.df[,2:8],2)
repro.summary.df[5,2] = round(rowMeans(repro.summary.df[4,2:8]),2)

repro.summary.table = flextable(repro.summary.df) %>%
  add_header_lines('Mean Absolute Percentage Error (MAPE) [%] of metrics derived from independent model pairs') %>%
  fontsize(j = 1, i = 1, size = 14, part = 'header') %>%
  fontsize(j = 2:8, i = 4:5, size = 12, part = 'body') %>%
  theme_vanilla() %>%
  align_text_col(align = 'center') %>%
  align_nottext_col(align = 'center') %>%
  bold(i = 4, bold = TRUE, part = "body") %>%
  bold(i = 5, bold = TRUE, part = "body") %>%
  bg(bg = 'white', part = 'all') %>%
  merge_at(i = 5, j = 2:8, part = 'body') %>%
  compose(part = 'header', j = 1, i = 2, value = as_paragraph('Site/Species')) %>%
  compose(part = 'header', j = 5, value = as_paragraph('Canopy Area [cm',as_sup('2'),']')) %>%
  compose(part = 'header', j = 6, value = as_paragraph('Voxel Vol. [cm',as_sup('3'),']')) %>%
  compose(part = 'header', j = 7, value = as_paragraph('Hull Vol. [m',as_sup('3'),']')) %>%
  compose(part = 'header', j = 8, value = as_paragraph('Canopy x Height Max [cm',as_sup('3'),']')) %>%
  width(j = 1, width = 1.5) %>%
  width(j = 2, width = 1) %>%
  width(j = 3, width = 1.25) %>%
  width(j = 4, width = 1) %>%
  width(j = 5, width = 1.25) %>%
  width(j = 6, width = 1) %>%
  width(j = 7, width = 0.75) %>%
  width(j = 8, width = 1.25) %>%
  set_table_properties(layout = 'fixed') %>%
  hline_top(border = fp_border_default(width = 0), part = 'header') %>%
  hline(i = 1, border = fp_border_default(width = 0), part = 'header')


save_as_image(x = repro.summary.table,
              path = paste(figs.fp, 'MAPE_Summary_Table.png', sep = '/'))


# ---------------------------------- Create models and generate summary bar chart 

# Create function to list all possible MLR model configurations
model.candidates = read.csv(paste(data.fp, 'MLR_Model_Candidates.csv', sep = '/'), header = TRUE)

# Function
list.model.combos = function(model.candidates) {
  
  mod.candidates = model.candidates[,2:6]
  
  # Create empty output lists
  models = list()
  models.r2 = list()
  model.names = list()
  
  # Loop through model candidates and populate lists with names and MLR models
  for (i in 1 : nrow(mod.candidates)) {
    
    # Get model variables 
    mod.vars = stringi::stri_remove_empty(mod.candidates[i,])
    
    # Rename model variables for output list
    mod.vars.rename = function(mod.vars){
      mod.names = vector(mode = 'character', length = length(mod.vars))
      for (i in 1 : length(mod.vars)) {
        if (mod.vars[i] == 'HeightMax_m') {mod.names[i] = 'HeightMax'}
        if (mod.vars[i] == 'HeightMean_m') {mod.names[i] = 'HeightMean'}
        if (mod.vars[i] == 'HeightSTD_m') {mod.names[i] = 'HeightSTD'}
        if (mod.vars[i] == 'VoxVol_cm3') {mod.names[i] = 'VoxVol'}
        if (mod.vars[i] == 'HullVol_m3') {mod.names[i] = 'HullVol'}
        if (mod.vars[i] == 'CanopyArea_cm2') {mod.names[i] = 'CanopyArea'}
      }
      return(mod.names)
    }
    
    mod.var.names = mod.vars.rename(mod.vars)
    
    # Assign model name based on number of variables
    if (length(mod.var.names) == 1) {mod.name = mod.var.names[1]}
    if (length(mod.var.names) > 1) {mod.name = paste(mod.var.names, collapse = '+')}
    
    # Create model
    if (length(mod.vars) == 1) {mod = lm(allsites.veg$AGB_g ~ 
                                           allsites.veg[[mod.vars[1]]], na.action = na.omit)}
    if (length(mod.vars) == 2) {mod = lm(allsites.veg$AGB_g ~ 
                                           allsites.veg[[mod.vars[1]]] + 
                                           allsites.veg[[mod.vars[2]]], na.action = na.omit)}
    if (length(mod.vars) == 3) {mod = lm(allsites.veg$AGB_g ~ 
                                           allsites.veg[[mod.vars[1]]] + 
                                           allsites.veg[[mod.vars[2]]] +
                                           allsites.veg[[mod.vars[3]]], na.action = na.omit)}
    if (length(mod.vars) == 4) {mod = lm(allsites.veg$AGB_g ~ 
                                           allsites.veg[[mod.vars[1]]] + 
                                           allsites.veg[[mod.vars[2]]] +
                                           allsites.veg[[mod.vars[3]]] +
                                           allsites.veg[[mod.vars[4]]], na.action = na.omit)}
    if (length(mod.vars) == 5) {mod = lm(allsites.veg$AGB_g ~ 
                                           allsites.veg[[mod.vars[1]]] + 
                                           allsites.veg[[mod.vars[2]]] +
                                           allsites.veg[[mod.vars[3]]] +
                                           allsites.veg[[mod.vars[4]]] +
                                           allsites.veg[[mod.vars[5]]], na.action = na.omit)}
    if (length(mod.vars) == 6) {mod = lm(allsites.veg$AGB_g ~ 
                                           allsites.veg[[mod.vars[1]]] + 
                                           allsites.veg[[mod.vars[2]]] +
                                           allsites.veg[[mod.vars[3]]] +
                                           allsites.veg[[mod.vars[4]]] +
                                           allsites.veg[[mod.vars[5]]] +
                                           allsites.veg[[mod.vars[6]]], na.action = na.omit)}
    
    # Populate lists
    models[[i]] = mod
    models.r2[[i]] = round(summary(mod)$r.squared, 2)
    model.names[[i]] = mod.name
  }
  model.names = unlist(model.names)
  models.r2 = unlist(models.r2)
  return(list(models, models.r2, model.names))
}

# Run function to generate full list of MLR model configurations
model.list = list.model.combos(model.candidates)

# Significance (p-value) function
sig.stars.fun = function(model) {
  model.coefs = summary(model)$coefficients[,4]
  sfm.var.p = model.coefs[2]
  if (sfm.var.p > 0.5) {sig = ''}
  if (sfm.var.p < 0.5 & sfm.var.p > 0.01) {sig = '*'}
  if (sfm.var.p < 0.01 & sfm.var.p > 0.001) {sig = '**'}
  if (sfm.var.p < 0.001){sig = '***'}
  return(sig)
}

# ------------------------------------------------------------
#   -------------------- Compute models --------------------
# ------------------------------------------------------------

# ----- Individual metrics for each site and across all sites
# VoxVol models
jorn.voxvol.agb.lm = lm(jorn.veg$AGB_g ~ jorn.veg$VoxVol_cm3)
octc.voxvol.agb.lm = lm(octc.veg$AGB_g ~ octc.veg$VoxVol_cm3)
nnss.voxvol.agb.lm = lm(nnss.veg$AGB_g ~ nnss.veg$VoxVol_cm3)
allsites.voxvol.agb.lm = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3)
# HullVol models
jorn.hullvol.agb.lm = lm(jorn.veg$AGB_g ~ jorn.veg$HullVol_m3)
octc.hullvol.agb.lm = lm(octc.veg$AGB_g ~ octc.veg$HullVol_m3)
nnss.hullvol.agb.lm = lm(nnss.veg$AGB_g ~ nnss.veg$HullVol_m3)
allsites.hullvol.agb.lm = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3)
# Mean height models
jorn.heightmean.agb.lm = lm(jorn.veg$AGB_g ~ jorn.veg$HeightMean_m)
octc.heightmean.agb.lm = lm(octc.veg$AGB_g ~ octc.veg$HeightMean_m)
nnss.heightmean.agb.lm = lm(nnss.veg$AGB_g ~ nnss.veg$HeightMean_m)
allsites.heightmean.agb.lm = lm(allsites.veg$AGB_g ~ allsites.veg$HeightMean_m)
# Max height models
jorn.heightmax.agb.lm = lm(jorn.veg$AGB_g ~ jorn.veg$HeightMax_m)
octc.heightmax.agb.lm = lm(octc.veg$AGB_g ~ octc.veg$HeightMax_m)
nnss.heightmax.agb.lm = lm(nnss.veg$AGB_g ~ nnss.veg$HeightMax_m)
allsites.heightmax.agb.lm = lm(allsites.veg$AGB_g ~ allsites.veg$HeightMax_m)
# STD height models
jorn.heightstd.agb.lm = lm(jorn.veg$AGB_g ~ jorn.veg$HeightSTD_m)
octc.heightstd.agb.lm = lm(octc.veg$AGB_g ~ octc.veg$HeightSTD_m)
nnss.heightstd.agb.lm = lm(nnss.veg$AGB_g ~ nnss.veg$HeightSTD_m)
allsites.heightstd.agb.lm = lm(allsites.veg$AGB_g ~ allsites.veg$HeightSTD_m)
# Canopy area models
jorn.canopy.agb.lm = lm(jorn.veg$AGB_g ~ jorn.veg$CanopyArea_cm2)
octc.canopy.agb.lm = lm(octc.veg$AGB_g ~ octc.veg$CanopyArea_cm2)
nnss.canopy.agb.lm = lm(nnss.veg$AGB_g ~ nnss.veg$CanopyArea_cm2)
allsites.canopy.agb.lm = lm(allsites.veg$AGB_g ~ allsites.veg$CanopyArea_cm2)
# Canopy area x max height models
jorn.canopy.x.heightmax = jorn.veg$CanopyArea_cm2 * (jorn.veg$HeightMax_m * 100)
octc.canopy.x.heightmax = octc.veg$CanopyArea_cm2 * (octc.veg$HeightMax_m * 100)
nnss.canopy.x.heightmax = nnss.veg$CanopyArea_cm2 * (nnss.veg$HeightMax_m * 100)
allsites.canopy.x.heightmax = allsites.veg$CanopyArea_cm2 * (allsites.veg$HeightMax_m * 100)
allsites.canopy.x.heightmean = allsites.veg$CanopyArea_cm2 * (allsites.veg$HeightMean_m * 100)
jorn.canopy.x.heightmax.agb.lm = lm(jorn.veg$AGB_g ~ jorn.canopy.x.heightmax)
octc.canopy.x.heightmax.agb.lm = lm(octc.veg$AGB_g ~ octc.canopy.x.heightmax)
nnss.canopy.x.heightmax.agb.lm = lm(nnss.veg$AGB_g ~ nnss.canopy.x.heightmax)
allsites.canopy.x.heightmax.agb.lm = lm(allsites.veg$AGB_g ~ allsites.canopy.x.heightmax)
allsites.canopy.x.heightmean.agb.lm = lm(allsites.veg$AGB_g ~ allsites.canopy.x.heightmean) # R2 = 0.9 -- better than above

# ----- Multiple linear regression (MLR) combining metrics across all sites
# VoxVol model combos
allsites.voxvol.canopy.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$CanopyArea_cm2)
allsites.voxvol.heightmean.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$HeightMean_m)
allsites.voxvol.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$HeightMax_m)
allsites.voxvol.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$HeightSTD_m)
allsites.voxvol.heightmean.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$HeightMean_m + allsites.veg$HeightMax_m)
allsites.voxvol.heightmean.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$HeightMean_m + allsites.veg$HeightSTD_m)
allsites.voxvol.heightmax.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$HeightMax_m + allsites.veg$HeightSTD_m)
allsites.voxvol.canopy.heightmean.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m)
allsites.voxvol.canopy.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMax_m)
allsites.voxvol.canopy.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightSTD_m)
allsites.voxvol.canopy.heightmean.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m + allsites.veg$HeightMax_m)
allsites.voxvol.canopy.heightmean.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m + allsites.veg$HeightSTD_m)
allsites.voxvol.canopy.heightmax.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMax_m + allsites.veg$HeightSTD_m)
allsites.voxvol.canopy.heightmean.heightmax.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$VoxVol_cm3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m + allsites.veg$HeightMax_m + allsites.veg$HeightSTD_m)
# HullVol model combos
allsites.hullvol.canopy.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$CanopyArea_cm2)
allsites.hullvol.heightmean.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$HeightMean_m)
allsites.hullvol.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$HeightMax_m)
allsites.hullvol.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$HeightSTD_m)
allsites.hullvol.heightmean.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$HeightMean_m + allsites.veg$HeightMax_m)
allsites.hullvol.heightmean.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$HeightMean_m + allsites.veg$HeightSTD_m)
allsites.hullvol.heightmax.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$HeightMax_m + allsites.veg$HeightSTD_m)
allsites.hullvol.canopy.heightmean.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m)
allsites.hullvol.canopy.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMax_m)
allsites.hullvol.canopy.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightSTD_m)
allsites.hullvol.canopy.heightmean.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m + allsites.veg$HeightMax_m)
allsites.hullvol.canopy.heightmean.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m + allsites.veg$HeightSTD_m)
allsites.hullvol.canopy.heightmax.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMax_m + allsites.veg$HeightSTD_m)
allsites.hullvol.canopy.heightmean.heightmax.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HullVol_m3 + allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m + allsites.veg$HeightMax_m + allsites.veg$HeightSTD_m)
# Canopy model combos
allsites.canopy.heightmean.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m)
allsites.canopy.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMax_m)
allsites.canopy.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$CanopyArea_cm2 + allsites.veg$HeightSTD_m)
allsites.canopy.heightmean.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m + allsites.veg$HeightMax_m)
allsites.canopy.heightmean.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMean_m + allsites.veg$HeightSTD_m)
allsites.canopy.heightmax.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$CanopyArea_cm2 + allsites.veg$HeightMax_m + allsites.veg$HeightSTD_m)
# Height model combos
allsites.heightmean.heightmax.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HeightMean_m + allsites.veg$HeightMax_m)
allsites.heightmean.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HeightMean_m + allsites.veg$HeightSTD_m)
allsites.heightmax.heightstd.agb.mlr = lm(allsites.veg$AGB_g ~ allsites.veg$HeightMax_m + allsites.veg$HeightSTD_m)

# ----------------------------------------------- Combine models into single list
allsites.mlr.list = list(# Individual metrics
                         allsites.voxvol.agb.lm,                                          # 01
                         allsites.hullvol.agb.lm,                                         # 02
                         allsites.heightmean.agb.lm,                                      # 03
                         allsites.heightmax.agb.lm,                                       # 04
                         allsites.heightstd.agb.lm,                                       # 05
                         allsites.canopy.agb.lm,                                          # 06
                         # VoxVol model combos
                         allsites.voxvol.canopy.agb.mlr,                                  # 07
                         allsites.voxvol.heightmean.agb.mlr,                              # 08
                         allsites.voxvol.heightmax.agb.mlr,                               # 09
                         allsites.voxvol.heightstd.agb.mlr,                               # 10
                         allsites.voxvol.heightmean.heightmax.agb.mlr,                    # 11
                         allsites.voxvol.heightmean.heightstd.agb.mlr,                    # 12
                         allsites.voxvol.heightmax.heightstd.agb.mlr,                     # 13
                         allsites.voxvol.canopy.heightmean.agb.mlr,                       # 14
                         allsites.voxvol.canopy.heightmax.agb.mlr,                        # 15
                         allsites.voxvol.canopy.heightstd.agb.mlr,                        # 16
                         allsites.voxvol.canopy.heightmean.heightmax.agb.mlr,             # 17
                         allsites.voxvol.canopy.heightmean.heightstd.agb.mlr,             # 18
                         allsites.voxvol.canopy.heightmax.heightstd.agb.mlr,              # 19
                         allsites.voxvol.canopy.heightmean.heightmax.heightstd.agb.mlr,   # 20
                         # HullVol model combos
                         allsites.hullvol.canopy.agb.mlr,                                 # 21
                         allsites.hullvol.heightmean.agb.mlr,                             # 22
                         allsites.hullvol.heightmax.agb.mlr,                              # 23
                         allsites.hullvol.heightstd.agb.mlr,                              # 24
                         allsites.hullvol.heightmean.heightmax.agb.mlr,                   # 25
                         allsites.hullvol.heightmean.heightstd.agb.mlr,                   # 26
                         allsites.hullvol.heightmax.heightstd.agb.mlr,                    # 27 
                         allsites.hullvol.canopy.heightmean.agb.mlr,                      # 28
                         allsites.hullvol.canopy.heightmax.agb.mlr,                       # 29
                         allsites.hullvol.canopy.heightstd.agb.mlr,                       # 30
                         allsites.hullvol.canopy.heightmean.heightmax.agb.mlr,            # 31
                         allsites.hullvol.canopy.heightmean.heightstd.agb.mlr,            # 32
                         allsites.hullvol.canopy.heightmax.heightstd.agb.mlr,             # 33
                         allsites.hullvol.canopy.heightmean.heightmax.heightstd.agb.mlr,  # 34
                         # Canopy model combos
                         allsites.canopy.heightmean.agb.mlr,                              # 35 
                         allsites.canopy.heightmax.agb.mlr,                               # 36
                         allsites.canopy.heightstd.agb.mlr,                               # 37
                         allsites.canopy.heightmean.heightmax.agb.mlr,                    # 38
                         allsites.canopy.heightmean.heightstd.agb.mlr,                    # 39
                         allsites.canopy.heightmax.heightstd.agb.mlr,                     # 40
                         # Height model combos
                         allsites.heightmean.heightmax.agb.mlr,                           # 41
                         allsites.heightmean.heightstd.agb.mlr,                           # 42
                         allsites.heightmax.heightstd.agb.mlr                             # 43
                         )

# Assign names to models
allsites.mlr.names = c(# Individual metrics
                       'VoxVol alone',                                             # 01
                       'HullVol alone',                                            # 02
                       'HeightMean alone',                                         # 03
                       'HeightMax alone',                                          # 04
                       'HeightSTD alone',                                          # 05
                       'CanopyArea alone',                                         # 06
                       # VoxVol model combos
                       'VoxVol + CanopyArea',                                      # 07
                       'VoxVol + HeightMean',                                      # 08
                       'VoxVol + HeightMax',                                       # 09
                       'VoxVol + HeightSTD',                                       # 10
                       'VoxVol + HeightMean + HeightMax',                          # 11
                       'VoxVol + HeightMean + HeightSTD',                          # 12
                       'VoxVol + HeightMax + HeightSTD',                           # 13
                       'VoxVol + CanopyArea + HeightMean',                         # 14
                       'VoxVol + CanopyArea + HeightMax',                          # 15
                       'VoxVol + CanopyArea + HeightSTD',                          # 16
                       'VoxVol + CanopyArea + HeightMean + HeightMax',             # 17
                       'VoxVol + CanopyArea + HeightMean + HeightSTD',             # 18
                       'VoxVol + CanopyArea + HeightMax + HeightSTD',              # 19
                       'VoxVol + CanopyArea + HeightMean + HeightMax + HeightSTD', # 20
                       # HullVol model combos
                       'HullVol + CanopyArea',                                     # 21
                       'HullVol + HeightMean',                                     # 22
                       'HullVol + HeightMax',                                      # 23
                       'HullVol + HeightSTD',                                      # 24
                       'HullVol + HeightMean + HeightMax',                         # 25
                       'HullVol + HeightMean + HeightSTD',                         # 26
                       'HullVol + HeightMax + HeightSTD',                          # 27
                       'HullVol + CanopyArea + HeightMean',                        # 28
                       'HullVol + CanopyArea + HeightMax',                         # 29
                       'HullVol + CanopyArea + HeightSTD',                         # 30
                       'HullVol + CanopyArea + HeightMean + HeightMax',            # 31
                       'HullVol + CanopyArea + HeightMean + HeightSTD',            # 32
                       'HullVol + CanopyArea + HeightMax + HeightSTD',             # 33
                       'HullVol + CanopyArea + HeightMean + HeightMax + HeightSTD',# 34
                       # Canopy model combos
                       'CanopyArea + HeightMean',                                  # 35
                       'CanopyArea + HeightMax',                                   # 36
                       'CanopyArea + HeightSTD',                                   # 37
                       'CanopyArea + HeightMean + HeightMax',                      # 38
                       'CanopyArea + HeightMean + HeightSTD',                      # 39
                       'CanopyArea + HeightMax + HeightSTD',                       # 40
                       # Height model combos
                       'HeightMean + HeightMax',                                   # 41
                       'HeightMean + HeightSTD',                                   # 42
                       'HeightMax + HeightSTD'                                     # 43
                       )

# Run AICc function
allsites.aic = aictab(allsites.mlr.list, allsites.mlr.names, second.ord = TRUE, sort = FALSE)

# Create data frame to house AICc model results
allsites.aic.df = data.frame('Model' = allsites.aic[,1],
                             'AICc' = allsites.aic[,3],
                             'R2' = c(# Individual metrics
                                      round(summary(allsites.voxvol.agb.lm)$r.squared,2), # 01
                                      round(summary(allsites.hullvol.agb.lm)$r.squared,2), # 02
                                      round(summary(allsites.heightmean.agb.lm)$r.squared,2), # 03
                                      round(summary(allsites.heightmax.agb.lm)$r.squared,2), # 04
                                      round(summary(allsites.heightstd.agb.lm)$r.squared,2), # 05
                                      round(summary(allsites.canopy.agb.lm)$r.squared,2), # 06
                                      # VoxVol model combos
                                      round(summary(allsites.voxvol.canopy.agb.mlr)$r.squared,2), # 07
                                      round(summary(allsites.voxvol.heightmean.agb.mlr)$r.squared,2), # 08
                                      round(summary(allsites.voxvol.heightmax.agb.mlr)$r.squared,2), # 09
                                      round(summary(allsites.voxvol.heightstd.agb.mlr)$r.squared,2), # 10
                                      round(summary(allsites.voxvol.heightmean.heightmax.agb.mlr)$r.squared,2), # 11
                                      round(summary(allsites.voxvol.heightmean.heightstd.agb.mlr)$r.squared,2), # 12
                                      round(summary(allsites.voxvol.heightmax.heightstd.agb.mlr)$r.squared,2), # 13
                                      round(summary(allsites.voxvol.canopy.heightmean.agb.mlr)$r.squared,2), # 14
                                      round(summary(allsites.voxvol.canopy.heightmax.agb.mlr)$r.squared,2), # 15
                                      round(summary(allsites.voxvol.canopy.heightstd.agb.mlr)$r.squared,2), # 16
                                      round(summary(allsites.voxvol.canopy.heightmean.heightmax.agb.mlr)$r.squared,2), # 17
                                      round(summary(allsites.voxvol.canopy.heightmean.heightstd.agb.mlr)$r.squared,2), # 18
                                      round(summary(allsites.voxvol.canopy.heightmax.heightstd.agb.mlr)$r.squared,2), # 19
                                      round(summary(allsites.voxvol.canopy.heightmean.heightmax.heightstd.agb.mlr)$r.squared,2), # 20
                                      # HullVol model combos
                                      round(summary(allsites.hullvol.canopy.agb.mlr)$r.squared,2), # 21
                                      round(summary(allsites.hullvol.heightmean.agb.mlr)$r.squared,2), # 22
                                      round(summary(allsites.hullvol.heightmax.agb.mlr)$r.squared,2), # 23
                                      round(summary(allsites.hullvol.heightstd.agb.mlr)$r.squared,2), # 24
                                      round(summary(allsites.hullvol.heightmean.heightmax.agb.mlr)$r.squared,2), # 25
                                      round(summary(allsites.hullvol.heightmean.heightstd.agb.mlr)$r.squared,2), # 26
                                      round(summary(allsites.hullvol.heightmax.heightstd.agb.mlr)$r.squared,2), # 27
                                      round(summary(allsites.hullvol.canopy.heightmean.agb.mlr)$r.squared,2), # 28
                                      round(summary(allsites.hullvol.canopy.heightmax.agb.mlr)$r.squared,2), # 29
                                      round(summary(allsites.hullvol.canopy.heightstd.agb.mlr)$r.squared,2), # 30
                                      round(summary(allsites.hullvol.canopy.heightmean.heightmax.agb.mlr)$r.squared,2), # 31
                                      round(summary(allsites.hullvol.canopy.heightmean.heightstd.agb.mlr)$r.squared,2), # 32
                                      round(summary(allsites.hullvol.canopy.heightmax.heightstd.agb.mlr)$r.squared,2), # 33
                                      round(summary(allsites.hullvol.canopy.heightmean.heightmax.heightstd.agb.mlr)$r.squared,2), # 34
                                      # Canopy model combos
                                      round(summary(allsites.canopy.heightmean.agb.mlr)$r.squared,2), # 35
                                      round(summary(allsites.canopy.heightmax.agb.mlr)$r.squared,2), # 36
                                      round(summary(allsites.canopy.heightstd.agb.mlr)$r.squared,2), # 37
                                      round(summary(allsites.canopy.heightmean.heightmax.agb.mlr)$r.squared,2), # 38
                                      round(summary(allsites.canopy.heightmean.heightstd.agb.mlr)$r.squared,2), # 39
                                      round(summary(allsites.canopy.heightmax.heightstd.agb.mlr)$r.squared,2), # 40
                                      # Height model combos
                                      round(summary(allsites.heightmean.heightmax.agb.mlr)$r.squared,2), # 41
                                      round(summary(allsites.heightmean.heightstd.agb.mlr)$r.squared,2), # 42
                                      round(summary(allsites.heightmax.heightstd.agb.mlr)$r.squared,2)  # 43
                                      ))

allsites.aic.df = allsites.aic.df[order(allsites.aic.df$AICc),]

# Plot AICc table w/ model R2 overlaied 
aic.lab.col = '#78ac9c'
r2.lab.col = '#D55E00'

aic.plot = ggplot(allsites.aic.df) +
  geom_bar(aes(x = reorder(Model, -AICc), y = AICc), stat = 'identity', fill = aic.lab.col) +
  coord_cartesian(ylim = c(450,1000)) +
  geom_line(aes(x = reorder(Model, -AICc), y = R2 * 1000, group = 1), col = r2.lab.col, lwd = 2) +
  geom_point(aes(x = reorder(Model, -AICc), y = R2 * 1000, group = 1, size = 1), col = r2.lab.col, pch = 19, show.legend = FALSE) +
  scale_y_continuous(name = 'AICc', 
                     sec.axis = sec_axis(~./1000, name = 'R2')) +
  scale_x_discrete(labels = function(x) stringr::str_wrap(x, width = 22)) +
  xlab('') +
  ggtitle('MLR model rankings based on various configurations of SfM structural metrics fit to harvested AGB (AllSites; n = 60)') +
  theme_bw() +
  theme(legend.position = 'top',
        legend.justification = 'right',
        legend.title = element_text(face = 'bold'),
        axis.text.x = element_text(angle = 40, hjust = 1, size = 9),
        axis.title.y.right = element_text(color = r2.lab.col, face = 'bold'),
        axis.title.y.left = element_text(color = aic.lab.col, face = 'bold'))


ggsave(filename = paste(figs.fp, 'MLR_AICc_R2_Plot_HullVolUpdate.png', sep = '/'),
       aic.plot,
       width = 30, height= 12, units = 'in')


# Generate AIC report for full list of MLR model configurations
allsites.aic.full = aictab(model.list[[1]], model.list[[3]], second.ord = TRUE, sort = FALSE)

allsites.aic.full.df = data.frame('Model' = model.list[[3]],
                                  'Parameters' = allsites.aic.full$K,
                                  'AICc' = round(allsites.aic.full$AICc, 2),
                                  'R2' = model.list[[2]])

allsites.aic.full.df = allsites.aic.full.df[order(allsites.aic.full.df$AICc),]

# Save full allsites AIC report as table
allsites.aic.full.cols = scales::col_numeric(palette = c('wheat', 'tomato'),
                                             domain = c(min(allsites.aic.full.df$AICc),max(allsites.aic.full.df$AICc)))

allsites.r2.full.cols = scales::col_numeric(palette = c('gray100', 'dodgerblue'),
                                            domain = c(min(allsites.aic.full.df$R2),0.99))


allsites.aic.full.table.p1 = flextable(allsites.aic.full.df[1:31,]) %>%
  theme_vanilla() %>%
  align_text_col(align = 'center') %>%
  align_nottext_col(align = 'center') %>%
  set_table_properties(layout = 'autofit') %>%
  bg(i = 1:31,
     j = 'AICc',
     bg = allsites.aic.full.cols) %>%
  bg(i = 1:31,
     j = 'R2',
     bg = allsites.r2.full.cols) %>%
  bg(i = 13,
     j = c('Model','Parameters'),
     bg = 'lightgreen') %>%
  bg(i = c(1:12,14:31),
     j = c('Model','Parameters'),
     bg = 'white') %>%
  bg(part = 'header', bg = 'white')

allsites.aic.full.table.p2 = flextable(allsites.aic.full.df[32:63,]) %>%
  theme_vanilla() %>%
  align_text_col(align = 'center') %>%
  align_nottext_col(align = 'center') %>%
  set_table_properties(layout = 'autofit') %>%
  bg(i = 1:32,
     j = 'AICc',
     bg = allsites.aic.full.cols) %>%
  bg(i = 1:32,
     j = 'R2',
     bg = allsites.r2.full.cols) %>%
  bg(i = c(1:32),
     j = c('Model','Parameters'),
     bg = 'white') %>%
  bg(part = 'header', bg = 'white')
  
save_as_image(allsites.aic.full.table.p1,
              path = paste(figs.fp, 'SfM_AGB_AICc_Report_Table_Full_p1.png', sep = '/'))

save_as_image(allsites.aic.full.table.p2,
              path = paste(figs.fp, 'SfM_AGB_AICc_Report_Table_Full_p2.png', sep = '/'))

aic.table.full.p1 = image_read(paste(figs.fp, 'SfM_AGB_AICc_Report_Table_Full_p1.png', sep = '/')) %>%
                               image_background('white')

aic.table.full.p2 = image_read(paste(figs.fp, 'SfM_AGB_AICc_Report_Table_Full_p2.png', sep = '/')) %>%
                               image_background('white')

combined = image_append(image_scale(c(aic.table.full.p1,aic.table.full.p2)), stack = FALSE)

image_write(combined, path = paste(figs.fp, 'SfM_AGB_AICc_Report_Table_Full.png', sep = '/'))

#----------------- ---------------------------------------------------------------------------------
# Correlation matrix for all SfM-derived structural metrics
#----------------- ---------------------------------------------------------------------------------

allsites.sfm.metrics = allsites.veg[,7:12]

allsites.metrics.cormatrix = cor(allsites.sfm.metrics, method = 'pearson', use = 'complete.obs')

sfm.metrics.corplot = ggcorrplot::ggcorrplot(allsites.metrics.cormatrix, hc.order = FALSE, type = 'upper',
                                             outline.col = 'white',
                                             lab = TRUE, show.legend = TRUE,
                                             title = 'Pearson R Correlation',
                                             colors = c('seagreen','white','red')) +
                                  theme(axis.text.x = element_text(angle = 35, hjust = 1, size = 12))

ggsave('SfM_Metrics_Corrplot.png',
       path = figs.fp,
       width = 6, height = 6, units = 'in',
       bg = 'white')


# Create function to compute RMSE values for individual metric-AGB models
ind.metric.model.rmse.fun = function(ind.metric.model) {
  agb.actual = ind.metric.model$model[,1]
  agb.estimated = ind.metric.model$fitted.values
  rmse = rmse.fun(agb.actual, agb.estimated)
  return(round(rmse, 2))
}

# Create function to combine metric-AGB model info in a data frame
sfm.agb.info.df.fun = function(model, sfm.metric.name, metric.dim, site.name){
  
  if (site.name == 'JORN') {
    shrub.name = 'Honey mesquite'
    shrub.species = 'Presopis glandulosa'
  }
  
  if (site.name == 'OCTC') {
    shrub.name = 'Big sagebrush'
    shrub.species = 'Artemisia tridentata'
  }
  
  if (site.name == 'NNSS') {
    shrub.name = 'Creosote bush'
    shrub.species = 'Larrea tridentata'
  }
  
  if (site.name == 'AllSites') {
    shrub.name = 'All'
    shrub.species = 'All'
  }
  
  mod.df = data.frame('SfM_Var' = sfm.metric.name,
                      'Dim' = metric.dim,
                      'R2' = round(summary(model)$r.squared, 2),
                      'Sig' = sig.stars.fun(model),
                      'p' = round(summary(model)$coefficients[,4][2], 5),
                      'RMSE' = ind.metric.model.rmse.fun(model),
                      'MAPE' = round(mape.fun(t(model$model[1]), unname(model$fitted.values)),2),
                      'Site' = site.name,
                      'ShrubName' = shrub.name,
                      'Species' = shrub.species)
  return(mod.df)
}


# Combine info for individual model configurations into new data frame
sfm.agb.df = rbind(sfm.agb.info.df.fun(jorn.voxvol.agb.lm, 'VoxVol', '3D', 'JORN'),
                   sfm.agb.info.df.fun(octc.voxvol.agb.lm, 'VoxVol', '3D', 'OCTC'),
                   sfm.agb.info.df.fun(nnss.voxvol.agb.lm, 'VoxVol', '3D', 'NNSS'),
                   sfm.agb.info.df.fun(allsites.voxvol.agb.lm, 'VoxVol', '3D', 'AllSites'),
                   sfm.agb.info.df.fun(jorn.hullvol.agb.lm, 'HullVol', '3D', 'JORN'),
                   sfm.agb.info.df.fun(octc.hullvol.agb.lm, 'HullVol', '3D', 'OCTC'),
                   sfm.agb.info.df.fun(nnss.hullvol.agb.lm, 'HullVol', '3D', 'NNSS'),
                   sfm.agb.info.df.fun(allsites.hullvol.agb.lm, 'HullVol', '3D', 'AllSites'),
                   sfm.agb.info.df.fun(jorn.heightmean.agb.lm, 'HeightMean', '1D', 'JORN'),
                   sfm.agb.info.df.fun(octc.heightmean.agb.lm, 'HeightMean', '1D', 'OCTC'),
                   sfm.agb.info.df.fun(nnss.heightmean.agb.lm, 'HeightMean', '1D', 'NNSS'),
                   sfm.agb.info.df.fun(allsites.heightmean.agb.lm, 'HeightMean', '1D', 'AllSites'),
                   sfm.agb.info.df.fun(jorn.heightmax.agb.lm, 'HeightMax', '1D', 'JORN'),
                   sfm.agb.info.df.fun(octc.heightmax.agb.lm, 'HeightMax', '1D', 'OCTC'),
                   sfm.agb.info.df.fun(nnss.heightmax.agb.lm, 'HeightMax', '1D', 'NNSS'),
                   sfm.agb.info.df.fun(allsites.heightmax.agb.lm, 'HeightMax', '1D', 'AllSites'),
                   sfm.agb.info.df.fun(jorn.heightstd.agb.lm, 'HeightSTD', '1D', 'JORN'),
                   sfm.agb.info.df.fun(octc.heightstd.agb.lm, 'HeightSTD', '1D', 'OCTC'),
                   sfm.agb.info.df.fun(nnss.heightstd.agb.lm, 'HeightSTD', '1D', 'NNSS'),
                   sfm.agb.info.df.fun(allsites.heightstd.agb.lm, 'HeightSTD', '1D', 'AllSites'),
                   sfm.agb.info.df.fun(jorn.canopy.agb.lm, 'CanopyArea', '2D', 'JORN'),
                   sfm.agb.info.df.fun(octc.canopy.agb.lm, 'CanopyArea', '2D', 'OCTC'),
                   sfm.agb.info.df.fun(nnss.canopy.agb.lm, 'CanopyArea', '2D', 'NNSS'),
                   sfm.agb.info.df.fun(allsites.canopy.agb.lm, 'CanopyArea', '2D', 'AllSites'),
                   sfm.agb.info.df.fun(jorn.canopy.x.heightmax.agb.lm, 'CanopyAreaxHeightMax', '3D', 'JORN'),
                   sfm.agb.info.df.fun(octc.canopy.x.heightmax.agb.lm, 'CanopyAreaxHeightMax', '3D', 'OCTC'),
                   sfm.agb.info.df.fun(nnss.canopy.x.heightmax.agb.lm, 'CanopyAreaxHeightMax', '3D', 'NNSS'),
                   sfm.agb.info.df.fun(allsites.canopy.x.heightmax.agb.lm, 'CanopyAreaxHeightMax', '3D', 'AllSites')
                   )


# Factor character variables
sfm.agb.df$ShrubName = factor(sfm.agb.df$ShrubName, levels = c('Honey mesquite','Big sagebrush','Creosote bush','All'))
sfm.agb.df$Species = factor(sfm.agb.df$Species, levels = c('Presopis glandulosa','Artemisia tridentata','Larrea tridentata','All'))
sfm.agb.df$Site = factor(sfm.agb.df$Site, levels = c('JORN','NNSS','OCTC','AllSites'))
sfm.agb.df$Dim = factor(sfm.agb.df$Dim, levels = c('1D','2D','3D'))
sfm.agb.df$SfM_Var = factor(sfm.agb.df$SfM_Var, levels = c('HeightMax',
                                                           'HeightMean',
                                                           'HeightSTD',
                                                           'CanopyArea',
                                                           'VoxVol',
                                                           'HullVol',
                                                           'CanopyAreaxHeightMax'))

# Bar chart
stats.boxplot = ggplot(data = sfm.agb.df, aes(y = R2, x = SfM_Var, fill = ShrubName)) +
  geom_bar(stat = 'identity', position = position_dodge()) +
  scale_fill_manual(values = c('#F8766D','#00BA38','#619CFF','gray28')) +
  geom_text(aes(label = Sig), position = position_dodge(0.9), size = 8) +
  ylab(bquote('Linear fit (' ~ R^2 ~ ') with harvested AGB')) +
  xlab('SfM structural metrics') +
  theme_bw() +
  facet_grid(.~Dim, scales = 'free_x', space = 'free_x') +
  theme(axis.title.y = element_text(size = 14),
        axis.title.x = element_text(size = 14, margin = margin(t = 7)),
        axis.text = element_text(size = 12),
        strip.background = element_rect(colour = 'white', fill = 'white'),
        strip.text = element_text(size = 17, face = 'bold'),
        legend.title = element_blank(),
        legend.text = element_text(size = 12)) 

# Table
sfm.agb.table.df = sfm.agb.df[,c(1,3,9)]
sfm.agb.table.df = reshape(sfm.agb.table.df, idvar = 'ShrubName', timevar = 'SfM_Var', direction = 'wide')
colnames(sfm.agb.table.df) = c('ShrubName',
                               'VoxVol',
                               'HullVol',
                               'HeightMean',
                               'HeightMax', 
                               'HeightSTD', 
                               'CanopyArea', 
                               'CanopyAreaxHeightMax')

sfm.agb.table.df = sfm.agb.table.df[,c('ShrubName',
                                       'HeightMax',
                                       'HeightMean',
                                       'HeightSTD',
                                       'CanopyArea',
                                       'VoxVol',
                                       'HullVol',
                                       'CanopyAreaxHeightMax')]


sfm.agb.table = ggtexttable(sfm.agb.table.df, 
                            rows = NULL, 
                            theme = ttheme('blank', base_size = 14)) %>%
  tab_add_hline(at.row = 1, row.side = 'bottom', linewidth = 2)

# Combine bar chart and table on same figure
sfm.r2.fig = grid.arrange(sfm.agb.table,
                          stats.boxplot,
                          nrow = 2, heights = c(1,3))

ggsave(paste(figs.fp, 'AGB_SfM_R2_AllMetrics_AllSites_with_Table.png', sep = '/'),
       sfm.r2.fig,
       width = 13, height = 6, units = 'in')

# Save bar chart as its own figure
ggsave(paste(figs.fp, 'AGB_SfM_R2_AllMetrics_AllSites.png', sep = '/'),
       stats.boxplot,
       width = 13, height = 5, units = 'in')


# --------------------------------------------------------------------------------------------------------

# Create second version of table (w/ p and RMSE values) for supplementary section

sfm.agb.table.df.v2 =  sfm.agb.df[,c(2,1,3,5,6,7,8,10,9)]
colnames(sfm.agb.table.df.v2)[1] = 'Dimension'
colnames(sfm.agb.table.df.v2)[2] = 'Metric'
sfm.agb.table.df.v2 = sfm.agb.table.df.v2[order(sfm.agb.table.df.v2$Dimension),]

sfm.agb.metric.stats.table = flextable(sfm.agb.table.df.v2) %>%
  merge_v(j = c('Dimension','Metric')) %>%
  merge_h() %>%
  theme_vanilla() %>%
  autofit(part = 'all') %>%
  align(align = 'center', part = 'all')%>% 
  merge_h(part = 'header') %>%
  merge_v(part = 'header') %>%
  compose(part = 'header', j = 3, value = as_paragraph('R',as_sup('2'))) %>%
  compose(part = 'header', j = 5, value = as_paragraph('RMSE [g]')) %>%
  compose(part = 'header', j = 6, value = as_paragraph('MAPE [%]')) %>%
  compose(part = 'header', j = 8, value = as_paragraph('Shrub Species')) %>%
  compose(part = 'header', j = 9, value = as_paragraph('Common Name')) %>%
  width(j = 5, width = 0.85) %>%
  width(j = 6, width = 0.9) %>%
  bg(bg = 'white', part = 'all')
  
save_as_image(sfm.agb.metric.stats.table,
              path = paste(figs.fp, 'SfM_AGB_Metrics_Stats_Full.png', sep = '/'))

# --------------------------------------------------------------------------------------------------------

# ------- Compare model coefficients for models fit to site data

# Voxel volume
jorn.voxvol.agb.coeffs = jorn.voxvol.agb.lm$coefficients
nnss.voxvol.agb.coeffs = nnss.voxvol.agb.lm$coefficients
octc.voxvol.agb.coeffs = octc.voxvol.agb.lm$coefficients
allsites.voxvol.agb.coeffs = allsites.voxvol.agb.lm$coefficients

# 3D convex hull volume
jorn.hullvol.agb.coeffs = jorn.hullvol.agb.lm$coefficients
nnss.hullvol.agb.coeffs = nnss.hullvol.agb.lm$coefficients
octc.hullvol.agb.coeffs = octc.hullvol.agb.lm$coefficients
allsites.hullvol.agb.coeffs = allsites.hullvol.agb.lm$coefficients

# Canopy area * height max (coarse cylinder)
jorn.canopy.x.heightmax.agb.coeffs = jorn.canopy.x.heightmax.agb.lm$coefficients
nnss.canopy.x.heightmax.agb.coeffs = nnss.canopy.x.heightmax.agb.lm$coefficients
octc.canopy.x.heightmax.agb.coeffs = octc.canopy.x.heightmax.agb.lm$coefficients
allsites.canopy.x.heightmax.agb.coeffs = allsites.canopy.x.heightmax.agb.lm$coefficients

# Canopy area + height mean (MLR)
jorn.canopy.heightmean.agb.mlr = lm(jorn.veg$AGB_g ~ jorn.veg$CanopyArea_cm2 + jorn.veg$HeightMean_m)
jorn.canopy.heightmean.agb.mlr.coeffs = jorn.canopy.heightmean.agb.mlr$coefficients
nnss.canopy.heightmean.agb.mlr = lm(nnss.veg$AGB_g ~ nnss.veg$CanopyArea_cm2 + nnss.veg$HeightMean_m)
nnss.canopy.heightmean.agb.mlr.coeffs = nnss.canopy.heightmean.agb.mlr$coefficients
octc.canopy.heightmean.agb.mlr = lm(octc.veg$AGB_g ~ octc.veg$CanopyArea_cm2 + octc.veg$HeightMean_m)
octc.canopy.heightmean.agb.mlr.coeffs = octc.canopy.heightmean.agb.mlr$coefficients
allsites.canopy.heightmean.agb.mlr.coeffs = allsites.canopy.heightmean.agb.mlr$coefficients


# -------------------------------------------------------- Measured vs. Estimated AGB

# ------------- Create models for estimated AGB

# Voxel volume as predictor of AGB
allsites.voxvol.agb.est = allsites.voxvol.agb.lm$coefficients[1] + (allsites.voxvol.agb.lm$coefficients[2] * allsites.veg$VoxVol_cm3)
allsites.voxvol.agb.est.rmse = rmse.fun(allsites.veg$AGB_g, allsites.voxvol.agb.est)
allsites.voxvol.agb.est.mape = mape.fun(allsites.veg$AGB_g, allsites.voxvol.agb.est)
allsites.voxvol.agb.est.mbe = mbe.fun(allsites.veg$AGB_g, allsites.voxvol.agb.est)
allsites.voxvol.agb.est.p = summary(lm(allsites.voxvol.agb.lm$model[,1] ~ unname(allsites.voxvol.agb.lm$fitted.values)))$coefficients[,4][2]
allsites.voxvol.agb.est.rse = summary(allsites.voxvol.agb.lm)$sigma

# Hull volume as predictor of AGB
allsites.hullvol.agb.est = allsites.hullvol.agb.lm$coefficients[1] + (allsites.hullvol.agb.lm$coefficients[2] * allsites.veg$HullVol_m3)
allsites.hullvol.agb.est.rmse = rmse.fun(allsites.veg$AGB_g, allsites.hullvol.agb.est)
allsites.hullvol.agb.est.mape = mape.fun(allsites.veg$AGB_g, allsites.hullvol.agb.est)
allsites.hullvol.agb.est.mbe = mbe.fun(allsites.veg$AGB_g, allsites.hullvol.agb.est)
allsites.hullvol.agb.est.p = summary(lm(allsites.hullvol.agb.lm$model[,1] ~ unname(allsites.hullvol.agb.lm$fitted.values)))$coefficients[,4][2]
allsites.hullvol.agb.est.rse = summary(allsites.hullvol.agb.lm)$sigma

# CanopyArea x HeightMax as predictor of AGB
allsites.canopy.x.heightmax.agb.est = allsites.canopy.x.heightmax.agb.lm$coefficients[1] + (allsites.canopy.x.heightmax.agb.lm$coefficients[2] * allsites.canopy.x.heightmax)
allsites.canopy.x.heightmax.agb.est.rmse = rmse.fun(allsites.veg$AGB_g, allsites.canopy.x.heightmax.agb.est)
allsites.canopy.x.heightmax.agb.est.mape = mape.fun(allsites.veg$AGB_g, allsites.canopy.x.heightmax.agb.est)
allsites.canopy.x.heightmax.agb.est.mbe = mbe.fun(allsites.veg$AGB_g, allsites.canopy.x.heightmax.agb.est)
allsites.canopy.x.heightmax.agb.est.p = summary(lm(allsites.canopy.x.heightmax.agb.lm$model[,1] ~ unname(allsites.canopy.x.heightmax.agb.lm$fitted.values)))$coefficients[,4][2]
allsites.canopy.x.heightmax.agb.est.rse = summary(allsites.canopy.x.heightmax.agb.lm)$sigma

# CanopyArea + HeightMean MLR as predictor of AGB (based on AICc MLR model ranking)
allsites.canopy.heightmean.mlr.agb.est = allsites.canopy.heightmean.agb.mlr$coefficients[1] + (allsites.canopy.heightmean.agb.mlr$coefficients[2] * allsites.veg$CanopyArea_cm2) + (allsites.canopy.heightmean.agb.mlr$coefficients[3] * allsites.veg$HeightMean_m)
allsites.canopy.heightmean.mlr.agb.est.rmse = rmse.fun(allsites.veg$AGB_g, allsites.canopy.heightmean.mlr.agb.est)
allsites.canopy.heightmean.mlr.agb.est.mape = mape.fun(allsites.veg$AGB_g, allsites.canopy.heightmean.mlr.agb.est)
allsites.canopy.heightmean.mlr.agb.est.mbe = mbe.fun(allsites.veg$AGB_g, allsites.canopy.heightmean.mlr.agb.est)
allsites.canopy.heightmean.mlr.agb.est.p = summary(lm(allsites.canopy.heightmean.agb.mlr$model[,1] ~ unname(allsites.canopy.heightmean.agb.mlr$fitted.values)))$coefficients[,4][2]
allsites.canopy.heightmean.mlr.agb.est.rse = summary(allsites.canopy.heightmean.agb.mlr)$sigma

# Combine RMSE, MBE, and MAPE values for each model into single data frame
eval.metrics.df = data.frame('Model' = c('Voxel Volume', 'Hull Volume', 'Coarse Volume 01 (CanopyArea x HeightMax)','Coarse Volume 02 (CanopyArea + HeightMean MLR)'),
                             'MAPE' = paste('MAPE =', round(c(allsites.voxvol.agb.est.mape, allsites.hullvol.agb.est.mape, allsites.canopy.x.heightmax.agb.est.mape, allsites.canopy.heightmean.mlr.agb.est.mape), 2), '[ % ]'),
                             'MBE' = round(c(allsites.voxvol.agb.est.mbe, allsites.hullvol.agb.est.mbe, allsites.canopy.x.heightmax.agb.est.mbe, allsites.canopy.heightmean.mlr.agb.est.mbe), 2),
                             'RMSE' = paste('RMSE =', round(c(allsites.voxvol.agb.est.rmse, allsites.hullvol.agb.est.rmse, allsites.canopy.x.heightmax.agb.est.rmse, allsites.canopy.heightmean.mlr.agb.est.rmse), 2), '[ g ]'),
                             'RSE' = paste('RSE = ', round(c(allsites.voxvol.agb.est.rse, allsites.hullvol.agb.est.rse, allsites.canopy.x.heightmax.agb.est.rse, allsites.canopy.heightmean.mlr.agb.est.rse),2)),
                             'p' = 'p < 0.001') # p values for all linear comparisons between actual and estimated AGB are < 0.001

eval.metrics.df$Model = factor(eval.metrics.df$Model, levels = unique(eval.metrics.df$Model))


# Create AGB(actual) vs. AGB(estimated) scatterplots
allsites.veg$AGB_Est01 = allsites.voxvol.agb.est
allsites.veg$AGB_Est02 = allsites.hullvol.agb.est
allsites.veg$AGB_Est03 = allsites.canopy.x.heightmax.agb.est
allsites.veg$AGB_Est04 = allsites.canopy.heightmean.mlr.agb.est

agb.df = rbind(data.frame('Site' = allsites.veg$Site,
                          'ShrubName' = allsites.veg$ShrubName,
                          'Plot' = allsites.veg$Plot,
                          'Treatment' = allsites.veg$Treatment,
                          'Actual_AGB' = allsites.veg$AGB_g,
                          'Estimated_AGB' = allsites.veg$AGB_Est01,
                          'Model' = 'Voxel Volume'),
               data.frame('Site' = allsites.veg$Site,
                          'ShrubName' = allsites.veg$ShrubName,
                          'Plot' = allsites.veg$Plot,
                          'Treatment' = allsites.veg$Treatment,
                          'Actual_AGB' = allsites.veg$AGB_g,
                          'Estimated_AGB' = allsites.veg$AGB_Est02,
                          'Model' = 'Hull Volume'),
               data.frame('Site' = allsites.veg$Site,
                          'ShrubName' = allsites.veg$ShrubName,
                          'Plot' = allsites.veg$Plot,
                          'Treatment' = allsites.veg$Treatment,
                          'Actual_AGB' = allsites.veg$AGB_g,
                          'Estimated_AGB' = allsites.veg$AGB_Est03,
                          'Model' = 'Coarse Volume 01 (CanopyArea x HeightMax)'),
               data.frame('Site' = allsites.veg$Site,
                          'ShrubName' = allsites.veg$ShrubName,
                          'Plot' = allsites.veg$Plot,
                          'Treatment' = allsites.veg$Treatment,
                          'Actual_AGB' = allsites.veg$AGB_g,
                          'Estimated_AGB' = allsites.veg$AGB_Est04,
                          'Model' = 'Coarse Volume 02 (CanopyArea + HeightMean MLR)'))

agb.df$Model = factor(agb.df$Model, levels = unique(agb.df$Model))


# Estimated vs. Actual AGB scatterplots
anno.text = data.frame(Model = unique(agb.df$Model),
                       label = c('a)','b)','c)','d)'))

agb.sp = ggplot(data = agb.df, aes(x = Actual_AGB, y = Estimated_AGB, color = ShrubName)) +
  geom_point(size = 3) +
  scale_x_continuous(limits = c(0,5100)) +
  scale_y_continuous(limits = c(0,5100)) +
  geom_smooth(data = agb.df,
              inherit.aes = FALSE, 
              color = 'black', linewidth = 1.5, linetype = 'dashed',
              aes(x = Actual_AGB, y = Estimated_AGB), 
              method = 'lm', fullrange = TRUE, se = FALSE) +
  geom_abline(slope = 1, intercept = 1, size = 1, linetype = 2, color = 'grey') +
  stat_poly_eq(data = agb.df, aes(x = Actual_AGB, y = Estimated_AGB),
               inherit.aes = FALSE,
               size = 5) +
  geom_text(data = eval.metrics.df,
            inherit.aes = FALSE,
            mapping = aes(x = 0, y = 4440, label = RMSE), 
            hjust = 'left', size = 5) +
  geom_text(data = eval.metrics.df,
            inherit.aes = FALSE,
            mapping = aes(x = 0, y = 4000, label = MAPE), 
            hjust = 'left', size = 5) +
  geom_text(data = eval.metrics.df,
            inherit.aes = FALSE,
            mapping = aes(x = 0, y = 3600, label = p), 
            hjust = 'left', size = 5) +
  geom_text(x = 5000, y = 5000, data = anno.text, aes(label = label), inherit.aes = FALSE, size = 8) +
  theme_bw() +
  labs(x = expression(AGB[Actual]~'[ g ]'),
       y = expression(AGB[Estimated]~'[ g ]')) +
  facet_wrap(~Model) +
  theme(strip.text = element_text(size = 13, face = 'bold'),
        axis.title = element_text(size = 15),
        axis.text = element_text(size = 11),
        legend.title = element_text(size = 12, face = 'bold') , 
        legend.text = element_text(size = 11),
        legend.position = c(0.4,0.6))

ggsave(filename = 'AGBest_vs_AGBact.png',
       plot = agb.sp,
       path = figs.fp,
       width = 10, height = 10, units = 'in')


# --------------------------------------------- Control vs. disturbance AGB

# Estimated AGB
agb.df.2 = agb.df[,c(1,2,3,4,6,7)]
colnames(agb.df.2) = c('Site','ShrubName','Plot','Treatment','AGB','Model')

# Actual AGB
agb.df.3 = agb.df[,c(1,2,3,4,5)]
colnames(agb.df.3) = c('Site','ShrubName','Plot','Treatment','AGB')
agb.df.3$Model = 'Actual'

agb.df.mod = rbind(agb.df.2, agb.df.3)
agb.df.mod$Model = factor(agb.df.mod$Model, levels = c('Actual',
                                                       'Voxel Volume',
                                                       'Hull Volume',
                                                       'Coarse Volume 01 (CanopyArea x HeightMax)',
                                                       'Coarse Volume 02 (CanopyArea + HeightMean MLR)'))

agb.df.mod = agb.df.mod[agb.df.mod$Model %in% c('Actual','Coarse Volume 02 (CanopyArea + HeightMean MLR)'),]
levels(agb.df.mod$Model)[levels(agb.df.mod$Model) == 'Coarse Volume 02 (CanopyArea + HeightMean MLR)'] = 'Estimated'



# Box/whisker plot
control.vs.dist.boxplot = ggplot(data = agb.df.mod,
                                 aes(x = Treatment, y = AGB, color = Model)) +
  scale_color_manual(values = c('Actual' = 'red',
                                'Estimated' = 'goldenrod3')) +
  ylab('AGB [ g ]') +
  xlab('') +
  geom_boxplot(lwd = 1) +
  theme_bw() +
  facet_wrap(.~Site,
             labeller = as_labeller(c(JORN = 'JORN (Honey mesquite)',
                                      NNSS = 'NNSS (Creosote bush)',
                                      OCTC = 'OCTC (Big sagebrush)'))) +
  theme(strip.text = element_text(size = 13, face = 'bold'),
        axis.text.x = element_text(size = 13),
        axis.title.y = element_text(size = 13),
        legend.title = element_blank(),
        legend.position = 'none')


agb.df.plotmeans = aggregate(AGB ~ Plot + Site + Treatment + Model, agb.df.mod, mean)
agb.df.sitetots = aggregate(AGB ~ Site + Treatment + Model, agb.df.plotmeans, sum)
# agb.df.sitetots$Model = factor(agb.df.sitetots$Model, levels = c('Actual',
#                                                                  'Voxel Volume',
#                                                                  'Hull Volume',
#                                                                  'Coarse Volume 01 (CanopyArea x HeightMax)',
#                                                                  'Coarse Volume 02 (CanopyArea + HeightMean MLR)'))

agb.df.sitetots$Model = factor(agb.df.sitetots$Model, levels = c('Actual','Estimated'))

control.vs.dist.agbtot.plot = ggplot(data = agb.df.sitetots,
                                     aes(x = Treatment, y = AGB, fill = Model)) +
  geom_bar(stat = 'identity', position = 'dodge') +
  scale_fill_manual(values = c('Actual' = 'red',
                               'Estimated' = 'goldenrod3')) +
  ylab('Total AGB [ g ]') +
  xlab('') +
  theme_bw() +
  facet_wrap(.~Site) +
  theme(strip.text = element_blank(),
        strip.background = element_blank(),
        axis.text.x = element_text(size = 13),
        axis.title.y = element_text(size = 13),
        legend.title = element_blank(),
        legend.position = 'bottom',
        legend.text = element_text(size = 16))

control.vs.dist.plots.combo = grid.arrange(arrangeGrob(arrangeGrob(control.vs.dist.boxplot, 
                                                                   left = textGrob('a)',
                                                                   gp = gpar(fontsize = 17),
                                                                   x = unit(1,'npc'), 
                                                                   y = unit(0.95,'npc'))),
                                                       arrangeGrob(control.vs.dist.agbtot.plot, 
                                                                   left = textGrob('b)', 
                                                                   gp = gpar(fontsize = 17),
                                                                   x = unit(1,'npc'), 
                                                                   y = unit(0.95,'npc'))),
                                                       nrow = 2))

ggsave(filename = 'Control_vs_Disturbance_AGB.png',
       plot = control.vs.dist.plots.combo,
       path = figs.fp,
       width = 10, height = 7, units = 'in')

agb.df.act.vs.est = agb.df.sitetots[agb.df.sitetots$Model %in% c('Actual','Estimated'),]
agb.df.act.vs.est.c = agb.df.act.vs.est[agb.df.act.vs.est$Treatment == 'Control',]
agb.df.act.vs.est.d = agb.df.act.vs.est[agb.df.act.vs.est$Treatment == 'Disturbance',]

# AGB loss (delta) for actual AGB 
agb.act.delta = as.data.frame(matrix(nrow = 3, ncol = 6))
colnames(agb.act.delta) = c('Site','CONTR AGB [g]','DIST AGB [g]','DIST-CONTR AGB (delta) [g]','%AGB Lost','gC Lost')
agb.act.delta$Site = c('JORN','NNSS','OCTC')
agb.act.delta[1,2] = agb.df.act.vs.est.c[1,4]
agb.act.delta[1,3] = agb.df.act.vs.est.d[1,4]
agb.act.delta[2,2] = agb.df.act.vs.est.c[2,4]
agb.act.delta[2,3] = agb.df.act.vs.est.d[2,4]
agb.act.delta[3,2] = agb.df.act.vs.est.c[3,4]
agb.act.delta[3,3] = agb.df.act.vs.est.d[3,4]

agb.act.delta[,4] = agb.act.delta[,3] - agb.act.delta[,2]
agb.act.delta[,5] = round(((abs(agb.act.delta[,4]) / agb.act.delta[,2]) * 100),2)
agb.act.delta[,6] = round((abs(agb.act.delta[,4]) * 0.5),2)

# AGB loss (delta) for estimated AGB (model: Coarse Volume 02)
agb.est.delta = as.data.frame(matrix(nrow = 3, ncol = 6))
colnames(agb.est.delta) = c('Site','CONTR AGB [g]','DIST AGB [g]','DIST-CONTR AGB (delta) (delta) [g]','%AGB Lost','gC Lost')
agb.est.delta$Site = c('JORN','NNSS','OCTC')
agb.est.delta[1,2] = agb.df.act.vs.est.c[4,4]
agb.est.delta[1,3] = agb.df.act.vs.est.d[4,4]
agb.est.delta[2,2] = agb.df.act.vs.est.c[5,4]
agb.est.delta[2,3] = agb.df.act.vs.est.d[5,4]
agb.est.delta[3,2] = agb.df.act.vs.est.c[6,4]
agb.est.delta[3,3] = agb.df.act.vs.est.d[6,4]

agb.est.delta[,4] = agb.est.delta[,3] - agb.est.delta[,2]
agb.est.delta[,5] = round(((abs(agb.est.delta[,4]) / agb.est.delta[,2]) * 100),2)
agb.est.delta[,6] = round((abs(agb.est.delta[,4]) * 0.5),2)

agb.act.delta.table = flextable(agb.act.delta) %>%
  theme_apa() %>%
  align_text_col(align = 'center') %>%
  align_nottext_col(align = 'center') %>%
  set_table_properties(layout = 'autofit') %>%
  add_header_lines('Actual AGB') %>%
  bold(bold = TRUE, part = 'header') %>%
  hline_top(border = fp_border_default(width = 0), part = 'header') %>%
  bg(bg = 'white', part = 'all')

save_as_image(agb.act.delta.table,
              path = paste(figs.fp, 'CONTR_vs_DIST_AGB_Loss_Actual.png', sep = '/'))

agb.est.delta.table = flextable(agb.est.delta) %>%
  theme_apa() %>%
  align_text_col(align = 'center') %>%
  align_nottext_col(align = 'center') %>%
  set_table_properties(layout = 'autofit') %>%
  add_header_lines('Estimated AGB [ g ] (model: Coarse Volume 02)') %>%
  bold(bold = TRUE, part = 'header') %>%
  hline_top(border = fp_border_default(width = 0), part = 'header') %>%
  bg(bg = 'white', part = 'all')

save_as_image(agb.est.delta.table,
              path = paste(figs.fp, 'CONTR_vs_DIST_AGB_Loss_Estimated.png', sep = '/'))


# ------------ Combine AGB delta tables and plot single flextable
colnames(agb.act.delta)[2:6] = paste(colnames(agb.act.delta)[2:6],'Actual', sep = '.')
colnames(agb.est.delta)[2:6] = paste(colnames(agb.est.delta)[2:6],'Estimated', sep = '.')

agb.delta = cbind(agb.act.delta, agb.est.delta)
agb.delta$Species = c('Honey mesquite','Creosote bush','Big sagebrush')
agb.delta = agb.delta[,c(1,13,2,8,3,9,4,10,5,11,6,12)]

# Compute means across all species
agb.delta.means = cbind('Site' = 'mean',
                        'Species' = 'mean',
                        as.data.frame(t(colMeans(agb.delta[,3:12]))))

# Combine with agb.delta data frame
agb.delta = rbind(agb.delta, agb.delta.means)

# Create table and export as png
agb.delta.table = flextable(agb.delta) %>%
  # --- Merge headers/columns
  colformat_double(digits = 2) %>%
  ftExtra::split_header(opts = 'span-top', fixed = FALSE) %>%
  merge_at(i = 1:2, j = 1, part = 'header') %>%
  merge_at(i = 1:2, j = 2, part = 'header') %>%
  merge_at(i = 1, j = 3:4, part = 'header') %>%
  merge_at(i = 1, j = 5:6, part = 'header') %>%
  merge_at(i = 1, j = 7:8, part = 'header') %>%
  merge_at(i = 1, j = 9:10, part = 'header') %>%
  merge_at(i = 1, j = 11:12, part = 'header') %>%
  merge_at(i = 4, j = 1:2, part = 'body') %>%
  # --- Align text
  align_text_col(align = 'center', header = TRUE) %>%
  align_nottext_col(align = 'center', header = TRUE) %>%
  # --- Set table theme and plot lines/borders
  theme_apa() %>%
  hline(i = 3, part = 'body',
        border = fp_border_default(color = 'white', width = 1.5)) %>%
  hline(i = 3, part = 'body',
        border = fp_border_default(color = 'black', width = 1.5)) %>%
  border_inner_h(border = fp_border_default(color = 'black', width = 1.5), part = 'header') %>%
  border_outer(part = 'body', border = fp_border_default(color = 'black', width = 1.5)) %>%
  border_outer(part = 'all', border = fp_border_default(color = 'white', width = 1.5)) %>%
  fix_border_issues() %>%
  # --- Set text colors and fonts
  color(i = 1:4,
        j = c(3,5,7,9,11),
        color = 'red') %>%
  color(i = 1:4,
        j = c(4,6,8,10,12),
        color = 'goldenrod3') %>%
  #bold(part = 'all') %>%
  #bold(j = 1:2, part = 'body') %>%
  bold(part = 'header') %>%
  bold(j = 3:12, i = 1:4, part = 'body') %>%
  bold(j = 1, i = 4, part = 'body') %>%
  fontsize(i = 1, size = 50, part = 'header') %>%
  fontsize(i = 2, size = 47, part = 'header') %>%
  fontsize(i = 1:4, j = 1:2, size = 50, part = 'body') %>%
  fontsize(i = 1:3, j = 3:12, size = 47, part = 'body') %>%
  fontsize(i = 4, j = 3:12, size = 50, part = 'body') %>%
  bg(part = 'all', bg = 'white') %>%
  # Adjust column/row widths/heights and set table dimensions/layout
  width(j = 1, width = 1.75) %>%
  width(j = 2, width = 3) %>%
  #width(j = 3:12, width = 2, unit = 'in') %>%
  height(i = 1:3, height = 0.4, part = 'body', unit = 'in') %>%
  height(i = 4, height = 0.25, part = 'body', unit = 'in') %>%
  line_spacing(i = 1:3, space = 1, part = 'body') %>%
  line_spacing(i = 1, space = 1, part = 'header') %>%
  set_table_properties(layout = 'fixed', align = 'center')

agb.delta.table.grob = gen_grob(agb.delta.table)

ggsave(filename = paste(figs.fp, 'CONTR_vs_DIST_AGB_Loss.png', sep = '/'),
       plot = agb.delta.table.grob,
       width = 12, height = 4)


