sfm.quant.fun = function(fp) {
  
  # Load libraries
  library(stringr)
  library(raster)
  library(terra)
  library(sf)
  library(lidR)
  library(ggplot2)
  library(ggpubr)
  library(rgl)
  library(geometry)
  
  # Read data
  print('READING FOCAL SHRUB LAS FILE')
  fs.las = readLAS(list.files(fp, pattern = 'FocalShrub.las', full.name = TRUE, recursive = FALSE))
  
  # Get plot information from plot naming convention
  get.plot.info = function() {
    plot.info = unlist(strsplit(plot.name, split = '_'))
    plot.info.df = data.frame(Project = plot.info[1],
                              Site = plot.info[2],
                              PlotID = plot.info[3])
    
    if (length(plot.info) == 4) {
      plot.info.df$Treatment = plot.info[4]
    }
    
    if (length(plot.info) == 5) {
      plot.info.df$Treatment = paste(plot.info[4],plot.info[5],sep = '+')
    }
    
    if (length(plot.info) == 6) {
      plot.info.df$Treatment = plot.info[4]
      plot.info.df$Harvest = 'Y'
      plot.info.df$ImageSet = plot.info[6]
    } else {
      plot.info.df$Harvest = 'N'
      plot.info.df$ImageSet = NA }
    
    return(plot.info.df)
  }
  
  plot.info = get.plot.info()
  
  # Create function to plot transect of classified points (ground vs. not ground)
  plot_crossection = function(las) {
    
    # Get information for figure title
    if (plot.info$Site == 'ID'){site = 'OCTC'}
    if (plot.info$Site == 'NM'){site = 'JORN'}
    if (plot.info$Site == 'NV'){site = 'NNSS'}
    
    if (plot.info$Treatment == 'C'){treatment = 'Control'}
    if (plot.info$Treatment == 'DR'){treatment = 'Drought'}
    if (plot.info$Treatment == 'DIST'){treatment = 'Disturbance'}
    if (plot.info$Treatment == 'DR+DIST'){treatment = 'Drought+Disturbance'}
    
    # Get A and B points of cross section
    p1 = c(min(las@data$X), mean(las@data$Y)) # Transect point #1
    p2 = c(max(las@data$X), mean(las@data$Y)) # Transect point #2
    
    # Mask classified points to the area of the cross section
    data_clip = clip_transect(las, p1, p2, 0.1) # 0.1 = 10 cm cross section
    
    # Generate plot
    p = ggplot(data_clip@data, aes(X, Z, color = factor(Classification))) + 
      geom_point(size = 0.5) + 
      theme_bw() +
      scale_color_manual(values = c('0' = 'forestgreen', '2' = 'brown'),
                         labels = c('Not ground', 'Ground')) +
      labs(#title = 'OCTC | Plot #205 (Control)',
           title = paste0(site, ' | Plot #', plot.info$PlotID, ' (',treatment,')'),
           subtitle = paste('Cloth Simulation Filter (CSF) | ClassThreshold =', class.threshold, 'm (z) | ClothResolution =', cloth.resolution, 'm (x)'),
           color = 'Classification') +
      theme(axis.title.x = element_blank(),
            axis.title.y = element_blank(),
            axis.ticks.x = element_blank(),
            axis.ticks.y = element_blank(),
            axis.text.x = element_blank(),
            axis.text.y = element_text(size = 13),
            legend.position = c(0.1,0.9),
            legend.title = element_text(face = 'bold'),
            legend.background = element_blank(),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank()) +
      guides(color = guide_legend(override.aes = list(size = 5)))
    
    return(p)
  }
  
  
  # Classify points (ground vs. not ground) using a Cloth Simulation Filter (CSF)
  # Set CSF class threshold, resolution, and rigidity
  if(plot.info$Site == 'NV') {
    class.threshold = 0.06 # NNSS (creosote)
  } else {
    class.threshsold = 0.03 # JORN and OCTC (mesquite and sagebrush)
  }
  cloth.resolution = 0.08
  cloth.rigidity = 3
  
  print('CLASSIFYING POINTS INTO GROUND VS. NOT GROUND')
  fs.classified = classify_ground(fs.las, algorithm = csf(sloop_smooth = FALSE,
                                                          class_threshold = class.threshold,
                                                          cloth_resolution = cloth.resolution,
                                                          rigidness = cloth.rigidity,
                                                          iterations = 1000))
  
  # Plot classification cross section and write as .png
  print('PLOTTING FIGURE SHOWING CROSS SECTION OF CLASSIFIED POINTS')
  # Plot transect of classified points
  fs.classified.plot = plot_crossection(fs.classified)
  ggsave(paste(fp, paste0(plot.name,'_Classified_Cross.png'), sep = '/'),
         fs.classified.plot, width = 7, height = 5, units = 'in')
  #dev.off()
  
  # Normalize vegetation height by subtracting the ground terrain surface from the voxelized point cloud
  # veg.norm = fs.classified - dtm
  # veg.norm = normalize_height(fs.classified, dtm, copy = TRUE)
  print('NORMALIZING VEGETATION HEIGHT VALUES')
  veg.norm = normalize_height(fs.classified, knnidw())
  
  print('PLOTTING FIGURE SHOWING CROSS SECTION OF NORMALIZED GROUND & VEGETATION POINTS')
  norm.plot = plot_crossection(veg.norm)
  ggsave(paste(fp, paste0(plot.name,'_Normalized_Cross.png'), sep = '/'),
         norm.plot, width = 7, height = 5, units = 'in')
  #dev.off()
  
  # Filter out ground points identified using CSF
  ground.points = filter_poi(veg.norm, Classification == 2)
  
  # Convert ground points to bare ground terrain (raster) at 1x1 mm spatial resolution
  print('CONVERTING GROUND POINTS TO DTM')
  dtm = rasterize_terrain(ground.points, res = 0.001, tin())
  
  # From the normalized points, remove those classified as ground and any with a height below 2 cm
  # All that should remain are points corresponding to aboveground vegetation
  veg.norm = filter_poi(veg.norm, Classification != 2 & Z > 0.02)
  print('PLOTTING FIGURE SHOWING CROSS SECTION OF NORMALIZED VEGETATION POINTS ONLY')
  veg.norm.plot = plot_crossection(veg.norm)
  ggsave(paste(fp, paste0(plot.name,'_Normalized_Veg_Cross.png'), sep = '/'),
         veg.norm.plot, width = 7, height = 5, units = 'in')
  #dev.off()
  
  # Convert clasified point cloud to 3D voxels at 1x1x1 mm cubic spatial resolution
  vox.res = 0.001 # 1mm^3
  veg.norm.vox = voxelize_points(veg.norm, vox.res)
  
  # Get number of points per 1mm^2 pixel
  pixel.metrics = raster(pixel_metrics(veg.norm, func = ~length(Z), res = 0.001))
  
  # Convert normalized, filtered vegetation voxels to 2D raster (height map)
  veg.height.map = grid_canopy(las = veg.norm.vox, res = 0.001, algorithm = p2r())
  
  # Compute voxel vegetation volume
  vox.volume.mm3 = npoints(veg.norm.vox) # Vegetation volume in cubic mm
  vox.volume.cm3 = vox.volume.mm3 * 0.001 # Vegetation volume in cubic cm
  vox.volume.m3 = vox.volume.mm3 * 1e-9 # Vegetation volume in cubic m
  
  # Fit 3D convex hull to normalized voxels and compute hull volume
  veg.norm.vox.df = data.frame('x' = veg.norm.vox$X,
                               'y' = veg.norm.vox$Y,
                               'z' = veg.norm.vox$Z)
  
  veg.norm.vox.volume.m3 = convhulln(as.matrix(veg.norm.vox.df), option = 'FA')$vol
  
  # Fit an alpha hull (concave hull that fits tightly around the point cloud) and compute hull volume
  # library(alphashape3d)
  # library(Morpho)
  # veg.norm.alpha.hull = ashape3d(cbind(veg.norm$X,veg.norm$Y,veg.norm$Z), alpha = 0.25, pert = TRUE)
  # veg.norm.alpha.hull.vol = volume_ashape3d(veg.norm.alpha.hull, byComponents = FALSE, indexAlpha = 1)
  # veg.norm.alpha.hull.mesh = as.mesh3d(veg.norm.alpha.hull)
  # mesh2ply(veg.norm.alpha.hull.mesh, filename = paste(fp, paste0(plot.name, '_AlphaHull_025_Mesh'), sep = '/'))
  
  # Compute vegetation canopy area by fitting a 2D convex hull around the outermost pixels of the 2D canopy height map
  canopy.area.fun = function() {
    # Convert veg height map to terra raster
    z = terra::rast(veg.height.map)
    # Convert terra raster pixels, vectorize, and dissolve as individual polygons
    poly = terra::as.polygons(z > -Inf, dissolve = TRUE)
    # Fill interior polygon holes, dissaggregate (orders by size - largest to smallest), and covert to 'Spatial' 
    poly.smooth = as(disagg(aggregate(fillHoles(poly))), 'Spatial')
    # Select main (i.e., largest) polygon representing the canopy parameter
    poly.main = poly.smooth[poly.smooth@plotOrder[1]]
    # Convert to SF object
    poly.main.sf = st_as_sf(poly.main)
    # Fit 2D convex hull around extent of main canopy polygon, convert back to 'Spatial'
    # poly.main.chull = as(st_convex_hull(poly.main.sf$geometry), 'Spatial')
    poly.main.chull = as(st_convex_hull(st_as_sf(poly)$geometry), 'Spatial')
    # Set CRS as NA, create blank raster object, and rasterize the 2D convex hull
    crs(poly.main.chull) = NA
    r = raster(ncols = ncol(veg.height.map), nrows = nrow(veg.height.map),
               crs = NA, ext = extent(veg.height.map))
    chull.ras = rasterize(poly.main.chull, r)
    # Compute total number of mm2 pixels within 2D convex hull
    area.mm2 = sum(!is.na(chull.ras[]))
    return(list(poly.smooth, poly.main, poly.main.chull, area.mm2))
  }
  
  canopy.area = canopy.area.fun()
  
  # Create canopy area variables based on 2D convex hull
  veg.area.mm2 = canopy.area[[4]] # Vegetation area in square mm
  veg.area.cm2 = veg.area.mm2 * 0.01 # Vegetation area in square cm
  veg.area.m2 = veg.area.mm2 * 1e-6 # Vegetation area in square m
  
  # Create data frame with summary height and volume information
  create.summary.table = function() {
    
    if (plot.info$Site == 'ID'){site = 'OCTC'}
    if (plot.info$Site == 'NM'){site = 'JORN'}
    if (plot.info$Site == 'NV'){site = 'NNSS'}
    
    if (plot.info$Treatment == 'C'){treatment = 'Control'}
    if (plot.info$Treatment == 'DR'){treatment = 'Drought'}
    if (plot.info$Treatment == 'DIST'){treatment = 'Disturbance'}
    if (plot.info$Treatment == 'DR+DIST'){treatment = 'Drought+Disturbance'}
    
    df = data.frame(Site = site,
                    Plot = plot.info$PlotID,
                    Treatment = treatment,
                    Harvest = plot.info$Harvest,
                    ImageSet = plot.info$ImageSet,
                    HeightMin_m = min(veg.height.map[], na.rm = TRUE),
                    HeightMax_m = max(veg.height.map[], na.rm = TRUE),
                    HeightMean_m = round(mean(veg.height.map[], na.rm = TRUE),3),
                    HeightSTD_m = round(sd(veg.height.map[], na.rm = TRUE),3),
                    VoxVol_cm3 = round(vox.volume.cm3,0),
                    HullVol_m3 = round(veg.norm.vox.volume.m3,3),
                    CanopyArea_cm2 = round(veg.area.cm2,0))
    return(df)
  }
  
  veg.summary.df = create.summary.table()
  
  # --------------------------------------------- Height map and histogram figures
  plot.height = function() {
    veg.height.spdf = as.data.frame(as(veg.height.map, 'SpatialPixelsDataFrame'))
    colnames(veg.height.spdf) = c('VegHeight','x','y')
    
    # Map
    height.map = ggplot(data = veg.height.spdf, aes(x = x, y = y, fill = VegHeight)) +
      #geom_raster() +
      geom_tile() +
      geom_sf(data = st_as_sf(canopy.area[[3]]), fill = NA, color = 'red', size = 1, inherit.aes = FALSE) +
      scale_x_continuous(expand = c(0,0)) +
      scale_y_continuous(expand = c(0,0)) +
      scale_fill_viridis_c(option = 'turbo', limits = c(0,1.25), direction = 1) +
      theme_test() +
      theme(axis.text = element_blank(),
            axis.title = element_blank(),
            axis.ticks = element_blank(),
            legend.key.width = unit(0.5, 'cm'),
            legend.key.height = unit(2, 'cm'),
            legend.title = element_blank(),
            legend.position = 'left')
    
    
    # Histogram
    height.hist = ggplot(data = veg.height.spdf, aes(x = VegHeight, fill = ..x..)) +
      geom_histogram(binwidth = 0.001) +
      #xlim(c(0,1)) +
      scale_fill_viridis_c(option = 'turbo', limits = c(0,1.25), direction = 1) +
      theme_bw() +
      labs(x = 'Vegetation Height (m)', y = 'Frequency') +
      theme(panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            legend.position = 'none',
            axis.title = element_text(face = 'bold'))
    
    # Info table
    info.table = ggtexttable(veg.summary.df, rows = NULL, theme = ttheme('blank')) %>%
      tab_add_hline(at.row = 1:2, row.side = "top", linewidth = 2)
    
    # Combine into single figure
    p = gridExtra::grid.arrange(info.table,
                                gridExtra::arrangeGrob(height.hist, height.map,
                                                   ncol = 2, widths = c(2.5, 2)),
                                nrow = 2, heights = c(0.5,4.5))
    return(p)
  }
  
  print('PLOTTING FIGURE SHOWING VEGETATION HEIGHT MAP, HISTOGRAM, AND STATS TABLE')
  veg.height.plot = plot.height()
  ggsave(paste(fp, paste0(plot.name,'_Veg_Height.png'), sep = '/'),
         veg.height.plot,
         width = 12, height = 5, units = 'in')
  #dev.off()
  
  
  
  # --------------------------------------------- Write files to disc
  
  # Disable .aux file creation when writing geotiff files
  rgdal::setCPLConfigOption("GDAL_PAM_ENABLED", "FALSE")
  
  # Focal shrub vegetation points LAS
  writeLAS(veg.norm,
           paste(fp, paste0(plot.name, '_FocalShrub_VegOnly.las'), sep = '/'))
  
  # Focal shrub vegetation voxel LAS
  vox.out = veg.norm.vox
  vox.out@header@VLR = list()
  writeLAS(vox.out,
           paste(fp, paste0(plot.name, '_FocalShrub_VegOnly_VOX_1mm.las'), sep = '/'))
  
  # Focal shrub DTM
  raster::writeRaster(raster(dtm),
                      filename = paste(fp, paste0(plot.name, '_DTM.tif'), sep = '/'),
                      format = 'GTiff',
                      overwrite = TRUE)
  
  # Focal shrub height .tif
  raster::writeRaster(veg.height.map,
                      filename = paste(fp, paste0(plot.name, '_VegHeightMap.tif'), sep = '/'),
                      format = 'GTiff',
                      overwrite = TRUE)
  
  # Canopy polygon (main)
  rgdal::writeOGR(as(canopy.area[[3]], 'SpatialPolygonsDataFrame'),
                  layer = '.',
                  paste(fp, paste0(plot.name, '_CanopyPolygon.shp'), sep = '/'),
                  driver = 'ESRI Shapefile',
                  overwrite_layer = TRUE)
  
  # Canopy area (convex hull from main polygon)
  rgdal::writeOGR(as(canopy.area[[3]], 'SpatialPolygonsDataFrame'),
                  layer = '.',
                  paste(fp, paste0(plot.name, '_CanopyArea.shp'), sep = '/'),
                  driver = 'ESRI Shapefile',
                  overwrite_layer = TRUE)
  
  # Vegetation info table .csv
  write.csv(veg.summary.df,
            file = paste(fp, paste0(plot.name, '_VegInfo.csv'), sep = '/'),
            row.names = FALSE)
}