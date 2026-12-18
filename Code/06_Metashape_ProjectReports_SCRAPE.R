library(pdftools)
library(readr)
library(stringr)

setwd('../')
root.fp = getwd()
data.fp = paste(root.fp, 'Data', sep = '/')
docs.fp = paste(root.fp, 'Documents', sep = '/')

jorn.projreport.docs = list.files(paste(docs.fp, 'Metashape_ProjectReports', sep = '/'), pattern = '_NM_', full.names = TRUE, recursive = TRUE)
octc.projreport.docs = list.files(paste(docs.fp, 'Metashape_ProjectReports', sep = '/'), pattern = '_ID_', full.names = TRUE, recursive = TRUE)
nnss.projreport.docs = list.files(paste(docs.fp, 'Metashape_ProjectReports', sep = '/'), pattern = '_NV_', full.names = TRUE, recursive = TRUE) 

# Create function to scrape metadata from project report PDFs for every plot at each site
scrape.project.metadata = function(doc.files, site.name) {
  
  for (i in 1 : length(doc.files)) {
    
    projreport.doc = pdf_text(doc.files[i])
    
    # ---- Get plot ID from project report document name
    plot.id = paste(unlist(str_split(unlist(strsplit(doc.files[i], '/'))[length(unlist(strsplit(doc.files[i], '/')))], '_'))[3:6], collapse = '_')
    
    # ---- Get basic survey data (page 2)
    survey.data = str_split_fixed(read_lines(projreport.doc[2])[21:24], ' {3,}', 4)
    survey.data = data.frame(rbind(survey.data[,1:2], survey.data[,3:4]))
    colnames(survey.data) = c('ParName','ParValue')
    
    # ---- Get scale bar error info (table on page 4)
    scale.bar.error = str_split_fixed(str_trim(read_lines(projreport.doc[4])), ' {3,}', 3)
    
    # For plots with all 6 scale bars present
    if (dim(scale.bar.error)[1] == 16) {
      # Parse data table
      scale.bar.error = scale.bar.error[4:10,] 
      scale.bar.11.12 = str_trim(unlist(str_split(scale.bar.error[6,], '12')))
      scale.bar.error.df = matrix(nrow = 7, ncol = 3)
      scale.bar.error.df[,1] = c('01','02','03','04','05','06','Total')
      scale.bar.error.df[1:5,2:3] = scale.bar.error[1:5,2:3]
      scale.bar.error.df[6,2:3] = scale.bar.11.12[2:3]
      scale.bar.error.df[7,3] = scale.bar.error[7,2]
      # Convert to data frame
      scale.bar.error.df = data.frame(scale.bar.error.df)
      colnames(scale.bar.error.df) = c('ScalebarID','Distance_m','Error_m')
      scale.bar.error.df$Distance_m = as.numeric(scale.bar.error.df$Distance_m)
      scale.bar.error.df$Error_m = as.numeric(scale.bar.error.df$Error_m)
    } 
    
    # For plots with 5 scale bars present
    if (dim(scale.bar.error)[1] == 15) { 
      # Parse data table
      scale.bar.error = scale.bar.error[4:9,]
      scale.bar.error.df = matrix(nrow = 6, ncol = 3)
      scale.bar.error.df[,1] = c('01','02','03','04','05','Total')
      scale.bar.error.df[1:4,2:3] = scale.bar.error[1:4,2:3]
      scale.bar.last = unlist(str_split(scale.bar.error[5,], pattern = ' '))
      scale.bar.error.tot = unlist(str_split(scale.bar.error[6,], pattern = ' '))
      scale.bar.error.df[5,2:3] = scale.bar.last[4:5] 
      scale.bar.error.df[6,3] = scale.bar.error.tot[2]
      # Convert to data frame
      scale.bar.error.df = data.frame(scale.bar.error.df)
      colnames(scale.bar.error.df) = c('ScalebarID','Distance_m','Error_m')
      scale.bar.error.df$Distance_m = as.numeric(scale.bar.error.df$Distance_m)
      scale.bar.error.df$Error_m = as.numeric(scale.bar.error.df$Error_m)
    }
    
    # ---- Get image processing parameters (pages 6 and 7)
    processing.parameters = data.frame(str_split_fixed(str_trim(read_lines(projreport.doc[c(6,7)], skip_empty_rows = TRUE)), ' {5,}', 2))
    colnames(processing.parameters) = c('ParName','ParValue')
    
    # Subset 
    general = processing.parameters[3:8,]
    sparse.cloud = processing.parameters[10:16,]
    alignment = processing.parameters[18:30,]
    optimization = processing.parameters[32:37,]
    depth.maps = processing.parameters[c(39,41:47),]
    dense.cloud = processing.parameters[c(49,58:62),]
    
    # ---- Export .csv files
    output.fp = paste(data.fp, 'Metashape_Project_Metadata', site.name, sep = '/')
    
    # Survey Data
    write.csv(survey.data,
              file = paste0(output.fp,'/',site.name,'_',plot.id,'_SurveyData.csv'), 
              row.names = FALSE)
    
    # Scalebar Error
    write.csv(scale.bar.error.df,
              file = paste0(output.fp,'/',site.name,'_',plot.id,'_ScalebarError.csv'), 
              row.names = FALSE)
    
    # General
    write.csv(general,
              file = paste0(output.fp,'/',site.name,'_',plot.id,'_General.csv'),
              row.names = FALSE)
    
    # Sparse Cloud
    write.csv(sparse.cloud,
              file = paste0(output.fp,'/',site.name,'_',plot.id,'_SparseCloud.csv'),
              row.names = FALSE)
    
    # Alignment
    write.csv(alignment,
              file = paste0(output.fp,'/',site.name,'_',plot.id,'_Alignment.csv'),
              row.names = FALSE)
    
    # Optimization
    write.csv(optimization,
              file = paste0(output.fp,'/',site.name,'_',plot.id,'_Optimization.csv'),
              row.names = FALSE)
    
    # Depth Maps
    write.csv(depth.maps,
              file = paste0(output.fp,'/',site.name,'_',plot.id,'_DepthMaps.csv'),
              row.names = FALSE)
    
    # Dense Cloud
    write.csv(dense.cloud,
              file = paste0(output.fp,'/',site.name,'_',plot.id,'_DenseCloud.csv'),
              row.names = FALSE)
  }
}

scrape.project.metadata(jorn.projreport.docs, 'JORN')
scrape.project.metadata(octc.projreport.docs, 'OCTC')
scrape.project.metadata(nnss.projreport.docs, 'NNSS')