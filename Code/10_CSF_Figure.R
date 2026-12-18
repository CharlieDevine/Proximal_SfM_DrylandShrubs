library(png)
library(magick)

setwd('../')
root.fp = getwd()
figs.fp = paste(root.fp, 'Figures', sep = '/')

panela = image_read(paste(figs.fp, 'OCTC_205_C_Cross_Section.png', sep = '/')) %>%
  image_annotate('a)', size = 40, location = '+835+50') %>%
  image_background('white')

panelb = image_read(paste(figs.fp, 'OCTC_205_C_CSF_Classification.png', sep = '/')) %>%
  image_annotate('b)', size = 40, location = '+770+50') %>%
  image_background('white')

panelc = image_read(paste(figs.fp, 'OCTC_205_C_CSF_Classification_Normalized_v2.png', sep = '/')) %>%
  image_annotate('c)', size = 40, location = '+770+50') %>%
  image_background('white')

paneld = image_read(paste(figs.fp, 'OCTC_205_C_CSF_Classification_Normalized_VegOnly_v2.png', sep = '/')) %>%
  image_annotate('d)', size = 40, location = '+770+50') %>%
  image_background('white')

top = image_append(image_scale(c(panela, panelb)), stack = FALSE)
bottom = image_append(image_scale(c(panelc, paneld)), stack = FALSE)

fig = image_append(image_scale(c(top, bottom)), stack = TRUE)

image_write(fig,
            path = paste(figs.fp, 'Shrub_CSF_Fig.png', sep = '/'))
