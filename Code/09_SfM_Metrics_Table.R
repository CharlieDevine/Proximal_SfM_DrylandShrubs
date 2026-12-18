library(flextable)
library(ftExtra)
library(png)
library(magick)

setwd('../')
root.fp = getwd()
figs.fp = paste(root.fp, 'Figures', sep = '/')

# ------- Plot table presenting SfM-derived structural metrics

sfm.metrics.df = data.frame('Dimension' = c(rep('1D',3),'2D',rep('3D',3)),
                            'Metric' = c(rep('Height',3),'CanopyArea',rep('Volume',3)),
                            'Method' = c('Max','Mean','STD','2D Convex Hull','Voxels','3D Convex Hull','CanopyArea x HeightMax'),
                            'Units' = c(rep('cm',3),'cm2','cm3','m3','cm3'),
                            stringsAsFactors = FALSE)

sfm.metrics.table = flextable(sfm.metrics.df) %>%
  theme_apa() %>%
  merge_v(j = c('Dimension','Metric','Units')) %>%
  align_text_col(align = 'center') %>%
  set_table_properties(layout = 'autofit') %>%
  add_header_lines('Structural metrics derived from 3D SfM models') %>%
  bold(bold = TRUE, part = 'header') %>%
  hline_top(border = fp_border_default(width = 0), part = 'header') %>%
  hline_bottom(border = fp_border_default(width = 1), part = 'body') %>%
  hline(i = c(1,2,3,4,5,6), j = NULL, part = 'body') %>%
  bg(bg = 'white', part = 'all') %>%
  width(j = 3, width = 2) %>%
  compose(part = 'body', i = 4, j = 4, value = as_paragraph('cm',as_sup('2'))) %>%
  compose(part = 'body', i = 5, j = 4, value = as_paragraph('cm',as_sup('3'))) %>%
  compose(part = 'body', i = 6, j = 4, value = as_paragraph('m',as_sup('3'))) %>%
  compose(part = 'body', i = 7, j = 4, value = as_paragraph('cm',as_sup('3')))


# Save as .png image
save_as_image(sfm.metrics.table,
              path = paste(figs.fp, 'SfM_Metrics_Table.png', sep = '/'))


# Combine table and illustration panels into single figure

panela = image_read(paste(figs.fp, 'SfM_Metrics_Table.png', sep = '/')) %>%
  image_annotate('a)', size = 80, location = '+20+10') %>%
  image_background('white')

panelb = image_read(paste(figs.fp, 'Fig1_PanelB.png', sep = '/')) %>%
  image_annotate('b)', size = 40, location = '+5+10') %>%
  image_background('white')

fig1 = image_append(image_scale(c(panela, panelb)), stack = FALSE)

image_write(fig1,
            path = paste(figs.fp, 'SfM_Metrics_Table_with_Illustration.png', sep = '/'))
