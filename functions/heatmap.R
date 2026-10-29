library(ComplexHeatmap)
set.seed(123)
mat = matrix(rnorm(500), ncol = 10)
colnames(mat) = letters[1:10]
densityHeatmap(mat)

frequencyHeatmap(mat)
frequencyHeatmap(mat, use_3d = TRUE)

ggplot(multilayer_bip_pru_modularity$modules, aes(x= as.factor(module), 
                                                  y= node_name))+ 
    geom_tile(aes(fill = flow),
              colour = "white") + 
    scale_fill_gradient(low = "#75C4F5",
                        high = "#14374B") 
#------------------------------------------------------
## Initialize an empty adjacency matrix
data<- multilayer_bip_pru_modularity$modules
str(data)

# Unstacking using pivot_wider()
df_wide <- pivot_wider(data, id_cols = node_name, names_from = module, values_from = flow)
str(df_wide)
head(df_wide)

df_wide.mat<- df_wide %>% select(3,4,5,2,8,6,7)
df_wide.mat<- as.data.frame(df_wide.mat)
df_wide.mat<- as.matrix(df_wide.mat)
rownames(df_wide.mat)<- df_wide$node_name
# Replace NA values with 0
df_wide.mat[is.na(df_wide.mat)] <- 0

# Plot
col_fun = circlize::colorRamp2(c(0, 0.005, 0.025, 0.05, 0.075, 0.1), 
                               c("#FFFFFF", "#B3C0F5", "#7A93F5", 
                                 "#1E36EB", "#070F85","#082173"))
ht_opt$TITLE_PADDING = unit(c(10, 2), "mm")
Heatmap3D(log(df_wide.mat+1), name = "strength", col = col_fun,
          cluster_columns = FALSE, show_row_dend = FALSE, 
          show_column_names = TRUE,
          heatmap_legend_param = list(at = c(0, 0.025, 0.05, 0.075, 0.1), 
                                      labels = c("0", "0.025", "0.05", " 0.075", "0.1")),
          column_title = '      ',
          row_names_side = "left", 
          row_names_gp = gpar(fontsize = 8),
          # new arguments for Heatmap3D()
          bar_rel_width = 1, bar_rel_height = 1, bar_max_length = unit(1.5, "cm")
          )

#----------------------------------------------------------------------------------------------
# 3d heatmap
# 
library(ComplexHeatmap)

mat = readRDS(system.file("extdata", "measles.rds", package = "ComplexHeatmap"))
year_text = as.numeric(colnames(mat))
year_text[year_text %% 10 != 0] = ""
ha_column = HeatmapAnnotation(
    year = anno_text(year_text, rot = 0, location = unit(1, "npc"), just = "top")
)
col_fun = circlize::colorRamp2(c(0, 800, 1000, 127000), c("white", "cornflowerblue", "yellow", "red"))
ht_opt$TITLE_PADDING = unit(c(15, 2), "mm")
Heatmap3D(mat, name = "cases", col = col_fun,
          cluster_columns = FALSE, show_row_dend = FALSE, 
          show_column_names = FALSE,
          row_names_side = "left", row_names_gp = gpar(fontsize = 8),
          column_title = 'Measles cases in US states 1930-2001\nVaccine introduced 1961',
          bottom_annotation = ha_column,
          heatmap_legend_param = list(at = c(0, 5e4, 1e5, 1.5e5), 
                                      labels = c("0", "50k", "100k", "150k")),
          # new arguments for Heatmap3D()
          bar_rel_width = 1, bar_rel_height = 1, bar_max_length = unit(2, "cm")
)
