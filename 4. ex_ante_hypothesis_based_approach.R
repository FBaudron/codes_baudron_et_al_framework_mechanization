# CLEAR ENVIRONMENT ------------------------------------------------------------

rm(list = ls())


# LOAD PACKAGES ----------------------------------------------------------------

library(geodata)
library(terra)
library(ade4)
library(factoextra)
library(caret)
library(ranger)
library(randomForest)
library(parallel)
library(doParallel)
library(ggplot2)
library(ggdendro)
library(dendextend)
library(GGally)
library(tidyterra)
library(ggspatial)
library(ggthemes)
library(egg)
library(cowplot)
library(grid)
library(openxlsx)
library(ggpubr)
library(NbClust)
library(factoextra)

# SET DIRECTORY AND DEFINE PATH-------------------------------------------------

setwd("D:/Mes Donnees/0. Publi/1. HAFIZ/Analysis")

path = "D:/Mes Donnees/0. Publi/1. HAFIZ/Analysis/Data"


# INPUT RATSERS-----------------------------------------------------------------

# gadm country
zim = geodata::gadm(country = "Zimbabwe", level = 1, path = path)

# mechanization niche
rth = terra::rast("Data/zwe_ruthenberg.tiff")
llr = terra::rast("Data/zwe-land-labour-ratio.tif")
ocv = terra::rast("Data/zwe-rainfall-cv.tif")
val = terra::rast("Data/zwe-value-production.tif")
mkt = terra::rast("Data/zwe-market-access.tif")
aac = terra::rast("Data/zwe-area-annual-crops.tif")
int = terra::rast("Data/zwe-intensification.tif")


cropland = terra::rast("Data/zwe_spam_area_processed.tiff")
ruralpop = terra::rast("Data/ZWE_rural_pop_1km.tif")
cattle = terra::rast("Data/zwe-cattle-density.tif")


# stack layers per niche
niche_mech = c(rth, llr, ocv, val, mkt) # aac, int

# remove cells with zero agricultural production
niche_mech[val == 0] = NA


# SUMMARY STATISTICS OF PREDICTORS----------------------------------------------

summary_layers = do.call(
  rbind,
  lapply(names(niche_mech), function(v){
    x = values(niche_mech[[v]], mat = FALSE)
    x = x[!is.na(x)]
    data.frame(
      Variable = v,
      Min    = min(x),
      P5     = unname(quantile(x, 0.05)),
      Median = median(x),
      P95    = unname(quantile(x, 0.95)),
      Max    = max(x))
  }))


summary_layers

write.xlsx(
  summary_layers,
  "Outputs/Summary_statistics_predictors.xlsx",
  overwrite = TRUE)


# DATA PREPARATION--------------------------------------------------------------

# log-transform data
stacked = niche_mech
stacked$ruthenberg = log10(stacked$ruthenberg + (0.5 * global(stacked$ruthenberg, min, na.rm=T)$min))
stacked$llr = log10(stacked$llr + (0.5 * global(stacked$llr, min, na.rm=T)$min))
stacked$rain_cv = log10(stacked$rain_cv + (0.5 * global(stacked$rain_cv, min, na.rm=T)$min))
stacked$value_prod = log10(stacked$value_prod + (0.5 * global(stacked$value_prod, min, na.rm=T)$min))
stacked$market = log10(stacked$market + (0.5 * global(stacked$market, min, na.rm=T)$min))
boxplot(stacked)

# correlation between layers
terra::pairs(stacked) #  layers poorly correlated

stacked_df = data.frame(terra::values(stacked))

# Extract all valid cells
sr = as.data.frame(stacked, xy = TRUE, na.rm = TRUE)
nrow(sr)


# PRINCIPAL COMPONENT ANALYSIS--------------------------------------------------

names(sr) = c("x", "y", "RTB", "LLR", "ERV", "VPD", "MKT")

# run pca
# pca = dudi.pca(sr[,c(3:7)], scannf = T)
pca = dudi.pca(sr[,c(3:7)], scannf = F, nf = 3)
(eig.val = data.frame(eigenvalue = c(pca$eig)))
(exp.var = c(cumsum(pca$eig) / sum(pca$eig)))
(loading = pca$co)

fviz_pca_var(pca, col.var = "contrib") + 
  scale_color_gradient2(low = "blue", mid = "purple", high = "red", midpoint = 14) +
  theme_minimal() 
fviz_pca_ind(pca)


# predict principal components
pc_rast = terra::predict(stacked, pca)
names(pc_rast) = c('pc1', 'pc2', 'pc3')
plot(pc_rast)

# keep only principal components with eigenvalues > 1
pc_final = subset(eig.val, eigenvalue > 1)


# HIERARCHICHAL CLUSTERING--------------------------------------------------------------------

pc_rast = pc_rast[[1:nrow(pc_final)]]  # considering only PCs with eigenvalue > 1

v = data.frame(terra::values(pc_rast))
v_na = na.omit(v)
hclust_r = hclust(dist(v_na), method = "ward.D2")
hclust_dendo = as.dendrogram(hclust_r)

plot(hclust_dendo, type = "rectangle", ylab = "Height", leaflab = "none")


# IDENTIFICATION OF CLUSTERS ---------------------------------------------------

# Random sample of 1000 cells for cluster validation
set.seed(123)

v_test =
  v_na[
    sample(
      1:nrow(v_na),
      min(1000, nrow(v_na))),
    1:nrow(pc_final)]

# Silhouette plot
fviz_nbclust(
  v_test,
  FUN = hcut,
  method = "silhouette",
  hc_method = "ward.D2")


# Gap statistic
fviz_nbclust(
  v_test,
  FUN = hcut,
  method = "gap_stat",
  hc_method = "ward.D2",
  nboot = 100)

# Calinski-Harabasz
nb_ch =
  NbClust(
    data = v_test,
    distance = "euclidean",
    min.nc = 2,
    max.nc = 8,
    method = "ward.D2",
    index = "ch")

nb_ch$Best.nc


# Silhouette
nb_sil =
  NbClust(
    data = v_test,
    distance = "euclidean",
    min.nc = 2,
    max.nc = 8,
    method = "ward.D2",
    index = "silhouette")

nb_sil$Best.nc


# Hartigan
nb_h =
  NbClust(
    data = v_test,
    distance = "euclidean",
    min.nc = 2,
    max.nc = 8,
    method = "ward.D2",
    index = "hartigan")

nb_h$Best.nc


# Krzanowski-Lai
nb_kl =
  NbClust(
    data = v_test,
    distance = "euclidean",
    min.nc = 2,
    max.nc = 8,
    method = "ward.D2",
    index = "kl")

nb_kl$Best.nc


# Summary
cluster_support =
  data.frame(
    Criterion = c(
      "Calinski-Harabasz",
      "Silhouette",
      "Hartigan",
      "Krzanowski-Lai"),
    K = c(
      nb_ch$Best.nc[1],
      nb_sil$Best.nc[1],
      nb_h$Best.nc[1],
      nb_kl$Best.nc[1]))

cluster_support

table(cluster_support$K)


hclust_cluster = cutree(hclust_r, k = 3)

# swap labels of clusters 1 and 2
hclust_cluster[hclust_cluster == 1] = 99
hclust_cluster[hclust_cluster == 3] = 1
hclust_cluster[hclust_cluster == 2] = 3
hclust_cluster[hclust_cluster == 99] = 2

# get clusters
v_na$cluster = hclust_cluster
v_na$id = row.names(v_na)

# plot clusters
s.class(na.omit(v), fac = as.factor(hclust_cluster), col = c("blue", "purple", "red"))
s.label(na.omit(v), xax = 1, yax = 2)

names(v_na)[4] = "Domain"

v_na$Domain = as.factor(v_na$Domain)


# back to spat raster
cluster_full = rep(NA, nrow(v))
cluster_full[complete.cases(v)] = hclust_cluster

hclust_raster = setValues(pc_rast[[1]], cluster_full)
names(hclust_raster) = "Domain"
hclust_raster = as.factor(hclust_raster)


plot(hclust_raster)

# save raster
terra::writeRaster(hclust_raster, "Data/zwe-mechanization-niche.tiff", overwrite=T)


# CHARACTERIZATION OF DOMAINS----------------------------------------------------

# dataframes
all = c(niche_mech, hclust_raster)
all_df = terra::as.data.frame(all)


# Random forest-----------------------------------------------------------------

set.seed(123)

# Hyperparameter grid
tune_grid = expand.grid(
  mtry = 2:4,
  splitrule = "gini",
  min.node.size = c(1, 5))


# Random 5-fold CV
ctrl_random = trainControl(
  method = "cv",
  number = 5,
  savePredictions = "final",
  verboseIter = TRUE)


# Prepare data
data_domain = all_df

data_domain$Domain = factor(data_domain$Domain)

# Fix potential missing values in predictors
data_domain[, 1:5] = randomForest::na.roughfix(data_domain[, 1:5])

data_domain = na.omit(data_domain)

# Parallel processing
cl = makePSOCKcluster(parallel::detectCores() - 1)
registerDoParallel(cl)

rf_domain = train(
  Domain ~ .,
  data = data_domain,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "Accuracy",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_domain$bestTune


# Extract cross-validated predictions
pred = rf_domain$pred %>%
  filter(mtry == rf_domain$bestTune$mtry,
         min.node.size == rf_domain$bestTune$min.node.size)

# Confusion matrix
cm_domain = confusionMatrix(
  factor(pred$pred, levels = levels(data_domain$Domain)),
  factor(pred$obs, levels = levels(data_domain$Domain)))

cm_domain_df = as.data.frame(cm_domain$table)

write.xlsx(cm_domain_df, "Outputs/cm_domain.xlsx")

perf_domain_df = data.frame(
  Metric = names(cm_domain$overall),
  Value = as.numeric(cm_domain$overall))

write.xlsx(perf_domain_df, "Outputs/perf_domain.xlsx")


# Variable importance
varimp_domain = data.frame(
  Variable = names(rf_domain$finalModel$variable.importance),
  Importance = rf_domain$finalModel$variable.importance)

varimp_domain = varimp_domain[order(varimp_domain$Importance, decreasing = TRUE), ]

# View top variables
head(varimp_domain)


# CROPLAND, RURAL POPULATION, CATTLE--------------------------------------------

area_tbl = zonal(cellSize(hclust_raster, unit = "km"), hclust_raster, "sum", na.rm = TRUE)
colnames(area_tbl) = c("Domain", "Area_km2")

cropland_tbl = zonal(sum(cropland), hclust_raster, fun = "sum", na.rm = TRUE)
colnames(cropland_tbl) = c("Domain", "Cropland_ha")

tbl = merge(area_tbl, cropland_tbl, by = "Domain")

ruralpop = resample(ruralpop, hclust_raster)
ruralpop_tbl = zonal(ruralpop, hclust_raster, fun = "mean", na.rm = TRUE)
colnames(ruralpop_tbl) = c("Domain", "Ruralpopdens_ppkm2")

tbl = merge(tbl, ruralpop_tbl, by = "Domain")

cattle_tbl = zonal(cattle, hclust_raster, fun = "sum", na.rm = TRUE)
colnames(cattle_tbl) = c("Domain", "Cattledens_ppkm2")

tbl = merge(tbl, cattle_tbl, by = "Domain")

write.xlsx(tbl, "Outputs/Domain characterization.xlsx")


# PUBLICATION-READY PLOTS-------------------------------------------------------

# Appendix 4--------------------------------------------------------------------

plot_data = all_df[, c("ruthenberg", "llr", "rain_cv", "value_prod", "market")]

plot_data$value_prod = plot_data$value_prod/1000

pm = ggpairs(plot_data,
              upper = list(continuous = wrap(ggally_cor, color = "black", size = 5)),
              lower = list(continuous = wrap("points", alpha = 0.3, size = 1, color = "#781C6D")),
              diag = list(continuous = wrap("barDiag", fill = "#E6A500", color = "black", alpha = 0.8)),
              columnLabels = c("RTB", "LLR", "ERV", "VPD", "MKT")) +
  theme_bw() +
  theme(axis.text = element_text(size = 12),
        strip.background = element_blank(),
        strip.text = element_text(size = 16, face = "bold"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


n = ncol(plot_data)

# LLR (column 2)
for (i in 1:n) {
  pm[i, 2] = pm[i, 2] + scale_x_log10()
  pm[2, i] = pm[2, i] + scale_y_log10()}

# VPD (column 4)
for (i in 1:n) {
  pm[i, 4] = pm[i, 4] + scale_x_log10()
  pm[4, i] = pm[4, i] + scale_y_log10()}

pm

ggsave("Outputs/Appendix 4.jpeg", units="cm", width = 25, height = 20, dpi = 320)


# Appendix 5--------------------------------------------------------------------

p1 = fviz_pca_var(pca, col.var="contrib", arrowsize = 1, labelsize = 5, repel = TRUE) + 
  scale_color_gradient2(low = "#E6A500", 
                        high = "#781C6D", midpoint = 14.5) +
  theme_bw() +
  labs(color = "Contribution") +
  ggtitle("A") +
  xlab("PC1 (40.3%)") + ylab("PC2 (26.6%)") +
  theme(plot.title = element_text(hjust = 0, size = 16, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_text(size = 14, face = 'bold'),
        axis.text = element_text(size = 12),
        legend.position = "bottom",
        legend.title = element_text(size = 12, face = 'bold'),
        legend.text = element_text(size = 10),
        legend.key.width = unit(1.5, 'cm'),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


ggd = as.dendrogram(hclust_r) 

ggd = color_branches(ggd, k = 3, co1 = c("#781C6D", "#ED6925", "#F7D13D"))
ggd = color_labels(ggd, k = 3, co1 = c("#781C6D", "#ED6925", "#F7D13D"))

ggd = as.ggdend(ggd) 

p2 = ggplot(ggd, labels = FALSE) +
  theme_classic() + ggtitle("B") +
  scale_color_manual(values = c("#781C6D", "#ED6925", "#F7D13D", "black")) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 16, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.ticks.x = element_blank(),
        axis.title = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(size = 12),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


p3 = ggplot(data = v_na) +
  geom_point(aes(x = pc1, y = pc2, color = Domain), size = 3, alpha = 0.6) + 
  scale_color_manual(values = c("1" = "#781C6D", "2" = "#ED6925", "3" = "#F7D13D"),
    labels = c("Favourable", "Extensive","Risky"),
    name = "Domain") +
  xlab("PC1") + ylab("PC2") +
  theme_bw() + 
  ggtitle("C") +
  theme(plot.title = element_text(hjust = 0, size = 16, face="bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "bottom",
        axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12, face = "bold"),
        legend.title = element_text(size = 12, face = 'bold'),
        legend.text = element_text(size = 10),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


APP5 = ggarrange(p1, p2, p3, nrow = 1, ncol = 3, widths = c(1, 1, 1))

APP5 = ggdraw(APP5) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(10, 10, 10, 10))

ggsave("Outputs/Appendix 5.jpeg", units = "cm", width = 50, height = 20, dpi = 320)


# Appendix 3----------------------------------------------------------------------

rth_df = as.data.frame(rth, xy = TRUE)
llr_df = as.data.frame(llr, xy = TRUE)
ocv_df = as.data.frame(ocv, xy = TRUE)
val_df = as.data.frame(val, xy = TRUE)
mkt_df = as.data.frame(mkt, xy = TRUE)
niche_df = as.data.frame(hclust_raster, xy = TRUE)


p4 = ggplot() + ggtitle("A - Ruthenberg coefficient") +
  geom_tile(data = na.omit(rth_df), aes(x = x, y = y, fill = ruthenberg), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno", trans = "log10",
                       breaks = c(0.01, 0.1, 1, 10),
                       labels = c("0.01", "0.1", "1", "10")) +
  theme_bw() + labs(fill = "%") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.position = c(0.05, 0.05), legend.justification = c(0.05, 0.05), 
        legend.background = element_blank(),
        legend.box.background = element_rect(colour = "black"),
        legend.key.size = unit(1, 'cm'),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


p5 = ggplot() + ggtitle("B - Land:labour ratio") +
  geom_tile(data = na.omit(llr_df), aes(x = x, y = y, fill = llr), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno", trans = "log10",
                       breaks = c(0.1, 1, 10, 100),
                       labels = c("0.1", "1", "10", "100")) +
  theme_bw() + labs(fill = "ha/person") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.position = c(0.05, 0.05), legend.justification = c(0.05, 0.05), 
        legend.background = element_blank(),
        legend.box.background = element_rect(colour = "black"),
        legend.key.size = unit(1, 'cm'),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


p6 = ggplot() + ggtitle("C - EGS rainfall variability") +
  geom_tile(data = na.omit(ocv_df), aes(x = x, y = y, fill = rain_cv), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "CV (%)") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.position = c(0.05, 0.05), legend.justification = c(0.05, 0.05), 
        legend.background = element_blank(),
        legend.box.background = element_rect(colour = "black"),
        legend.key.size = unit(1, 'cm'),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


p7 = ggplot() + ggtitle("D - Value of production") +
  geom_tile(data = na.omit(val_df), aes(x = x, y = y, fill = value_prod/1000), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno", trans = scales::pseudo_log_trans(base = 10),
                      breaks = c(1, 10, 100, 1000),
                      labels = c("1", "10", "100", "1000")) +
  theme_bw() + labs(fill = "Thousand\nUSD") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.position = c(0.05, 0.05), legend.justification = c(0.05, 0.05), 
        legend.background = element_blank(),
        legend.box.background = element_rect(colour = "black"),
        legend.key.size = unit(1, 'cm'),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


p8 = ggplot() + ggtitle("E - Acccess to market") +
  geom_tile(data = na.omit(mkt_df), aes(x = x, y = y, fill = market), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno", direction = -1) +
  theme_bw() + labs(fill = "h to\nmain city") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.position = c(0.05, 0.05), legend.justification = c(0.05, 0.05), 
        legend.background = element_blank(),
        legend.box.background = element_rect(colour = "black"),
        legend.key.size = unit(1, 'cm'),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


APP3 = ggarrange(p4, p5, p6, p7, p8,
                 ncol = 5, nrow = 1, widths = c(1, 1, 1, 1, 1), heights = c(1))

APP3 = ggdraw(APP3) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(20, 20, 20, 20))

ggsave("Outputs/Appendix 3.jpeg", units = "cm", width = 110, height = 23, dpi = 320)


# Figure 2----------------------------------------------------------------------

niche_df$Domain = as.factor(niche_df$Domain)

p9 = ggplot() + ggtitle("A") +
  geom_tile(data = na.omit(niche_df), aes(x = x, y = y, fill = Domain), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 1, color = "black") +
  scale_fill_manual(
    values = c("#781C6D", "#ED6925", "#F7D13D", "black"),
    labels = c("Favourable", "Extensive", "Risky")) +
  theme_bw() + labs(fill = "Domain") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 24),
        axis.text.x = element_text(size = 24),
        legend.title = element_text(size = 32, face = "bold"),
        legend.text = element_text(size = 28),
        legend.position = c(0.05, 0.1), legend.justification = c(0.05, 0.1), 
        legend.background = element_blank(),
        legend.box.background = element_rect(colour = "black"),
        legend.key.size = unit(1, 'cm'),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  annotation_scale(location = "bl", width_hint = 0.5, height = unit(0.75, "cm"), 
                   text_cex = 2, pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm")) +
  annotation_north_arrow(location = "tl", which_north = "true", 
                         height = unit(3, "cm"), width = unit(3, "cm"),
                         pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm"),
                         style = north_arrow_fancy_orienteering(text_size = 20))


p10 = ggplot(varimp_domain, aes(x = reorder(Variable , Importance), y = Importance)) +
  geom_bar(stat = 'identity', fill = "#E6A500", width = .4, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("Variable") + ylab("Importance") + 
  ggtitle("B") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 24),
        axis.title.x = element_text(size = 28, face = "bold", margin = ggplot2::margin(10, 0, 0, 0)),
        axis.title.y = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


FIG2 = ggarrange(p9, p10, nrow = 1, ncol = 2, widths = c(1, 0.5), heights = c(1))


FIG2 = ggdraw(FIG2) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(10, 10, 10, 10))

ggsave("Outputs/Figure 2.jpeg", units="cm", width = 50, height = 34, dpi = 320)


# Figure 3----------------------------------------------------------------------

domain_df = all_df[!is.na(all_df$Domain), ]

kruskal.test(ruthenberg ~ Domain, data = domain_df)

pairwise.wilcox.test(domain_df$ruthenberg,
                     domain_df$Domain,
                     p.adjust.method = "BH")

p11 = ggplot(domain_df, aes(x = Domain, y = ruthenberg, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1)+
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 6, bracket.size = 0.6) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D", "black")) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1)),
                     breaks = c(0, 10, 20, 30, 40),
                     labels = c("0", "10", "20", "30", "40")) +
  ylab("%") + xlab("") +
  ggtitle("A - Ruthenberg coefficient") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 16, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 12),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, face = "bold", margin = ggplot2::margin(0, 10, 0, 0)),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(llr ~ Domain, data = domain_df)

pairwise.wilcox.test(domain_df$llr,
                     domain_df$Domain,
                     p.adjust.method = "BH")

p12 = ggplot(domain_df, aes(x = Domain, y = llr, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 6, bracket.size = 0.6) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D", "black")) +
  scale_y_continuous(trans = 'log10', expand = expansion(mult = c(0.05, 0.1)),
                     breaks = c(1, 10, 100),
                     labels = c("1", "10", "100")) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("ha/person") + xlab("") +
  ggtitle("B - Land:labour ratio") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 16, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 12),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, face = "bold", margin = ggplot2::margin(0, 10, 0, 0)),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv ~ Domain, data = domain_df)

pairwise.wilcox.test(domain_df$rain_cv,
                     domain_df$Domain,
                     p.adjust.method = "BH")

p13 = ggplot(domain_df, aes(x = Domain, y = rain_cv, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 6, bracket.size = 0.6) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D", "black")) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1)),
                     breaks = c(60, 70, 80, 90),
                     labels = c("60", "70", "80", "90")) +
  ylab("CV (%)") + xlab("") +
  ggtitle("C - EGS rainfall variability") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 16, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 12),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, face = "bold", margin = ggplot2::margin(0, 10, 0, 0)),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod ~ Domain, data = domain_df)

pairwise.wilcox.test(domain_df$value_prod,
                     domain_df$Domain,
                     p.adjust.method = "BH")

p14 = ggplot(domain_df, aes(x = Domain, y = value_prod/1000, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 6, bracket.size = 0.6) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D", "black")) +
  scale_y_continuous(trans = 'log10', expand = expansion(mult = c(0.05, 0.1)),
                     breaks = c(1, 10, 100, 1000),
                     labels = c("1", "10", "100", "1000")) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("Thousand USD") + xlab("") +
  ggtitle("D - Value of production") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 16, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 12),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, face = "bold", margin = ggplot2::margin(0, 10, 0, 0)),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(market ~ Domain, data = domain_df)

pairwise.wilcox.test(domain_df$market,
                     domain_df$Domain,
                     p.adjust.method = "BH")

p15 = ggplot(domain_df, aes(x = Domain, y = market, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 6, bracket.size = 0.6) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D", "black")) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1)),
                     breaks = c(0, 10, 20),
                     labels = c("0", "10", "20")) +
  ylab("h to main city") + xlab("") +
  ggtitle("E - Access to market") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 16, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 12),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, face = "bold", margin = ggplot2::margin(0, 10, 0, 0)),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


FIG3 = ggarrange(p11, p12, p13, p14, p15,
                 ncol = 5, nrow = 1, widths = c(1, 1, 1, 1, 1), heights = c(1))

x.grob = textGrob("Domain", gp = gpar(fontface = "bold", fontsize = 14))

FIG3 = ggdraw(arrangeGrob(FIG3, bottom = x.grob)) +
  theme(plot.margin = ggplot2::margin(10, 10, 10, 10))

FIG3 = ggdraw(FIG3) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(10, 10, 10, 10))

ggsave("Outputs/Figure 3.jpeg", units = "cm", width = 55, height = 15, dpi = 320)



