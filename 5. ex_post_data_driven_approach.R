# CLEAR ENVIRONMENT ------------------------------------------------------------

rm(list = ls())


# LOAD PACKAGES ----------------------------------------------------------------

library(geodata)
library(terra)
library(reshape2)
library(tidyverse)
library(caret)
library(ranger)
library(randomForest)
library(pROC)
library(ggplot2)
library(dplyr)
library(doParallel)
library(pdp)
library(tidyterra)
library(egg)
library(cowplot)
library(grid)
library(scales)
library(gtsummary)
library(openxlsx)
library(ggpubr)
library(tidyr)


# SET DIRECTORY AND DEFINE PATH-------------------------------------------------

setwd("D:/Mes Donnees/0. Publi/1. HAFIZ/Analysis")

path = "D:/Mes Donnees/0. Publi/1. HAFIZ/Analysis/Data"


# INPUT RATSERS-----------------------------------------------------------------

# gadm country
zim = geodata::gadm(country = "Zimbabwe", level = 1, path = path)

# predictive rasters
rth = terra::rast("Data/zwe_ruthenberg.tiff")
llr = terra::rast("Data/zwe-land-labour-ratio.tif")
ocv = terra::rast("Data/zwe-rainfall-cv.tif")
val = terra::rast("Data/zwe-value-production.tif")
mkt = terra::rast("Data/zwe-market-access.tif")
aac = terra::rast("Data/zwe-area-annual-crops.tif")
int = terra::rast("Data/zwe-intensification.tif")

niche = terra::rast("Data/zwe-mechanization-niche.tiff")
niche = niche$Domain

niche_mech = c(rth, llr, ocv, val, mkt, niche)
plot(niche_mech)

# remove cells with zero agricultural production
niche_mech[val == 0] = NA

stacked = niche_mech

stacked$ruthenberg = log10(stacked$ruthenberg + (0.5 * global(stacked$ruthenberg, min, na.rm=T)$min))
stacked$llr = log10(stacked$llr + (0.5 * global(stacked$llr, min, na.rm=T)$min))
stacked$rain_cv = log10(stacked$rain_cv + (0.5 * global(stacked$rain_cv, min, na.rm=T)$min))
stacked$value_prod = log10(stacked$value_prod + (0.5 * global(stacked$value_prod, min, na.rm=T)$min))
stacked$market = log10(stacked$market + (0.5 * global(stacked$market, min, na.rm=T)$min))
boxplot(stacked)


# SURVEY DATA-------------------------------------------------------------------

data = read.xlsx("Data/Survey/survey_data.xlsx")


# temporary spatial object for extraction
data_extract = vect(
  data,
  geom = c("longitude", "latitude"),
  crs = "EPSG:4326")

plot(data_extract)


# merge predictors
data = cbind(
  data,
  terra::extract(
    stacked,
    data_extract)[,-1])


farm_summary_domain =
  data %>%
  filter(!is.na(Domain)) %>%
  pivot_longer(
    cols = c(Tractor,
             LandPrep,
             Planting,
             Fertilization,
             Spraying,
             Harvesting,
             Post.harvest,
             Feed.process,
             Transport),
    names_to = "Implement",
    values_to = "Presence") %>%
  group_by(Domain, Implement) %>%
  summarise(
    Farms_yes = sum(Presence == "yes", na.rm = TRUE),
    Farms_total = n(),
    Farms_percent = round(100 * Farms_yes / Farms_total, 1),
    .groups = "drop")

# write.xlsx(
#   farm_summary_domain,
#   "Outputs/farm_summary_domain.xlsx",
#   overwrite = TRUE)


# assign each farm to a raster cell
data$cell_id = terra::cellFromXY(
  stacked[[1]],
  data[, c("longitude", "latitude")])


# count owners per cell
cell_summary = data %>%
  group_by(cell_id) %>%
  summarise(
    tractor_n =
      sum(Tractor == "yes"),
    landprep_n =
      sum(LandPrep == "yes"),
    planting_n =
      sum(Planting == "yes"),
    spraying_n =
      sum(Spraying == "yes"),
    transport_n =
      sum(Transport == "yes"),
    fertilization_n =
      sum(Fertilization == "yes"),
    harvesting_n =
      sum(Harvesting == "yes"),
    postharvest_n =
      sum(Post.harvest == "yes"),
    feedprocess_n =
      sum(Feed.process == "yes"),
    .groups = "drop")


# all cells in Zimbabwe
all_cells =
  data.frame(
    cell_id = 1:ncell(stacked[[1]]))


# merge counts with all cells
cell_summary =
  merge(
    all_cells,
    cell_summary,
    by = "cell_id",
    all.x = TRUE)


# replace missing with absence
cell_summary[is.na(cell_summary)] = 0


# convert counts to occurence
cell_summary$Tractor =
  factor(
    ifelse(cell_summary$tractor_n > 0,
           "yes", "no"),
    levels = c("no","yes"))

cell_summary$LandPrep =
  factor(
    ifelse(cell_summary$landprep_n > 0,
           "yes", "no"),
    levels = c("no","yes"))

cell_summary$Planting =
  factor(
    ifelse(cell_summary$planting_n > 0,
           "yes", "no"),
    levels = c("no","yes"))

cell_summary$Spraying =
  factor(
    ifelse(cell_summary$spraying_n > 0,
           "yes", "no"),
    levels = c("no","yes"))

cell_summary$Transport =
  factor(
    ifelse(cell_summary$transport_n > 0,
           "yes", "no"),
    levels = c("no","yes"))

cell_summary$Fertilization =
  factor(
    ifelse(cell_summary$fertilization_n > 0,
           "yes", "no"),
    levels = c("no","yes"))

cell_summary$Harvesting =
  factor(
    ifelse(cell_summary$harvesting_n > 0,
           "yes", "no"),
    levels = c("no","yes"))

cell_summary$PostHarvest =
  factor(
    ifelse(cell_summary$postharvest_n > 0,
           "yes", "no"),
    levels = c("no","yes"))

cell_summary$FeedProcess =
  factor(
    ifelse(cell_summary$feedprocess_n > 0,
           "yes", "no"),
    levels = c("no","yes"))


cell_summary$FeedProcess =
  factor(
    ifelse(cell_summary$feedprocess_n > 0,
           "yes", "no"),
    levels = c("no","yes"))


# ADD LOG-TRANSFORMED PREDICTORS TO EACH CELL-----------------------------------

predictors =
  as.data.frame(
    stacked,
    cells = TRUE,
    xy = FALSE,
    na.rm = FALSE)

names(predictors)[1] = "cell_id"

cell_summary =
  left_join(
    cell_summary,
    predictors,
    by = "cell_id")


cell_summary_domain =
  cell_summary %>%
  filter(!is.na(Domain)) %>%
  pivot_longer(
    cols = c(Tractor,
             LandPrep,
             Planting,
             Fertilization,
             Spraying,
             Harvesting,
             PostHarvest,
             FeedProcess,
             Transport),
    names_to = "Implement",
    values_to = "Presence") %>%
  group_by(Domain, Implement) %>%
  summarise(
    Cells_yes = sum(Presence == "yes", na.rm = TRUE),
    Cells_total = n(),
    Cells_percent = round(100 * Cells_yes / Cells_total, 1),
    .groups = "drop")

# write.xlsx(
#   cell_summary_domain,
#   "Outputs/cell_summary_domain.xlsx",
#   overwrite = TRUE)


# DOMAIN MEDIAN CHARACTERISTICS (ORIGINAL VARIABLES)----------------------------

domain_medians =
  as.data.frame(niche_mech, na.rm = TRUE) %>%
  group_by(Domain) %>%
  summarise(
    Ruthenberg = median(ruthenberg),
    Land_labour = median(llr),
    Rainfall_CV = median(rain_cv),
    Crop_value = median(value_prod),
    Market_access = median(market),
    Cells = n(),
    .groups = "drop")

domain_medians

write.xlsx(
  domain_medians,
  "Outputs/domain_medians.xlsx",
  overwrite = TRUE)


# OCCURRENCE FREQUENCIES--------------------------------------------------------

prop.table(table(cell_summary$Tractor))
prop.table(table(cell_summary$LandPrep))
prop.table(table(cell_summary$Planting))
prop.table(table(cell_summary$Spraying))
prop.table(table(cell_summary$Transport))
prop.table(table(cell_summary$Fertilization))
prop.table(table(cell_summary$Harvesting))
prop.table(table(cell_summary$PostHarvest))
prop.table(table(cell_summary$FeedProcess))


data.frame(
  Implement = c(
    "Tractor",
    "LandPrep",
    "Planting",
    "Spraying",
    "Transport",
    "Fertilization",
    "Harvesting",
    "PostHarvest",
    "FeedProcess"),
  Occurrence = c(
    mean(cell_summary$Tractor == "yes"),
    mean(cell_summary$LandPrep == "yes"),
    mean(cell_summary$Planting == "yes"),
    mean(cell_summary$Spraying == "yes"),
    mean(cell_summary$Transport == "yes"),
    mean(cell_summary$Fertilization == "yes"),
    mean(cell_summary$Harvesting == "yes"),
    mean(cell_summary$PostHarvest == "yes"),
    mean(cell_summary$FeedProcess == "yes")))


# RANDOM FORESTS FOR IMPLEMENT OCCURRENCE---------------------------------------

set.seed(123)

# Hyperparameter grid
tune_grid = expand.grid(
  mtry = 2:4,
  splitrule = "gini",
  min.node.size = c(1, 5))


# Random 5-fold CV with downsampling
ctrl_random = trainControl(
  method = "cv",
  number = 5,
  sampling = "down",
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final",
  verboseIter = TRUE)


# Spatial preparation
stacked_df = as.data.frame(
  stacked,
  xy = FALSE,
  na.rm = FALSE)


na_mask = !complete.cases(values(stacked))


# RANDOM FOREST FOR TRACTOR-----------------------------------------------------

nrow(cell_summary)
table(cell_summary$Tractor)


# Prepare data
data_tractor = cell_summary[, c(
  "Tractor",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_tractor = na.omit(data_tractor)

data_tractor[, 2:6] =
  randomForest::na.roughfix(
    data_tractor[, 2:6])


# Check class balance
table(data_tractor$Tractor)

prop.table(table(data_tractor$Tractor))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_tractor = train(
  Tractor ~ .,
  data = data_tractor,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_tractor$bestTune


# Predictions from CV
pred = rf_tractor$pred %>%
  filter(
    mtry == rf_tractor$bestTune$mtry,
    min.node.size == rf_tractor$bestTune$min.node.size)


# ROC and AUC
roc_obj_tractor =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_tractor,
  col = "blue",
  main = "ROC Curve (Tractor)")

auc(roc_obj_tractor)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_tractor,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_tractor =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_tractor


cm_tractor_df =
  as.data.frame(
    cm_tractor$table)

perf_tractor_df =
  data.frame(
    Metric =
      names(
        cm_tractor$overall),
    Value =
      as.numeric(
        cm_tractor$overall))

auc(roc_obj_tractor)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_tractor$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]


rf_tractor_pred =
  rast(
    stacked[[1]])

values(
  rf_tractor_pred) =
  pred_yes

names(rf_tractor_pred) =  "tractor_yes"

plot(rf_tractor_pred)


# Variable importance
varimp_tractor =
  as.data.frame(
    rf_tractor$finalModel$variable.importance)

names(varimp_tractor) =  "Importance"

varimp_tractor$Variable =
  rownames(
    varimp_tractor)

varimp_tractor =
  varimp_tractor[
    order(
      varimp_tractor$Importance,
      decreasing = TRUE),]

head(varimp_tractor)


# Performance summary
results_tractor = data.frame(
  Implement = "Tractor",
  AUC = as.numeric(auc(roc_obj_tractor)),
  BalancedAccuracy = cm_tractor$byClass["Balanced Accuracy"],
  Sensitivity = cm_tractor$byClass["Sensitivity"],
  Specificity = cm_tractor$byClass["Specificity"])


# RANDOM FOREST FOR LAND PREPARATION--------------------------------------------

# Prepare data
data_landprep = cell_summary[, c(
  "LandPrep",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_landprep = na.omit(data_landprep)

data_landprep[, 2:6] =
  randomForest::na.roughfix(
    data_landprep[, 2:6])


# Check class balance
table(data_landprep$LandPrep)

prop.table(table(data_landprep$LandPrep))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_landprep = train(
  LandPrep ~ .,
  data = data_landprep,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_landprep$bestTune


# Predictions from CV
pred = rf_landprep$pred %>%
  filter(
    mtry == rf_landprep$bestTune$mtry,
    min.node.size == rf_landprep$bestTune$min.node.size)


# ROC and AUC
roc_obj_landprep =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_landprep,
  col = "blue",
  main = "ROC Curve (Land Preparation)")

auc(roc_obj_landprep)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_landprep,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_landprep =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_landprep

cm_landprep_df =
  as.data.frame(
    cm_landprep$table)

perf_landprep_df =
  data.frame(
    Metric =
      names(
        cm_landprep$overall),
    Value =
      as.numeric(
        cm_landprep$overall))

auc(roc_obj_landprep)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_landprep$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]


rf_landprep_pred =
  rast(
    stacked[[1]])

values(
  rf_landprep_pred) =
  pred_yes

names(rf_landprep_pred) =  "landprep_yes"

plot(rf_landprep_pred)


# Variable importance
varimp_landprep =
  as.data.frame(
    rf_landprep$finalModel$variable.importance)

names(varimp_landprep) = "Importance"

varimp_landprep$Variable =
  rownames(
    varimp_landprep)

varimp_landprep =
  varimp_landprep[
    order(
      varimp_landprep$Importance,
      decreasing = TRUE),]

head(varimp_landprep)


# Performance summary
results_landprep = data.frame(
  Implement = "Land Preparation",
  AUC = as.numeric(auc(roc_obj_landprep)),
  BalancedAccuracy = cm_landprep$byClass["Balanced Accuracy"],
  Sensitivity = cm_landprep$byClass["Sensitivity"],
  Specificity = cm_landprep$byClass["Specificity"])


# RANDOM FOREST FOR PLANTING----------------------------------------------------

# Prepare data
data_planting = cell_summary[, c(
  "Planting",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_planting = na.omit(data_planting)

data_planting[, 2:6] =
  randomForest::na.roughfix(
    data_planting[, 2:6])

# Check class balance
table(data_planting$Planting)

prop.table(table(data_planting$Planting))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_planting = train(
  Planting ~ .,
  data = data_planting,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_planting$bestTune


# Predictions from CV
pred = rf_planting$pred %>%
  filter(
    mtry == rf_planting$bestTune$mtry,
    min.node.size == rf_planting$bestTune$min.node.size)


# ROC and AUC
roc_obj_planting =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_planting,
  col = "blue",
  main = "ROC Curve (Planting)")

auc(roc_obj_planting)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_planting,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_planting =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_planting

cm_planting_df =
  as.data.frame(
    cm_planting$table)

perf_planting_df =
  data.frame(
    Metric =
      names(
        cm_planting$overall),
    Value =
      as.numeric(
        cm_planting$overall))

auc(roc_obj_planting)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_planting$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]

rf_planting_pred =
  rast(
    stacked[[1]])

values(
  rf_planting_pred) =
  pred_yes

names(rf_planting_pred) =  "planting_yes"

plot(rf_planting_pred)


# Variable importance
varimp_planting =
  as.data.frame(
    rf_planting$finalModel$variable.importance)

names(varimp_planting) = "Importance"

varimp_planting$Variable =
  rownames(
    varimp_planting)

varimp_planting =
  varimp_planting[
    order(
      varimp_planting$Importance,
      decreasing = TRUE),]

head(varimp_planting)


# Performance summary
results_planting = data.frame(
  Implement = "Planting",
  AUC = as.numeric(auc(roc_obj_planting)),
  BalancedAccuracy = cm_planting$byClass["Balanced Accuracy"],
  Sensitivity = cm_planting$byClass["Sensitivity"],
  Specificity = cm_planting$byClass["Specificity"])



# RANDOM FOREST FOR SPRAYING----------------------------------------------------

# Prepare data
data_spraying = cell_summary[, c(
  "Spraying",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_spraying = na.omit(data_spraying)

data_spraying[, 2:6] =
  randomForest::na.roughfix(
    data_spraying[, 2:6])

# Check class balance
table(data_spraying$Spraying)

prop.table(table(data_spraying$Spraying))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_spraying = train(
  Spraying ~ .,
  data = data_spraying,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_spraying$bestTune


# Predictions from CV
pred = rf_spraying$pred %>%
  filter(
    mtry == rf_spraying$bestTune$mtry,
    min.node.size == rf_spraying$bestTune$min.node.size)


# ROC and AUC
roc_obj_spraying =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_spraying,
  col = "blue",
  main = "ROC Curve (Spraying)")

auc(roc_obj_spraying)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_spraying,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_spraying =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_spraying

cm_spraying_df =
  as.data.frame(
    cm_spraying$table)

perf_spraying_df =
  data.frame(
    Metric =
      names(
        cm_spraying$overall),
    Value =
      as.numeric(
        cm_spraying$overall))

auc(roc_obj_spraying)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_spraying$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]

rf_spraying_pred =
  rast(
    stacked[[1]])

values(
  rf_spraying_pred) =
  pred_yes

names(
  rf_spraying_pred) =
  "spraying_yes"

plot(rf_spraying_pred)


# Variable importance
varimp_spraying =
  as.data.frame(
    rf_spraying$finalModel$variable.importance)

names(varimp_spraying) =  "Importance"

varimp_spraying$Variable =
  rownames(
    varimp_spraying)

varimp_spraying =
  varimp_spraying[
    order(
      varimp_spraying$Importance,
      decreasing = TRUE),]

head(varimp_spraying)


# Performance summary
results_spraying = data.frame(
  Implement = "Spraying",
  AUC = as.numeric(auc(roc_obj_spraying)),
  BalancedAccuracy = cm_spraying$byClass["Balanced Accuracy"],
  Sensitivity = cm_spraying$byClass["Sensitivity"],
  Specificity = cm_spraying$byClass["Specificity"])


# RANDOM FOREST FOR TRANSPORT---------------------------------------------------

# Prepare data
data_transport = cell_summary[, c(
  "Transport",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_transport = na.omit(data_transport)

data_transport[, 2:6] =
  randomForest::na.roughfix(
    data_transport[, 2:6])


# Check class balance
table(data_transport$Transport)

prop.table(table(data_transport$Transport))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_transport = train(
  Transport ~ .,
  data = data_transport,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_transport$bestTune


# Predictions from CV
pred = rf_transport$pred %>%
  filter(
    mtry == rf_transport$bestTune$mtry,
    min.node.size == rf_transport$bestTune$min.node.size)


# ROC and AUC
roc_obj_transport =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_transport,
  col = "blue",
  main = "ROC Curve (Transport)")

auc(roc_obj_transport)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_transport,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_transport =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_transport

cm_transport_df =
  as.data.frame(
    cm_transport$table)

perf_transport_df =
  data.frame(
    Metric =
      names(
        cm_transport$overall),
    Value =
      as.numeric(
        cm_transport$overall))

auc(roc_obj_transport)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_transport$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]

rf_transport_pred =
  rast(
    stacked[[1]])

values(
  rf_transport_pred) =
  pred_yes

names(rf_transport_pred) = "transport_yes"

plot(rf_transport_pred)


# Variable importance
varimp_transport =
  as.data.frame(
    rf_transport$finalModel$variable.importance)

names(varimp_transport) = "Importance"

varimp_transport$Variable =
  rownames(
    varimp_transport)

varimp_transport =
  varimp_transport[
    order(
      varimp_transport$Importance,
      decreasing = TRUE),]

head(varimp_transport)


# Performance summary
results_transport = data.frame(
  Implement = "Transport",
  AUC = as.numeric(auc(roc_obj_transport)),
  BalancedAccuracy = cm_transport$byClass["Balanced Accuracy"],
  Sensitivity = cm_transport$byClass["Sensitivity"],
  Specificity = cm_transport$byClass["Specificity"])


# RANDOM FOREST FOR FERTILIZATION-----------------------------------------------

# Prepare data
data_fertilization = cell_summary[, c(
  "Fertilization",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_fertilization = na.omit(data_fertilization)

data_fertilization[, 2:6] =
  randomForest::na.roughfix(
    data_fertilization[, 2:6])


# Check class balance
table(data_fertilization$Fertilization)

prop.table(table(data_fertilization$Fertilization))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_fertilization = train(
  Fertilization ~ .,
  data = data_fertilization,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_fertilization$bestTune


# Predictions from CV
pred = rf_fertilization$pred %>%
  filter(
    mtry == rf_fertilization$bestTune$mtry,
    min.node.size == rf_fertilization$bestTune$min.node.size)


# ROC and AUC
roc_obj_fertilization =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_fertilization,
  col = "blue",
  main = "ROC Curve (Fertilization)")

auc(roc_obj_fertilization)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_fertilization,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_fertilization =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_fertilization

cm_fertilization_df =
  as.data.frame(
    cm_fertilization$table)

perf_fertilization_df =
  data.frame(
    Metric =
      names(
        cm_fertilization$overall),
    Value =
      as.numeric(
        cm_fertilization$overall))

auc(roc_obj_fertilization)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_fertilization$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]

rf_fertilization_pred =
  rast(
    stacked[[1]])

values(
  rf_fertilization_pred) =
  pred_yes

names(rf_fertilization_pred) = "fertilization_yes"

plot(rf_fertilization_pred)


# Variable importance
varimp_fertilization =
  as.data.frame(
    rf_fertilization$finalModel$variable.importance)

names(varimp_fertilization) = "Importance"

varimp_fertilization$Variable =
  rownames(
    varimp_fertilization)

varimp_fertilization =
  varimp_fertilization[
    order(
      varimp_fertilization$Importance,
      decreasing = TRUE),]

head(varimp_fertilization)


# Performance summary
results_fertilization = data.frame(
  Implement = "Fertilization",
  AUC = as.numeric(auc(roc_obj_fertilization)),
  BalancedAccuracy = cm_fertilization$byClass["Balanced Accuracy"],
  Sensitivity = cm_fertilization$byClass["Sensitivity"],
  Specificity = cm_fertilization$byClass["Specificity"])


# RANDOM FOREST FOR FEED PROCESSING---------------------------------------------

# Prepare data
data_feedprocess = cell_summary[, c(
  "FeedProcess",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_feedprocess = na.omit(data_feedprocess)

data_feedprocess[, 2:6] =
  randomForest::na.roughfix(
    data_feedprocess[, 2:6])


# Check class balance
table(data_feedprocess$FeedProcess)

prop.table(
  table(data_feedprocess$FeedProcess))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_feedprocess = train(
  FeedProcess ~ .,
  data = data_feedprocess,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_feedprocess$bestTune


# Predictions from CV
pred = rf_feedprocess$pred %>%
  filter(
    mtry == rf_feedprocess$bestTune$mtry,
    min.node.size == rf_feedprocess$bestTune$min.node.size)


# ROC and AUC
roc_obj_feedprocess =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_feedprocess,
  col = "blue",
  main = "ROC Curve (Feed Processing)")

auc(roc_obj_feedprocess)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_feedprocess,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_feedprocess =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_feedprocess

cm_feedprocess_df =
  as.data.frame(
    cm_feedprocess$table)

perf_feedprocess_df =
  data.frame(
    Metric =
      names(
        cm_feedprocess$overall),
    Value =
      as.numeric(
        cm_feedprocess$overall))

auc(roc_obj_feedprocess)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_feedprocess$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]

rf_feedprocess_pred =
  rast(
    stacked[[1]])

values(
  rf_feedprocess_pred) =
  pred_yes

names(rf_feedprocess_pred) = "feedprocess_yes"

plot(rf_feedprocess_pred)


# Variable importance
varimp_feedprocess =
  as.data.frame(
    rf_feedprocess$finalModel$variable.importance)

names(varimp_feedprocess) = "Importance"

varimp_feedprocess$Variable =
  rownames(
    varimp_feedprocess)

varimp_feedprocess =
  varimp_feedprocess[
    order(
      varimp_feedprocess$Importance,
      decreasing = TRUE),]

head(varimp_feedprocess)


# Performance summary
results_feedprocess = data.frame(
  Implement = "Feed Processing",
  AUC = as.numeric(auc(roc_obj_feedprocess)),
  BalancedAccuracy = cm_feedprocess$byClass["Balanced Accuracy"],
  Sensitivity = cm_feedprocess$byClass["Sensitivity"],
  Specificity = cm_feedprocess$byClass["Specificity"])


# RANDOM FOREST FOR POST-HARVEST------------------------------------------------

# Prepare data
data_postharvest = cell_summary[, c(
  "PostHarvest",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_postharvest = na.omit(data_postharvest)

data_postharvest[, 2:6] =
  randomForest::na.roughfix(
    data_postharvest[, 2:6])


# Check class balance
table(data_postharvest$PostHarvest)

prop.table(table(data_postharvest$PostHarvest))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_postharvest = train(
  PostHarvest ~ .,
  data = data_postharvest,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_postharvest$bestTune


# Predictions from CV
pred = rf_postharvest$pred %>%
  filter(
    mtry == rf_postharvest$bestTune$mtry,
    min.node.size == rf_postharvest$bestTune$min.node.size)


# ROC and AUC
roc_obj_postharvest =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_postharvest,
  col = "blue",
  main = "ROC Curve (Post-Harvest)")

auc(roc_obj_postharvest)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_postharvest,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_postharvest =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_postharvest

cm_postharvest_df =
  as.data.frame(
    cm_postharvest$table)

perf_postharvest_df =
  data.frame(
    Metric =
      names(
        cm_postharvest$overall),
    Value =
      as.numeric(
        cm_postharvest$overall))

auc(roc_obj_postharvest)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_postharvest$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]

rf_postharvest_pred =
  rast(
    stacked[[1]])

values(
  rf_postharvest_pred) =
  pred_yes

names(rf_postharvest_pred) = "postharvest_yes"

plot(rf_postharvest_pred)


# Variable importance
varimp_postharvest =
  as.data.frame(
    rf_postharvest$finalModel$variable.importance)

names(varimp_postharvest) = "Importance"

varimp_postharvest$Variable =
  rownames(
    varimp_postharvest)

varimp_postharvest =
  varimp_postharvest[
    order(
      varimp_postharvest$Importance,
      decreasing = TRUE),]

head(varimp_postharvest)


# Performance summary
results_postharvest = data.frame(
  Implement = "Post-Harvest",
  AUC = as.numeric(auc(roc_obj_postharvest)),
  BalancedAccuracy = cm_postharvest$byClass["Balanced Accuracy"],
  Sensitivity = cm_postharvest$byClass["Sensitivity"],
  Specificity = cm_postharvest$byClass["Specificity"])


# RANDOM FOREST FOR HARVESTING--------------------------------------------------

# Prepare data
data_harvesting = cell_summary[, c(
  "Harvesting",
  "ruthenberg",
  "llr",
  "rain_cv",
  "value_prod",
  "market")]

data_harvesting = na.omit(data_harvesting)

data_harvesting[, 2:6] =
  randomForest::na.roughfix(
    data_harvesting[, 2:6])


# Check class balance
table(data_harvesting$Harvesting)

prop.table(table(data_harvesting$Harvesting))


# Parallel processing
cl = makePSOCKcluster(
  parallel::detectCores() - 1)

registerDoParallel(cl)

rf_harvesting = train(
  Harvesting ~ .,
  data = data_harvesting,
  method = "ranger",
  trControl = ctrl_random,
  tuneGrid = tune_grid,
  metric = "ROC",
  num.trees = 500,
  importance = "permutation")

stopCluster(cl)
registerDoSEQ()


# Check results
rf_harvesting$bestTune


# Predictions from CV
pred = rf_harvesting$pred %>%
  filter(
    mtry == rf_harvesting$bestTune$mtry,
    min.node.size == rf_harvesting$bestTune$min.node.size)


# ROC and AUC
roc_obj_harvesting =
  roc(
    pred$obs,
    pred$yes)

plot(
  roc_obj_harvesting,
  col = "blue",
  main = "ROC Curve (Harvesting)")

auc(roc_obj_harvesting)


# Optimal threshold
opt_thresh =
  as.numeric(
    coords(
      roc_obj_harvesting,
      "best",
      ret = "threshold"))

opt_thresh


# Confusion matrix
pred$class_pred =
  ifelse(
    pred$yes > opt_thresh,
    "yes",
    "no")

cm_harvesting =
  confusionMatrix(
    factor(
      pred$class_pred,
      levels = c("no", "yes")),
    factor(
      pred$obs,
      levels = c("no", "yes")),
    positive = "yes")

cm_harvesting

cm_harvesting_df =
  as.data.frame(
    cm_harvesting$table)

perf_harvesting_df =
  data.frame(
    Metric =
      names(
        cm_harvesting$overall),
    Value =
      as.numeric(
        cm_harvesting$overall))

auc(roc_obj_harvesting)


# Spatial predictions
pred_yes =
  rep(
    NA,
    ncell(stacked[[1]]))

pred_yes[!na_mask] =
  predict(
    rf_harvesting$finalModel,
    data = stacked_df[!na_mask, ]
  )$predictions[, "yes"]

rf_harvesting_pred =
  rast(
    stacked[[1]])

values(
  rf_harvesting_pred) =
  pred_yes

names(rf_harvesting_pred) = "harvesting_yes"

plot(rf_harvesting_pred)


# Variable importance
varimp_harvesting =
  as.data.frame(
    rf_harvesting$finalModel$variable.importance)

names(varimp_harvesting) = "Importance"

varimp_harvesting$Variable =
  rownames(
    varimp_harvesting)

varimp_harvesting =
  varimp_harvesting[
    order(
      varimp_harvesting$Importance,
      decreasing = TRUE),]

head(varimp_harvesting)


# Performance summary
results_harvesting = data.frame(
  Implement = "Harvesting",
  AUC = as.numeric(auc(roc_obj_harvesting)),
  BalancedAccuracy = cm_harvesting$byClass["Balanced Accuracy"],
  Sensitivity = cm_harvesting$byClass["Sensitivity"],
  Specificity = cm_harvesting$byClass["Specificity"])




results_all = rbind(
  results_tractor,
  results_landprep,
  results_planting,
  results_spraying,
  results_transport,
  results_fertilization,
  results_feedprocess,
  results_postharvest,
  results_harvesting
)

rownames(results_all) = NULL

results_all[, 2:5] =
  round(results_all[, 2:5], 3)

results_all


# FINAL SPATIAL OBJECT----------------------------------------------------------

data_spatial = vect(
  data,
  geom = c("longitude", "latitude"),
  crs = "EPSG:4326")


# PUBLICATION-READY PLOTS-------------------------------------------------------


# APENDIX 2 --------------------------------------------------------------------

tractor_yes =
  data_spatial[data_spatial$Tractor == "yes"]

landprep_yes =
  data_spatial[data_spatial$LandPrep == "yes"]

planting_yes =
  data_spatial[data_spatial$Planting == "yes"]

spraying_yes =
  data_spatial[data_spatial$Spraying == "yes"]

transport_yes =
  data_spatial[data_spatial$Transport == "yes"]

fertilization_yes =
  data_spatial[data_spatial$Fertilization == "yes"]

feedprocess_yes =
  data_spatial[data_spatial$Feed.process == "yes"]

postharvest_yes =
  data_spatial[data_spatial$Post.harvest == "yes"]

harvesting_yes =
  data_spatial[data_spatial$Harvesting == "yes"]


# Tractor

p1 = ggplot() +
  ggtitle("A - Tractor") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = tractor_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


# Land preparation

p2 = ggplot() +
  ggtitle("B - Land preparation") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = landprep_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


# Planting

p3 = ggplot() +
  ggtitle("C - Planting") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = planting_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


# Fertilization

p4 = ggplot() +
  ggtitle("D - Fertilizing") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = fertilization_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


# Spraying

p5 = ggplot() +
  ggtitle("E - Spraying") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = spraying_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


# Harvesting
  
p6 = ggplot() +
  ggtitle("F - Harvesting") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = harvesting_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


# Post-harvest

p7 = ggplot() +
  ggtitle("G - Post-harvest") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = postharvest_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


# Feed processing

p8 = ggplot() +
  ggtitle("H - Feed processing") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = feedprocess_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


# Transport

p9 = ggplot() +
  ggtitle("I - Transport") +
  geom_spatvector(
    data = zim,
    fill = NA,
    linewidth = 0.5,
    colour = "black") +
  geom_spatvector(
    data = transport_yes,
    shape = 21,
    fill = "#E6A500",
    alpha = 0.4,
    size = 3) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "bottom",
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.key.size = unit(1, "cm"),
        plot.margin = ggplot2::margin(10, 10, 10, 10))


APP2 =
  ggarrange(
    p1, p2, p3,
    p4, p5, p6,
    p7, p8, p9,
    ncol = 3,
    nrow = 3)


APP2 = ggdraw(APP2) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(20, 20, 20, 20))
ggsave(
  filename = "Outputs/Appendix 2.jpeg",
  plot = APP2,
  units = "cm",
  width = 55,
  height = 55,
  dpi = 320)


# FIGURE 4 ---------------------------------------------------------------------

rf_tractor_pred_df = as.data.frame(rf_tractor_pred, xy = TRUE)

p10 = ggplot() + ggtitle("A - Tractor") +
  geom_tile(data = na.omit(rf_tractor_pred_df), aes(x = x, y = y, fill = tractor_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno",
                       guide = guide_colorbar(barwidth = unit(12, "cm"),
                         barheight = unit(0.6, "cm"))) +
  theme_bw() + labs(fill = "Probability of occurence     ") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.position = "bottom",
        legend.key.size = unit(1, 'cm'),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


rf_landprep_pred_df = as.data.frame(rf_landprep_pred, xy = TRUE)

p11 = ggplot() + ggtitle("B - Land preparation") +
  geom_tile(data = na.omit(rf_landprep_pred_df), aes(x = x, y = y, fill = landprep_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability of occurence (%)     ") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "none",
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


rf_planting_pred_df = as.data.frame(rf_planting_pred, xy = TRUE)

p12 = ggplot() + ggtitle("C - Planting") +
  geom_tile(data = na.omit(rf_planting_pred_df), aes(x = x, y = y, fill = planting_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability of occurence (%)") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "none",
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


rf_fertilization_pred_df = as.data.frame(rf_fertilization_pred, xy = TRUE)

p13 = ggplot() + ggtitle("D - Fertilizing") +
  geom_tile(data = na.omit(rf_fertilization_pred_df), aes(x = x, y = y, fill = fertilization_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability of occurence (%)") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "none",
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


rf_spraying_pred_df = as.data.frame(rf_spraying_pred, xy = TRUE)

p14 = ggplot() + ggtitle("E - Spraying") +
  geom_tile(data = na.omit(rf_spraying_pred_df), aes(x = x, y = y, fill = spraying_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability of occurence (%)") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "none",
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


rf_harvesting_pred_df = as.data.frame(rf_harvesting_pred, xy = TRUE)

p15= ggplot() + ggtitle("F - Harvesting") +
  geom_tile(data = na.omit(rf_harvesting_pred_df), aes(x = x, y = y, fill = harvesting_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability of occurence (%)") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "none",
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


rf_postharvest_pred_df = as.data.frame(rf_postharvest_pred, xy = TRUE)

p16 = ggplot() + ggtitle("G - Post-harvest") +
  geom_tile(data = na.omit(rf_postharvest_pred_df), aes(x = x, y = y, fill = postharvest_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability of occurence (%)") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "none",
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


rf_feedprocess_pred_df = as.data.frame(rf_feedprocess_pred, xy = TRUE)

p17 = ggplot() + ggtitle("G - Feed processing") +
  geom_tile(data = na.omit(rf_feedprocess_pred_df), aes(x = x, y = y, fill = feedprocess_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability of occurence (%)") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "none",
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


rf_transport_pred_df = as.data.frame(rf_transport_pred, xy = TRUE)

p18 = ggplot() + ggtitle("I - Transport") +
  geom_tile(data = na.omit(rf_transport_pred_df), aes(x = x, y = y, fill = transport_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability of occurence (%)") +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        axis.title = element_blank(),
        axis.text.y = element_text(angle = 90, hjust = 0.5, size = 20),
        axis.text.x = element_text(size = 20),
        legend.position = "none",
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 


g_legend = function(a.gplot){
  tmp = ggplot_gtable(ggplot_build(a.gplot))
  leg = which(sapply(tmp$grobs, function(x) x$name) == "guide-box")
  legend = tmp$grobs[[leg]]
  return(legend)}

mylegend = g_legend(p10)


FIG4 = grid.arrange(arrangeGrob(p10 + theme(legend.position = "none"),
                                p11, p12,
                                p13, p14, p15,
                                p16, p17, p18,
                                nrow = 3, ncol = 3),
                    mylegend, nrow = 2, heights = c(30, 1.5))

FIG4 = ggdraw(FIG4) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(20, 20, 20, 20))

ggsave(
  filename = "Outputs/Figure 4.jpeg",
  plot = FIG4,
  units = "cm",
  width = 55,
  height = 55,
  dpi = 320)


# FIGURE 5 ---------------------------------------------------------------------

p19 = ggplot(varimp_tractor, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("A - Tractor") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


p20 = ggplot(varimp_landprep, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("B - Land preparation") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


p21 = ggplot(varimp_planting, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("C - Planting") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


p22 = ggplot(varimp_fertilization, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("D - Fertilizing") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


p23 = ggplot(varimp_spraying, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("E - Spraying") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


p24 = ggplot(varimp_harvesting, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("F - Harvesting") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


p25 = ggplot(varimp_postharvest, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("G - Post-harvest") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


p26 = ggplot(varimp_feedprocess, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("H - Feed processing") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


p27 = ggplot(varimp_transport, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "ERV",
                              "ruthenberg" = "RTB",
                              "value_prod" = "VPD",
                              "llr" = "LLR",
                              "market" = "MKT")) +
  xlab("") + ylab("") + 
  ggtitle("I - Transport") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()


FIG5 =
  ggarrange(
    p19, p20, p21,
    p22, p23, p24,
    p25, p26, p27,
    ncol = 3,
    nrow = 3)

FIG5

x.grob = textGrob("Importance", gp = gpar(fontface = "bold", fontsize = 30))

FIG5 = ggdraw(arrangeGrob(FIG5, bottom = x.grob)) +
  theme(plot.margin = ggplot2::margin(10, 10, 10, 10))

FIG5 = ggdraw(FIG5) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(20, 20, 20, 20))

ggsave(
  filename = "Outputs/Figure 5.jpeg",
  plot = FIG5,
  units = "cm",
  width = 55,
  height = 45,
  dpi = 320)


# APPENDIX 9 -------------------------------------------------------------------

predictors_orig =
  as.data.frame(
    niche_mech,
    cells = TRUE,
    xy = FALSE,
    na.rm = FALSE)

names(predictors_orig)[1] = "cell_id"

names(predictors_orig)[2:6] =
  paste0(names(predictors_orig)[2:6], "_orig")

cell_summary =
  left_join(
    cell_summary,
    predictors_orig,
    by = "cell_id")


kruskal.test(rain_cv_orig ~ Tractor, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$Tractor,
                     p.adjust.method = "BH")

p28 = ggplot(cell_summary, aes(x = Tractor, y = rain_cv_orig, fill = Tractor)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("A - Tractor") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv_orig ~ LandPrep, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$LandPrep,
                     p.adjust.method = "BH")

p29 = ggplot(cell_summary, aes(x = LandPrep, y = rain_cv_orig, fill = LandPrep)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("B - Land preparation") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv_orig ~ Planting, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$Planting,
                     p.adjust.method = "BH")

p30 = ggplot(cell_summary, aes(x = Planting, y = rain_cv_orig, fill = Planting)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("C - Planting") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv_orig ~ Fertilization, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$Fertilization,
                     p.adjust.method = "BH")

p31 = ggplot(cell_summary, aes(x = Fertilization, y = rain_cv_orig, fill = Fertilization)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("D - Fertilizing") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv_orig ~ Spraying, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$Spraying,
                     p.adjust.method = "BH")

p32 = ggplot(cell_summary, aes(x = Spraying, y = rain_cv_orig, fill = Spraying)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("E - Spraying") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv_orig ~ Harvesting, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$Harvesting,
                     p.adjust.method = "BH")

p33 = ggplot(cell_summary, aes(x = Harvesting, y = rain_cv_orig, fill = Harvesting)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("F - Harvesting") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv_orig ~ PostHarvest, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$PostHarvest,
                     p.adjust.method = "BH")

p34 = ggplot(cell_summary, aes(x = PostHarvest, y = rain_cv_orig, fill = PostHarvest)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("G - Post-harvest") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv_orig ~ FeedProcess, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$FeedProcess,
                     p.adjust.method = "BH")

p35 = ggplot(cell_summary, aes(x = FeedProcess, y = rain_cv_orig, fill = FeedProcess)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("H - Feed processing") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(rain_cv_orig ~ Transport, data = cell_summary)

pairwise.wilcox.test(cell_summary$rain_cv_orig,
                     cell_summary$Transport,
                     p.adjust.method = "BH")

p36 = ggplot(cell_summary, aes(x = Transport, y = rain_cv_orig, fill = Transport)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("I - Transport") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


APP9 =
  ggarrange(
    p28, p29, p30,
    p31, p32, p33,
    p34, p35, p36,
    ncol = 3,
    nrow = 3)

APP9

y.grob = textGrob("Early growing season rainfall variability (%)", rot = 90, gp = gpar(fontface = "bold", fontsize = 30))

APP9 = ggdraw(arrangeGrob(APP9, left = y.grob)) +
  theme(plot.margin = ggplot2::margin(10, 10, 10, 10))

APP9 = ggdraw(APP9) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(20, 20, 20, 20))


ggsave(
  filename = "Outputs/Appendix 9.jpeg",
  plot = APP9,
  units = "cm",
  width = 55,
  height = 45,
  dpi = 320)


# APPENDIX 10 ------------------------------------------------------------------

kruskal.test(value_prod_orig ~ Tractor, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$Tractor,
                     p.adjust.method = "BH")

p37 = ggplot(cell_summary, aes(x = Tractor, y = value_prod_orig/1000, fill = Tractor)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("A - Tractor") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod_orig ~ LandPrep, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$LandPrep,
                     p.adjust.method = "BH")

p38 = ggplot(cell_summary, aes(x = LandPrep, y = value_prod_orig/1000, fill = LandPrep)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("B - Land preparation") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod_orig ~ Planting, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$Planting,
                     p.adjust.method = "BH")

p39 = ggplot(cell_summary, aes(x = Planting, y = value_prod_orig/1000, fill = Planting)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("C - Planting") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod_orig ~ Fertilization, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$Fertilization,
                     p.adjust.method = "BH")

p40 = ggplot(cell_summary, aes(x = Fertilization, y = value_prod_orig/1000, fill = Fertilization)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("D - Fertilizing") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod_orig ~ Spraying, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$Spraying,
                     p.adjust.method = "BH")

p41 = ggplot(cell_summary, aes(x = Spraying, y = value_prod_orig/1000, fill = Spraying)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("E - Spraying") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod_orig ~ Harvesting, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$Harvesting,
                     p.adjust.method = "BH")

p42 = ggplot(cell_summary, aes(x = Harvesting, y = value_prod_orig/1000, fill = Harvesting)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("F - Harvesting") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod_orig ~ PostHarvest, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$PostHarvest,
                     p.adjust.method = "BH")

p43 = ggplot(cell_summary, aes(x = PostHarvest, y = value_prod_orig/1000, fill = PostHarvest)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("G - Post-harvest") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod_orig ~ FeedProcess, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$FeedProcess,
                     p.adjust.method = "BH")

p44 = ggplot(cell_summary, aes(x = FeedProcess, y = value_prod_orig/1000, fill = FeedProcess)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("H - Feed processing") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


kruskal.test(value_prod_orig ~ Transport, data = cell_summary)

pairwise.wilcox.test(cell_summary$value_prod_orig,
                     cell_summary$Transport,
                     p.adjust.method = "BH")

p45 = ggplot(cell_summary, aes(x = Transport, y = value_prod_orig/1000, fill = Transport)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("yes","no")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#E6A500")) +
  scale_y_log10(expand = expansion(mult = c(0.05, 0.1))) +
  ylab("") + xlab("") +
  ggtitle("I - Transport") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


APP10 =
  ggarrange(
    p37, p38, p39,
    p40, p41, p42,
    p43, p44, p45,
    ncol = 3,
    nrow = 3)

APP10

y.grob = textGrob("Value of production (Thousand USD)", rot = 90, gp = gpar(fontface = "bold", fontsize = 30))

APP10 = ggdraw(arrangeGrob(APP10, left = y.grob)) +
  theme(plot.margin = ggplot2::margin(10, 10, 10, 10))

APP10 = ggdraw(APP10) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(20, 20, 20, 20))


ggsave(
  filename = "Outputs/Appendix 10.jpeg",
  plot = APP10,
  units = "cm",
  width = 55,
  height = 45,
  dpi = 320)


# Figure 6 ---------------------------------------------------------------------

pred_dom = c(rf_tractor_pred, rf_landprep_pred, rf_planting_pred,
             rf_fertilization_pred, rf_spraying_pred, rf_harvesting_pred,
             rf_postharvest_pred, rf_feedprocess_pred, rf_transport_pred,
             niche)


pred_dom_df = as.data.frame(
  pred_dom,
  xy = FALSE,
  na.rm = TRUE)


p46 = ggplot(pred_dom_df, aes(x = Domain, y = tractor_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("A - Tractor") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


p47 = ggplot(pred_dom_df, aes(x = Domain, y = landprep_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("B - Land preparation") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


p48 = ggplot(pred_dom_df, aes(x = Domain, y = planting_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("C - Planting") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


p49 = ggplot(pred_dom_df, aes(x = Domain, y = fertilization_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("D - Fertilizing") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


p50 = ggplot(pred_dom_df, aes(x = Domain, y = spraying_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("E - Spraying") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


p51 = ggplot(pred_dom_df, aes(x = Domain, y = harvesting_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("F - Harvesting") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


p52 = ggplot(pred_dom_df, aes(x = Domain, y = postharvest_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("G - Post-harvest") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


p53 = ggplot(pred_dom_df, aes(x = Domain, y = feedprocess_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("H - Feed processing") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


p54 = ggplot(pred_dom_df, aes(x = Domain, y = transport_yes, fill = Domain)) + 
  ggdist::stat_halfeye(adjust = 0.6, width = 0.6, .width = 0, justification = -.4, point_colour = NA, alpha = 0.8, color = "black") + 
  geom_point(shape = 21, size = 0.5, alpha = 0.3, position = position_jitter(seed = 1, width = .15)) + 
  geom_boxplot(width = .3, outlier.shape = NA, alpha = 0.5, size = 1) +
  stat_compare_means(comparisons = list(c("1","2"), c("1","3"), c("2","3")),
                     method = "wilcox.test", label = "p.signif",
                     size = 8, bracket.size = 0.8) +
  scale_fill_manual(values = c("#781C6D", "#ED6925", "#F7D13D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1))) +
  scale_x_discrete(labels = c("1" = "Favourable", "2" = "Extensive", "3" = "Risky")) +
  ylab("") + xlab("") +
  ggtitle("I - Transport") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0, size = 32, face = "bold", margin = ggplot2::margin(0, 0, 10, 0)),
        legend.position = "none",
        axis.text = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_cartesian(clip = "off")


FIG6 =
  ggarrange(
    p46, p47, p48,
    p49, p50, p51,
    p52, p53, p54,
    ncol = 3,
    nrow = 3)


x.grob = textGrob("Domain", gp = gpar(fontface = "bold", fontsize = 30))

y.grob = textGrob("Probability of occurence", rot = 90, gp = gpar(fontface = "bold", fontsize = 30))

FIG6 = ggdraw(arrangeGrob(FIG6, bottom = x.grob, left = y.grob)) +
  theme(plot.margin = ggplot2::margin(10, 10, 10, 10))

FIG6 = ggdraw(FIG6) + theme(plot.background = element_rect(fill = "white", color = NA),
                            plot.margin = ggplot2::margin(20, 20, 20, 20))


ggsave(
  filename = "Outputs/Figure 6.jpeg",
  plot = FIG6,
  units = "cm",
  width = 55,
  height = 45,
  dpi = 320)


# APPENDIX 8 -------------------------------------------------------------------

# Extract predicted probabilities
probabilities = data.frame(
  Tractor            = values(rf_tractor_pred),
  `Land preparation` = values(rf_landprep_pred),
  Planting           = values(rf_planting_pred),
  Fertilizing        = values(rf_fertilization_pred),
  Spraying           = values(rf_spraying_pred),
  Harvesting         = values(rf_harvesting_pred),
  `Post-harvest`     = values(rf_postharvest_pred),
  `Feed processing`  = values(rf_feedprocess_pred),
  Transport          = values(rf_transport_pred))

# Remove non-agricultural cells (already NA)
probabilities = na.omit(probabilities)

# Convert to long format
probabilities_long =
  pivot_longer(
    probabilities,
    cols = everything(),
    names_to = "Implement",
    values_to = "Probability")

probabilities_long$Implement <- factor(
  probabilities_long$Implement,
  levels = c(
    "tractor_yes",
    "landprep_yes",
    "transport_yes",
    "postharvest_yes",
    "planting_yes",
    "fertilization_yes",
    "harvesting_yes",
    "feedprocess_yes",
    "spraying_yes"),
  labels = c(
    "Tractor",
    "Land preparation",
    "Transport",
    "Post-harvest",
    "Planting",
    "Fertilization",
    "Harvesting",
    "Feed processing",
    "Spraying"))


ggplot(
  probabilities_long,
  aes(x = Probability, colour = Implement)) +
  stat_ecdf(linewidth = 1.2) +
  geom_hline(yintercept = 0.5, linetype = "dashed", colour = "grey40", linewidth = 1.5) +
  scale_x_continuous(limits = c(0,1), expand = c(0,0)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_colour_viridis_d(option = "inferno", begin = 0.05, end = 0.85) +
  labs(
    x = "Predicted probability of occurrence",
    y = "Cumulative share of agricultural land (%)") +
  theme_bw() +
  theme(
    legend.title = element_blank(),
    legend.text = element_text(size = 24),
    legend.position = c(0.85, 0.15), legend.justification = c(0.85, 0.15),
    legend.background = element_rect(color = "black", fill = "white"),
    axis.text = element_text(size = 24),
    axis.title.x = element_text(size = 28, face = "bold", margin = ggplot2::margin(10, 0, 0, 0)),
    axis.title.y = element_text(size = 28, face = "bold", margin = ggplot2::margin(0, 10, 0, 0)),
    plot.margin = ggplot2::margin(10, 10, 10, 10))

ggsave("Outputs/Appendix 8.jpeg", units = "cm", width = 40, height = 30, dpi = 320)


# Median predicted probability (50% of cropland)
median_probability = sapply(
  list(
    Tractor            = values(rf_tractor_pred),
    `Land preparation` = values(rf_landprep_pred),
    Planting           = values(rf_planting_pred),
    Fertilizing        = values(rf_fertilization_pred),
    Spraying           = values(rf_spraying_pred),
    Harvesting         = values(rf_harvesting_pred),
    `Post-harvest`     = values(rf_postharvest_pred),
    `Feed processing`  = values(rf_feedprocess_pred),
    Transport          = values(rf_transport_pred)),
  function(x) median(x, na.rm = TRUE))

round(median_probability, 2)


# TABLES -----------------------------------------------------------------------

# TABLE 2 ----------------------------------------------------------------------

farm_summary_domain = farm_summary_domain %>%
  mutate(
    Implement = recode(
      Implement,
      "Feed.process" = "Feed processing",
      "Post.harvest" = "Post-harvest",
      "LandPrep" = "Land preparation"))

cell_summary_domain = cell_summary_domain %>%
  mutate(
    Implement = recode(
      Implement,
      "FeedProcess" = "Feed processing",
      "PostHarvest" = "Post-harvest",
      "LandPrep" = "Land preparation"))

table2 = farm_summary_domain %>%
  left_join(
    cell_summary_domain,
    by = c("Domain", "Implement")) %>%
  arrange(
    factor(
      Implement,
      levels = c(
        "Tractor",
        "Land preparation",
        "Planting",
        "Fertilization",
        "Spraying",
        "Harvesting",
        "Post-harvest",
        "Feed processing",
        "Transport")),
    Domain)

write.xlsx(table2, "Outputs/Table 2.xlsx")


# Appendix 1 -------------------------------------------------------------------

data$Feed.process = ifelse(data$Feed.process == "yes", 1, 0)
data$Fertilization = ifelse(data$Fertilization == "yes", 1, 0)
data$Harvesting = ifelse(data$Harvesting == "yes", 1, 0)
data$LandPrep = ifelse(data$LandPrep == "yes", 1, 0)
data$Planting = ifelse(data$Planting == "yes", 1, 0)
data$Post.harvest = ifelse(data$Post.harvest == "yes", 1, 0)
data$Spraying = ifelse(data$Spraying == "yes", 1, 0)
data$Tractor = ifelse(data$Tractor == "yes", 1, 0)
data$Transport = ifelse(data$Transport == "yes", 1, 0)

table_total = data[, c(2, 9:12, 14:18)] %>%
  tbl_summary(
    by = province, 
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     all_categorical() ~ "{n}"),
    digits = all_continuous() ~ 2,
    missing = "no")%>%
  add_overall()

table_total

table_total = as_tibble(table_total)

write.xlsx(table_total, "Outputs/Appendix 1.xlsx")


# Appendix 7 -------------------------------------------------------------------

cm_tractor_df$Implement = "Tractor"
cm_tractor_df = cm_tractor_df[, c("Implement", names(cm_tractor_df)[1:(ncol(cm_tractor_df)-1)])]

cm_landprep_df$Implement = "Land preparation"
cm_landprep_df = cm_landprep_df[, c("Implement", names(cm_landprep_df)[1:(ncol(cm_landprep_df)-1)])]

cm_planting_df$Implement = "Planting"
cm_planting_df = cm_planting_df[, c("Implement", names(cm_planting_df)[1:(ncol(cm_planting_df)-1)])]

cm_fertilization_df$Implement = "Fertilizing"
cm_fertilization_df = cm_fertilization_df[, c("Implement", names(cm_fertilization_df)[1:(ncol(cm_fertilization_df)-1)])]

cm_spraying_df$Implement = "Spraying"
cm_spraying_df = cm_spraying_df[, c("Implement", names(cm_spraying_df)[1:(ncol(cm_spraying_df)-1)])]

cm_harvesting_df$Implement = "Harvesting"
cm_harvesting_df = cm_harvesting_df[, c("Implement", names(cm_harvesting_df)[1:(ncol(cm_harvesting_df)-1)])]

cm_postharvest_df$Implement = "Post-harvest"
cm_postharvest_df = cm_postharvest_df[, c("Implement", names(cm_postharvest_df)[1:(ncol(cm_postharvest_df)-1)])]

cm_feedprocess_df$Implement = "Feed processing"
cm_feedprocess_df = cm_feedprocess_df[, c("Implement", names(cm_feedprocess_df)[1:(ncol(cm_feedprocess_df)-1)])]

cm_transport_df$Implement = "Transport"
cm_transport_df = cm_transport_df[, c("Implement", names(cm_transport_df)[1:(ncol(cm_transport_df)-1)])]

cm_implements = rbind(cm_tractor_df, cm_landprep_df, cm_planting_df,
                      cm_fertilization_df, cm_spraying_df, cm_harvesting_df,
                      cm_postharvest_df, cm_feedprocess_df, cm_transport_df)

write.xlsx(cm_implements, "Outputs/cm_implements.xlsx")


# Appendix 6 -------------------------------------------------------------------

perf_tractor_df$Implement = "Tractor"
perf_tractor_df = perf_tractor_df[, c("Implement", names(perf_tractor_df)[1:(ncol(perf_tractor_df)-1)])]

perf_landprep_df$Implement = "Land preparation"
perf_landprep_df = perf_landprep_df[, c("Implement", names(perf_landprep_df)[1:(ncol(perf_landprep_df)-1)])]

perf_planting_df$Implement = "Planting"
perf_planting_df = perf_planting_df[, c("Implement", names(perf_planting_df)[1:(ncol(perf_planting_df)-1)])]

perf_fertilization_df$Implement = "Fertilizing"
perf_fertilization_df = perf_fertilization_df[, c("Implement", names(perf_fertilization_df)[1:(ncol(perf_fertilization_df)-1)])]

perf_spraying_df$Implement = "Spraying"
perf_spraying_df = perf_spraying_df[, c("Implement", names(perf_spraying_df)[1:(ncol(perf_spraying_df)-1)])]

perf_harvesting_df$Implement = "Harvesting"
perf_harvesting_df = perf_harvesting_df[, c("Implement", names(perf_harvesting_df)[1:(ncol(perf_harvesting_df)-1)])]

perf_postharvest_df$Implement = "Post-harvest"
perf_postharvest_df = perf_postharvest_df[, c("Implement", names(perf_postharvest_df)[1:(ncol(perf_postharvest_df)-1)])]

perf_feedprocess_df$Implement = "Feed processing"
perf_feedprocess_df = perf_feedprocess_df[, c("Implement", names(perf_feedprocess_df)[1:(ncol(perf_feedprocess_df)-1)])]

perf_transport_df$Implement = "Transport"
perf_transport_df = perf_transport_df[, c("Implement", names(perf_transport_df)[1:(ncol(perf_transport_df)-1)])]

perf_implements = rbind(perf_tractor_df, perf_landprep_df, perf_planting_df, 
                        perf_fertilization_df, perf_spraying_df, perf_harvesting_df,
                        perf_postharvest_df, perf_feedprocess_df, perf_transport_df)

write.xlsx(perf_implements, "Outputs/perf_implements.xlsx")


# FOR GRAPHICAL ABSTRACT--------------------------------------------------------

niche_df = as.data.frame(niche, xy = TRUE)

niche_df$Domain = as.factor(niche_df$Domain)

ggplot() + ggtitle("A") +
  geom_tile(data = na.omit(niche_df), aes(x = x, y = y, fill = Domain), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 1, color = "black") +
  scale_fill_manual(values = c("1" = "#781C6D", "2" = "#ED6925", "3" = "#F7D13D"),
    labels = c("Favourable", "Extensive", "Risky"),
    name = "Recommendation\ndomain",
    na.value = "black") +
  theme_bw() + labs(fill = "Domain") +
  theme(plot.title = element_blank(),
        axis.title = element_blank(),
        axis.text = element_blank(),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 16),
        legend.position = "right", 
        legend.background = element_blank(),
        legend.key.size = unit(1.5, 'cm'),
        axis.ticks = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 

ggsave("Outputs/Figure_abstract_1.jpeg", units="cm", width = 27, height = 20, dpi = 320)


ggplot() + ggtitle("A - Tractor") +
  geom_tile(data = na.omit(rf_tractor_pred_df), aes(x = x, y = y, fill = tractor_yes), alpha = 0.8) +
  geom_spatvector(data = zim, fill = NA, linewidth = 0.5, color = "black") +
  scale_fill_viridis_c(option = "inferno") +
  theme_bw() + labs(fill = "Probability\nof occurence\n") +
  theme(plot.title = element_blank(),
        axis.title = element_blank(),
        axis.text = element_blank(),
        legend.title = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 20),
        legend.position = "right",
        legend.key.size = unit(1, 'cm'),
        axis.ticks = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) 

ggsave("Outputs/Figure_abstract_2.jpeg", units="cm", width = 27, height = 20, dpi = 320)


ggplot(varimp_tractor, aes(x = reorder(Variable, Importance), y = Importance)) + 
  geom_bar(stat = 'identity', fill = "#E6A500", width = .6, color = "black", alpha = 0.8) +
  scale_x_discrete(labels = c("rain_cv" = "early growing season\nrainfall variability",
                              "ruthenberg" = "ruthenberg coefficient",
                              "value_prod" = "value of crop production",
                              "llr" = "land:labour ratio",
                              "market" = "market access")) +
  xlab("") + ylab("") + 
  ggtitle("A - Tractor") +
  theme_bw() +
  theme(plot.title = element_blank(),
        legend.position = "none",
        axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        axis.title = element_blank(),
        plot.margin = ggplot2::margin(10, 10, 10, 10)) +
  coord_flip()

ggsave("Outputs/Figure_abstract_3.jpeg", units="cm", width = 27, height = 20, dpi = 320)







