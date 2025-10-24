library(tidyverse)
library(dplyr)
library(data.table)
library(caret)
library(randomForest)
library(tictoc)
library(DataExplorer)
library(forcats)
library(naniar)
library(VIM)
library(MLmetrics)
library(caretEnsemble)
library(devtools)
library(DMwR)
library(pROC)
library(ggplot2)


originalDat <- read.csv("")
dat <- originalDat


height <- dat$height
sorted_height <- sort(height, na.last = NA)
head(sorted_height, 10)

dat$height[dat$height == 73.00] <- NA

age <- dat$age_visit
sorted_age <- sort(age, na.last = NA)
head(sorted_age, 10)

target_value <- 0.1971293
tolerance <- 1e-6  # Adjust the tolerance as needed
dat$age_visit[abs(dat$age_visit - target_value) < tolerance] <- NA

weight <- dat$weight
sorted_weight <- sort(weight, na.last = NA)
head(sorted_weight, 10)
sorted_weight2 <- sort(weight, decreasing = T, na.last = NA)
head(sorted_weight2, 10)

dat$weight[dat$weight == 18.70] <- NA

bmi <- dat$bmi
sorted_bmi <- sort(bmi, decreasing = T, na.last = NA)
head(sorted_bmi, 10)

target_value2 <- 149.18371
tolerance2 <- 1  # Adjust the tolerance as needed
dat$bmi[abs(dat$bmi - target_value2) < tolerance2] <- NA



dat <- dplyr::select(dat, -c("studyid", "record_id", "site", "DOB", "DOI", "DateV1", "Date_final_fu", "sxresdate",
                             "Final.FU.MH", "Predictors_v1", "pcsi_13to18_timestamp", "pcsi_8to12_timestamp", 
                             "V1.PROMIS", "V1.CLASS", "seizure_inj_time", "class_other2"))
numeric_cols <- c("inj_v1", "inj_finalfu", "inj_sxres", "anxiety_final_t", "dep_final_t", "age_visit", 
          "height", "weight", "bmi", "bess_total", "bess_double", "bess_single", "bess_tandem",          
          "conchx_num", "schl_miss_days", "exerretn_time", "exerretn_freq", "ex_vol_initial",
          "b1318_headache_b", "b1318_nausea_b", "b1318_balance_b", "b1318_dizzy_b", "b1318_fatig_b",
          "b1318_sleepmor_b", "b1318_drowsy_b", "b1318_sensligh_b", "b1318_noises_b", "b1318_irrit_b",
          "b1318_sad_b", "b1318_nervous_b", "b1318_emo_b", "b1318_slow_b", "b1318_foggy_b", "b1318_diffconc_b",
          "b1318_rememb_b", "b1318_visualprob_b", "b1318_confused_b", "b1318_clumsy_b", "b1318_answslow_b",
          "pcsi_total_preinj", "b1318_headache_c", "b1318_nausea_c", "b1318_balance_c", "b1318_dizzy_c",        
          "b1318_fatig_c", "b1318_sleepmor_c", "b1318_drowsy_c", "b1318_sensligh_c", "b1318_noises_c",
          "b1318_irrit_c", "b1318_sad_c", "b1318_nervous_c", "b1318_emo_c", "b1318_slow_c",
          "b1318_foggy_c", "b1318_diffconc_c", "b1318_rememb_c", "b1318_visualprob_c", "b1318_confused_c", 
          "b1318_clumsy_c", "b1318_answslow_c", "b1318_diff_current", "pcsi_score_current", "b812_headache_b", 
          "b812_nausea_b", "b812_balance_b", "b812_dizzy_b", "b812_fatig_b", "b812_drowsy_b", "b812_sensligh_b", 
          "b812_noises_b", "b812_irrit_b", "b812_sad_b", "b812_nervous_b", "b812_moveslow_b", "b812_thinkslow_b", 
          "b812_thinkclear_b", "b812_diffconc_b", "b812_remember_b", "b812_blurry_b", "b812pcsiscore_b", 
          "b812_headache_c", "b812_nausea_c", "b812_balance_c", "b812_dizzy_c", "b812_fatig_c", "b812_drowsy_c", "b812_sensligh_c", "b812_noises_c", "b812_irrit_c", "b812_sad_c", "b812_nervous_c", "b812_moveslow_c", "b812_thinkslow_c", "b812_thinkclear_c", "b812_diffconc_c", 
          "b812_remember_c", "b812_blurry_c", "b812_differ_c", "b812pcsiscore_c", "PCSI_Pct_Max", "mob_t", "anx_t",               
           "dep_t", "fatigue_t",            
           "peer_t", "pain_t", "pain_intensity")        
dat <- dat %>% 
  mutate_at(vars(numeric_cols), as.numeric)  # na.rm removes NA
dat <- dat %>% 
  mutate_at(vars(-one_of(numeric_cols)), as.factor)  # na.rm removes NA


original_vars <- colnames(originalDat)
new_vars <- colnames(dat)
setdiff(original_vars, new_vars)

dat <- dplyr::select(dat,-c("anxiety_final_t", "anxiety_final_yn_t", "dep_final_t", "dep_final_yn_t"))


prop.table(table(dat$anx_or_dep_final_yn_t, useNA = "always"))
table(dat$anx_or_dep_final_yn_t, useNA = "always")

#remove subjects with NA for outcome variable
dat <- dat[!is.na(dat$anx_or_dep_final_yn_t), ]
table(dat$anx_or_dep_final_yn_t, useNA = "always")
prop.table(table(dat$anx_or_dep_final_yn_t, useNA = "always"))

# clean conchx_num
dat <- dat %>%
  mutate(conchx_num = ifelse(conc_hx_yn == 0, 0, conchx_num))

plot_intro(dat)
plot_correlation(dat, type = "discrete")

# remove high missings
high_missing_cols <- which(colMeans(is.na(dat)) >= 0.5) # columns w/ >50% missing data
(vars_to_remove <- names(dat)[high_missing_cols])  # Extract column names
datFiltered <- dat[, !(names(dat) %in% vars_to_remove)]

colSums(is.na(datFiltered)) # check for more NA's
gg_miss_var(datFiltered)

# feature variance
(nearzeros <- nearZeroVar(datFiltered, freqCut = 80/20, uniqueCut = 3)) # check features to see if any are not providing unique info (i.e., have no variance or very little variance)
summary(datFiltered[, nearzeros]) 
str(datFiltered[, nearzeros]) 
# remove due to low variance
# migraine hist 
# seizure 
# inj_sports 
# pcsi_13to18_complete
datFiltered <- dplyr::select(datFiltered,
                                    -c("migraine_his", "seizure_inj", "inj_sports_yn", "pcsi_13to18_complete", "class_subtroub___7"))
# colapse due to low factor level frequency
# age group
# amnesia
datFiltered <- datFiltered %>%
  mutate(age_group = fct_collapse(age_group, "0" = c("0", "1"), "1" = c("2")))
datFiltered <- datFiltered %>%
  mutate(amnesia_yn = fct_collapse(amnesia_yn, "0" = c("0"), "1" = c("1", "2")))
datFiltered <- datFiltered %>%
  mutate(conc_hx_num = fct_collapse(conc_hx_num, "0" = c("0"), "1" = c("1"), "2" = c("2", "3", "5")))
datFiltered <- datFiltered %>%
  mutate(inj_sport_type = fct_collapse(inj_sport_type, "1" = c("0", "4", "6", "8", "9", "12", "16", "20", "22", "28", "37"), 
                                       "0" = c("2", "7", "23", "30", "34", "38", "47", "54", "55", "57", "59", "65")))
summary(datFiltered$inj_sport_type)
summary(datFiltered$age_group)
summary(datFiltered$amnesia_yn)
summary(datFiltered$conc_hx_num)

# data partition
set.seed(66) 
index <- createDataPartition(datFiltered$anx_or_dep_final_yn_t, p=0.65, list=FALSE) # partition based on proportion of outcome
train_dat <- datFiltered[index,] 
test_dat <- datFiltered[-index,] 

cbind((table(train_dat$anx_or_dep_final_yn_t, useNA = "always")), #compare train and test sets
      (table(test_dat$anx_or_dep_final_yn_t, useNA = "always"))) 

cbind((prop.table(table(train_dat$anx_or_dep_final_yn_t, useNA = "no"))), # compare proportions 
      (prop.table(table(test_dat$anx_or_dep_final_yn_t, useNA = "no")))) 

### Train set imputation
###
# visualize missing data
gg_miss_var(train_dat)
# visualize missing data
train_dat <- train_dat %>%
  mutate(row_number = row_number())
ggplot(data = train_dat) +
  geom_miss_point(mapping = aes(y=inj_sxres, 
                                x=pcsi_score_current),
                  size = 5) + 
  labs(title = "Missing points",
       x = "Time to Symptom Resolution",
       y = "PCSI Total")

# KNN imputation
train_dat_imputed <- VIM::kNN(train_dat, k = 12) # k nearest neighbors for imputation
# use sqrt of sample size for k

# created imnputation indicator
train_dat_imputed <- train_dat_imputed %>%
  mutate(imputed = as.factor(ifelse(inj_sxres_imp == 1 | pcsi_score_current_imp == 1, "Imputed", "Original")))
summary(train_dat_imputed$imputed)
# visualize
ggplot(data = train_dat_imputed) +
  geom_point(mapping = aes(y = inj_sxres, 
                           x = pcsi_score_current, 
                           color = imputed), # Color by imputation indicator
             size = 5) + # Set dot size
  labs(title = "KNN Imputation (k=5)",
       x = "Time to Symptom Resolution",
       y = "PCSI Total",
       color = "Imputation Status") 


### Test set imputation
###
###
gg_miss_var(test_dat)
# visualize missing data
test_dat <- test_dat %>%
  mutate(row_number = row_number())
ggplot(data = test_dat) +
  geom_miss_point(mapping = aes(y=inj_sxres, 
                                x=pcsi_score_current),
                  size = 5) + 
  labs(title = "Missing points",
       x = "Time to Symptom Resolution",
       y = "PCSI Total")

# KNN imputation
test_dat_imputed <- VIM::kNN(test_dat, k = 9) # k nearest neighbors for imputation

# created imnputation indicator
test_dat_imputed <- test_dat_imputed %>%
  mutate(imputed = as.factor(ifelse(inj_sxres_imp == 1 | pcsi_score_current == 1, "Imputed", "Original")))
summary(test_dat_imputed$imputed)
# visualize
ggplot(data = test_dat_imputed) +
  geom_point(mapping = aes(y = inj_sxres, 
                           x = pcsi_score_current, 
                           color = imputed), # Color by imputation indicator
             size = 5) + # Set dot size
  labs(title = "KNN Imputation (k=5)",
       x = "Time to Symptom Resolution",
       y = "PCSI Total",
       color = "Imputation Status") 

# remove imp columns
train_dat_imputed <- train_dat_imputed %>%
  select(-ends_with("_imp"))
train_dat_imputed <- dplyr::select(train_dat_imputed, -c("imputed", "row_number", "conchx_num"))


# revisualize
plot_intro(train_dat)
plot_intro(train_dat_imputed)
plot_correlation(train_dat_imputed, type = "discrete")




### RFE 
###
### 
tic("RFE time 1")
subsets <- c(94)
# Recursive Feature Elimination: runs many models to identify which factors are used the most often
rfeCtrl <- rfeControl(functions = rfFuncs, #rf = random forests
                      method = "cv", # cross validation
                      number = 10, # number of k's for the cross validation
                      verbose = FALSE)
rfProfile <- rfe(x = train_dat_imputed[, -4], # remove suicide as a possible x 
                 y = train_dat_imputed$anx_or_dep_final_yn_t, 
                 sizes = subsets, # number of features included in the model
                 rfeControl = rfeCtrl)
rfProfile
toc() # 2 minutes
predictors(rfProfile) # print all the feature names in best model

# high importance
high_importance <- data.frame(feature = row.names(varImp(rfProfile))[1:93],
                              importance = varImp(rfProfile)[1:93, 1])
ggplot(data = high_importance, 
       aes(x = reorder(feature, -importance), y = importance, fill = feature)) +
  geom_bar(stat="identity") + labs(x = "Features", y = "Variable Importance") + 
  geom_text(aes(label = round(importance, 2)), vjust=1.6, color="white", size=4) + 
  theme_bw() + theme(legend.position = "none")

# print the variable importance
importance <- varImp(rfProfile, scale = FALSE)
print(importance)


importance$VarName <- rownames(importance) # make the varible name an actual column
importance_filtered <- importance[importance$Overall >= 0.5, ] # remove variables with importance <1.0
print(importance_filtered)


# filter down the train_dat
vars_to_keep <- unique(importance_filtered$VarName)
vars_to_keep <- c(vars_to_keep, "anx_or_dep_final_yn_t")
train_dat_imputed <- train_dat_imputed[, vars_to_keep]
str(train_dat_imputed)


# remove inter-related variables
train_dat_imputed <- dplyr::select(train_dat_imputed, -c("PCSI_Pct_Max", "inj_sxres"))




### simple model
###
###
set.seed(1989) 
tic("rf time")
rf <- train(anx_or_dep_final_yn_t ~., # predict suicide using all remaining factors
            data = (train_dat_imputed), # use the filtered dat
            method = "rf", 
            ntree = 128,
            tuneLength = 10)
rf
toc()
# 13 seconds
(varimp_RF <- varImp(rf)) #variable importance
plot(varimp_RF, main = "Variable Importance for Predicting Presence of Anx/Dep (Random Forest)")
fitted <- predict(rf, test_dat_imputed)
confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fitted, mode = "everything")






### more complex Model
###
###
# for some reason, r is making me change the levels of the outcome variable for the next model...
levels(train_dat_imputed$anx_or_dep_final_yn_t)
levels(train_dat_imputed$anx_or_dep_final_yn_t) <- make.names(levels(train_dat_imputed$anx_or_dep_final_yn_t))
levels(train_dat_imputed$anx_or_dep_final_yn_t)
levels(test_dat_imputed$anx_or_dep_final_yn_t)
levels(test_dat_imputed$anx_or_dep_final_yn_t) <- make.names(levels(test_dat_imputed$anx_or_dep_final_yn_t))
levels(test_dat_imputed$anx_or_dep_final_yn_t)


prsummaryCtrl <- trainControl(
  method = "repeatedcv", #repeated cross-validation
  number = 5,
  repeats = 5,
  savePredictions = "final",
  classProbs = T,
  summaryFunction = prSummary # "prSummary" to optimize between Recall/Precision (sensitivity & positive predictive value)
)
tic("rf time 2")
rf2 <- train(anx_or_dep_final_yn_t ~., # predict suicide using all remaining factors
            data = train_dat_imputed, # use the filtered dat
            method = "rf",
            metric = "ROC",
            trControl = prsummaryCtrl,
            ntree = 128,
            tuneLength = 5)
rf2
toc()
# 7 seconds
(varimp_RF2 <- varImp(rf2))
plot(varimp_RF2, main = "Variable Importance for Predicting Presence of Anx/Dep (Random Forest)")
fitted2 <- predict(rf2, test_dat_imputed)
confusionMatrix(reference = test_dat_imputed$anx_or_dep_final_yn_t, data = fitted2, mode = "everything", positive = "X1")