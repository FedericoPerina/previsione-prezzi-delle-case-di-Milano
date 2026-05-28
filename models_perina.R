
library(tidyverse)

data = read.csv("clean_train.csv", header = T)

# creo una variabile che suddivida l'anno di costruzione in categorie:
data = data %>%
  mutate(
    year_category = case_when(
      year_of_construction <= 1900 ~ "1_pre1900",
      year_of_construction <= 1945 ~ "2_1901_1945",
      year_of_construction <= 1969 ~ "3_1946_1969",
      year_of_construction <= 1989 ~ "4_1970_1989",
      year_of_construction <= 2009 ~ "5_1990_2009",
      year_of_construction <= 2019 ~ "6_2010_2019",
      year_of_construction >= 2020 ~ "7_2020plus",
      TRUE ~ NA_character_
    ),
    year_category = factor(
      year_category,
      levels = c("1_pre1900", "2_1901_1945", "3_1946_1969", "4_1970_1989",
                 "5_1990_2009", "6_2010_2019", "7_2020plus"),
      ordered = TRUE
    )
  )
table(data$year_category)

library(visdat)
vis_dat(data)
skimr::skim(data)

# trasformo le variabili in factor, in quanto creando il csv alcune variabili sono trasformate in character:
data = data %>%
  mutate(across(c(bathrooms_number, rooms_number, car_parking, conditions, furnished, garden, luxury_level,
                  lift, floor, cellar, fireplace, tavern, concierge.reception, balcony.terrace, wood_frames,
                  security_level, year_category, zone, zone_cluster_hc, total_floors_in_building, heating_centralized,
                  energy_efficiency_class), 
                as.factor))

# divido il dataset in training e validation

set.seed(123)
sample = sort(sample(1:nrow(data), round(nrow(data)*0.75), replace = F))
train = data[sample,]
validation = data[-sample,]

# scrivo una funzione per MAE e per MSE

MAE = function(y, y_fit){
  mean(abs(y - y_fit))
}

MSE = function(y, y_fit){
  mean((y - y_fit)^2)
}

# ------------------------------------------------------------------------------
### MODELLI ###
# ------------------------------------------------------------------------------

# mediana ----------------------------------------------------------------------

y_hat_median = rep(median(train$selling_price), nrow(validation)) 

round(MAE(train$selling_price, y_hat_median), 4)
round(MSE(train$selling_price, y_hat_median), 4)

# best subset ------------------------------------------------------------------

steplog_mod = step(lm(log(selling_price) ~ log(square_meters) + bathrooms_number + lift + rooms_number + total_floors_in_building +
                         condominium_fees + conditions + floor + energy_efficiency_class + furnished + concierge.reception +
                         balcony.terrace + garden + distance + zone_cluster_hc + security_level + year_category, data = train[,-10]))

yhat_steplog = exp(predict(steplog_mod, validation))

MAE(validation$selling_price, yhat_steplog)
MSE(validation$selling_price, yhat_steplog)

# Ridge regression -------------------------------------------------------------

library(glmnet)

# definisco la formula coerente:
formula_ridge = log(selling_price) ~ log(square_meters) + as.numeric(bathrooms_number) + lift + as.numeric(rooms_number) + total_floors_in_building +
  condominium_fees + conditions + floor + heating_centralized +
  energy_efficiency_class + furnished + concierge.reception + balcony.terrace +
  garden + distance + zone_cluster_hc + security_level + year_category

# creo le matrici design separatamente:
X_shrinkage = model.matrix(formula_ridge, data = train[-10])[, -1]
X_valid = model.matrix(formula_ridge, data = validation[-10])[, -1]

# (verifica che le colonne di X_shrinkage e X_valid coincidano):
common_cols = intersect(colnames(X_shrinkage), colnames(X_valid))
X_shrinkage = X_shrinkage[, common_cols]
X_valid = X_valid[, common_cols]

# creo il vettore risposta trasformato con log:
y_shrinkage = log(train$selling_price)

# cross-validation per Ridge (alpha = 0):
set.seed(123)
ridge_cv = cv.glmnet(
  X_shrinkage, y_shrinkage,
  alpha = 0,
  nfolds = 10,
  standardize = TRUE
)

# lambda ottimale:
lambda_opt = ridge_cv$lambda.min
cat("Lambda ottimale selezionato:", lambda_opt, "\n")

# predizioni logaritmiche sulla validation set:
y_pred_log = predict(ridge_cv, newx = X_valid, s = lambda_opt)

# riporto alla scala originale:
y_pred = exp(y_pred_log)

# calcolo MAE e MSE su scala originale:
round(MAE(validation$selling_price, y_pred), 4)
round(MSE(validation$selling_price, y_pred), 4)

plot(ridge_cv)
abline(v = log(lambda_opt), col = "red", lty = 2)

## Elastic-net -----------------------------------------------------------------

# definisco la formula coerente:
formula_enet = (log(selling_price) ~ log(square_meters) - square_meters + . - zone)

# uniformo i livelli dei fattori in validation in base a quelli del train:
factor_vars = names(Filter(is.factor, train))
for (var in factor_vars) {
  validation[[var]] = factor(validation[[var]], levels = levels(train[[var]]))
}

# creo le matrici design separatamente:
X_shrinkage = model.matrix(formula_enet, data = train)[, -1]
X_valid = model.matrix(formula_enet, data = validation)[, -1]

common_cols = intersect(colnames(X_shrinkage), colnames(X_valid))
X_shrinkage = X_shrinkage[, common_cols]
X_valid = X_valid[, common_cols]

# vettore risposta (log):
y_shrinkage = log(train$selling_price)

# elastic Net con alpha = 0.5:
set.seed(123)
enet_cv = cv.glmnet(
  X_shrinkage, y_shrinkage,
  alpha = 0.5,
  nfolds = 10,
  standardize = TRUE
)

# previsioni e valutazione:
lambda_enet_opt = enet_cv$lambda.min
y_pred_enet_log = predict(enet_cv, newx = X_valid, s = lambda_enet_opt)
y_pred_enet = exp(y_pred_enet_log)

round(MAE(validation$selling_price, y_pred_enet), 4)

# Random forests:---------------------------------------------------------------
library(ranger)
m_rf <- ranger(log(selling_price) ~ . - zone, data = train, num.trees = 2000, 
               mtry = 10, max.depth = 30)
y_hat_rf <- exp(predict(m_rf, data = validation, 
                        type = "response")$predictions)

MAE(validation$selling_price, y_hat_rf)
MSE(validation$selling_price, y_hat_rf)

# GAM:--------------------------------------------------------------------------
library(mgcv)
m_gam_simple <- gam(log(selling_price) ~ s(log(square_meters)) + bathrooms_number + lift + rooms_number + total_floors_in_building +
                      s(condominium_fees) + conditions + floor + heating_centralized +
                      energy_efficiency_class + furnished + concierge.reception + balcony.terrace +
                      garden + distance + zone_cluster_hc + security_level + year_category, data = train[,-10], family = "gaussian")
y_hat_gam_simple <- exp(c(predict(m_gam_simple, newdata = validation, type = "response")))
round(MAE(validation$selling_price, y_hat_gam_simple), 4)
summary(m_gam_simple)

# regressione lineare furba: ---------------------------------------------------
class(data$zone_cluster_hc)
data$bathrooms_number = factor(data$bathrooms_number, levels = c("1", "2", "3", "3+"), ordered = TRUE)

ggplot(data, aes(x = as.factor(floor), y = log(selling_price))) +
  geom_boxplot(color = "red")
cor(sqrt(train$condominium_fees[train$condominium_fees>0]), log(train$selling_price[train$condominium_fees>0]))
plot(sqrt(data$distance), log(data$selling_price))
plot(log(data$condominium_fees + 1), log(data$selling_price))
table(data$zone_cluster_hc)
names(data)
str(data)
skimr::skim(data)

lm_m = lm(log(selling_price) ~ log(square_meters) + bathrooms_number + lift + rooms_number + total_floors_in_building +
            condominium_fees + conditions + floor + energy_efficiency_class + furnished + concierge.reception + balcony.terrace +
            garden + distance + zone_cluster_hc + year_category, data = train[,-10])

y_lm = exp(predict(lm_m, validation))
round(MAE(validation$selling_price, y_lm), 4)
summary(lm_m)
length(coef(lm_m))-1

### sub2:-----------------------------------------------------
lm_m = lm(log(selling_price) ~ log(square_meters) + bathrooms_number + lift + rooms_number + total_floors_in_building +
             condominium_fees + conditions + floor + energy_efficiency_class + furnished + concierge.reception + balcony.terrace +
             garden + distance + zone_cluster_hc + security_level + year_category, data = data[,-10])
test <- read.csv("clean_test.csv")
test = test %>%
  mutate(
    year_category = case_when(
      year_of_construction <= 1900 ~ "1_pre1900",
      year_of_construction <= 1945 ~ "2_1901_1945",
      year_of_construction <= 1969 ~ "3_1946_1969",
      year_of_construction <= 1989 ~ "4_1970_1989",
      year_of_construction <= 2009 ~ "5_1990_2009",
      year_of_construction <= 2019 ~ "6_2010_2019",
      year_of_construction >= 2020 ~ "7_2020plus",
      TRUE ~ NA_character_
    ),
    year_category = factor(
      year_category,
      levels = c("1_pre1900", "2_1901_1945", "3_1946_1969", "4_1970_1989",
                 "5_1990_2009", "6_2010_2019", "7_2020plus"),
      ordered = TRUE
    )
  )

test = test %>%
  mutate(across(c(bathrooms_number, rooms_number, car_parking, conditions, furnished, garden, luxury_level,
                  lift, floor, cellar, fireplace, tavern, concierge.reception, balcony.terrace, wood_frames,
                  security_level, year_category, total_floors_in_building, heating_centralized, energy_efficiency_class), 
                as.factor))
skimr::skim(test)

# crea una codifica unica zona -> cluster dal train:
zone_to_cluster = data %>%
  dplyr::select(zone, zone_cluster_hc) %>%
  distinct()

# converti in named vector per codifica diretta:
zone_cluster_map = setNames(zone_to_cluster$zone_cluster_hc, zone_to_cluster$zone)

# applica la codifica al test: crea nuova variabile con cluster corrispondente:
test$zone_cluster_hc = zone_cluster_map[test$zone]

skimr::skim(test)
table(test$zone_cluster_hc)
y_lm = exp(predict(lm_m, test))

sub2 = cbind((1:length(y_lm)), round(y_lm, 2))
colnames(sub2) = c('ID', 'prediction')
write.csv(data.frame(sub2), "sub2.csv",
          row.names = F)
