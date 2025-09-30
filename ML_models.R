
# install.packages('furrr')
library(furrr) # parallel processing

plan(multisession, workers = availableCores() - 1)

library(tidyverse)
library(devtools)
library(pxwebtools)
library(ggcustom)
library(pttdatahaku)
library(ggptt)
library(statfitools)
library(slider)
library(dplyr)
library(lubridate)
library(tidyr)
library(zoo)
library(caret)
library(ranger)
library(randomForest)
library(glmnet)
library(xgboost)
library(e1071)
library(rBayesianOptimization)
library(forecast)
library(patchwork)
library(tseries)
library(broom)

###### Aineisto ######
# pxw_print_code_full_query_c("https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/ntp/statfin_ntp_pxt_132h.px")

dat_statfin_ntp_pxt_132h_px <- pxw_get_data(
  url = "https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/ntp/statfin_ntp_pxt_132h.px",
  query = 
    list("Vuosineljännes"=c("*"),
         "Taloustoimi"=c("B1GMH","P7R","P71R","P72R","P6K", "P61K" , "P62K","P3K",
                         "P3KS13","P3KS14_S15","P51K","P51KN111","P51KS13","P51KXS13",
                         "P51KN111_N112","P51KN1122_N1123","P51KN115_N117", "P51KN111_N1121", 
                         "P51KN1121","P51KN1131", "P31KCD","P31KCND","P31KCS","P31KCSD"),
         "Tiedot"=c("tasmcp","tasmvv2015")))

df <- dat_statfin_ntp_pxt_132h_px %>%
  mutate(Quarter = as.yearqtr(as.Date(time))) %>%
  pivot_wider(
    id_cols    = c(Quarter, taloustoimi),
    names_from = tiedot,
    values_from= values,
    names_prefix = "",      
    names_sep    = "_"      
  ) %>% rename(
    `tasmcp`       = tasmcp,
    `tasmvv2015`   = tasmvv2015)

df <- df %>%
  group_by(taloustoimi, Quarter) %>%
  arrange(Quarter) %>%
  mutate(Arvo = (tasmcp / tasmvv2015) * 100) %>%
  ungroup()

df <- df %>%
  group_by(taloustoimi) %>%
  arrange(Quarter) %>%
  mutate(Arvo = (Arvo - lag(Arvo, 4)) / lag(Arvo, 4) * 100) %>%
  ungroup()


df <- df %>%
  dplyr::select(Quarter, taloustoimi, Arvo) %>%      
  pivot_wider(
    id_cols      = Quarter,                   
    names_from   = taloustoimi,               
    values_from  = Arvo                       
  )

df <-df[-(1:4),]
df
#KHI
# pxw_print_code_full_query_c("https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/khi/statfin_khi_pxt_122p.px")

dat_statfin_khi_pxt_122p_px <- pxw_get_data(
  url = "https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/khi/statfin_khi_pxt_122p.px",
  query = 
    list("Kuukausi"=c("*"),
         "Tiedot"=c("Vuosimuutos")))

df_khi <- dat_statfin_khi_pxt_122p_px %>%
  mutate(
    time = as.Date(time), 
    Quarter = paste0(year(time), "Q", quarter(time))
  ) %>%
  filter(time >= as.Date("1991-01-01")) %>%
  dplyr::select(Quarter, KHI = values) %>%
  mutate(
    Quarter = as.yearqtr(Quarter, format = "%Y Q%q")
  ) %>%
  group_by(Quarter) %>%
  slice_tail(n=1) %>%
  ungroup()


#RKI
# pxw_print_code_full_query_c("https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/rki/statfin_rki_pxt_118p.px")

df_rki <- pxw_get_data(
  url = "https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/rki/statfin_rki_pxt_118p.px",
  query = 
    list("Kuukausi"=c("*"),
         "Perusvuosi"=c("1990_100"),
         "Indeksi"=c("Kokonaisindeksi"),
         "Tiedot"=c("vuosimuutos")))


df_rki <- df_rki %>%
  mutate(
    time = as.Date(time),
    Quarter = paste0(year(time), "Q", quarter(time))
  ) %>%
  filter(time >= as.Date("1991-01-01")) %>%
  dplyr::select (Quarter, RKI = values) %>%
  mutate(
    Quarter = as.yearqtr(Quarter, format = "%Y Q%q")
  ) %>%
  group_by(Quarter) %>%
  slice_tail(n=1) %>%
  ungroup()


# Tuottajahintaindeksi ja KMPHI

# pxw_print_code_full_query_c("https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/thi/statfin_thi_pxt_118g.px")

df_thi <- pxw_get_data(
  url = "https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/thi/statfin_thi_pxt_118g.px",
  query = 
    list("Tuotteet toimialoittain (CPA 2015, MIG)"=c("SSS"),
         "Kuukausi"=c("*"),
         "Indeksisarja"=c("1"),
         "Tiedot"=c("pisteluku15")))

df_kmphi <- pxw_get_data(
  url = "https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/thi/statfin_thi_pxt_118g.px",
  query = 
    list("Tuotteet toimialoittain (CPA 2015, MIG)"=c("SSS"),
         "Kuukausi"=c("*"),
         "Indeksisarja"=c("6"),
         "Tiedot"=c("pisteluku15")))


df_thi <- df_thi %>%
  mutate(
    time = as.Date(time),
    Quarter = paste0(year(time), "Q", quarter(time))
  ) %>%
  filter(time >= as.Date("1991-01-01")) %>%
  dplyr::select (Quarter, THI = values) %>%
  mutate(
    Quarter = as.yearqtr(Quarter, format = "%Y Q%q")
  ) %>%
  group_by(Quarter) %>%
  slice_tail(n=1) %>%
  ungroup() %>%
  mutate(THI = 100 * (THI - lag(THI)) / lag(THI))


df_kmphi <- df_kmphi %>%
  mutate(
    time = as.Date(time),
    Quarter = paste0(year(time), "Q", quarter(time))
  ) %>%
  filter(time >= as.Date("1991-01-01")) %>%
  dplyr::select (Quarter, KMPHI = values) %>%
  mutate(
    Quarter = as.yearqtr(Quarter, format = "%Y Q%q")
  ) %>%
  group_by(Quarter) %>%
  slice_tail(n=1) %>%
  ungroup() %>%
  mutate(KMPHI = 100 * (KMPHI - lag(KMPHI)) / lag(KMPHI))


df <- df %>% mutate(Quarter = as.yearqtr(Quarter, format = "%Y Q%q")) %>%
  left_join(df_khi, by = "Quarter") %>%
  left_join(df_rki, by = "Quarter") %>%
  left_join(df_kmphi, by = "Quarter") %>%
  left_join(df_thi, by = "Quarter")


#YKHI

# pxw_print_code_full_query_c("https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/khi/statfin_khi_pxt_11xj.px")

df_ykhi <- pxw_get_data(
  url = "https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/khi/statfin_khi_pxt_11xj.px",
  query = 
    list("Kuukausi"=c("*"),
         "Indeksisarja"=c("YKHI"),
         "Tiedot"=c("vuosimuutos")))


df_ykhi <- df_ykhi %>%
  mutate(
    time = as.Date(time),
    Quarter = paste0(year(time), "Q", quarter(time))
  ) %>%
  filter(time >= as.Date("1991-01-01")) %>%
  dplyr::select (Quarter, YKHI = values) %>%
  mutate(
    Quarter = as.yearqtr(Quarter, format = "%Y Q%q")
  ) %>%
  group_by(Quarter) %>%
  slice_tail(n=1) %>%
  ungroup()


df <- df %>% mutate(Quarter = as.yearqtr(Quarter, format = "%Y Q%q")) %>%
  left_join(df_ykhi, by = "Quarter") 

# Ansiotasoindeksi


# pxw_print_code_full_query_c("https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/ati/statfin_ati_pxt_14um.px")

dat_statfin_ati_pxt_14um_px <- pxw_get_data(
  url = "https://pxdata.stat.fi:443/PxWeb/api/v1/fi/StatFin/ati/statfin_ati_pxt_14um.px",
  query = 
    list("Sektori"=c("SSS"),
         "Palkkausmuoto"=c("0"),
         "Sukupuoli"=c("SSS"),
         "Vuosineljännes"=c("*"),
         "Tiedot"=c("ati_vuosimuutosprosentti")))


df_ati <- dat_statfin_ati_pxt_14um_px %>%
  mutate(
    time = as.Date(time),
    Quarter = paste0(year(time), "Q", quarter(time))
  ) %>%
  filter(time >= as.Date("1991-01-01")) %>%
  dplyr::select (Quarter, ATI = values) %>%
  mutate(
    Quarter = as.yearqtr(Quarter, format = "%Y Q%q")
  ) %>%
  group_by(Quarter) %>%
  slice_tail(n=1) %>%
  ungroup()

df <- df %>% mutate(Quarter = as.yearqtr(Quarter, format = "%Y Q%q")) %>%
  left_join(df_ati, by = "Quarter") 


#Puuttuvien arvojen täyttö sarjan keskiarvolla

df <- df %>%
  mutate(across(where(is.numeric),
                ~ ifelse(
                  is.na(.x),
                  mean(.x, na.rm = TRUE),
                  .x)))




#####Muuttujien tarkastelua ######

### Aineiston muuttujien korrelaatiot ###

corr_mat <- cor(df[-1], use = "pairwise.complete.obs")

corrplot::corrplot(corr_mat,
                   method = "color",
                   type = "upper",
                   order = "hclust",
                   tl.cex = .6,
                   addCoef.col = "black",
                   number.cex = .7)


### Muuttujien stationaarisuus##

# ADF
adf_results <- df[-1] %>% 
  summarise_all(~tidy(adf.test(.x, alternative = "stationary"))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "test") %>%
  unnest_wider(test, names_repair = "unique") %>%
  select(variable, statistic, p.value)

#  KPSS
kpss_results <- df[-1] %>% 
  summarise_all(~tidy(kpss.test(.x))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "test") %>%
  unnest_wider(test, names_repair = "unique") %>%
  select(variable, statistic, p.value)

#
stationarity_summary <- left_join(
  adf_results  %>% rename(adf_stat = statistic, adf_p = p.value),
  kpss_results %>% rename(kpss_stat = statistic, kpss_p = p.value),
  by = "variable"
)


######## Rekursiiviset ennusteet #########
# = Mallin ennusteet toimivat tulevissa ennusteissa muuttujina, joihin perustuen uudet ennusteet muodostetaan

# Ennustejakso (h=4) 2024Q2-2025Q1

train_df2 <- df %>%
  filter(Quarter <= as.yearqtr("2024 Q1"))

future_df <- df %>%
  filter(Quarter > as.yearqtr("2024 Q1"))

#Muuttujat (Aikaperiodi pois)
vars <- colnames(train_df2)[-1]
p    <- length(vars)

#
mse <- function(actual, pred) mean((actual - pred)^2, na.rm = TRUE)


####################### Benchmark ARMA-malli testattavien mallien ennustekyvyn vertailua varten#####


# Mallin ja arvojen tallennus
forecasts_arma  <- matrix(NA, nrow(future_df), p, dimnames = list(as.character(future_df$Quarter), vars))
model_objs_arma <- setNames(vector("list", p), vars)
mse_arma        <- setNames(numeric(p), vars)
sq_errors_arma  <- matrix(NA, nrow(future_df), p, dimnames = list(as.character(future_df$Quarter), vars))


for(j in seq_along(vars)) {
  resp <- vars[j]
  y    <- train_df2[[resp]]
  
  # ARMA-mallin sovitus
  fit      <- auto.arima(y, ic = "aic")
  model_objs_arma[[resp]] <- fit
  
  # Suora ennuste
  fc       <- forecast(fit, h = nrow(future_df))$mean
  forecasts_arma[,resp] <- as.numeric(fc)
  
  # MSE ja yksittäiset neliövirheet
  mse_arma[resp]       <- mean((future_df[[resp]] - fc)^2)
  sq_errors_arma[,resp] <- (future_df[[resp]] - fc)^2
}


# Listat ennusteille, malleille... jne.


# Rekursiivisten ennusteiden listaus
forecasts <- list(
  lasso = matrix(NA, nrow = future_df, ncol = p,
                 dimnames = list(as.character(future_df$Quarter), vars)), # Jos ennusteet tulevaisuuteen, muuta kaikille "dimnames"-määritys ---> esim. "list(as.character(as.yearqtr("2025 Q2") + 0:3/4), vars))"
  ridge = matrix(NA, nrow = nrow(future_df), ncol = p,
                 dimnames = list(as.character(future_df$Quarter), vars)),
  enet  = matrix(NA, nrow = nrow(future_df), ncol = p,
                 dimnames = list(as.character(future_df$Quarter), vars)),
  adalasso = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  XGBoost = matrix(NA, nrow = nrow(future_df), ncol = p,
                   dimnames = list(as.character(future_df$Quarter), vars)),
  SVM = matrix(NA, nrow = nrow(future_df), ncol = p,
               dimnames = list(as.character(future_df$Quarter), vars)),
  ANN = matrix(NA, nrow = nrow(future_df), ncol = p,
               dimnames = list(as.character(future_df$Quarter), vars)),
  RF = matrix(NA, nrow = 3, ncol = p,
              dimnames = list(as.character(future_df$Quarter), vars)) 
)


# Sovitettujen mallien listaus
model_objs <- list(
  lasso = vector("list", length = p),
  ridge = vector("list", length = p),
  enet  = vector("list", length = p),
  adalasso = vector("list", length = p),
  XGBoost = vector("list", length = p),
  SVM = vector("list", length = p),
  ANN = vector("list", length = p),
  RF = vector("list", length = p)
)

for (m in names(model_objs)) {
  names(model_objs[[m]]) <- vars
}

# Keskineliövirheiden listaus
mse_vals <- list(
  lasso = numeric(p),
  ridge = numeric(p),
  enet  = numeric(p),
  adalasso = numeric(p),
  XGBoost  = numeric(p),
  SVM  = numeric(p),
  ANN  = numeric(p),
  RF  = numeric(p)
)
for (m in names(mse_vals)) {
  names(mse_vals[[m]]) <- vars
}


# Yksittäisten ennusteiden neliövirheiden listaus
sq_errors <- list(
  lasso    = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  ridge    = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  enet     = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  adalasso = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  XGBoost = matrix(NA, nrow = nrow(future_df), ncol = p,
                   dimnames = list(as.character(future_df$Quarter), vars)),
  SVM = matrix(NA, nrow = nrow(future_df), ncol = p,
               dimnames = list(as.character(future_df$Quarter), vars)),
  ANN = matrix(NA, nrow = nrow(future_df), ncol = p,
               dimnames = list(as.character(future_df$Quarter), vars)),
  RF = matrix(NA, nrow = nrow(future_df), ncol = p,
              dimnames = list(as.character(future_df$Quarter), vars))
)


###### Regularisointimenetelmät: LASSO, Ridge & ENEt ######

# Lasso, Ridge & Elastic Net kahdella lag-arvolla

#Mallin koulutus loop

for (j in seq_along(vars)) {
  resp    <- vars[j]
  y_train <- train_df2[[resp]]
  X_train <- train_df2 %>% dplyr::select(all_of(vars))
  
  # Koulutusdatan määrittäminen
  
  # Selittävät muuttujat
  X1 <- X_train[2:(nrow(X_train)-1), , drop = FALSE]
  X2 <- X_train[1:(nrow(X_train)-2), , drop = FALSE]
  
  train_mat <- as.matrix(cbind(X1, X2))
  colnames(train_mat) <- c(
    paste0(vars, "_lag1"),
    paste0(vars, "_lag2")
  )
  # Target muuttuja
  y_lag <- y_train[3:nrow(train_df2)]
  
  # Aikasarja CV
  ctrl <- trainControl(
    method        = "timeslice",
    initialWindow = floor(nrow(train_mat) * 0.54),   ## Ensimmäisen koulutusaineiston koko
    horizon       = 12, # Ennustettavien havaintojen määrä seuraavista aineiston havainnoista
    skip          = 12, # Seuraavaan koulutusaineistoon lisättävien muuttujien määrä
    fixedWindow   = TRUE, # Samankokoinen koulutusaineisto jokaisessa jaossa (TRUE)
    summaryFunction = defaultSummary)
  
  # LASSO (alpha = 1)
  
  model_objs$lasso[[resp]] <- caret::train(
    x         = train_mat,
    y         = y_lag,
    method    = "glmnet",
    trControl = ctrl, # Ylempänä määritelty ristiinvalidointitapa
    tuneGrid  = expand.grid(alpha = 1,
                            lambda = 10^seq(-3, 1, length = 70)), ## lambdan optimointialue
    metric    = "RMSE")
  
  # Ridge (alpha = 0)
  model_objs$ridge[[resp]] <- caret::train(
    x         = train_mat,
    y         = y_lag,
    method    = "glmnet",
    trControl = ctrl,
    tuneGrid  = expand.grid(alpha = 0,
                            lambda = 10^seq(-3, 1, length = 70)),
    metric    = "RMSE"
  )
  
  # ENet
  model_objs$enet[[resp]] <- caret::train(
    x         = train_mat,
    y         = y_lag,
    method    = "glmnet",
    trControl = ctrl,
    tuneGrid  = expand.grid(
      alpha  = seq(0.1, 0.9, by = 0.05),
      lambda = 10^seq(-3, 1, length = 70)
    ),
    metric    = "RMSE"
  )
  
  # AdaLasso
  
  #Aluksi ridge-mallin kertoimien ajaminen, joista tehdään painotetut kertoimet seuraaville kertoimille
  cv0 <- cv.glmnet(x = train_mat, y = y_lag, alpha = 0,
                   nfolds = 5, type.measure = "mse")
  beta0 <- as.numeric(coef(cv0, s = "lambda.min"))[-1]
  wts   <- 1 / abs(beta0)  # Ridge kertoimien käänteisluku sakkoterminä
  wts[!is.finite(wts)] <- max(wts[is.finite(wts)])
  
  model_objs$adalasso[[resp]] <- caret::train(
    x              = train_mat,
    y              = y_lag,
    method         = "glmnet",
    trControl      = ctrl,
    tuneGrid       = expand.grid(
      alpha  = seq(0.1, 1, by = 0.05),
      lambda = 10^seq(-3, 1, length = 70)
    ),
    metric         = "RMSE",
    penalty.factor = wts 
  )
}

## Ennusteet

# Kaksi viimeisintä viivearvoa ensimmäiselle ennusteelle

prev1_lasso <- train_df2[nrow(train_df2), vars] %>% unlist()
prev2_lasso <- train_df2[nrow(train_df2) - 1, vars] %>% unlist()

prev1_ridge <- prev1_lasso; prev2_ridge <- prev2_lasso
prev1_enet  <- prev1_lasso; prev2_enet  <- prev2_lasso
prev1_adalasso <- prev1_lasso; prev2_adalasso <- prev2_lasso

# Ennuste-Loop
for (i in seq_len(nrow(future_df))) { ### Tulevaisuuden ennusteille vaihdettava: seq_len(nrow(future_df)) <----> ennusteperiodin pituus
  
  # Selittäjien lag1 ja lag2 yhdistelmä testidataksi
  cols_lag <- c(paste0(vars, "_lag1"), paste0(vars, "_lag2"))
  
  #Jokaiselle mallille oma matriisi viiveistä
  #, jotta saadaan päivtettyä jokaiselle mallille omat ennusteet "input"-muuttujiksi
  Xlag_l <- matrix(c(prev1_lasso, prev2_lasso), nrow = 1)
  colnames(Xlag_l) <- cols_lag
  Xlag_r <- matrix(c(prev1_ridge, prev2_ridge), nrow = 1)
  colnames(Xlag_r) <- cols_lag
  Xlag_e <- matrix(c(prev1_enet,  prev2_enet),  nrow = 1)
  colnames(Xlag_e) <- cols_lag
  Xlag_a <- matrix(c(prev1_adalasso, prev2_adalasso), 
                   nrow = 1, dimnames = list(NULL, cols_lag))
  
  for (j in seq_along(vars)) {
    resp <- vars[j]
    
    # LASSO ennuste
    forecasts$lasso[i, resp] <- predict(model_objs$lasso[[resp]],
                                        newdata =  as.data.frame(Xlag_l))
    # Ridge ennuste
    forecasts$ridge[i, resp] <- predict(model_objs$ridge[[resp]],
                                        newdata =  as.data.frame(Xlag_r))
    # ENet ennuste
    forecasts$enet[i, resp] <- predict(model_objs$enet[[resp]],
                                       newdata = as.data.frame(Xlag_e))
    # ADALasso
    forecasts$adalasso[i, resp] <- predict(
      model_objs$adalasso[[resp]],
      newdata =  as.data.frame(Xlag_a))
    
  }
  
  
  # Päivitetään viiveet seuraavaa kierrosta varten
  prev2_lasso <- prev1_lasso ## Viive h=1 ---> viive h=2 seuraavalle ennusteelle
  prev1_lasso <- forecasts$lasso[i, ] ## Edeltävä ennuste h=1 viivemuuttuja seuraavalle ennusteelle
  prev2_ridge <- prev1_ridge
  prev1_ridge <- forecasts$ridge[i, ]
  prev2_enet  <- prev1_enet
  prev1_enet  <- forecasts$enet[i, ]
  prev2_adalasso <- prev1_adalasso
  prev1_adalasso <- forecasts$adalasso[i, ]
}


# MSE ja neliövirhe looppi
for (j in seq_along(vars)) {
  resp      <- vars[j]
  true_vals <- future_df[[resp]]
  #Keskineliövirhe
  mse_vals$lasso[resp] <- mse(true_vals, forecasts$lasso[, resp])
  mse_vals$ridge[resp] <- mse(true_vals, forecasts$ridge[, resp])
  mse_vals$enet[resp]  <- mse(true_vals, forecasts$enet[, resp])
  mse_vals$adalasso[resp] <- mse(true_vals, forecasts$adalasso[, resp])
  # Yksittäiset neliövirheet jokaiselle ennusteajankohdalle (h=1-4)
  for (i in seq_len(nrow(sq_errors$lasso))) {
    sq_errors$lasso[i,    resp] <- (true_vals[i] - forecasts$lasso[i,    resp])^2
    sq_errors$ridge[i,    resp] <- (true_vals[i] - forecasts$ridge[i,    resp])^2
    sq_errors$enet[i,     resp] <- (true_vals[i] - forecasts$enet[i,     resp])^2
    sq_errors$adalasso[i, resp] <- (true_vals[i] - forecasts$adalasso[i, resp])^2
  }
}


#####  Muuttujien kertoimien tarkastelu #####

## Lasso, ENet, AdaLasso
coefcomb_df <- data.frame(
  `X (Y = P51K)` = rownames(as.matrix(coef(model_objs$lasso[["RKI"]]$finalModel, s = model_objs$lasso[["RKI"]]$bestTune$lambda))),
  LASSO = as.numeric(coef(model_objs$lasso[["RKI"]]$finalModel, s = model_objs$lasso[["RKI"]]$bestTune$lambda)),
  ENet = as.numeric(coef(model_objs$enet[["RKI"]]$finalModel, s = model_objs$enet[["RKI"]]$bestTune$lambda)),
  AdaLASSO = as.numeric(coef(model_objs$adalasso[["RKI"]]$finalModel, s = model_objs$adalasso[["RKI"]]$bestTune$lambda)),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# Dataframeen vain nollasta poikkeavat kertoimet
coefcomb_df <- subset(coefcomb_df,
                      coefcomb_df$LASSO    != 0 |
                        coefcomb_df$ENet     != 0 |
                        coefcomb_df$AdaLASSO != 0)


# Ridge
# (ei muuttujan valintaa, kaikkien kertoimet nollasta poikkeavia)
# Tarkastellaan viittä/X suurikertoimisnta muuttujaa
coefs <- as.matrix(coef(model_objs$ridge[["RKI"]]$finalModel, s = model_objs$ridge[["RKI"]]$bestTune$lambda))[-1,1]            # Kertoimet + vakiotermi pois

data.frame(Variable = names(coefs)[order(-abs(coefs))[1:10]], 
           Coefficient = coefs[order(-abs(coefs))[1:10]]) # Dataframeksi

###### XGBoost  ######


##### Apufunktio koulutusmatriisin määrittämiselle SVM:lle & XGBoostille
build_lagged <- function(df_sub, resp) {
  # Response
  y <- df_sub[[resp]]
  
  X_all <- df_sub %>%
    dplyr::select(all_of(vars)) %>%
    dplyr::select(-all_of(resp)) %>%
    as.matrix()
  
  
  X_lag1 <- X_all[2:(nrow(df_sub)-1), , drop = FALSE] # Ensimmäinen viive
  X_lag2 <- X_all[1:(nrow(df_sub)-2), , drop = FALSE] # toinen viive
  
  y_lag1 <- y[2:(nrow(df_sub)-1)] # Responsen viiveet
  y_lag2 <- y[1:(nrow(df_sub)-2)]
  
  # Viiveistä koulutusmatriisi
  mat <- cbind(
    X_lag1,
    X_lag2,
    lag1 = y_lag1,
    lag2 = y_lag2
  )
  
  colnames(mat) <- c(
    paste0(colnames(X_all), "_lag1"),
    paste0(colnames(X_all), "_lag2"),
    paste0(resp,         "_lag1"),
    paste0(resp,         "_lag2")
  )
  
  y_target <- y[3:nrow(df_sub)] #Ennustettava muuttuja (kaksi ensimmäistä havaintoa pois)
  
  # Listaan erikseen viivemuuttujat ja ennustettava muuttuja
  list(X = mat, y = y_target)
}

# Mallin koulutus
for (j in seq_along(vars)) {
  resp    <- vars[j]
  message("Sovitus muuttujalle: ", resp)
  
  # 
  y_full <- train_df2[[resp]]
  X_full <- train_df2 %>% select(all_of(vars))
  X_other   <- X_full %>% select(-all_of(resp))
  other_vars <- colnames(X_other)
  
  # Viivemuuttujat
  train_mat <- cbind(
    as.matrix(X_other[2:(nrow(train_df2)-1), , drop=FALSE]),
    as.matrix(X_other[1:(nrow(train_df2)-2), , drop=FALSE]),
    resp_lag1 = y_full[2:(nrow(train_df2)-1)],
    resp_lag2 = y_full[1:(nrow(train_df2)-2)]
  )
  colnames(train_mat) <- c(
    paste0(other_vars, "_lag1"),
    paste0(other_vars, "_lag2"),
    paste0(resp, "_lag1"),
    paste0(resp, "_lag2")
  )
  
  y_target <- y_full[3:nrow(train_df2)]
  
  #Matriisiksi (XGB:n oma matriisifuncktio)
  dtrain   <- xgb.DMatrix(data = train_mat, label = y_target, missing = NA)
  
  #Aikasarja-ristiinvalidointi - Foldien määritys
  slices   <- createTimeSlices(
    y             = seq_along(y_target),
    initialWindow = floor(0.545 * nrow(train_mat)),
    horizon       = 12,
    fixedWindow   = FALSE,
    skip          = 12
  )
  ts_folds <- slices$test
  
  
  # Mallin määritys - funktion määritys Bayesian optimoinnille
  xgb_bayes_cv <- function(eta,
                           max_depth,
                           subsample,
                           colsample_bytree,
                           gamma,
                           min_child_weight,
                           lambda,
                           alpha) {
    params <- list(
      booster          = "gbtree",
      objective        = "reg:squarederror",
      eval_metric      = "rmse",
      eta              = eta,
      max_depth        = as.integer(max_depth),
      subsample        = subsample,
      colsample_bytree = colsample_bytree,
      gamma            = gamma,
      min_child_weight = min_child_weight,
      lambda           = lambda,
      alpha            = alpha
    )
    cv_out <- xgb.cv(
      params                = params,
      data                  = dtrain,
      nrounds               = 1500,
      folds                 = ts_folds,
      early_stopping_rounds = 20,
      verbose               = 0
    )
    best_rmse <- min(cv_out$evaluation_log$test_rmse_mean)
    list(Score = -best_rmse, Pred = 0)
  }
  
  # Bayes opt.
  
  
  # Optimoitavien parametrien rajat
  bounds <- list(
    eta              = c(0.0009, 0.03), # Learning rate
    max_depth        = c(3L, 10L), # Puiden syvyys
    subsample        = c(0.5, 0.72), # Satunnaisotoksen koko
    colsample_bytree = c(0.5, 0.72), # Tarkasteltujen muuttujien määrä per puu
    gamma            = c(0, 1), # Regularisointitermi puiden syvyydelle
    min_child_weight = c(1, 5), # Yhteen soluun jäävien havaintojen minimimäärä
    lambda           = c(0, 1), # Regularisointitermitlambda ja alpha
    alpha            = c(0, 1)) #
  
  # Optimointi
  bayes_res <- BayesianOptimization(
    FUN         = xgb_bayes_cv,
    bounds      = bounds,
    init_points = 10,
    n_iter      = 15,
    acq         = "ucb",
    kappa       = 2.576,
    eps         = 0,
    verbose     = FALSE
  )
  
  #Parhaiden parametrien tallennus
  best_params  <- bayes_res$Best_Par
  best_rmse    <- -bayes_res$Best_Value
  
  final_cv <- xgb.cv(
    params                = as.list(best_params),
    data                  = dtrain,
    nrounds               = 1500, # puiden määrä
    folds                 = ts_folds,
    early_stopping_rounds = 13, # Lopettaa jos RMSE ei parane määrätyllä puiden määrällä
    verbose               = 0
  )
  best_nrounds <- final_cv$best_iteration
  
  
  #Mallin koulutus optimoinnin perusteella parhailla parametreilla
  final_mod <- xgb.train(
    params  = as.list(best_params),
    data    = dtrain,
    nrounds = best_nrounds,
    verbose = 0
  )
  #Mallin tallennus
  model_objs$XGBoost[[resp]] <- list(
    model    = final_mod,
    colnames = colnames(train_mat)
  )
}

# Ennuste

#Viimeisimmät viivearvot ensimmäisille ennusteilla
prev1_vals <- train_df2[nrow(train_df2), vars] %>% unlist()
prev2_vals <- train_df2[nrow(train_df2)-1, vars] %>% unlist()

#Ennuste-loop
for (i in seq_len(nrow(future_df))) {
  new_forecasts <- numeric(p)
  names(new_forecasts) <- vars
  
  for (j in seq_along(vars)) {
    resp      <- vars[j]
    other_vars <- vars[vars != resp]
    
    one_row <- c(
      prev1_vals[other_vars],   # Selittävien viiveet
      prev2_vals[other_vars],   
      prev1_vals[j],            # responsen viiveet
      prev2_vals[j]
    )
    one_mat <- matrix(one_row, nrow = 1,
                      dimnames = list(NULL, model_objs$XGBoost[[resp]]$colnames))
    
    # Matriisiksi (XGB:n oma matriisifunktio)
    dtest <- xgb.DMatrix(data = one_mat, missing = NA)
    pred  <- predict(model_objs$XGBoost[[resp]]$model, newdata = dtest)
    new_forecasts[resp] <- as.numeric(pred)
  }
  #Viivearvojen päivitys seuraaville ennusteille
  prev2_vals <- prev1_vals 
  prev1_vals <- new_forecasts
  forecasts$XGBoost[i, ] <- new_forecasts
}

#MSE
for (j in seq_along(vars)) {
  resp      <- vars[j]
  true_vals <- future_df[[resp]]
  mse_vals$XGBoost[resp] <- mse(true_vals, forecasts$XGBoost[, resp])
  
  #Yksittäiset neliövirheet
  for (i in seq_len(nrow(sq_errors$XGB))) {
    sq_errors$XGBoost[i, resp] <-
      (true_vals[i] - forecasts$XGBoost[i, resp])^2
  }
}



##### XGBoost, muuttujien tärkeys-taulukko

imp <-  xgb.importance(
  feature_names = feat_names <- model_objs_dir$XGBoost[["RKI"]][[2]]$colnames,
  model         = mod_rki   <- model_objs_dir$XGBoost[["RKI"]][[2]]$model
)

xgb.plot.importance(imp[1:10, ], 
                    rel_to_first = TRUE,
                    main = "XGBoost: RKI - muuttujien tärkeys",
                    xlab = "Relative importance")



###### Neuroverkko - malli ######

# Mallin sovittaminen 
for (j in seq_along(vars)) {
  resp   <- vars[j]
  y_full <- train_df2[[resp]]
  X_full <- train_df2 %>% select(all_of(vars))
  
  # Lag h=1 ja h=2 selittäjille
  X1 <- as.matrix(X_full[2:(nrow(train_df2)-1), , drop = FALSE])
  X2 <- as.matrix(X_full[1:(nrow(train_df2)-2), , drop = FALSE])
  
  # matriisiksi
  train_mat <- cbind(X1, X2)
  colnames(train_mat) <- c(
    paste0(colnames(X1), "_lag1"),
    paste0(colnames(X2), "_lag2")
  )
  
  # Response 
  y_target <- y_full[3:nrow(train_df2)]
  
  # Aikasarja-ristiinvalidointi
  ctrl <- trainControl(
    method        = "timeslice",
    initialWindow = floor(nrow(train_mat) * 0.54),
    horizon       = 12,
    skip          = 12,
    fixedWindow   = FALSE
  )
  
  # Optimointialue
  tune_grid <- expand.grid(
    layer1 = c(0, 3, 4 ,6),   # Kerroksien neuronit
    layer2 = c(0, 3, 4 ,6),
    layer3 = c(1, 3),
    decay  = 10^seq(-5, -1, length = 20) # Painotermien regularisointi
  )
  
  fit <- caret::train(
    x          = train_mat,
    y          = y_target,
    method     = "mlpWeightDecayML",    # RSNNS-wrapper, tukee decay-parametria
    preProcess = c("center", "scale"),  # standardisointi
    tuneGrid   = tune_grid,
    trControl  = ctrl,
    linOut     = TRUE,                  # lineaarinen output regressioon
    maxit      = 1300                   # maksimissaan 1300 iteraatiota
  )
  
  # Mallin tallennus
  model_objs$ANN[[resp]] <- list(
    model    = fit,
    colnames = colnames(train_mat)
  )
}

# Sovittaminen testidataan 
# Viimeisimmät viivearvot
prev1_vals <- train_df2[nrow(train_df2), vars] %>% unlist()
prev2_vals <- train_df2[nrow(train_df2) - 1, vars] %>% unlist()

# Ennusteet
for (i in seq_len(nrow(future_df))) {
  new_forecasts <- numeric(p)
  names(new_forecasts) <- vars
  
  for (j in seq_along(vars)) {
    resp       <- vars[j]
    
    # Viiveet
    one_row <- c(prev1_vals, prev2_vals)          
    one_mat <- matrix(one_row, nrow = 1)
    colnames(one_mat) <- model_objs$ANN[[resp]]$colnames
    one_mat <- one_mat[, model_objs$ANN[[resp]]$colnames, drop = FALSE]
    
    # Ennuste
    pred <- predict(model_objs$ANN[[resp]]$model, newdata = one_mat)
    new_forecasts[resp] <- as.numeric(pred)
  }
  
  # Päivitä viivearvot
  prev2_vals <- prev1_vals 
  prev1_vals <- new_forecasts # Edeltävä ennuste viimeisimmäksi viivearvoksi 
  
  forecasts$ANN[i, ] <- new_forecasts # Ennusteiden tallennus
}


# MSE:n lasku
for (j in seq_along(vars)) {
  resp       <- vars[j]
  mse_vals$ANN[resp] <- mse(future_df[[resp]], forecasts$ANN[, resp])
  
  for (i in seq_len(nrow(sq_errors$ANN))) {
    sq_errors$ANN[i,    resp] <- (future_df[[resp]][i] - forecasts$ANN[i,    resp])^2
  }
}

######### Satunnaismetsä  ###########

#Parametrihaku

grid <- expand.grid(
  mtry          = seq(3, 25, by = 2),
  splitrule     = "variance",
  min.node.size = seq(3, 17, by = 2))


for (j in seq_along(vars)) {
  resp   <- vars[j]
  y_full <- train_df2[[resp]]
  X_full <- train_df2 %>% dplyr::select(all_of(vars)) %>% as.matrix()
  
  X_other    <- X_full[, vars != resp, drop = FALSE]
  other_vars <- colnames(X_other)
  X1_o <- X_other[2:(nrow(X_full)-1), , drop = FALSE]
  X2_o <- X_other[1:(nrow(X_full)-2), , drop = FALSE]
  
  rl1 <- y_full[2:(length(y_full)-1)]
  rl2 <- y_full[1:(length(y_full)-2)]
  
  train_mat <- cbind(X1_o, X2_o, rl1, rl2)
  colnames(train_mat) <- c(
    paste0(other_vars, "_lag1"),
    paste0(other_vars, "_lag2"),
    paste0(resp,       "_lag1"),
    paste0(resp,       "_lag2")
  )
  y_target <- y_full[3:length(y_full)]
  
  # Aikasarja ristiinvalidointi
  cv_ctrl <- trainControl(
    method        = "timeslice",
    initialWindow = floor(0.54 * nrow(train_mat)), 
    horizon       = 12,
    skip = 12,
    fixedWindow   = FALSE,
    verboseIter   = FALSE)
  
  # Mallin koulutus
  fit <- caret::train(
    x         = train_mat,
    y         = y_target,
    method    = "ranger",
    trControl = cv_ctrl,
    tuneGrid  = grid,
    num.trees = 1600,
    importance = "impurity")
  
  model_objs$RF[[resp]] <- list(
    model    = fit,
    colnames = colnames(train_mat)
  )
}

prev1_vals <- train_df2[nrow(train_df2), vars] %>% unlist()
prev2_vals <- train_df2[nrow(train_df2) - 1, vars] %>% unlist()


# Ennuste-loop
for (i in seq_len(nrow(future_df))) {
  for (resp in vars) {
    other_vars <- vars[vars != resp]
    one_row <- c(
      prev1_vals[other_vars],
      prev2_vals[other_vars],
      prev1_vals[resp],
      prev2_vals[resp]
    )
    one_mat <- matrix(one_row, nrow = 1)
    colnames(one_mat) <- model_objs$RF[[resp]]$colnames
    one_df <- as.data.frame(one_mat)
    
    pred <- predict(
      model_objs$RF[[resp]]$model,
      newdata = one_df
    )
    forecasts$RF[i, resp] <- as.numeric(pred)
  }
  prev2_vals <- prev1_vals
  prev1_vals <- forecasts$RF[i, ]
}


# MSE ja yksittöiset neliövirheet
for (j in seq_along(vars)) {
  resp      <- vars[j]
  true_vals <- future_df[[resp]]
  mse_vals$RF[resp] <- mean((true_vals - forecasts$RF[, resp])^2)
  for (i in seq_len(nrow(sq_errors$RF))) {
    sq_errors$RF[i, resp] <- (true_vals[i] - forecasts$RF[i, resp])^2
  }
} 

# Muuttujien tärkeys - Kuvaaja
plot(varImp(model_objs$RF[["RKI"]]$model),
     top = 10,
     main="Random Forest muuttujien tärkeys (Y = RKI)")


#### Support Vector Machine - Aikasarja ristiinvalidointi #######
###

# Sovitettava kernelifunktio

kernels <- c("svmRadial","svmLinear")


for (resp in vars) {
  
  # Viivematriisi
  lag_svm <- build_lagged(train_df2, resp)
  Xmat    <- lag_svm$X
  yvec    <- lag_svm$y
  
  dat <- as.data.frame(Xmat)
  dat$y <- yvec
  
  #Aikasarja-ristiinvalidointi, koulutus- ja testiaineiston jako
  slices <- createTimeSlices(
    1:nrow(dat),
    initialWindow = floor(0.54 * nrow(dat)),
    horizon       = 12,
    skip          = 12,
    fixedWindow   = FALSE
  )
  
  train_slices <- slices$train
  test_slices  <- slices$test
  
  # Parametri - grid
  grid_radial <- expand.grid(
    C       = c(0.0075, 0.05, 0.075, 0.1, 1, 10),
    sigma   = c(0.0005, 0.0007, 0.001, 0.005, 0.0075, 0.01, 0.05, 0.1, 1),
    epsilon = c(0.00075, 0.001, 0.005 ,0.1, 0.15, 0.5)
  )
  grid_linear <- expand.grid(
    C       = c(0.0075, 0.05, 0.075, 0.1, 1, 10),
    epsilon = c(0.00075, 0.001, 0.005, 0.1, 0.15, 0.5)
  )
  
  # Radial
  best_radial <- NULL
  for (i in seq_len(nrow(grid_radial))) {
    params <- grid_radial[i, ]
    rmses <- numeric(length(train_slices))
    for (j in seq_along(train_slices)) {
      tr <- train_slices[[j]]
      te <- test_slices[[j]]
      model <- ksvm(
        y ~ .,
        data    = dat[tr, ],                    
        kernel  = "rbfdot",
        kpar    = list(sigma = params$sigma),
        type    = "eps-svr",
        C       = params$C,
        epsilon = params$epsilon,
        scaled  = TRUE
      )
      preds <- predict(model, dat[te, ])
      rmses[j] <- sqrt(mean((preds - dat$y[te])^2))
    }
    avg_rmse <- mean(rmses)
    candidate <- data.frame(
      kernel  = "svmRadial",
      C       = params$C,
      sigma   = params$sigma,
      epsilon = params$epsilon,
      RMSE    = avg_rmse,
      stringsAsFactors = FALSE
    )
    if (is.null(best_radial) || candidate$RMSE < best_radial$RMSE) {
      best_radial <- candidate
    }
  }
  
  best_linear <- NULL
  for (i in seq_len(nrow(grid_linear))) {
    params <- grid_linear[i, ]
    rmses  <- numeric(length(train_slices))
    for (j in seq_along(train_slices)) {
      tr <- train_slices[[j]]
      te <- test_slices[[j]]
      model <- ksvm(
        y ~ .,
        data    = dat[tr, ],       
        kernel  = "vanilladot",
        type    = "eps-svr",
        C       = params$C,
        epsilon = params$epsilon,
        scaled  = TRUE
      )
      preds    <- predict(model, dat[te, ])
      rmses[j] <- sqrt(mean((preds - dat$y[te])^2))
    }
    avg_rmse <- mean(rmses)
    candidate <- data.frame(
      kernel  = "svmLinear",
      C       = params$C,
      sigma   = NA,
      epsilon = params$epsilon,
      RMSE    = avg_rmse,
      stringsAsFactors = FALSE
    )
    if (is.null(best_linear) || candidate$RMSE < best_linear$RMSE) {
      best_linear <- candidate
    }
  }
  
  # Paras malli
  best_fit <- if (best_radial$RMSE <= best_linear$RMSE) best_radial else best_linear
  
  # Parhaan mallin koulutus
  
  if (best_fit$kernel == "svmRadial") {
    final_model <- ksvm(
      y ~ .,
      data    = dat,
      kernel  = "rbfdot",
      kpar    = list(sigma = best_fit$sigma),
      type    = "eps-svr",
      C       = best_fit$C,
      epsilon = best_fit$epsilon,
      scaled  = TRUE
    )
  } else {
    final_model <- ksvm(
      y ~ .,
      data    = dat,
      kernel  = "vanilladot",
      type    = "eps-svr",
      C       = best_fit$C,
      epsilon = best_fit$epsilon,
      scaled  = TRUE
    )
  }
  # Mallin tallennus
  model_objs$SVM[[resp]] <- list(
    fit  = final_model,
    cols = colnames(Xmat)
  )
  
  message(sprintf(
    "Response %s → %s: C=%.4f%s%s (CV-RMSE=%.3f)",
    resp,
    best_fit$kernel,
    best_fit$C,
    if (best_fit$kernel == "svmRadial") sprintf(", σ=%.4f", best_fit$sigma) else "",
    if (!is.na(best_fit$epsilon)) sprintf(", ε=%.4f", best_fit$epsilon) else "",
    best_fit$RMSE
  ))
}


#Viimeisimmät viivearvot ennusteilla
prev1 <- train_df2[nrow(train_df2), vars] %>% unlist()
prev2 <- train_df2[nrow(train_df2) - 1, vars] %>% unlist()

# Ennuste-loop
for (h in seq_len(nrow(future_df))) {
  for (resp in vars) {
    # Matriisi viivearvoista ensimmäistä ennustetta varten
    row_vec <- c(
      prev1[setdiff(vars, resp)],  # exp lag1
      prev2[setdiff(vars, resp)],  # exp lag2
      prev1[resp],                 # response lag1
      prev2[resp]                  # response lag2
    )
    col_vec <- c(
      paste0(setdiff(vars, resp), "_lag1"),
      paste0(setdiff(vars, resp), "_lag2"),
      paste0(resp, "_lag1"),
      paste0(resp, "_lag2")
    )
    #Matriisiksi
    mat_df <- as.data.frame(matrix(row_vec, nrow = 1, dimnames = list(NULL, col_vec)))
    
    # Ennustaminen parhaalla mallilla
    forecasts$SVM[h, resp] <- predict(
      model_objs$SVM[[resp]]$fit,
      newdata = mat_df[, model_objs$SVM[[resp]]$cols, drop = FALSE]
    )
  }
  
  #Viivearvojen päivitys
  prev2 <- prev1
  prev1 <- forecasts$SVM[h, ]
}

# MSE ja yksittäiset neliövirheet
for (j in seq_along(vars)) {
  resp      <- vars[j]
  true_vals <- future_df[[resp]]
  
  mse_vals$SVM[resp] <- mean((true_vals - forecasts$SVM[, resp])^2)
  
  for (i in seq_len(nrow(sq_errors$SVM))) {
    sq_errors$SVM[i, resp] <- (true_vals[i] - forecasts$SVM[i, resp])^2
  }
}

###### Suorat h = 1-4 stepin ennusteet #######
# = Kaikki ennusteet perustuvat toteutuneisiin historiallisiin arvoihin. 
# 2024Q2-2025Q1 ennusteet perustuen toteutuneisiin arvoihin 2024Q1 & 2023Q4
# Jokaiselle peridille 1-4 koulutetaan oma malli

###### Regularisointimenetelmät: LASSO, Ridge & ENEt ######

# Lasso, Ridge & Elastic Net kahdella lag-arvolla


# Ennusteiden listaus

forecasts_dir <- list(
  lasso = matrix(NA, nrow = nrow(future_df), ncol = p,
                 dimnames = list(as.character(future_df$Quarter), vars)),
  ridge = matrix(NA, nrow = nrow(future_df), ncol = p,
                 dimnames = list(as.character(future_df$Quarter), vars)),
  enet  = matrix(NA, nrow = nrow(future_df), ncol = p,
                 dimnames = list(as.character(future_df$Quarter), vars)),
  adalasso = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  XGBoost = matrix(NA, nrow = nrow(future_df), ncol = p,
                   dimnames = list(as.character(future_df$Quarter), vars)),
  SVM = matrix(NA, nrow = nrow(future_df), ncol = p,
               dimnames = list(as.character(future_df$Quarter), vars)),
  ANN = matrix(NA, nrow = nrow(future_df), ncol = p,
               dimnames = list(as.character(future_df$Quarter), vars)),
  RF = matrix(NA, nrow = nrow(future_df), ncol = p,
              dimnames = list(as.character(future_df$Quarter), vars))
)


# Sovitettujen mallien listaus
model_objs_dir <- list(
  lasso = vector("list", length = p),
  ridge = vector("list", length = p),
  enet  = vector("list", length = p),
  adalasso = vector("list", length = p),
  XGBoost = vector("list", length = p),
  SVM = vector("list", length = p),
  ANN = vector("list", length = p),
  RF = vector("list", length = p)
)

for (m in names(model_objs_dir)) {
  names(model_objs_dir[[m]]) <- vars
}

# Keskineliövirheiden listaus
mse_vals_dir <- list(
  lasso = numeric(p),
  ridge = numeric(p),
  enet  = numeric(p),
  adalasso = numeric(p),
  XGBoost  = numeric(p),
  SVM  = numeric(p),
  ANN  = numeric(p),
  RF  = numeric(p)
)
for (m in names(mse_vals_dir)) {
  names(mse_vals_dir[[m]]) <- vars
}

# Yksittäisten ennusteiden neliövirheiden listaus
sq_errors_dir <- list(
  lasso    = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  ridge    = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  enet     = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  adalasso = matrix(NA, nrow = nrow(future_df), ncol = p,
                    dimnames = list(as.character(future_df$Quarter), vars)),
  XGBoost = matrix(NA, nrow = nrow(future_df), ncol = p,
                   dimnames = list(as.character(future_df$Quarter), vars)),
  SVM = matrix(NA, nrow = nrow(future_df), ncol = p,
               dimnames = list(as.character(future_df$Quarter), vars)),
  ANN = matrix(NA, nrow = nrow(future_df), ncol = p,
               dimnames = list(as.character(future_df$Quarter), vars)),
  RF = matrix(NA, nrow = nrow(future_df), ncol = p,
              dimnames = list(as.character(future_df$Quarter), vars)))


#Regularisointimenetelmät
# Mallin koulutus-loop
for (j in seq_along(vars)) {
  resp    <- vars[j]
  y_train <- train_df2[[resp]]
  X_train <- train_df2 %>% dplyr::select(all_of(vars))
  
  for (h in seq_len(4)) {
    # Viivematriisi
    X1        <- X_train[2:(nrow(X_train) - h), , drop = FALSE]
    X2        <- X_train[1:(nrow(X_train) - h - 1), , drop = FALSE]
    train_mat <- as.matrix(cbind(X1, X2))
    colnames(train_mat) <- c(paste0(vars, "_lag1"), paste0(vars, "_lag2"))
    y_train_lag <- y_train[(h + 2):nrow(train_df2)]
    
    # Aikasarja ristiinvalidointi
    ctrl <- trainControl(
      method        = "timeslice",
      initialWindow = floor(nrow(train_mat) * 0.54),
      horizon       = 12,
      skip          = 12,
      fixedWindow   = TRUE
    )
    
    # LASSO
    grid_lasso <- expand.grid(
      alpha  = 1,
      lambda = 10^seq(-3, 1, length = 100)
    )
    model_objs_dir$lasso[[resp]][[h]] <- caret::train(
      x         = train_mat,
      y         = y_train_lag,
      method    = "glmnet",
      trControl = ctrl,
      tuneGrid  = grid_lasso,
      metric    = "RMSE"
    )
    
    # Ridge
    grid_ridge <- expand.grid(
      alpha  = 0,
      lambda = 10^seq(-3, 1, length = 100)
    )
    model_objs_dir$ridge[[resp]][[h]] <- caret::train(
      x         = train_mat,
      y         = y_train_lag,
      method    = "glmnet",
      trControl = ctrl,
      tuneGrid  = grid_ridge,
      metric    = "RMSE"
    )
    
    # Elastic Net
    grid_enet <- expand.grid(
      alpha  = seq(0.1, 0.9, by = 0.05),
      lambda = 10^seq(-3, 1, length = 100)
    )
    model_objs_dir$enet[[resp]][[h]] <- caret::train(
      x         = train_mat,
      y         = y_train_lag,
      method    = "glmnet",
      trControl = ctrl,
      tuneGrid  = grid_enet,
      metric    = "RMSE"
    )
    
    # AdaLasso
    
    # Ridge, jolla painotukset eri kertoimien sakkotermeille
    cv_r0 <- cv.glmnet(
      x            = train_mat,
      y            = y_train_lag,
      alpha        = 0,
      nfolds       = 5,
      type.measure = "mse"
    )
    beta0 <- as.numeric(coef(cv_r0, s = "lambda.min"))[-1]
    wts   <- 1 / abs(beta0) # Ridge-kertoimienkäänteisluku sakkotermiksi
    wts[!is.finite(wts)] <- max(wts[is.finite(wts)])
    
    #AdaLasso
    grid_ada <- expand.grid(
      alpha  = seq(0.1, 1, by = 0.05),
      lambda = 10^seq(-3, 1, length = 100)
    )
    model_objs_dir$adalasso[[resp]][[h]] <- caret::train(
      x              = train_mat,
      y              = y_train_lag,
      method         = "glmnet",
      trControl      = ctrl,
      tuneGrid       = grid_ada,
      metric         = "RMSE",
      penalty.factor = wts
    )
  }
}


# Kaksi viimeisintä viivearvoa suoraan testidataan
prev1_d <- as.numeric(
  train_df2 %>%
    filter(Quarter == as.yearqtr("2024 Q1")) %>%
    dplyr::select(all_of(vars))
)
prev2_d <- as.numeric(
  train_df2 %>%
    filter(Quarter == as.yearqtr("2023 Q4")) %>%
    dplyr::select(all_of(vars))
)

# Näistä arvoistga matriisi, joihin perustuen ensimmäinen ennuste muodostetaan
Xlag_d <- matrix(c(prev1_d, prev2_d), nrow = 1)
colnames(Xlag_d) <- c(paste0(vars, "_lag1"), paste0(vars, "_lag2"))

# Ennuste-Loop
for (i in seq_len(4)) {
  for (j in seq_along(vars)) {
    resp <- vars[j]
    
    forecasts_dir$lasso[i,    resp] <- predict(
      model_objs_dir$lasso[[resp]][[i]],
      newdata = as.data.frame(Xlag_d)
    )
    forecasts_dir$ridge[i,    resp] <- predict(
      model_objs_dir$ridge[[resp]][[i]],
      newdata = as.data.frame(Xlag_d)
    )
    forecasts_dir$enet[i,     resp] <- predict(
      model_objs_dir$enet[[resp]][[i]],
      newdata = as.data.frame(Xlag_d)
    )
    forecasts_dir$adalasso[i, resp] <- predict(
      model_objs_dir$adalasso[[resp]][[i]],
      newdata = as.data.frame(Xlag_d)
    )
  }
}

mse_vals_dir$lasso
mse_vals_dir$ridge
mse_vals_dir$enet

# MSE-looppi
for (j in seq_along(vars)) {
  resp      <- vars[j]
  true_vals <- future_df[[resp]]
  
  mse_vals_dir$lasso[resp]    <- mse(true_vals, forecasts_dir$lasso[, resp])
  mse_vals_dir$ridge[resp]    <- mse(true_vals, forecasts_dir$ridge[, resp])
  mse_vals_dir$enet[resp]     <- mse(true_vals, forecasts_dir$enet[, resp])
  mse_vals_dir$adalasso[resp] <- mse(true_vals, forecasts_dir$adalasso[, resp])
  
  for (i in seq_len(nrow(sq_errors_dir$lasso))) {
    sq_errors_dir$lasso[i,    resp] <- (true_vals[i] - forecasts_dir$lasso[i,    resp])^2
    sq_errors_dir$ridge[i,    resp] <- (true_vals[i] - forecasts_dir$ridge[i,    resp])^2
    sq_errors_dir$enet[i,     resp] <- (true_vals[i] - forecasts_dir$enet[i,     resp])^2
    sq_errors_dir$adalasso[i, resp] <- (true_vals[i] - forecasts_dir$adalasso[i, resp])^2
  }
}


## Muuttujien kertoimien tarkastelu

models_RKI <- model_objs_dir[c("lasso","enet","adalasso")] #Mallit, jotka tekevät muuttujanvalinnan
models_RKI <- lapply(models_RKI, `[[`, "RKI")

preds <- rownames(coef(models_RKI[[1]][[1]], s = "lambda.min"))[-1]

col_names <- as.vector(outer(c("Lasso","Enet","Adalasso"), seq_len(4), 
                             FUN = function(m,h) paste0(m, "Q", h)))
coef_mat <- matrix(NA,
                   nrow = length(preds),
                   ncol = length(col_names),
                   dimnames = list(preds, col_names))

for(m in c("Lasso","Enet","Adalasso")) {
  for(h in seq_len(4)) {
    coefs <- as.vector(coef(models_RKI[[m]][[h]], s = "lambda.min"))[-1]
    coef_mat[, paste0(m, "Q", h)] <- coefs
  }
}

coef_df <- as.data.frame(coef_mat)
coef_df <- coef_df[rowSums(coef_df != 0) > 0, ]


####
####### Support Vector Machine #######

build_lagged <- function(df_sub, resp, h) {
  y <- df_sub[[resp]]
  X <- df_sub %>%
    dplyr::select(all_of(vars)) %>%
    dplyr::select(-all_of(resp)) %>%
    as.matrix()
  # Viiveen h=1 matriisi training-dataksi generalisoituna
  X1 <- X[2:(nrow(train_df2) - h),     , drop = FALSE]
  X2 <- X[1:(nrow(train_df2) - h - 1), , drop = FALSE]
  # Vasteen lag-arvot
  y1 <- y[2:(nrow(train_df2) - h)]
  y2 <- y[1:(nrow(train_df2) - h - 1)]
  mat <- cbind(X1, X2, lag1 = y1, lag2 = y2)
  colnames(mat) <- c(
    paste0(colnames(X), "_lag1"),
    paste0(colnames(X), "_lag2"),
    paste0(resp,         "_lag1"),
    paste0(resp,         "_lag2")
  )
  list(
    X = mat,
    y = y[(h + 2):nrow(train_df2)]
  )
}


# Mallin kouluttaminen

# Mallin kouluttaminen with epsilon tuning (manual CV)
for (resp in vars) {
  model_objs_dir$SVM[[resp]] <- vector("list", 4)
  
  for (h in 1:4) {
    # Viivematriisi
    lag_svm <- build_lagged(train_df2, resp, h)
    Xmat    <- lag_svm$X
    yvec    <- lag_svm$y
    
    dat <- as.data.frame(Xmat)
    dat$y <- yvec
    
    # Time-slice splits (mirrors your previous trainControl)
    slices <- createTimeSlices(
      1:nrow(dat),
      initialWindow = floor(0.54 * nrow(dat)),
      horizon       = 12,
      skip          = 12,
      fixedWindow   = FALSE
    )
    train_slices <- slices$train
    test_slices  <- slices$test
    
    # Grids
    grid_radial <- expand.grid(
      C       = c(0.0075, 0.05, 0.075, 0.1, 1, 10),
      sigma   = c(0.0005, 0.0007, 0.001, 0.005, 0.0075, 0.01, 0.05, 0.1, 1),
      epsilon = c(0.001, 0.005 ,0.1, 0.15)
    )
    grid_linear <- expand.grid(
      C       = c(0.0075, 0.05, 0.075, 0.1, 1, 10),
      epsilon = c(0.001, 0.005, 0.1, 0.15)
    )
    
    
    # Radiaali funktio
    best_radial <- NULL
    for (i in seq_len(nrow(grid_radial))) {
      params <- grid_radial[i, ]
      rmses <- numeric(length(train_slices))
      for (j in seq_along(train_slices)) {
        tr <- train_slices[[j]]
        te <- test_slices[[j]]
        model <- ksvm(
          y ~ .,
          data    = dat[tr, ],             
          kernel  = "rbfdot",
          kpar    = list(sigma = params$sigma),
          type    = "eps-svr",
          C       = params$C,
          epsilon = params$epsilon,
          scaled  = TRUE
        )
        preds <- predict(model, dat[te, ])
        rmses[j] <- sqrt(mean((preds - dat$y[te])^2))
      }
      avg_rmse <- mean(rmses)
      candidate <- data.frame(
        kernel  = "svmRadial",
        C       = params$C,
        sigma   = params$sigma,
        epsilon = params$epsilon,
        RMSE    = avg_rmse,
        stringsAsFactors = FALSE
      )
      if (is.null(best_radial) || candidate$RMSE < best_radial$RMSE) {
        best_radial <- candidate
      }
    }
    
    # Lineaarinen funktio
    best_linear <- NULL
    for (i in seq_len(nrow(grid_linear))) {
      params <- grid_linear[i, ]
      rmses <- numeric(length(train_slices))
      for (j in seq_along(train_slices)) {
        tr <- train_slices[[j]]
        te <- test_slices[[j]]
        model <- ksvm(
          y ~ .,
          data    = dat[tr, ],          
          kernel  = "vanilladot",
          type    = "eps-svr",
          C       = params$C,
          epsilon = params$epsilon,
          scaled  = TRUE
        )
        preds <- predict(model, dat[te, ])
        rmses[j] <- sqrt(mean((preds - dat$y[te])^2))
      }
      avg_rmse <- mean(rmses)
      candidate <- data.frame(
        kernel  = "svmLinear",
        C       = params$C,
        sigma   = NA,
        epsilon = params$epsilon,
        RMSE    = avg_rmse,
        stringsAsFactors = FALSE
      )
      if (is.null(best_linear) || candidate$RMSE < best_linear$RMSE) {
        best_linear <- candidate
      }
    }
    
    # Pick best overall
    best_fit <- if (best_radial$RMSE <= best_linear$RMSE) best_radial else best_linear
    
    # Fit final model on all data
    if (best_fit$kernel == "svmRadial") {
      final_fit <- ksvm(
        y ~ .,
        data    = dat,
        kernel  = "rbfdot",
        kpar    = list(sigma = best_fit$sigma),
        type    = "eps-svr",
        C       = best_fit$C,
        epsilon = best_fit$epsilon,
        scaled  = TRUE
      )
    } else {
      final_fit <- ksvm(
        y ~ .,
        data    = dat,
        kernel  = "vanilladot",
        type    = "eps-svr",
        C       = best_fit$C,
        epsilon = best_fit$epsilon,
        scaled  = TRUE
      )
    }
    
    # Save
    model_objs_dir$SVM[[resp]][[h]] <- list(
      fit  = final_fit,
      cols = colnames(Xmat)
    )
    
    message(sprintf(
      "Resp %s, h=%d → %s: C=%.4f%s%s (RMSE=%.3f)",
      resp, h,
      best_fit$kernel,
      best_fit$C,
      if (best_fit$kernel == "svmRadial") sprintf(", σ=%.4f", best_fit$sigma) else "",
      if (!is.na(best_fit$epsilon)) sprintf(", ε=%.4f", best_fit$epsilon) else "",
      best_fit$RMSE
    ))
  }
}

# Kaksi viimeisintä viivearvoa suoraan testidataan 
prev1_d <- train_df2 %>%
  filter(Quarter == as.yearqtr("2024 Q1")) %>%
  dplyr::select(all_of(vars)) %>%
  unlist()
prev2_d <- train_df2 %>%
  filter(Quarter == as.yearqtr("2023 Q4")) %>%
  dplyr::select(all_of(vars)) %>%
  unlist()

for (h in 1:4) {
  new_pred <- numeric(p); names(new_pred) <- vars
  
  for (resp in vars) {
    # Ennustematriisi
    row_vec <- c(
      prev1_d[ setdiff(vars, resp) ],  # selittävien lag1
      prev2_d[ setdiff(vars, resp) ],  # selittävien lag2
      prev1_d[ resp ],                      # responsen lag1
      prev2_d[ resp ]                       # responsen lag2
    )
    col_vec <- c(
      paste0(setdiff(vars, resp), "_lag1"),
      paste0(setdiff(vars, resp), "_lag2"),
      paste0(resp,                "_lag1"),
      paste0(resp,                "_lag2")
    )
    mat_df <- as.data.frame(matrix(row_vec, nrow = 1, dimnames = list(NULL, col_vec)))
    
    # Ennuste 
    m_svm     <- model_objs_dir$SVM[[resp]][[h]]$fit
    
    new_pred[resp] <- predict(
      model_objs_dir$SVM[[resp]][[h]]$fit,
      newdata = mat_df[, model_objs_dir$SVM[[resp]][[h]]$cols, drop = FALSE]
    )
  }
  # Ennusteen tallennus
  forecasts_dir$SVM[h, ] <- new_pred
}

# MSE
for (resp in vars) {
  mse_vals_dir$SVM[resp] <- mse(future_df[[resp]][1:4], forecasts_dir$SVM[, resp])
  sq_errors_dir$SVM[, resp] <- (future_df[[resp]][1:4] - forecasts_dir$SVM[, resp])^2
}



##### XGBoost #######

# Kouluttaminen
for (resp in vars) {
  y_full   <- train_df2[[resp]]
  X_other  <- train_df2 %>% select(all_of(vars)) %>% select(-all_of(resp))
  other_nm <- colnames(X_other)
  
  # Viivematriisi
  X1_o      <- as.matrix(X_other[2:(nrow(X_other)-1), ])
  X2_o      <- as.matrix(X_other[1:(nrow(X_other)-2), ])
  resp_lag1 <- y_full[2:(length(y_full)-1)]
  resp_lag2 <- y_full[1:(length(y_full)-2)]
  base_mat  <- cbind(X1_o, X2_o, resp_lag1, resp_lag2)
  base_cols <- colnames(base_mat) <- c(
    paste0(other_nm, "_lag1"),
    paste0(other_nm, "_lag2"),
    paste0(resp,     "_lag1"),
    paste0(resp,     "_lag2")
  )
  
  # 4 mallia per muuttuja
  model_objs_dir$XGBoost[[resp]] <- vector("list", 4)
  
  # Ennuste loop neljälle periodille
  for (h in 1:4) {
    # 
    y_target_h  <- y_full[(3 + h - 1):length(y_full)]
    train_mat_h <- base_mat[1:(nrow(base_mat) - h + 1), , drop = FALSE]
    
    # XGBoost matriisi
    dtrain_h <- xgb.DMatrix(data = train_mat_h, label = y_target_h, missing = NA)
    
    # TS-CV
    slices_h  <- createTimeSlices(
      1:nrow(train_mat_h),
      initialWindow = floor(0.54 * nrow(train_mat_h)),
      horizon       = 12,
      fixedWindow   = FALSE,
      skip = 12
    )
    xgb_folds_h <- lapply(slices_h$test, as.integer)
    
    # 3) Bayesian optimointi
    BO_gbtree_h <- BayesianOptimization(
      FUN = function(eta, max_depth, subsample, colsample_bytree, lambda, alpha) {
        params <- list(
          booster          = "gbtree",
          objective        = "reg:squarederror",
          eval_metric      = "rmse",
          eta              = eta,
          max_depth        = as.integer(max_depth),
          subsample        = subsample,
          colsample_bytree = colsample_bytree,
          lambda           = lambda,
          alpha            = alpha
        )
        cv_out <- xgb.cv(
          params                = params,
          data                  = dtrain_h,
          nrounds               = 1500,
          folds                 = xgb_folds_h,
          early_stopping_rounds = 20,
          verbose               = 0
        )
        list(
          Score = -min(cv_out$evaluation_log$test_rmse_mean),
          Pred  = cv_out$best_iteration
        )
      },
      bounds = list(
        eta              = c(0.00090, 0.05),
        max_depth        = c(3L, 10L),
        subsample        = c(0.5, 0.8),
        colsample_bytree = c(0.5, 0.8),
        lambda           = c(0, 0.8),
        alpha            = c(0, 0.8)),
      init_points = 5,
      n_iter      = 20,
      acq         = "ucb",
      kappa       = 2.576,
      verbose     = FALSE)
    
    bp_h <- BO_gbtree_h$Best_Par
    best_params_h <- list(
      booster          = "gbtree",
      objective        = "reg:squarederror",
      eval_metric      = "rmse",
      eta              = bp_h["eta"],
      max_depth        = as.integer(bp_h["max_depth"]),
      subsample        = bp_h["subsample"],
      colsample_bytree = bp_h["colsample_bytree"],
      lambda           = bp_h["lambda"],
      alpha            = bp_h["alpha"])
    
    cv_fin_h <- xgb.cv(
      params                = best_params_h,
      data                  = dtrain_h,
      nrounds               = 1600,
      folds                 = xgb_folds_h,
      early_stopping_rounds = 15,
      verbose               = 0)
    
    nrounds_h <- cv_fin_h$best_iteration
    
    # Valitun mallin koulutus jokaiselle periodille
    final_mod_h <- xgb.train(
      params  = best_params_h,
      data    = dtrain_h,
      nrounds = nrounds_h,
      verbose = 0)
    
    # Mallien tallennus
    model_objs_dir$XGBoost[[resp]][[h]] <- list(
      model    = final_mod_h,
      colnames = base_cols)
  }
}
forecasts$RF
# Ennusteet
full_mat     <- train_df2 %>% arrange(Quarter) %>% select(all_of(vars)) %>% as.matrix()
prev1_valsRFprev1_vals   <- full_mat[nrow(full_mat),   ]
prev2_vals   <- full_mat[nrow(full_mat)-1, ]

for (h in 1:4) {
  for (resp in vars) {
    other_vars <- setdiff(vars, resp)
    one_row <- c(
      prev1_vals[other_vars], prev2_vals[other_vars],
      prev1_vals[resp],       prev2_vals[resp])
    
    one_mat <- matrix(one_row, nrow = 1)
    colnames(one_mat) <- model_objs_dir$XGBoost[[resp]][[h]]$colnames
    
    dtest <- xgb.DMatrix(data = one_mat, missing = NA)
    forecasts_dir$XGBoost[h, resp] <- as.numeric(
      predict(model_objs_dir$XGBoost[[resp]][[h]]$model, dtest))
  }
}

# MSE ja yksittäiset neliövirheet
for (resp in vars) {
  mse_vals_dir$XGBoost[resp] <- mse(future_df[[resp]], forecasts_dir$XGBoost[, resp])
  sq_errors_dir$XGBoost[, resp] <- (future_df[[resp]] - forecasts_dir$XGBoost[, resp])^2
}
print(mse_xgbh4_d)
print(forecasts_xgb_d)
sq_errors_xgb_d

sqrt(mse_xgbh4_d) / sqrt(mse_arma)

####### Neuroverkko #######
# Ennusteiden ja mallien tallennus


# Koulutus loop
tune_grid <- expand.grid(
  layer1 = c(5, 5, 5),                
  layer2 = c(0, 5, 5),
  layer3 = c(0, 0, 5),
  decay  = 10^seq(-4, -1, length = 15)
)

# Koulutus loop
for (j in seq_along(vars)) {
  resp     <- vars[j]
  y_full   <- train_df2[[resp]]
  X_full   <- train_df2 %>% select(all_of(vars))
  X_other  <- X_full %>% select(-all_of(resp))
  
  # Viivematriisit
  X1_other   <- as.matrix(X_other[2:(nrow(train_df2)-1), ])
  X2_other   <- as.matrix(X_other[1:(nrow(train_df2)-2), ])
  resp_lag1  <- y_full[2:(nrow(train_df2)-1)]
  resp_lag2  <- y_full[1:(nrow(train_df2)-2)]
  base_mat   <- cbind(X1_other, X2_other, resp_lag1, resp_lag2)
  base_cols  <- colnames(base_mat) <- c(
    paste0(colnames(X_other), "_lag1"),
    paste0(colnames(X_other), "_lag2"),
    paste0(resp, "_lag1"),
    paste0(resp, "_lag2")
  )
  
  # Ennuste loop
  for (h in 1:4) {
    y_target_h   <- y_full[(3 + h - 1):nrow(train_df2)]
    train_mat_h  <- base_mat[1:(nrow(base_mat) - h + 1), , drop = FALSE]
    
    ctrl_h <- trainControl(
      method           = "timeslice",
      initialWindow    = floor(nrow(train_mat_h) * 0.54),
      horizon          = 12,
      fixedWindow      = FALSE,
      skip             = 12,
      summaryFunction  = defaultSummary
    )
    
    fit_h <- train(
      x          = train_mat_h,
      y          = y_target_h,
      method     = "mlpWeightDecayML",  
      preProcess = c("center", "scale"), # Muuttujien standardisointi koulutusta varten
      tuneGrid   = tune_grid,
      trControl  = ctrl_h,
      linOut     = TRUE,             # Regressioennuste
      maxit      = 750 # 
    )
    
    model_objs_dir$ANN[[resp]][[h]] <- list(
      model = fit_h,
      cols  = base_cols
    )
  }
}

# Kaksi viimeisinta arvoa tehtäville ennusteille
prev1_vals <- train_df2 %>%
  filter(Quarter == as.yearqtr("2024 Q1")) %>%
  select(all_of(vars)) %>% unlist()
prev2_vals <- train_df2 %>%
  filter(Quarter == as.yearqtr("2023 Q4")) %>%
  select(all_of(vars)) %>% unlist()

# Suora ennuste seuraavalle neljälle periodille
for (h in 1:4) {
  for (j in seq_along(vars)) {
    resp <- vars[j]
    one_row <- c(
      prev1_vals[vars != resp], prev2_vals[vars != resp],
      prev1_vals[resp], prev2_vals[resp])
    
    one_mat <- matrix(one_row, nrow = 1,
                      dimnames = list(NULL, model_objs_dir$ANN[[resp]][[h]]$cols))
    
    forecasts_dir$ANN[h, resp] <- as.numeric(predict(model_objs_dir$ANN[[resp]][[h]]$model, newdata = one_mat))
  }
}


# MSE
for (resp in vars) {
  mse_vals_dir$ANN[resp] <- mse(future_df[[resp]], forecasts_dir$ANN[, resp])
  sq_errors_dir$ANN[, resp] <- (future_df[[resp]] - forecasts_dir$ANN[, resp])^2
}

####### Satunnaismetsä #######

# Parametrihaku


grid <- expand.grid(
  mtry          = seq(3, 27, by = 2), #Tarkasteltujen muuttujien määrä per puu
  splitrule     = "variance",
  min.node.size = seq(3, 12, by = 2))#Minimimäärä havaintoja, mitä viimeisiin solmuihin pitää jäädä


for (resp in vars) {
  y_full   <- train_df2[[resp]]
  X_full   <- train_df2 %>% dplyr::select(all_of(vars)) %>% as.matrix()
  X_other  <- X_full[, vars != resp, drop = FALSE]
  other_nm <- colnames(X_other)
  
  # Viivematriisinteko
  X1_o      <- X_other[2:(nrow(X_full)-1), , drop = FALSE]
  X2_o      <- X_other[1:(nrow(X_full)-2), , drop = FALSE]
  rl1       <- y_full[2:(length(y_full)-1)]
  rl2       <- y_full[1:(length(y_full)-2)]
  base_mat  <- cbind(X1_o, X2_o, rl1, rl2)
  base_cols <- colnames(base_mat) <- c(
    paste0(other_nm, "_lag1"),
    paste0(other_nm, "_lag2"),
    paste0(resp,     "_lag1"),
    paste0(resp,     "_lag2")
  )
  
  # Lista malleille
  model_objs_dir$RF[[resp]] <- vector("list", 4)
  
  # Suora ennusteet
  for (h in 1:4) {
    
    train_mat_h <- base_mat[1:(nrow(base_mat) - h + 1), , drop = FALSE]
    y_target_h  <- y_full[(3 + h - 1):length(y_full)]
    n           <- nrow(train_mat_h)
    
    cv_ctrl <- trainControl(
      method        = "timeslice",
      initialWindow = floor(0.54 * nrow(train_mat_h)), 
      horizon       = 12,
      fixedWindow   = FALSE,
      skip = 12,
      summaryFunction = defaultSummary)
    
    # Dataframeiksi
    df_h <- as.data.frame(train_mat_h)
    df_h$.y <- y_target_h
    
    fit <- caret::train(
      .y ~ .,
      data      = df_h,
      method    = "ranger",
      metric    = "RMSE",
      trControl = cv_ctrl,
      tuneGrid  = grid,
      num.trees     = 1200,
      importance = "impurity"
    )
    
    model_objs_dir$RF[[resp]][[h]] <- list(
      model    = fit,
      colnames = base_cols
    )
  }
}

# Ennusteiden muodostaminen
full_mat   <- train_df2 %>% arrange(Quarter) %>% select(all_of(vars)) %>% as.matrix()
prev1_vals <- full_mat[nrow(full_mat),   ]
prev2_vals <- full_mat[nrow(full_mat)-1, ]

for (h in 1:4) {
  for (resp in vars) {
    other_vars <- setdiff(vars, resp)
    one_row    <- c(
      prev1_vals[other_vars], prev2_vals[other_vars],
      prev1_vals[resp],       prev2_vals[resp]
    )
    one_mat    <- matrix(one_row, nrow = 1)
    colnames(one_mat) <- model_objs_dir$RF[[resp]][[h]]$colnames
    pred        <- predict(
      model_objs_dir$RF[[resp]][[h]]$model,
      newdata = as.data.frame(one_mat)
    )
    forecasts_dir$RF[h, resp] <- as.numeric(pred)
  }
}

# MSE ja yksittäiset neliövirheet
for (resp in vars) {
  mse_vals_dir$RF[resp]      <- mean((future_df[[resp]] - forecasts_dir$RF[, resp])^2)
  sq_errors_dir$RF[, resp] <- (future_df[[resp]] - forecasts_dir$RF[, resp])^2
}




#####################################################################
############ TESTI ##########

#### Kertoimet, taulukot



sds <- sapply(df[-1], sd, na.rm = TRUE)

sds_df <- data.frame(
  variable = names(sds),
  sd       = as.numeric(sds),
  row.names = NULL
)
sds_df <- sds_df[order(sds_df$sd), ]

# view
print(sds_df)


sed_df <- data.frame(
  ARMA = sqrt(sq_errors_arma[, "RKI"]),
  LASSO_r = sqrt(sq_errors$lasso[,"RKI"]),
  LASSO_d = sqrt(sq_errors_dir$lasso[,"RKI"]),
  Ridge_r = sqrt(sq_errors$ridge[, "RKI"]),
  Ridge_d = sqrt(sq_errors_dir$ridge[, "RKI"]),
  ENet_r = sqrt(sq_errors$enet[, "RKI"]),
  ENet_d = sqrt(sq_errors_dir$enet[, "RKI"]),
  AdaLasso_r = sqrt(sq_errors$adalasso[, "RKI"]),
  AdaLasso_d = sqrt(sq_errors_dir$adalasso[, "RKI"]),
  row.names = as.character(future_df$Quarter)
)

sed_df <- data.frame(
  ARMA = sqrt(sq_errors_arma[, "RKI"]),
  RF_r = sqrt(sq_errors$RF[,"RKI"]),
  RF_d = sqrt(sq_errors_dir$RF[,"RKI"]),
  XGBoost_r = sqrt(sq_errors$XGBoost[, "RKI"]),
  XGBoost_d = sqrt(sq_errors_dir$XGBoost[, "RKI"]),
  SVM_r = sqrt(sq_errors$SVM[, "RKI"]),
  SVM_d = sqrt(sq_errors_dir$SVM[, "RKI"]),
  ANN_r = sqrt(sq_errors$ANN[, "RKI"]),
  ANN_d = sqrt(sq_errors_dir$ANN[, "RKI"]),
  row.names = as.character(future_df$Quarter)
)



regse_df <- data.frame(
  ARMA = sq_errors_arma[, "RKI"],
  LASSO = sq_errors_dir$lasso[,"RKI"],
  Ridge = sq_errors_dir$ridge[, "RKI"],
  ENet = sq_errors_dir$enet[, "RKI"],
  AdaLasso = sq_errors_dir$adalasso[, "RKI"],
  XGBoost = sq_errors_dir$XGBoost[, "RKI"],
  SVM = sq_errors_dir$SVM[, "RKI"],
  RF = sq_errors_dir$RF[, "RKI"],
  ANN = sq_errors_dir$ANN[, "RKI"],
  row.names = as.character(future_df$Quarter)
)

reg2_df  <- cbind(
  `SE (Y = RKI)` = rownames(regse_df),
  regse_df)

rownames(reg2_df) <- NULL
sq_errors_svm_d


######### Kuvaajia

hist  <- train_df2 %>%
  filter(as.integer(format(as.Date(Quarter), "%Y")) >= 2021) %>%
  transmute(
    Quarter = as.Date(Quarter),
    Data    = P51KN111
  )

fut  <- future_df %>%
  transmute(
    Quarter = as.Date(Quarter),
    Data    = P51KN111
  )

make_panel <- function(model_name) {
  rec_fc <- tibble(
    Quarter  = as.Date(future_df$Quarter),
    forecast = forecasts[[model_name]][, "P51KN111"],
    type     = "Rekursiivinen"
  )
  dir_fc <- tibble(
    Quarter  = as.Date(future_df$Quarter),
    forecast = forecasts_dir[[model_name]][, "P51KN111"],
    type     = "Suora"
  )
  
  observed <- bind_rows(hist, fut) %>%
    arrange(Quarter)
  
  ggplot() +
    
    geom_line(data = observed,
              aes(Quarter, Data, group = 1),
              color = "black", size = 1.0) +
    geom_line(data = rec_fc,
              aes(Quarter, forecast, color = type),
              linetype = "dashed", size = 1.2) +
    geom_line(data = dir_fc,
              aes(Quarter, forecast, color = type),
              linetype = "longdash", size = 1.2) +
    scale_color_manual(NULL, values = c("Rekursiivinen" = "blue", "Suora" = "red")) +
    labs(
      title = toupper(model_name),
      x     = "Quarter", 
      y     = "P51KN111"
    ) +
    theme_minimal()
}

p_xgb     <- make_panel("XGBoost")
p_svm     <- make_panel("SVM")
p_ann      <- make_panel("ANN")
p_rfb  <- make_panel("RF")


p_lasso     <- make_panel("lasso")
p_ridge     <- make_panel("ridge")
p_enet      <- make_panel("enet")
p_adalasso  <- make_panel("adalasso")


(p_lasso + p_ridge) /
  (p_enet  + p_adalasso) +
  plot_annotation(title = "P51KN111: Suorat & Rekursiiviset ennusteet")


(p_xgb + p_svm) /
  (p_rfb + p_ann) +
  plot_annotation(title = "P51KN111: Suorat & rekursiiviset ennusteet")

##### Testi rekursiivisten ennusteiden yhdistäminen ######

# Luodaan erillinen validointidata parhaille malleille (2023Q2-2024Q1)

# (Keski)neliövirheden listaus
squared_errors <- matrix(NA, nrow = h, ncol = length(vars),
                         dimnames = list(forecast_quarters, vars))
mse_values <- list(mse = numeric(p))

for (m in names(mse_values)) {
  names(mse_values[[m]]) <- vars
}


# Jokaiselle muuttujalle malli, joka minimoi keskineliövirheen testiajanjaksolla
mse_f <- lapply(sq_errors, function(df) {
  colMeans(df[1:8, , drop = FALSE], na.rm = TRUE)
})

best_model_for_var <- sapply(vars, function(v) {
  model_mses <- sapply(mse_f, `[[`, v)
  names(which.min(model_mses[model_mses >0]))
})
best_model_for_var



# Ennusteiden tallennus
h <- 4
best_forecasts <- matrix(NA, nrow = h, ncol = length(vars),
                         dimnames = list(as.character(as.yearqtr("2024 Q2") + 0:3/4), vars))

# Ensimmäiset viivetermit


# 2. Tai todelliset viivetermit
prev1 <- as.numeric(future_df %>%
                      filter(Quarter == as.yearqtr("2024 Q1")) %>%
                      dplyr::select(all_of(vars)))
prev2 <- as.numeric(future_df %>%
                      filter(Quarter == as.yearqtr("2023 Q4")) %>%
                      dplyr::select(all_of(vars)))

# Ennuste-loop
for (i in 1:h) {
  
  X_lag <- matrix(c(prev1, prev2), nrow = 1)
  colnames(X_lag) <- c(paste0(vars, "_lag1"), paste0(vars, "_lag2"))
  
  this_forecast <- numeric(length(vars))
  names(this_forecast) <- vars
  
  for (v in vars) {
    best_model <- best_model_for_var[v]
    model <- model_objs[[best_model]][[v]]
    
    this_forecast[v] <- tryCatch({
      if (best_model %in% c("lasso", "ridge", "enet")) {
        used_cols <- setdiff(model$glmnet.fit$beta@Dimnames[[1]], "(Intercept)")
        used_cols <- intersect(used_cols, colnames(X_lag))
        newx <- X_lag[, used_cols, drop = FALSE]
        predict(model, s = model$lambda.min, newx = newx)
        
      } else if (best_model == "adalasso") {
        used_cols <- setdiff(model$model$glmnet.fit$beta@Dimnames[[1]], "(Intercept)")
        used_cols <- intersect(used_cols, colnames(X_lag))
        newx <- X_lag[, used_cols, drop = FALSE]
        predict(model$model, s = model$model$lambda.min, newx = newx)
        
      } else if (best_model == "XGBoost") {
        used_cols <- intersect(model$colnames, colnames(X_lag))
        newx <- X_lag[, used_cols, drop = FALSE]
        dtest <- xgb.DMatrix(data = newx)
        as.numeric(predict(model$model, dtest))
        
      } else if (best_model == "SVM") {
        used_cols <- intersect(model$cols, colnames(X_lag))
        newx <- as.data.frame(X_lag[, used_cols, drop = FALSE])
        as.numeric(predict(model$fit, newdata = newx))
        
      } else if (best_model == "ANN") {
        used_cols <- intersect(model$colnames, colnames(X_lag))
        newx <- as.data.frame(X_lag[, used_cols, drop = FALSE])
        as.numeric(predict(model$model, newdata = newx))
        
      } else if (best_model == "RF") {
        used_cols <- intersect(model$colnames, colnames(X_lag))
        newx <- as.data.frame(X_lag[, used_cols, drop = FALSE])
        as.numeric(predict(model$model, newdata = newx))
        
      } else {
        stop(sprintf("Unsupported model type for %s", v))
      }
      
    }, error = function(e) {
      warning(sprintf("Forecast failed for %s (%s): %s", v, best_model, e$message))
      NA
    })
  }
  
  # Save and update lags
  best_forecasts[i, ] <- this_forecast
  prev2 <- prev1
  prev1 <- this_forecast
}

best_forecasts

# MSE ja neliövirhe looppi

for (j in seq_along(vars)) {
  resp      <- vars[j]
  true_vals2 <- future_df2[[resp]]
  #Keskineliövirhe
  mse_values$mse[resp] <- mse(true_vals2, best_forecasts[, resp])
  
  # Yksittäiset neliövirheet jokaiselle ennusteajankohdalle (h=1-4)
  for (i in seq_len(nrow(squared_errors))) {
    squared_errors[i,    resp] <- (true_vals2[i] - best_forecasts[i,    resp])^2
  }
}





# Kuvaajat
# Funktio, joka tuottaa kuvaajat mallin suorista ja rekursiivisista ennusteista
# syötä malli ja muuttuja
make_panel <- function(model_name, response_var) {
  
  hist <- train_df2 %>%
    filter(lubridate::year(as.Date(Quarter)) >= 2016) %>%
    transmute(
      Quarter = as.Date(Quarter),
      Data    = !!sym(response_var)
    )
  
  fut <- future_df %>%
    transmute(
      Quarter = as.Date(Quarter),
      Data    = !!sym(response_var)
    )
  
  observed <- bind_rows(hist, fut) %>%
    arrange(Quarter)
  
  rec_vals <- forecasts[[model_name]][ , response_var, drop = TRUE]
  dir_vals <- forecasts_dir[[model_name]][ , response_var, drop = TRUE]
  
  rec_fc <- tibble(
    Quarter  = as.Date(future_df$Quarter),
    forecast = rec_vals,
    type     = "Rekursiivinen"
  )
  dir_fc <- tibble(
    Quarter  = as.Date(future_df$Quarter),
    forecast = dir_vals,
    type     = "Suora"
  )
  
  ggplot() +
    geom_line(data = observed,
              aes(Quarter, Data),
              color = "black", size = 1) +
    geom_line(data = rec_fc,
              aes(Quarter, forecast, color = type),
              linetype = "dashed", size = 1.2) +
    geom_line(data = dir_fc,
              aes(Quarter, forecast, color = type),
              linetype = "longdash", size = 1.2) +
    scale_color_manual(NULL, values = c(
      "Rekursiivinen" = "blue",
      "Suora"         = "red"
    )) +
    labs(
      title = paste0(toupper(model_name), ": Suorat ja rekursiiviset ennusteet"),
      x     = "Quarter",
      y     = response_var
    ) +
    theme_minimal()
}

### makepanel("malli", "muuttuja")
make_panel("XGBoost", "P51KN1131")


