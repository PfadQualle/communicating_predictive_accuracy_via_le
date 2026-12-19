## ---------------------------
##
## Script name: inflation_analysis_ECB_SPF.R
##
## Purpose of script: We explore the accuracy of the ECBs Survey of professional forecasters using certainty-equivalent accuracy scores
##
## Author: Niklas V. Lehmann
##
## Date Created: 2026-05-07
##
## Copyright (c) Niklas V. Lehmann, 2026
## Email: Niklas-Valentin.Lehmann@vwl.tu-freiberg.de
##
## ---------------------------
##
## Notes: We pull the density forecasts from the ECB data, as well as outcomes and analyze the data.
##   This script requires the microdata for all SPF rounds, available via the ECB website: https://www.ecb.europa.eu/stats/ecb_surveys/survey_of_professional_forecasters/html/all_data.en.html
##
## ---------------------------




library(tidyverse)
library(scales) # for percent_format() only (can be kicked)
library(latex2exp) # for plot use only
library(boot) # for bootstrapping, needed later to estimate se




## ---------------------------

######### IMPORTING DATA ############## (if not done already)

data_1999Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/1999Q1.csv")
data_2000Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2000Q1.csv")
data_2001Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2001Q1.csv")
data_2002Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2002Q1.csv")
data_2003Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2003Q1.csv")
data_2004Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2004Q1.csv")
data_2005Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2005Q1.csv")
data_2006Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2006Q1.csv")
data_2007Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2007Q1.csv")
data_2008Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2008Q1.csv")
data_2009Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2009Q1.csv")
data_2010Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2010Q1.csv")
data_2011Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2011Q1.csv")
data_2012Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2012Q1.csv")
data_2013Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2013Q1.csv")
data_2014Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2014Q1.csv")
data_2015Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2015Q1.csv")
data_2016Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2016Q1.csv")
data_2017Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2017Q1.csv")
data_2018Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2018Q1.csv")
data_2019Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2019Q1.csv")
data_2020Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2020Q1.csv")
data_2021Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2021Q1.csv")
data_2022Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2022Q1.csv")
data_2023Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2023Q1.csv")
data_2024Q1 <- read.csv("data/raw/ECB_SPF/SPF_individual_forecasts/2024Q1.csv")



######### BUILDING DATAFRAME ##############


#--------- Subsetting data ------------#


# First question: What will inflation be for the next calendar year? 



inflation_forecast_1999Q1 <- data_1999Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(134:199) #keep only rows with relevant forecasts - target year is 2000
  
inflation_forecast_2000Q1 <- data_2000Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(122:181) #keep only rows with relevant forecasts - target year is 2001

inflation_forecast_2001Q1 <- data_2001Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(124:184) #keep only rows with relevant forecasts 

inflation_forecast_2002Q1 <- data_2002Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(116:172) #keep only rows with relevant forecasts 


inflation_forecast_2003Q1 <- data_2003Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(114:169) #keep only rows with relevant forecasts 

inflation_forecast_2004Q1 <- data_2004Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(124:184) #keep only rows with relevant forecasts 


inflation_forecast_2005Q1 <- data_2005Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(130:193) #keep only rows with relevant forecasts 


inflation_forecast_2006Q1 <- data_2006Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(128:190) #keep only rows with relevant forecasts 


inflation_forecast_2007Q1 <- data_2007Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(130:193) #keep only rows with relevant forecasts 


inflation_forecast_2008Q1 <- data_2008Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10") |> #keep only density bins
  slice(110:163) #keep only rows with relevant forecasts 


inflation_forecast_2009Q1 <- data_2009Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11") |> #keep only density bins
  slice(128:190) #keep only rows with relevant forecasts 


inflation_forecast_2010Q1 <- data_2010Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(124:184) #keep only rows with relevant forecasts 


inflation_forecast_2011Q1 <- data_2011Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(114:169) #keep only rows with relevant forecasts 


inflation_forecast_2012Q1 <- data_2012Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(118:175) #keep only rows with relevant forecasts 


inflation_forecast_2013Q1 <- data_2013Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(114:169) #keep only rows with relevant forecasts 

inflation_forecast_2014Q1 <- data_2014Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(108:160) #keep only rows with relevant forecasts 

inflation_forecast_2015Q1 <- data_2015Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(120:178) #keep only rows with relevant forecasts 

inflation_forecast_2016Q1 <- data_2016Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(116:172) #keep only rows with relevant forecasts 

inflation_forecast_2017Q1 <- data_2017Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(114:169) #keep only rows with relevant forecasts 

inflation_forecast_2018Q1 <- data_2018Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(114:169) #keep only rows with relevant forecasts 

inflation_forecast_2019Q1 <- data_2019Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(118:175) #keep only rows with relevant forecasts 

inflation_forecast_2020Q1 <- data_2020Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(146:217) #keep only rows with relevant forecasts 

inflation_forecast_2021Q1 <- data_2021Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(132:196) #keep only rows with relevant forecasts 

inflation_forecast_2022Q1 <- data_2022Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13") |> #keep only density bins
  slice(126:187) #keep only rows with relevant forecasts 

inflation_forecast_2023Q1 <- data_2023Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13","X.14","X.15") |> #keep only density bins
  slice(107:160) #keep only rows with relevant forecasts

inflation_forecast_2024Q1 <- data_2024Q1 |>
  select(1:2,"X.2","X.3","X.4","X.5","X.6","X.7","X.8","X.9","X.10","X.11","X.12","X.13","X.14","X.15") |> #keep only density bins
  slice(108:164) #keep only rows with relevant forecasts



#--------- Harmonizing to cdf and constant bin formats ------------#


# We kick forecasters whose total probability assigned does not sum to anything close to 100. 
# how far from 1 a forecast may be and still count as valid.
# 1e-8  = only floating-point noise tolerated 
# 0.005 = also tolerate rounding to 99.9 / 100.1 in the source file
VALID_TOL <- 0.005

# function to filter out invalid forecasts
keep_valid <- function(df, tol = VALID_TOL) {
  total <- df$F5_0T_11_0
  ok    <- !is.na(total) & abs(total - 1) < tol
  # diagnostics: what is being thrown away, and why
  dropped <- df[!ok, , drop = FALSE]
  if (nrow(dropped) > 0) {
    message(sprintf(
      "dropping %d of %d rows (totals: %s)", nrow(dropped), nrow(df),
      paste(sprintf("%.6f", head(dropped$F5_0T_11_0, 10)), collapse = ", ")
    ))
  }
  # loud failure if the tolerance itself is doing the damage
  near_miss <- sum(!ok & !is.na(total) & abs(total - 1) < 1e-6)
  if (near_miss > 0) {
    warning(sprintf("%d row(s) failed only by floating-point noise.", near_miss))
  }
  df[ok, , drop = FALSE]
}


# We do this dataset by dataset, as it is easier, starting with 1999Q1


inflation_forecast_1999Q1 <- inflation_forecast_1999Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |> #rename by position as X is somehow not read correctly
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_1999Q1[inflation_forecast_1999Q1 == ""] <- 0 
  
#compute cdf by getting all columns
inflation_forecast_1999Q1[3:16] <- t(apply(inflation_forecast_1999Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_1999Q1[3:16] <- inflation_forecast_1999Q1[3:16]/100


#kick all rows/forecasts that do not sum to 1
inflation_forecast_1999Q1 <- keep_valid(inflation_forecast_1999Q1)


# 2000Q1 


inflation_forecast_2000Q1 <- inflation_forecast_2000Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2000Q1[inflation_forecast_2000Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2000Q1[3:16] <- t(apply(inflation_forecast_2000Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2000Q1[3:16] <- inflation_forecast_2000Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2000Q1 <- keep_valid(inflation_forecast_2000Q1)



# 2001Q1 


inflation_forecast_2001Q1 <- inflation_forecast_2001Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2001Q1[inflation_forecast_2001Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2001Q1[3:16] <- t(apply(inflation_forecast_2001Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2001Q1[3:16] <- inflation_forecast_2001Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2001Q1 <- keep_valid(inflation_forecast_2001Q1)




# 2002Q1 


inflation_forecast_2002Q1 <- inflation_forecast_2002Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2002Q1[inflation_forecast_2002Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2002Q1[3:16] <- t(apply(inflation_forecast_2002Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2002Q1[3:16] <- inflation_forecast_2002Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2002Q1 <- keep_valid(inflation_forecast_2002Q1)



# 2003Q1 


inflation_forecast_2003Q1 <- inflation_forecast_2003Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2003Q1[inflation_forecast_2003Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2003Q1[3:16] <- t(apply(inflation_forecast_2003Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2003Q1[3:16] <- inflation_forecast_2003Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2003Q1 <- keep_valid(inflation_forecast_2003Q1)




# 2004Q1 


inflation_forecast_2004Q1 <- inflation_forecast_2004Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2004Q1[inflation_forecast_2004Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2004Q1[3:16] <- t(apply(inflation_forecast_2004Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2004Q1[3:16] <- inflation_forecast_2004Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2004Q1 <- keep_valid(inflation_forecast_2004Q1)



# 2005Q1 


inflation_forecast_2005Q1 <- inflation_forecast_2005Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2005Q1[inflation_forecast_2005Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2005Q1[3:16] <- t(apply(inflation_forecast_2005Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2005Q1[3:16] <- inflation_forecast_2005Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2005Q1 <- keep_valid(inflation_forecast_2005Q1)


# 2006Q1 


inflation_forecast_2006Q1 <- inflation_forecast_2006Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2006Q1[inflation_forecast_2006Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2006Q1[3:16] <- t(apply(inflation_forecast_2006Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2006Q1[3:16] <- inflation_forecast_2006Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2006Q1 <- keep_valid(inflation_forecast_2006Q1)



# 2007Q1 


inflation_forecast_2007Q1 <- inflation_forecast_2007Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2007Q1[inflation_forecast_2007Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2007Q1[3:16] <- t(apply(inflation_forecast_2007Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2007Q1[3:16] <- inflation_forecast_2007Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2007Q1 <- keep_valid(inflation_forecast_2007Q1)




# 2008Q1 


inflation_forecast_2008Q1 <- inflation_forecast_2008Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_0T4_4 = 0, .after="F3_5T3_9") |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2008Q1[inflation_forecast_2008Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2008Q1[3:16] <- t(apply(inflation_forecast_2008Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2008Q1[3:16] <- inflation_forecast_2008Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2008Q1 <- keep_valid(inflation_forecast_2008Q1)



# 2009Q1 


inflation_forecast_2009Q1 <- inflation_forecast_2009Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN0_5TN0_1 = X.2) |> # matching bins (also open-ended)
  rename(F0_0T0_4 = X.3) |>
  rename(F0_5T0_9 = X.4) |>
  rename(F1_0T1_4 = X.5 ) |>
  rename(F1_5T1_9 = X.6 ) |>
  rename(F2_0T2_4 = X.7) |>
  rename(F2_5T2_9 = X.8) |>
  rename(F3_0T3_4 = X.9) |>
  rename(F3_5T3_9 = X.10 ) |> 
  rename(F4_0T4_4 = X.11 ) |>
  add_column(FN1_0TN0_6 = 0, .after="forecaster_ID") |>
  add_column(FN1_1TN_7_0 = 0, .after="forecaster_ID") |> #new, closed, final bin 
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2009Q1[inflation_forecast_2009Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2009Q1[3:16] <- t(apply(inflation_forecast_2009Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2009Q1[3:16] <- inflation_forecast_2009Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2009Q1 <- keep_valid(inflation_forecast_2009Q1)



# 2010Q1 


inflation_forecast_2010Q1 <- inflation_forecast_2010Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2010Q1[inflation_forecast_2010Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2010Q1[3:16] <- t(apply(inflation_forecast_2010Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2010Q1[3:16] <- inflation_forecast_2010Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2010Q1 <- keep_valid(inflation_forecast_2010Q1)


# 2011Q1 


inflation_forecast_2011Q1 <- inflation_forecast_2011Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2011Q1[inflation_forecast_2011Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2011Q1[3:16] <- t(apply(inflation_forecast_2011Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2011Q1[3:16] <- inflation_forecast_2011Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2011Q1 <- keep_valid(inflation_forecast_2011Q1)



# 2012Q1 


inflation_forecast_2012Q1 <- inflation_forecast_2012Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2012Q1[inflation_forecast_2012Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2012Q1[3:16] <- t(apply(inflation_forecast_2012Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2012Q1[3:16] <- inflation_forecast_2012Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2012Q1 <- keep_valid(inflation_forecast_2012Q1)

# 2013Q1 


inflation_forecast_2013Q1 <- inflation_forecast_2013Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2013Q1[inflation_forecast_2013Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2013Q1[3:16] <- t(apply(inflation_forecast_2013Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2013Q1[3:16] <- inflation_forecast_2013Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2013Q1 <- keep_valid(inflation_forecast_2013Q1)



# 2014Q1 


inflation_forecast_2014Q1 <- inflation_forecast_2014Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2014Q1[inflation_forecast_2014Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2014Q1[3:16] <- t(apply(inflation_forecast_2014Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2014Q1[3:16] <- inflation_forecast_2014Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2014Q1 <- keep_valid(inflation_forecast_2014Q1)


# 2015Q1 


inflation_forecast_2015Q1 <- inflation_forecast_2015Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2015Q1[inflation_forecast_2015Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2015Q1[3:16] <- t(apply(inflation_forecast_2015Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2015Q1[3:16] <- inflation_forecast_2015Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2015Q1 <- keep_valid(inflation_forecast_2015Q1)


# 2016Q1 


inflation_forecast_2016Q1 <- inflation_forecast_2016Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2016Q1[inflation_forecast_2016Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2016Q1[3:16] <- t(apply(inflation_forecast_2016Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2016Q1[3:16] <- inflation_forecast_2016Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2016Q1 <- keep_valid(inflation_forecast_2016Q1)



# 2017Q1 


inflation_forecast_2017Q1 <- inflation_forecast_2017Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2017Q1[inflation_forecast_2017Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2017Q1[3:16] <- t(apply(inflation_forecast_2017Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2017Q1[3:16] <- inflation_forecast_2017Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2017Q1 <- keep_valid(inflation_forecast_2017Q1)

# 2018Q1 


inflation_forecast_2018Q1 <- inflation_forecast_2018Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2018Q1[inflation_forecast_2018Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2018Q1[3:16] <- t(apply(inflation_forecast_2018Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2018Q1[3:16] <- inflation_forecast_2018Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2018Q1 <- keep_valid(inflation_forecast_2018Q1)


# 2019Q1 


inflation_forecast_2019Q1 <- inflation_forecast_2019Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2019Q1[inflation_forecast_2019Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2019Q1[3:16] <- t(apply(inflation_forecast_2019Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2019Q1[3:16] <- inflation_forecast_2019Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2019Q1 <- keep_valid(inflation_forecast_2019Q1)


# 2020Q1 


inflation_forecast_2020Q1 <- inflation_forecast_2020Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2020Q1[inflation_forecast_2020Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2020Q1[3:16] <- t(apply(inflation_forecast_2020Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2020Q1[3:16] <- inflation_forecast_2020Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2020Q1 <- keep_valid(inflation_forecast_2020Q1)


# 2021Q1 


inflation_forecast_2021Q1 <- inflation_forecast_2021Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2021Q1[inflation_forecast_2021Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2021Q1[3:16] <- t(apply(inflation_forecast_2021Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2021Q1[3:16] <- inflation_forecast_2021Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2021Q1 <- keep_valid(inflation_forecast_2021Q1)



# 2022Q1 


inflation_forecast_2022Q1 <- inflation_forecast_2022Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  add_column(F4_5T4_9 = 0, .after="F4_0T4_4") |>
  add_column(F5_0T_11_0 = 0, .after="F4_5T4_9")  #new, closed, final bin 

#fill up with zeros where values are missing
inflation_forecast_2022Q1[inflation_forecast_2022Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2022Q1[3:16] <- t(apply(inflation_forecast_2022Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2022Q1[3:16] <- inflation_forecast_2022Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2022Q1 <- keep_valid(inflation_forecast_2022Q1)


# 2023Q1 


inflation_forecast_2023Q1 <- inflation_forecast_2023Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  rename(F4_5T4_9 = X.14 ) |>
  rename(F5_0T_11_0  = X.15 ) 

#fill up with zeros where values are missing
inflation_forecast_2023Q1[inflation_forecast_2023Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2023Q1[3:16] <- t(apply(inflation_forecast_2023Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2023Q1[3:16] <- inflation_forecast_2023Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2023Q1 <- keep_valid(inflation_forecast_2023Q1)


# 2024Q1 


inflation_forecast_2024Q1 <- inflation_forecast_2024Q1 |>
  rename(target_year = INFLATION.EXPECTATIONS..YEAR.ON.YEAR.CHANGE.IN.HICP) |>
  rename(forecaster_ID = X) |>
  rename(FN1_1TN_7_0 = X.2) |> # matching bins (also open-ended)
  rename(FN1_0TN0_6 = X.3) |>
  rename(FN0_5TN0_1 = X.4) |>
  rename(F0_0T0_4 = X.5 ) |>
  rename(F0_5T0_9 = X.6 ) |>
  rename(F1_0T1_4 = X.7) |>
  rename(F1_5T1_9 = X.8) |>
  rename(F2_0T2_4 = X.9) |>
  rename(F2_5T2_9 = X.10 ) |> 
  rename(F3_0T3_4 = X.11 ) |>
  rename(F3_5T3_9 = X.12 ) |>
  rename(F4_0T4_4 = X.13 ) |>
  rename(F4_5T4_9 = X.14 ) |>
  rename(F5_0T_11_0  = X.15 ) 

#fill up with zeros where values are missing
inflation_forecast_2024Q1[inflation_forecast_2024Q1 == ""] <- 0 

#compute cdf by getting all columns
inflation_forecast_2024Q1[3:16] <- t(apply(inflation_forecast_2024Q1[3:16], 1, cumsum))

#convert to probability format
inflation_forecast_2024Q1[3:16] <- inflation_forecast_2024Q1[3:16]/100

#kick all rows/forecasts that do not sum to 100 
inflation_forecast_2024Q1 <- keep_valid(inflation_forecast_2024Q1)


## ----- adding reference forecast ------- ##

# the reference forecast is simply "predict the past"

# historic data from
#Source: https://ec.europa.eu/eurostat/databrowser/view/prc_hicp_ainr/default/table?lang=en&category=prc.prc_hicp.prc_hicp_ecoicop2
# we take the euro area outcomes since that is what the forecasts refer to

inflation_rate <- tibble(
  year= 1997:2024,
  pi =c(1.6, 1.1, 1.1, 2.1, 2.3, 2.3, 2.1, 2.1, 2.2, 2.2, 2.1, 3.3, 0.3, 1.6, 2.7, 2.5, 1.4, 0.4, 0.2, 0.2, 1.5, 1.8, 1.2, 0.3, 2.6, 8.4, 5.4, 2.4)
)


# names for bins for later use
labs <- c("FN1_1TN_7_0","FN1_0TN0_6","FN0_5TN0_1","F0_0T0_4","F0_5T0_9",
          "F1_0T1_4","F1_5T1_9","F2_0T2_4","F2_5T2_9","F3_0T3_4",
          "F3_5T3_9","F4_0T4_4","F4_5T4_9","F5_0T_11_0")

# The bins 
bins <- c(-Inf, seq(-1, 5, by = 0.5), Inf)     # 15 breaks -> 14 bins

# Function that constructs the reference prediction for each target year
baseline_prediction_function <- function(forecast_target_year, df){
  
  past <- inflation_rate$pi[inflation_rate$year < forecast_target_year] # (i) fetch history
  
  #FOR each forecast bin - how many forecast data points of the total are in there. This is the probability assigned to the bin.
  pdf  <- cumsum(tabulate(cut(past, bins, right = FALSE), 14)) / length(past)  # (ii) build PDF
  
  #add the forecast to the inflation forecast data
  df <- df |> 
    mutate(target_year = as.numeric(target_year)) |>  # ensure matching types
    mutate(forecaster_ID = as.numeric(forecaster_ID)) |>  # ensure matching types
    add_row(target_year = forecast_target_year,
            forecaster_ID = 0, #reference forecaster gets ID 0
            !!!set_names(as.list(pdf), labs)
    )
}

inflation_forecast_1999Q1 <- baseline_prediction_function(2000, inflation_forecast_1999Q1)
inflation_forecast_2000Q1 <- baseline_prediction_function(2001, inflation_forecast_2000Q1)
inflation_forecast_2001Q1 <- baseline_prediction_function(2002, inflation_forecast_2001Q1)
inflation_forecast_2002Q1 <- baseline_prediction_function(2003, inflation_forecast_2002Q1)
inflation_forecast_2003Q1 <- baseline_prediction_function(2004, inflation_forecast_2003Q1)
inflation_forecast_2004Q1 <- baseline_prediction_function(2005, inflation_forecast_2004Q1)
inflation_forecast_2005Q1 <- baseline_prediction_function(2006, inflation_forecast_2005Q1)
inflation_forecast_2006Q1 <- baseline_prediction_function(2007, inflation_forecast_2006Q1)
inflation_forecast_2007Q1 <- baseline_prediction_function(2008, inflation_forecast_2007Q1)
inflation_forecast_2008Q1 <- baseline_prediction_function(2009, inflation_forecast_2008Q1)
inflation_forecast_2009Q1 <- baseline_prediction_function(2010, inflation_forecast_2009Q1)
inflation_forecast_2010Q1 <- baseline_prediction_function(2011, inflation_forecast_2010Q1)
inflation_forecast_2011Q1 <- baseline_prediction_function(2012, inflation_forecast_2011Q1)
inflation_forecast_2012Q1 <- baseline_prediction_function(2013, inflation_forecast_2012Q1)
inflation_forecast_2013Q1 <- baseline_prediction_function(2014, inflation_forecast_2013Q1)
inflation_forecast_2014Q1 <- baseline_prediction_function(2015, inflation_forecast_2014Q1)
inflation_forecast_2015Q1 <- baseline_prediction_function(2016, inflation_forecast_2015Q1)
inflation_forecast_2016Q1 <- baseline_prediction_function(2017, inflation_forecast_2016Q1)
inflation_forecast_2017Q1 <- baseline_prediction_function(2018, inflation_forecast_2017Q1)
inflation_forecast_2018Q1 <- baseline_prediction_function(2019, inflation_forecast_2018Q1)
inflation_forecast_2019Q1 <- baseline_prediction_function(2020, inflation_forecast_2019Q1)
inflation_forecast_2020Q1 <- baseline_prediction_function(2021, inflation_forecast_2020Q1)
inflation_forecast_2021Q1 <- baseline_prediction_function(2022, inflation_forecast_2021Q1)
inflation_forecast_2022Q1 <- baseline_prediction_function(2023, inflation_forecast_2022Q1)
inflation_forecast_2023Q1 <- baseline_prediction_function(2024, inflation_forecast_2023Q1)
inflation_forecast_2024Q1 <- baseline_prediction_function(2025, inflation_forecast_2024Q1)



#--------- Add outcomes ------------#

#Source: https://ec.europa.eu/eurostat/databrowser/view/prc_hicp_ainr/default/table?lang=en&category=prc.prc_hicp.prc_hicp_ecoicop2
# we take the euro area outcomes since that is what the forecasts refer to

# We add outcomes to the inflation forecasts

add_outcome <- function(df, inflation_rate){
  
  df <- df |>
    add_column(outcome = inflation_rate)
  
}

inflation_forecast_1999Q1 <- add_outcome(inflation_forecast_1999Q1, 2.1)#added value from 2000
inflation_forecast_2000Q1 <- add_outcome(inflation_forecast_2000Q1, 2.3)
inflation_forecast_2001Q1 <- add_outcome(inflation_forecast_2001Q1, 2.3)
inflation_forecast_2002Q1 <- add_outcome(inflation_forecast_2002Q1, 2.1)
inflation_forecast_2003Q1 <- add_outcome(inflation_forecast_2003Q1, 2.1)
inflation_forecast_2004Q1 <- add_outcome(inflation_forecast_2004Q1, 2.2)
inflation_forecast_2005Q1 <- add_outcome(inflation_forecast_2005Q1, 2.2)
inflation_forecast_2006Q1 <- add_outcome(inflation_forecast_2006Q1, 2.1)
inflation_forecast_2007Q1 <- add_outcome(inflation_forecast_2007Q1, 3.3)
inflation_forecast_2008Q1 <- add_outcome(inflation_forecast_2008Q1, 0.3)
inflation_forecast_2009Q1 <- add_outcome(inflation_forecast_2009Q1, 1.6)
inflation_forecast_2010Q1 <- add_outcome(inflation_forecast_2010Q1, 2.7)
inflation_forecast_2011Q1 <- add_outcome(inflation_forecast_2011Q1, 2.5)
inflation_forecast_2012Q1 <- add_outcome(inflation_forecast_2012Q1, 1.4)
inflation_forecast_2013Q1 <- add_outcome(inflation_forecast_2013Q1, 0.4)
inflation_forecast_2014Q1 <- add_outcome(inflation_forecast_2014Q1, 0.2)
inflation_forecast_2015Q1 <- add_outcome(inflation_forecast_2015Q1, 0.2)
inflation_forecast_2016Q1 <- add_outcome(inflation_forecast_2016Q1, 1.5)
inflation_forecast_2017Q1 <- add_outcome(inflation_forecast_2017Q1, 1.8)
inflation_forecast_2018Q1 <- add_outcome(inflation_forecast_2018Q1, 1.2)
inflation_forecast_2019Q1 <- add_outcome(inflation_forecast_2019Q1, 0.3)
inflation_forecast_2020Q1 <- add_outcome(inflation_forecast_2020Q1, 2.6)
inflation_forecast_2021Q1 <- add_outcome(inflation_forecast_2021Q1, 8.4)
inflation_forecast_2022Q1 <- add_outcome(inflation_forecast_2022Q1, 5.4)
inflation_forecast_2023Q1 <- add_outcome(inflation_forecast_2023Q1, 2.4)
inflation_forecast_2024Q1 <- add_outcome(inflation_forecast_2024Q1, 2.1)





######### EVALUATING FORECASTS ############## 

## --- RPS

#we calculate the simple ranked probability score (squared error) for all forecasts
get_RPS <- function(df){
  
  df <- df |>
    mutate(  #Calculate individual squared errors for the cumulative probabilities 
      S_FN1_1TN_7_0 = (FN1_1TN_7_0 - if_else(outcome < -1 , 1, 0))^2,
      S_FN1_0TN0_6 = (FN1_0TN0_6 - if_else(outcome < -0.5, 1, 0))^2,
      S_FN0_5TN0_1 = (FN0_5TN0_1 - if_else(outcome < 0, 1, 0))^2,
      S_F0_0T0_4 = (F0_0T0_4 - if_else(outcome < 0.5, 1, 0))^2,
      S_F0_5T0_9 = (F0_5T0_9 - if_else(outcome < 1, 1, 0))^2,
      S_F1_0T1_4 = (F1_0T1_4 - if_else(outcome < 1.5, 1, 0))^2,
      S_F1_5T1_9 = (F1_5T1_9 - if_else(outcome < 2, 1, 0))^2,
      S_F2_0T2_4 = (F2_0T2_4 - if_else(outcome < 2.5, 1, 0))^2,
      S_F2_5T2_9 = (F2_5T2_9 - if_else(outcome < 3, 1, 0))^2,
      S_F3_0T3_4 = (F3_0T3_4 - if_else(outcome < 3.5, 1, 0))^2,
      S_F3_5T3_9 = (F3_5T3_9 - if_else(outcome < 4, 1, 0))^2,
      S_F4_0T4_4 = (F4_0T4_4 - if_else(outcome < 4.5, 1, 0))^2,
      S_F4_5T4_9 = (F4_5T4_9 - if_else(outcome < 5, 1, 0))^2,
      S_F5_0T_11_0 = (F5_0T_11_0 - if_else(outcome < 11, 1, 0))^2
      ) |>
  rowwise() |> 
    mutate(RPS = sum(c_across(starts_with("S_"))) ) |> #sum them across bins for the RPS 
    ungroup() 

}

# make evaluations of all datasets

eval_inflation_forecast_1999Q1 <- get_RPS(inflation_forecast_1999Q1)
eval_inflation_forecast_2000Q1 <- get_RPS(inflation_forecast_2000Q1)
eval_inflation_forecast_2001Q1 <- get_RPS(inflation_forecast_2001Q1)
eval_inflation_forecast_2002Q1 <- get_RPS(inflation_forecast_2002Q1)
eval_inflation_forecast_2003Q1 <- get_RPS(inflation_forecast_2003Q1)
eval_inflation_forecast_2004Q1 <- get_RPS(inflation_forecast_2004Q1)
eval_inflation_forecast_2005Q1 <- get_RPS(inflation_forecast_2005Q1)
eval_inflation_forecast_2006Q1 <- get_RPS(inflation_forecast_2006Q1)
eval_inflation_forecast_2007Q1 <- get_RPS(inflation_forecast_2007Q1)
eval_inflation_forecast_2008Q1 <- get_RPS(inflation_forecast_2008Q1)
eval_inflation_forecast_2009Q1 <- get_RPS(inflation_forecast_2009Q1)
eval_inflation_forecast_2010Q1 <- get_RPS(inflation_forecast_2010Q1)
eval_inflation_forecast_2011Q1 <- get_RPS(inflation_forecast_2011Q1)
eval_inflation_forecast_2012Q1 <- get_RPS(inflation_forecast_2012Q1)
eval_inflation_forecast_2013Q1 <- get_RPS(inflation_forecast_2013Q1)
eval_inflation_forecast_2014Q1 <- get_RPS(inflation_forecast_2014Q1)
eval_inflation_forecast_2015Q1 <- get_RPS(inflation_forecast_2015Q1)
eval_inflation_forecast_2016Q1 <- get_RPS(inflation_forecast_2016Q1)
eval_inflation_forecast_2017Q1 <- get_RPS(inflation_forecast_2017Q1)
eval_inflation_forecast_2018Q1 <- get_RPS(inflation_forecast_2018Q1)
eval_inflation_forecast_2019Q1 <- get_RPS(inflation_forecast_2019Q1)
eval_inflation_forecast_2020Q1 <- get_RPS(inflation_forecast_2020Q1)
eval_inflation_forecast_2021Q1 <- get_RPS(inflation_forecast_2021Q1)
eval_inflation_forecast_2022Q1 <- get_RPS(inflation_forecast_2022Q1)
eval_inflation_forecast_2023Q1 <- get_RPS(inflation_forecast_2023Q1)
eval_inflation_forecast_2024Q1 <- get_RPS(inflation_forecast_2024Q1)


### --- CRPS

# We calculate the CRPS by assuming that the implied probability densities
# are piecewise linear, i.e. we linearly interpolate from bin to bin 

# bin edges (outer bins closed at -7 and 11)
bin_lower <- c(-7, seq(-1, 5, by = 0.5))
bin_upper <- c(seq(-1, 5, by = 0.5), 11)

# integral of g(x)^2 over a stretch of length len, where g is a straight line from a to b
int_sq <- function(len, a, b){ len * (a^2 + a * b + b^2) / 3 }

# CRPS contribution of ONE bin: integral of (F(x) - 1{x >= outcome})^2 over the bin
bin_error <- function(y, lower, upper, F_lower, F_upper) {
  
  if (y >= upper) {                       # outcome above bin: truth is 0, error is F^2
    int_sq(upper - lower, F_lower, F_upper)
    
  } else if (y <= lower) {                # outcome below bin: truth is 1, error is (1-F)^2
    int_sq(upper - lower, 1 - F_lower, 1 - F_upper)
    
  } else {                                # outcome inside bin: split the bin at the outcome
    F_y <- F_lower + (y - lower) / (upper - lower) * (F_upper - F_lower)
    int_sq(y - lower, F_lower, F_y) + int_sq(upper - y, 1 - F_y, 1 - F_upper)
  }
}

# CRPS for every forecast in a data frame
get_CRPS <- function(df) {
  F_upper <- as.matrix(df[, labs])        # CDF at upper edge of each bin
  F_lower <- cbind(0, F_upper[, -14])     # It shifts the columns one place to the right, so each bin gets the CDF value from the bin before it.
  
  df$CRPS <- sapply(seq_len(nrow(df)), function(i) {
    sum(mapply(bin_error,
               y       = df$outcome[i],
               lower   = bin_lower,
               upper   = bin_upper,
               F_lower = F_lower[i, ],
               F_upper = F_upper[i, ]))
  })
  df
}

# add CRPS to each dataset

eval_inflation_forecast_1999Q1 <- get_CRPS(eval_inflation_forecast_1999Q1)
eval_inflation_forecast_2000Q1 <- get_CRPS(eval_inflation_forecast_2000Q1)
eval_inflation_forecast_2001Q1 <- get_CRPS(eval_inflation_forecast_2001Q1)
eval_inflation_forecast_2002Q1 <- get_CRPS(eval_inflation_forecast_2002Q1)
eval_inflation_forecast_2003Q1 <- get_CRPS(eval_inflation_forecast_2003Q1)
eval_inflation_forecast_2004Q1 <- get_CRPS(eval_inflation_forecast_2004Q1)
eval_inflation_forecast_2005Q1 <- get_CRPS(eval_inflation_forecast_2005Q1)
eval_inflation_forecast_2006Q1 <- get_CRPS(eval_inflation_forecast_2006Q1)
eval_inflation_forecast_2007Q1 <- get_CRPS(eval_inflation_forecast_2007Q1)
eval_inflation_forecast_2008Q1 <- get_CRPS(eval_inflation_forecast_2008Q1)
eval_inflation_forecast_2009Q1 <- get_CRPS(eval_inflation_forecast_2009Q1)
eval_inflation_forecast_2010Q1 <- get_CRPS(eval_inflation_forecast_2010Q1)
eval_inflation_forecast_2011Q1 <- get_CRPS(eval_inflation_forecast_2011Q1)
eval_inflation_forecast_2012Q1 <- get_CRPS(eval_inflation_forecast_2012Q1)
eval_inflation_forecast_2013Q1 <- get_CRPS(eval_inflation_forecast_2013Q1)
eval_inflation_forecast_2014Q1 <- get_CRPS(eval_inflation_forecast_2014Q1)
eval_inflation_forecast_2015Q1 <- get_CRPS(eval_inflation_forecast_2015Q1)
eval_inflation_forecast_2016Q1 <- get_CRPS(eval_inflation_forecast_2016Q1)
eval_inflation_forecast_2017Q1 <- get_CRPS(eval_inflation_forecast_2017Q1)
eval_inflation_forecast_2018Q1 <- get_CRPS(eval_inflation_forecast_2018Q1)
eval_inflation_forecast_2019Q1 <- get_CRPS(eval_inflation_forecast_2019Q1)
eval_inflation_forecast_2020Q1 <- get_CRPS(eval_inflation_forecast_2020Q1)
eval_inflation_forecast_2021Q1 <- get_CRPS(eval_inflation_forecast_2021Q1)
eval_inflation_forecast_2022Q1 <- get_CRPS(eval_inflation_forecast_2022Q1)
eval_inflation_forecast_2023Q1 <- get_CRPS(eval_inflation_forecast_2023Q1)
eval_inflation_forecast_2024Q1 <- get_CRPS(eval_inflation_forecast_2024Q1)



######### EXPLORE EVALUATIONS ############## 


# --- in order to plot the scores of forecasters, we need to bring them all back to one dataframe.

# bind all dataframes first
eval_inflation_forecast_all <- list("1999" = eval_inflation_forecast_1999Q1,
                                    "2000" = eval_inflation_forecast_2000Q1,
                                    "2001" = eval_inflation_forecast_2001Q1,
                                    "2002" = eval_inflation_forecast_2002Q1,
                                    "2003" = eval_inflation_forecast_2003Q1,
                                    "2004" = eval_inflation_forecast_2004Q1,
                                    "2005" = eval_inflation_forecast_2005Q1,
                                    "2006" = eval_inflation_forecast_2006Q1,
                                    "2007" = eval_inflation_forecast_2007Q1,
                                    "2008" = eval_inflation_forecast_2008Q1,
                                    "2009" = eval_inflation_forecast_2009Q1,
                                    "2010" = eval_inflation_forecast_2010Q1,
                                    "2011" = eval_inflation_forecast_2011Q1,
                                    "2012" = eval_inflation_forecast_2012Q1,
                                    "2013" = eval_inflation_forecast_2013Q1,
                                    "2014" = eval_inflation_forecast_2014Q1,
                                    "2015" = eval_inflation_forecast_2015Q1,
                                    "2016" = eval_inflation_forecast_2016Q1,
                                    "2017" = eval_inflation_forecast_2017Q1,
                                    "2018" = eval_inflation_forecast_2018Q1,
                                    "2019" = eval_inflation_forecast_2019Q1,
                                    "2020" = eval_inflation_forecast_2020Q1,
                                    "2021" = eval_inflation_forecast_2021Q1,
                                    "2022" = eval_inflation_forecast_2022Q1,
                                    "2023" = eval_inflation_forecast_2023Q1,
                                    "2024" = eval_inflation_forecast_2024Q1) |>
  list_rbind() |>
  select(forecaster_ID, CRPS, RPS, target_year)



# get vector of persistent forecasters 

persistent_forecasters_recent_years <- eval_inflation_forecast_all |>
  group_by(forecaster_ID) |>
  summarise(years_present = n_distinct(target_year)) |>
  filter(years_present >= 9) |>
  pull(forecaster_ID)
  

# get dataframe of persistent forecasters only 

eval_inflation_forecast_persistent_humans <- eval_inflation_forecast_all |>
  filter(forecaster_ID %in% persistent_forecasters_recent_years) |>
  filter(forecaster_ID != 0)

# reported main result
# mean(eval_inflation_forecast_persistent_humans$CRPS)


eval_inflation_forecast_reference <- eval_inflation_forecast_all |>
  filter(forecaster_ID == 0)

# mean(eval_inflation_forecast_reference$CRPS)

# -- plot scores across recent years 

ggplot() +
  # One dot per human forecaster, all in grey
  geom_point(
    alpha = 0.3,
    data = eval_inflation_forecast_persistent_humans,
    aes(x = target_year-1, y = RPS),
    color = "steelblue"  
    ) +

  # Single line for the special forecaster, highlighted
  geom_line(
    data = eval_inflation_forecast_reference,
    aes(x = target_year-1, y = RPS),
    color = "green",
    linewidth = 1.2
  ) +
  labs(
    x = "Year of forecast submission",
    y = TeX("RPS")
  ) +
  theme_minimal(base_size = 13)
  


ggplot() +
  # One dot per human forecaster, all in grey
  geom_point(
    alpha = 0.3,
    data = eval_inflation_forecast_persistent_humans,
    aes(x = target_year-1, y = CRPS),
    color = "steelblue"  
  ) +
  
  # Single line for the special forecaster, highlighted
  geom_line(
    data = eval_inflation_forecast_reference,
    aes(x = target_year-1, y = CRPS),
    color = "green",
    linewidth = 1.2
  ) +
  labs(
    x = "Year of forecast submission",
    y = TeX("CRPS")
  ) +
  theme_minimal(base_size = 13)



## --- Plot a forecaster's interpolated CDF
plot_cdf <- function(df, id, xlim = c(-2, 6)) {
  
  row <- df |> filter(forecaster_ID == id)
  
  # CDF at the bin edges, starting from 0 at the lower edge of the first bin
  cdf_points <- tibble(
    x = c(bin_lower[1], bin_upper),
    F = c(0, as.numeric(row[1, labs]))
  )
  
  # legend labels
  cdf_label     <- paste("Forecaster", id, "(CDF)")
  outcome_label <- paste0("Outcome (", row$outcome[1], "%)")
  
  ggplot(cdf_points, aes(x, F)) +
    geom_line(aes(colour = cdf_label, linetype = cdf_label), linewidth = 1) +
    geom_point(data = cdf_points[-1, ], size = 2) +                  # reported values (no legend entry)
    geom_vline(data = tibble(x = row$outcome[1]),
               aes(xintercept = x, colour = outcome_label, linetype = outcome_label),
               inherit.aes = FALSE) +
    scale_colour_manual(values   = setNames(c("black", "red"),   c(cdf_label, outcome_label))) +
    scale_linetype_manual(values = setNames(c("solid", "dashed"), c(cdf_label, outcome_label))) +
    coord_cartesian(xlim = xlim, ylim = c(0, 1)) +
    labs(
      x = "Inflation (%)",
      y = "Cumulative probability"
    ) +
    theme_minimal() +
    theme(legend.title = element_blank())    # legend sits on the right by default
}

# example: forecaster 0 (the reference forecast) in the 2008Q1 survey
plot_cdf(eval_inflation_forecast_2009Q1, id = 1)


