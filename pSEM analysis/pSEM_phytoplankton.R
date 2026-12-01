### pSEM analysis of chlorophyll data
#install.packages("multcompView")
library(piecewiseSEM)
library(tidyverse)
library(nlme)
library(slider)
library(cimir)
library(purrr)
library(zoo)
library(imputeTS)
library(mice)
library(multcompView)

#### Load data ####

df <- read.csv("Data/regional_integrated_dataset3.csv" )
df$Date = as.Date(df$Date)

df_test <-df %>% subset(select = c(Date, Regions,Secchi,TurbidityNTU, TurbidityFNU))

df_test <-df %>% subset(select = c(Date, Regions,DissNitrateNitrite,lagDissNitrateNitrite))
#lag value is mean of previous season in region


# 1979 is the start of the study period.
df <- subset(df,df$Date >= "1979-01-01")
# 2022 is the end of the study period
df <- subset(df,df$Date <= "2022-12-31")

# Changing categorical variables to factors
# need to change regions to factor farther down so dataframe splitting by region works properly
#df$Regions = as.factor(df$Regions)
df$season = as.factor(df$season)
df$season_num = as.numeric(df$season)


# Replacing clam variables with a step function (pre/post potamocorbula introduction to the Bay in 1987)
df <- df%>%mutate(clam_step=if_else(Year>1987, "post clam", "pre clam")) 
df$clam_step <- as.factor(df$clam_step)

# Check all dates present
start_date <- min(df$Date)
end_date <-  max(df$Date)

# Generate the sequence of dates
date_sequence <- seq.Date(from = start_date, to = end_date, by = "month")
date_sequence <- as.data.frame(date_sequence)


Site_list<- unique(df$Regions)
Site_list<- as.data.frame(Site_list)
#cross join with full site list
Sites_date<-cross_join(date_sequence,Site_list)
Sites_date <- Sites_date %>%
  rename(Date =date_sequence ,
         Regions=Site_list)
# left_join with discrete sample
df<- left_join(Sites_date,df) # 1980 January Central missing, added in as NA's
# Make DIN variable and fill in missing flow values for 1980 January
df<-df%>%
  mutate(DIN=ifelse(!is.na(DissNitrateNitrite) & !is.na(DissAmmonia), DissNitrateNitrite+DissAmmonia, NA))  %>%
  group_by(Date) %>%
  fill(OUT, .direction = "up")%>%
  fill(SAC, .direction = "up")%>%
  fill(SJR, .direction = "up")
  
# Get % missing data
df_NA <- df %>%
  group_by(Regions) %>%
  mutate(NA_chl =100*sum(is.na(Chlorophyll))/n() ) %>%
  mutate(NA_turb =100*sum(is.na(TurbidityNTU))/n() ) %>%
  mutate(NA_NH4 =100*sum(is.na(DissAmmonia))/n() ) %>%
  mutate(NA_NO23 =100*sum(is.na(DissNitrateNitrite))/n() )%>%
  mutate(NA_DIN =100*sum(is.na(DIN))/n() ) %>%
  mutate(NA_PO4 =100*sum(is.na(DissOrthophos))/n() )%>%
  mutate(NA_Si =100*sum(is.na(DissSilica))/n() )%>%
  subset(select = c(Regions, NA_chl, NA_turb,NA_NH4,  NA_NO23, NA_PO4,NA_Si,NA_DIN)) %>%
  unique()

ggplot(df, aes(x = Date, y = Regions,color = !is.na(TurbidityNTU), fill = !is.na(TurbidityNTU))) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_viridis_c( option = "magma",  direction = 1,  name = "Completeness (%)") +
  scale_x_date(date_breaks = "2 years", date_labels = "%b %Y") +
  labs(  title = "Turbidity",  x = "Date",  y = "Region" ) +
  theme_classic(base_size = 24) +
  theme( axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank() )

ggplot(df, aes(x = Date, y = Regions,color = !is.na(DissOrthophos), fill = !is.na(DissOrthophos))) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_viridis_c( option = "magma",  direction = 1,  name = "Completeness (%)") +
  scale_x_date(date_breaks = "2 years", date_labels = "%b %Y") +
  labs(  title = "Phosphate",  x = "Date",  y = "Region" ) +
  theme_classic(base_size = 24) +
  theme( axis.text.x = element_text(angle = 45, hjust = 1),
         panel.grid = element_blank() )

ggplot(df, aes(x = Date, y = TurbidityNTU,color = Regions)) +
  geom_line()+
  theme_classic(base_size = 24)

### Impute data final version ####
# remove outliers

df_no_nutrient_outliers <- df

df_no_nutrient_outliers$DissAmmonia[abs(scale(df_no_nutrient_outliers$DissAmmonia)) > 3.29] <- NA

df_no_nutrient_outliers$DissNitrateNitrite[abs(scale(df_no_nutrient_outliers$DissNitrateNitrite)) > 3.29] <- NA

df_no_nutrient_outliers$DissOrthophos[abs(scale(df_no_nutrient_outliers$DissOrthophos)) > 3.29] <- NA

df_no_nutrient_outliers$DIN[abs(scale(df_no_nutrient_outliers$DIN)) > 3.29] <- NA


outliers_z <- anti_join(df, df_no_nutrient_outliers)

df <- df_no_nutrient_outliers

print(paste("rows changed:",nrow(outliers_z)))

# Get discharge value
unique(df$Regions)
df<- df %>%
  mutate(Discharge = ifelse(Regions=="North Delta", SAC, OUT))%>%
  mutate(year_month = as.yearmon(Date))

# get precipitation
df_precip <- read.csv("Data/cimis_station_47_precip.csv" )
df_precip <- df_precip %>%
  subset(select = c(Date, Precip..mm.)) %>%
  mutate(Date= as.Date(Date, format = "%m/%d/%y")) %>%
  mutate(year_month = as.yearmon(Date)) %>%
  group_by(year_month) %>%
  mutate(precip_month_sum = sum(Precip..mm.)) %>%
  subset(select = c(year_month, precip_month_sum)) %>%
  unique()

df<-left_join(df, df_precip)


# Subset to only necessary covariates
df <- df %>%
  subset( select = c("Date", "season", "Month", "Regions","Chlorophyll","Temperature","Discharge", "DIN", "DissNitrateNitrite",
                     "DissAmmonia", "Conductivity", "DissOrthophos","clam_step", "precip_month_sum")) %>%
  group_by(Date) %>%
  fill(clam_step, .direction = "up") %>%
  fill(season, .direction = "up") %>%
  fill(Month, .direction = "up") %>%
  mutate(Month = as.character(Month))



### MICE interpolation
r <- unique(df$Regions)
region_list <- list()
for (region in r){
  df_regional <- df %>% filter(Regions == region)
  region <- gsub(" ","",region)
  region_list[[region]] <- df_regional
}

m_num = 40
regional_imp <- list()
for (region_name in as.character(names(region_list))){
  current_df <- region_list[[region_name]]
  predictors <- quickpred(current_df)
  imp <- mice(current_df, m = m_num,seed = 123, print=F, predictorMatrix = predictors) 
  #changed m from default 5 to 10 or 60, see site for details on setting m based on fraction of missing information (FMI) in pooled results: https://stefvanbuuren.name/fimd/sec-howmany.html
  new_name <- paste0(region_name, "_imp")
  regional_imp[[new_name]]<- imp
}

regional_imp_dfs <- list()
action_seq <- as.list(seq(1,m_num))
for (region_imp in as.character(names(regional_imp))){
  current_imp <- regional_imp[[region_imp]]
  for (i in action_seq){
    df_new <- complete(current_imp,action = i, include=FALSE)
#    df_new <- left_join( df_new,df_flow, by=c("Date","Regions"))
    new_name <- paste0(region_imp, "_df", i)
    regional_imp_dfs[[new_name]]<- df_new}}


# Get 1 month lags of data
df_list_lag <- lapply(regional_imp_dfs, function(y){
  
  lagged_df <- y %>%
    group_by(Regions) %>%
    arrange(Regions, Date) %>%
    complete(Date = seq(min(Date), max(Date), by = "1 month")) %>%
    mutate(across(where(is.numeric), ~ lag(.x, n = 1), .names = "lag1_{col}")) %>%
    ungroup()
})


combined_df <- bind_rows(df_list_lag, .id = "Dataset")

combined_df <- combined_df %>%
  mutate(df_iteration = substr(Dataset, nchar(Dataset),nchar(Dataset)))


combined_df <- combined_df %>%
  filter(Date>= as.Date("1985-01-01")) %>%
  group_by(df_iteration) %>%
  na.omit() %>%
  mutate(across(where(is.numeric), ~ as.numeric(scale(.x)))) 
    

combined_df <- combined_df%>%
  mutate(
    Regions = as.factor(Regions),
    # Extract month as an unordered factor (1 to 12)
    Month = factor(format(Date, "%m"))
  )%>%
  arrange(df_iteration,Regions, Date) %>%
  group_by(df_iteration,Regions) %>%
  mutate(time_index = row_number()) %>%
  ungroup() %>%
  mutate(clam_step_n= ifelse(clam_step=="post clam", 1, 0))


ggplot(combined_df %>% filter(Dataset=="Central_imp_df1")) +
  geom_line(aes(x= Date, y = DissOrthophos), color= "blue")+
  geom_line(data=combined_df %>% filter(Dataset=="Central_imp_df2"),aes(x= Date, y = DissOrthophos), color= "red")+
  geom_line(data=combined_df %>% filter(Dataset=="Central_imp_df3"),aes(x= Date, y = DissOrthophos), color= "green")+
 # geom_line(data = df %>% filter(Regions=="Central"), aes(x= Date, y = DissOrthophos))+
  theme_classic()



### visualize data ####

ggplot(combined_df,aes(x =Date, y = Chlorophyll, color = Regions ))+
  geom_line()+
  theme_classic(base_size = 24)


### run pSEM ####

fit_psem_list <- combined_df %>%
  split(.$df_iteration) %>%
  lapply(function(df_iter) {

    # Fit the pSEM
    psem(
      lme(Discharge ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions, data = df_iter),
      lme(Temperature ~ Discharge + lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions, correlation = corAR1(form = ~ time_index | Regions), data = df_iter),
      lme(Conductivity ~ Discharge + lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions, correlation = corAR1(form = ~ time_index | Regions), data = df_iter),
      lme(lag1_DIN ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions, correlation = corAR1(form = ~ time_index | Regions), data = df_iter),
      lme(lag1_DissOrthophos ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions, correlation = corAR1(form = ~ time_index | Regions), data = df_iter),
      lme(DissOrthophos ~ lag1_Discharge + Discharge+lag1_precip_month_sum, random = ~ 1 | Regions, correlation = corAR1(form = ~ time_index | Regions), data = df_iter),
      lme(DIN ~ lag1_Discharge + Discharge+lag1_precip_month_sum, random = ~ 1 | Regions, correlation = corAR1(form = ~ time_index | Regions), data = df_iter),
      lme(Chlorophyll ~ Discharge + lag1_Discharge+lag1_precip_month_sum + Temperature + DIN+ lag1_DIN + Conductivity  + DissOrthophos+ lag1_DissOrthophos  + clam_step_n  ,
          random = ~ 1 | Regions, correlation = corAR1(form = ~ time_index | Regions), data = df_iter)
    )
  })


all_std_coefs <- lapply(fit_psem_list, function(mod) {
  coefs(mod, standardize = "none")
}) %>%
  bind_rows(.id = "iteration")

# Pool with Rubin's Rules via pool.scalar()
pooled_std_results <- all_std_coefs %>%
  group_by(Response, Predictor) %>%
  summarise(
    m = n(),
    pooled = list(pool.scalar(
      Q = Estimate,
      U = Std.Error^2,
      n = mean(DF),
      k = 1
    )),
    .groups = "drop"
  ) %>%
  mutate(
    Std.Estimate = sapply(pooled, function(x) x$qbar),
    Std.Error    = sqrt(sapply(pooled, function(x) x$t)),
    DF           = sapply(pooled, function(x) x$df),
    t_value      = Std.Estimate / Std.Error,
    P.Value      = 2 * pt(-abs(t_value), df = DF),
    CI_Lower     = Std.Estimate - qt(0.975, df = DF) * Std.Error,
    CI_Upper     = Std.Estimate + qt(0.975, df = DF) * Std.Error,
    FMI          = sapply(pooled, function(x) x$fmi) #estimates if parameter estimates have high variability due to imputed data.
  ) %>%
  select(Response, Predictor, Std.Estimate, Std.Error, CI_Lower, CI_Upper, DF, t_value, P.Value, FMI)

print(pooled_std_results, n = Inf)

###### Try model where month is used instead of autocorrelation- results in lagged PO4 having significant positive relationship. 
fit_psem_list <- combined_df %>%
  split(.$df_iteration) %>%
  lapply(function(df_iter) {
    
    # Fit the pSEM
    psem(
      lme(Discharge ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions/ Month, data = df_iter),
      lme(Temperature ~ Discharge + lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions/ Month, data = df_iter),
      lme(Conductivity ~ Discharge + lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions/ Month, data = df_iter),
      lme(lag1_DIN ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions/ Month, data = df_iter),
      lme(lag1_DissOrthophos ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 | Regions/ Month, data = df_iter),
      lme(DissOrthophos ~ lag1_Discharge + Discharge+lag1_precip_month_sum, random = ~ 1 | Regions/ Month, data = df_iter),
      lme(DIN ~ lag1_Discharge + Discharge+lag1_precip_month_sum, random = ~ 1 | Regions/ Month, data = df_iter),
      lme(Chlorophyll ~ Discharge + lag1_Discharge+lag1_precip_month_sum + Temperature + DIN+ lag1_DIN + Conductivity  + DissOrthophos+ lag1_DissOrthophos  + clam_step_n  ,
          random = ~ 1 | Regions/ Month, data = df_iter)
    )
  })


all_std_coefs <- lapply(fit_psem_list, function(mod) {
  coefs(mod, standardize = "none")
}) %>%
  bind_rows(.id = "iteration")

# Pool with Rubin's Rules via pool.scalar()
pooled_std_results <- all_std_coefs %>%
  group_by(Response, Predictor) %>%
  summarise(
    m = n(),
    pooled = list(pool.scalar(
      Q = Estimate,
      U = Std.Error^2,
      n = mean(DF),
      k = 1
    )),
    .groups = "drop"
  ) %>%
  mutate(
    Std.Estimate = sapply(pooled, function(x) x$qbar),
    Std.Error    = sqrt(sapply(pooled, function(x) x$t)),
    DF           = sapply(pooled, function(x) x$df),
    t_value      = Std.Estimate / Std.Error,
    P.Value      = 2 * pt(-abs(t_value), df = DF),
    CI_Lower     = Std.Estimate - qt(0.975, df = DF) * Std.Error,
    CI_Upper     = Std.Estimate + qt(0.975, df = DF) * Std.Error,
    FMI          = sapply(pooled, function(x) x$fmi) #estimates if parameter estimates have high variability due to imputed data.
  ) %>%
  select(Response, Predictor, Std.Estimate, Std.Error, CI_Lower, CI_Upper, DF, t_value, P.Value, FMI)

print(pooled_std_results, n = Inf)


##### Try model using just one region at a time. 
# Confluence has DIN and clams neg relationship
# Central - clams, temp+, and PO4 significant
# South - Conductivity+, temp+, and lagged PO4 + sig. Positive conductivity relationship likely associated with low flow
# Suisun Bay - DIN and clams have neg relationship
# North Delta - lagged flow, lagged DIN, conductivity, and temperature all have positive relationships

fit_psem_list <- combined_df %>% filter(Regions == "South") %>%
  split(.$df_iteration) %>%
  lapply(function(df_iter) {
    
    # Fit the pSEM
    psem(
      lme(Discharge ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 |  Month, data = df_iter),
      lme(Temperature ~ Discharge + lag1_Discharge+lag1_precip_month_sum, random = ~ 1 |  Month, data = df_iter),
      lme(Conductivity ~ Discharge + lag1_Discharge+lag1_precip_month_sum, random = ~ 1 |  Month, data = df_iter),
      lme(lag1_DIN ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 |  Month, data = df_iter),
      lme(lag1_DissOrthophos ~ lag1_Discharge+lag1_precip_month_sum, random = ~ 1 |  Month, data = df_iter),
      lme(DissOrthophos ~ lag1_Discharge + Discharge+lag1_precip_month_sum, random = ~ 1 |  Month, data = df_iter),
      lme(DIN ~ lag1_Discharge + Discharge+lag1_precip_month_sum, random = ~ 1 |  Month, data = df_iter),
      lme(Chlorophyll ~ Discharge + lag1_Discharge+lag1_precip_month_sum + Temperature + DIN+ lag1_DIN + Conductivity  + DissOrthophos+ lag1_DissOrthophos  + clam_step_n  ,
          random = ~ 1 | Month, data = df_iter)
    )
  })


all_std_coefs <- lapply(fit_psem_list, function(mod) {
  coefs(mod, standardize = "none")
}) %>%
  bind_rows(.id = "iteration")

# Pool with Rubin's Rules via pool.scalar()
pooled_std_results <- all_std_coefs %>%
  group_by(Response, Predictor) %>%
  summarise(
    m = n(),
    pooled = list(pool.scalar(
      Q = Estimate,
      U = Std.Error^2,
      n = mean(DF),
      k = 1
    )),
    .groups = "drop"
  ) %>%
  mutate(
    Std.Estimate = sapply(pooled, function(x) x$qbar),
    Std.Error    = sqrt(sapply(pooled, function(x) x$t)),
    DF           = sapply(pooled, function(x) x$df),
    t_value      = Std.Estimate / Std.Error,
    P.Value      = 2 * pt(-abs(t_value), df = DF),
    CI_Lower     = Std.Estimate - qt(0.975, df = DF) * Std.Error,
    CI_Upper     = Std.Estimate + qt(0.975, df = DF) * Std.Error,
    FMI          = sapply(pooled, function(x) x$fmi) #estimates if parameter estimates have high variability due to imputed data.
  ) %>%
  select(Response, Predictor, Std.Estimate, Std.Error, CI_Lower, CI_Upper, DF, t_value, P.Value, FMI)

print(pooled_std_results, n = Inf)















################################################## OLD
#### Suisuin Bay
Region = "Suisun Bay"
Region = "South"
Region = "Confluence"
Region ="North Delta"
Region = "Central"

phytoplankton_psem <- psem(
  lme(Discharge ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset %>% filter(Regions==Region)) ,
  lme(Temperature ~ Discharge+lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset %>% filter(Regions==Region)) ,
  lme(Conductivity ~ Discharge+lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset %>% filter(Regions==Region)) ,
  lme(lag1_DIN ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset %>% filter(Regions==Region)) ,
  lme(lag1_DissSilica ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset %>% filter(Regions==Region)),
  lme(lag1_DissOrthophos ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset %>% filter(Regions==Region)) ,
  
  lme(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DIN+ Conductivity+lag1_DissSilica+lag1_DissOrthophos,
      random = ~ 1 | Month, na.action = na.omit,  data = df_subset %>% filter(Regions==Region) )
  
)

summary(phytoplankton_psem)

DF_phytoplankton_psem<-coefs(phytoplankton_psem, standardize = "scale")

#Directed separation tests state if there is a significant relationship in an untested relationship.
# C is significant which suggests links are not included in the model that would be significant
# As sample size increases, the probability of recovering a “significant” P-vaue increases, reducing the potential for a good-fitting model.
#Sample size may be too large for FishersC to be helpful

#Standardize standard error and get confidence intervals
names(DF_phytoplankton_psem)[names(DF_phytoplankton_psem) == 'Std.Estimate'] <- 'Std_Estimate'
names(DF_phytoplankton_psem)[names(DF_phytoplankton_psem) == 'Std.Error'] <- 'Std_Error'
names(DF_phytoplankton_psem)[names(DF_phytoplankton_psem) == ''] <- 'Significance'

DF_phytoplankton_psem <- DF_phytoplankton_psem %>%
  mutate(std_error_std_estimate = (Std_Estimate/Estimate)*Std_Error) %>%
  mutate(lower_ci_95 = Std_Estimate - 1.96*std_error_std_estimate)%>%
  mutate(upper_ci_95 = Std_Estimate + 1.96*std_error_std_estimate)



## test model with no region
phytoplankton_psem <- psem(
  lme(Discharge ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(Temperature ~ Discharge+lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(Conductivity ~ Discharge+lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(lag1_DIN ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(lag1_DissSilica ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ),
  lme(lag1_DissOrthophos ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  
  lme(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DIN+ Conductivity+lag1_DissSilica+lag1_DissOrthophos+lag1_Chlorophyll+clam_step,
      random = ~ 1 | Month, na.action = na.omit,  data = df_subset  )
  
)

summary(phytoplankton_psem)

### Test models with NH4 and NO23 separate

phytoplankton_psem <- psem(
  lme(Discharge ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(Temperature ~ Discharge+lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(Conductivity ~ Discharge+lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(lag1_DissNitrateNitrite ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ),
  lme(lag1_DissAmmonia ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(lag1_DissSilica ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ),
  lme(lag1_DissOrthophos ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  
  lme(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DissNitrateNitrite+lag1_DissAmmonia+ Conductivity+lag1_DissSilica+lag1_DissOrthophos+lag1_Chlorophyll+clam_step,
      random = ~ 1 | Month, na.action = na.omit,  data = df_subset  )
  
)

summary(phytoplankton_psem)

## test model with precipitation
phytoplankton_psem <- psem(
  lme(Discharge ~ lag1_Discharge+lag1_precip_month, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(Temperature ~ Discharge+lag1_Discharge+lag1_precip_month, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(Conductivity ~ Discharge+lag1_Discharge+lag1_precip_month, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(lag1_DIN ~ lag1_Discharge+lag1_precip_month, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(lag1_DissSilica ~ lag1_Discharge+lag1_precip_month, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ),
  lme(lag1_DissOrthophos ~ lag1_Discharge+lag1_precip_month, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  
  lme(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DIN+ Conductivity+lag1_DissSilica+lag1_DissOrthophos+lag1_Chlorophyll+clam_step+lag1_precip_month,
      random = ~ 1 | Month, na.action = na.omit,  data = df_subset  )
)


summary(phytoplankton_psem)

## test model with no region and current DIN + PO4
phytoplankton_psem <- psem(
  lme(Discharge ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(Temperature ~ Discharge+lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(Conductivity ~ Discharge+lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(lag1_DIN ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  lme(lag1_DissSilica ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ),
  lme(lag1_DissOrthophos ~ lag1_Discharge, random = ~ 1 | Month, na.action = na.omit,  data = df_subset ) ,
  
  lme(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DIN+ Conductivity+lag1_DissSilica+lag1_DissOrthophos+lag1_Chlorophyll+clam_step+DissOrthophos+DIN,
      random = ~ 1 | Month, na.action = na.omit,  data = df_subset  )
  
)

summary(phytoplankton_psem)

### Try model with autocorrelation

df_subset_no_na <- df_subset_no_na %>%
  mutate(
    Regions = as.factor(Regions),
    # Extract month as an unordered factor (1 to 12)
    Month = factor(format(Date, "%m"))
  )%>%
  arrange(Regions, Date) %>%
  group_by(Regions) %>%
  mutate(time_index = row_number()) %>%
  ungroup()


phytoplankton_psem <- psem(
  lme(Discharge ~ lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  lme(Temperature ~ Discharge+lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  lme(Conductivity ~ Discharge+lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  lme(lag1_DIN ~ lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  lme(lag1_DissSilica ~ lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ),
  lme(lag1_DissOrthophos ~ lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ),
  lme(DissOrthophos ~ lag1_Discharge+Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ),
  lme(DIN ~ lag1_Discharge+Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  
  lme(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DIN+ Conductivity+lag1_DissSilica+lag1_DissOrthophos+lag1_Chlorophyll+clam_step+DissOrthophos+DIN,
      random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na  )
)

summary(phytoplankton_psem)


# Test NH4 + NO23
phytoplankton_psem <- psem(
  lme(Discharge ~ lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  lme(Temperature ~ Discharge+lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  lme(Conductivity ~ Discharge+lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  lme(lag1_DIN ~ lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  lme(lag1_DissSilica ~ lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ),
  lme(lag1_DissOrthophos ~ lag1_Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ),
  lme(DissOrthophos ~ lag1_Discharge+Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ),
  lme(DIN ~ lag1_Discharge+Discharge, random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na ) ,
  
  lme(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DissAmmonia+lag1_DissNitrateNitrite+ Conductivity+lag1_DissSilica+lag1_DissOrthophos+lag1_Chlorophyll+clam_step+DissOrthophos+DissAmmonia+DissNitrateNitrite,
      random = ~ 1 | Regions/ Month,   correlation = corAR1(form = ~ time_index | Regions),  data = df_subset_no_na  )
  
)

summary(phytoplankton_psem)

# Model with no random effects
phytoplankton_psem <- psem(
  lm(Discharge ~ lag1_Discharge,  data = df_subset_no_na ) ,
  lm(Temperature ~ Discharge+lag1_Discharge,  data = df_subset_no_na ) ,
  lm(Conductivity ~ Discharge+lag1_Discharge,  data = df_subset_no_na ) ,
  lm(lag1_DIN ~ lag1_Discharge,  data = df_subset_no_na ) ,
  lm(lag1_DissSilica ~ lag1_Discharge,  data = df_subset_no_na ),
  lm(lag1_DissOrthophos ~ lag1_Discharge,  data = df_subset_no_na ),
  lm(DissOrthophos ~ lag1_Discharge+Discharge,  data = df_subset_no_na ),
  lm(DIN ~ lag1_Discharge+Discharge,  data = df_subset_no_na ) ,
  
  lm(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DIN+ Conductivity+lag1_DissSilica+lag1_DissOrthophos+lag1_Chlorophyll+clam_step+DissOrthophos+DIN,
          data = df_subset_no_na  )
  
)

summary(phytoplankton_psem)
psem(lm(log_chl_plus1 ~ Discharge+lag1_Discharge+Temperature+lag1_DIN+ Conductivity+lag1_DissSilica+lag1_DissOrthophos+lag1_Chlorophyll+clam_step+DissOrthophos+DIN,
         data = df_subset_no_na  ))


### Interpolate data compare to old method ####
##### Ryan's GAM code method####

c = c("Chlorophyll","logchla", "Regions", "Date","Year", "Month",  "season","SAC",
      "EXPORT","logEXPORT","OUT", "DissAmmonia",
      "TotPhos","DissNitrateNitrite", 
      "Temperature","lagTemperature","Secchi", 
      "Conductivity","season_num", "DissOrthophos",  "clam_step","logDissNitrateNitrite","logDissAmmonia","logDissOrthophos","logConductivity","logSAC","logOUT")

df_ryan_gam <- df%>%
  mutate(logConductivity = log(Conductivity),
         logDissOrthophos= log(DissOrthophos),
         logDissAmmonia = log(DissAmmonia),
         logDissNitrateNitrite = log(DissNitrateNitrite),
         logchla = log(Chlorophyll),
         logOUT = log(OUT),
         logEXPORT = log(EXPORT),
         logSAC = log(SAC)) 

df_ryan_gam <- subset(df_ryan_gam, select = c)


clean_df_z <- df_ryan_gam 
#clean_df_z$logDissAmmoniaTest[abs(scale(clean_df_z$logDissAmmoniaTest)) > 3.29] <- NA

clean_df_z$logDissAmmonia[abs(scale(clean_df_z$logDissAmmonia)) > 3.29] <- NA

clean_df_z$logDissNitrateNitrite[abs(scale(clean_df_z$logDissNitrateNitrite)) > 3.29] <- NA

clean_df_z$logDissOrthophos[abs(scale(clean_df_z$logDissOrthophos)) > 3.29] <- NA

outliers_z <- anti_join(df_ryan_gam, clean_df_z)

df_ryan_gam <- clean_df_z

print(paste("rows changed:",nrow(outliers_z)))

df_flow <- df_ryan_gam[,c("Date","Regions","SAC", "OUT",  "EXPORT", "logEXPORT","logOUT","logSAC")]

df_no_flow <- df_ryan_gam[,!(names(df_ryan_gam) %in% c("SAC", "logSAC", "OUT", "logOUT", "EXPORT", "logEXPORT"))]

r <- unique(df_no_flow$Regions)
region_list <- list()
for (region in r){
  df_regional <- df_no_flow %>% filter(Regions == region)
  region <- gsub(" ","",region)
  region_list[[region]] <- df_regional
}


regional_imp <- list()
for (region_name in as.character(names(region_list))){
  current_df <- region_list[[region_name]]
  predictors <- quickpred(current_df)
  imp <- mice(current_df,seed = 123, print=F, predictorMatrix = predictors)
  new_name <- paste0(region_name, "_imp")
  regional_imp[[new_name]]<- imp
}

regional_imp_dfs <- list()
action_seq <- as.list(seq(1,5))
for (region_imp in as.character(names(regional_imp))){
  current_imp <- regional_imp[[region_imp]]
  for (i in action_seq){
    df_new <- complete(current_imp,action = i, include=FALSE)
    df_new <- left_join( df_new,df_flow, by=c("Date","Regions"))
    new_name <- paste0(region_imp, "_df", i)
    regional_imp_dfs[[new_name]]<- df_new}}

df_list_lag <- lapply(regional_imp_dfs, function(y){
  
  lagged_df <- y %>%
    # Group by region so completion happens independently per region
    group_by(Regions) %>%
    
    # Sort chronologically within each group
    arrange(Regions, Date) %>%
    
    # Make sure all dates are present for lag variables later on.
    complete(Date = seq(min(Date), max(Date), by = "1 month")) %>%
    
    # Lag all numeric columns by 3 rows
    mutate(across(where(is.numeric), ~ lag(.x, n = 3), .names = "lag1_{col}")) %>%
    
    ungroup()
})

df1 <- distinct(rbind(df_list_lag$Central_imp_df1, df_list_lag$Confluence_imp_df1,
                      df_list_lag$NorthDelta_imp_df1, df_list_lag$South_imp_df1,df_list_lag$SuisunBay_imp_df1)) #%>%

### df2
df2 <- distinct(rbind(df_list_lag$Central_imp_df2, df_list_lag$Confluence_imp_df2,
                      df_list_lag$NorthDelta_imp_df2, df_list_lag$South_imp_df2,df_list_lag$SuisunBay_imp_df2))#%>%

### df3

df3 <- distinct(rbind(df_list_lag$Central_imp_df3, df_list_lag$Confluence_imp_df3,
                      df_list_lag$NorthDelta_imp_df3, df_list_lag$South_imp_df3,df_list_lag$SuisunBay_imp_df3))#%>%

### df4
df4 <- distinct(rbind(df_list_lag$Central_imp_df4, df_list_lag$Confluence_imp_df4,
                      df_list_lag$NorthDelta_imp_df4, df_list_lag$South_imp_df4,df_list_lag$SuisunBay_imp_df4))#%>%


### df5

df5 <- distinct(rbind(df_list_lag$Central_imp_df5, df_list_lag$Confluence_imp_df5,
                      df_list_lag$NorthDelta_imp_df5, df_list_lag$South_imp_df5,df_list_lag$SuisunBay_imp_df5))#%>%



##### Kyle's method #####

# log transforming some variables to better visualize

df_kyle <- df%>%
  mutate(logConductivity = log(Conductivity),
         logDissOrthophos= log(DissOrthophos),
         logDissAmmonia = log(DissAmmonia),
         logDissNitrateNitrite = log(DissNitrateNitrite),
         logChlorophyll = log(Chlorophyll)) %>%
  arrange(Regions, Date) %>%
  group_by(Regions) %>%
  mutate(
    ts_val = ts(logDissOrthophos, frequency = 12),
    logDissOrthophos = as.numeric(na_kalman(ts_val, model = "StructTS", smooth = TRUE)),
    
    ts_val = ts(logDissAmmonia, frequency = 12),
    logDissAmmonia = as.numeric(na_kalman(ts_val, model = "StructTS", smooth = TRUE)),
    
    ts_val = ts(logDissNitrateNitrite, frequency = 12),
    logDissNitrateNitrite = as.numeric(na_kalman(ts_val, model = "StructTS", smooth = TRUE)),
    
    ts_val = ts(logConductivity, frequency = 12),
    logConductivity = as.numeric(na_kalman(ts_val, model = "StructTS", smooth = TRUE)),
    
    ts_val = ts(logChlorophyll, frequency = 12),
    logChlorophyll = as.numeric(na_kalman(ts_val, model = "StructTS", smooth = TRUE)),
  ) %>%
  ungroup() %>%
  select(-ts_val)


#### Compare methods
df1<- as.data.frame(df1)

chl_comp_plot_North<- ggplot() +
  geom_line(data=df1 %>%filter(Regions=="North Delta"), aes(x = Date, y = logchla),color = "blue")+
  geom_line(data=df2 %>%filter(Regions=="North Delta"), aes(x = Date, y = logchla),color = "green")+
  geom_line(data=df3 %>%filter(Regions=="North Delta"), aes(x = Date, y = logchla),color = "black")+
  geom_line(data=df4 %>%filter(Regions=="North Delta"), aes(x = Date, y = logchla),color = "gray")+
  geom_line(data=df5 %>%filter(Regions=="North Delta"), aes(x = Date, y = logchla),color = "purple")+
  geom_line(data=df_kyle %>%filter(Regions=="North Delta"), aes(x = Date, y = logChlorophyll),color = "red")+
  theme_classic(base_size = 24)
chl_comp_plot_North
ggsave("pSEM analysis/chl_comp_plot_North.jpg",chl_comp_plot_North, width = 15, height = 8)


chl_comp_plot_south<- ggplot() +
  geom_line(data=df1 %>%filter(Regions=="South"), aes(x = Date, y = logchla),color = "blue")+
  geom_line(data=df2 %>%filter(Regions=="South"), aes(x = Date, y = logchla),color = "green")+
  geom_line(data=df3 %>%filter(Regions=="South"), aes(x = Date, y = logchla),color = "black")+
  geom_line(data=df4 %>%filter(Regions=="South"), aes(x = Date, y = logchla),color = "gray")+
  geom_line(data=df5 %>%filter(Regions=="South"), aes(x = Date, y = logchla),color = "purple")+
  geom_line(data=df_kyle %>%filter(Regions=="South"), aes(x = Date, y = logChlorophyll),color = "red")+
  theme_classic(base_size = 24)
chl_comp_plot_south
ggsave("pSEM analysis/chl_comp_plot_south.jpg",chl_comp_plot_south, width = 15, height = 8)

PO4_comp_plot_south<- ggplot() +
  geom_line(data=df1 %>%filter(Regions=="South"), aes(x = Date, y = logDissOrthophos),color = "blue")+
  geom_line(data=df2 %>%filter(Regions=="South"), aes(x = Date, y = logDissOrthophos),color = "green")+
  geom_line(data=df3 %>%filter(Regions=="South"), aes(x = Date, y = logDissOrthophos),color = "black")+
  geom_line(data=df4 %>%filter(Regions=="South"), aes(x = Date, y = logDissOrthophos),color = "gray")+
  geom_line(data=df5 %>%filter(Regions=="South"), aes(x = Date, y = logDissOrthophos),color = "purple")+
  geom_line(data=df_kyle %>%filter(Regions=="South"), aes(x = Date, y = logDissOrthophos),color = "red")+
  theme_classic(base_size = 24)
PO4_comp_plot_south
ggsave("pSEM analysis/PO4_comp_plot_south.jpg",PO4_comp_plot_south, width = 15, height = 8)

PO4_comp_plot_North<- ggplot() +
  geom_line(data=df1 %>%filter(Regions=="North Delta"), aes(x = Date, y = logDissOrthophos),color = "blue")+
  geom_line(data=df2 %>%filter(Regions=="North Delta"), aes(x = Date, y = logDissOrthophos),color = "green")+
  geom_line(data=df3 %>%filter(Regions=="North Delta"), aes(x = Date, y = logDissOrthophos),color = "black")+
  geom_line(data=df4 %>%filter(Regions=="North Delta"), aes(x = Date, y = logDissOrthophos),color = "gray")+
  geom_line(data=df5 %>%filter(Regions=="North Delta"), aes(x = Date, y = logDissOrthophos),color = "purple")+
  geom_line(data=df_kyle %>%filter(Regions=="North Delta"), aes(x = Date, y = logDissOrthophos),color = "red")+
  theme_classic(base_size = 24)
PO4_comp_plot_North
ggsave("pSEM analysis/PO4_comp_plot_North.jpg",PO4_comp_plot_North, width = 15, height = 8)

PO4_comp_plot_Central<- ggplot() +
  geom_line(data=df1 %>%filter(Regions=="Central"), aes(x = Date, y = logDissOrthophos),color = "blue")+
  geom_line(data=df2 %>%filter(Regions=="Central"), aes(x = Date, y = logDissOrthophos),color = "green")+
  geom_line(data=df3 %>%filter(Regions=="Central"), aes(x = Date, y = logDissOrthophos),color = "black")+
  geom_line(data=df4 %>%filter(Regions=="Central"), aes(x = Date, y = logDissOrthophos),color = "gray")+
  geom_line(data=df5 %>%filter(Regions=="Central"), aes(x = Date, y = logDissOrthophos),color = "purple")+
  geom_line(data=df_kyle %>%filter(Regions=="Central"), aes(x = Date, y = logDissOrthophos),color = "red")+
  theme_classic(base_size = 24)
PO4_comp_plot_Central
ggsave("pSEM analysis/PO4_comp_plot_Central.jpg",PO4_comp_plot_Central, width = 15, height = 8)
psem


### Old CIMIS download data code
### Download precipitation data, with Cimis 3 update I am manually downloading the csv file as a station report from the website
# df_precip <- read.csv("Data/cimis_station_47_precip.csv" )
# df_precip <- df_precip %>%
#   subset(select = c(Date, Precip..mm.)) %>%
#   mutate(Date= as.Date(Date, format = "%m/%d/%y")) %>%
#   mutate(year_month = as.yearmon(Date)) %>%
#   group_by(year_month) %>%
#   mutate(precip_month_sum = sum(Precip..mm.)) %>%
#   subset(select = c(year_month, precip_month_sum)) %>%
#   unique()
# 
# 
# remove_key()
# cimir::set_key("791fb4ea-2cac-47f3-8a06-582ab58592c7") ### My key, change this for publication
# is_key_set()
# 
# cimis_station(station = 47)
# 
# station_metadata <- cimir::cimis_station()
# 
# # 2. Extract and format the active periods 
# station_active_ranges <- station_metadata %>%
#   select(StationNbr, Name, County, IsActive, ConnectDate, DisconnectDate) %>%
#   mutate(
#     ConnectDate = as.Date(ConnectDate, format ="%m/%d/%Y"),
#     # If it's active, it's still running "Today" rather than the placeholder 2100 date
#     EndDate = if_else(IsActive == "True", Sys.Date(), as.Date(DisconnectDate, format ="%m/%d/%Y"))
#   ) %>% unique()
# 
# # 3. View the date ranges
# delta_stations <- c(47) 
# 
# # 3. Specify data items to download (Daily parameters)
# # Learn more via cimis_items("Daily")
# data_items <- c(
#   "day-precip"
# )
# 
# # 4. Generate annual date windows (CIMIS limits queries to 1-year max)
# # Note: Data begins mid-1982, but loop runs through requested period safely
# years <- 1985:2022 #1985
# date_ranges <- data.frame(
#   start = paste0(years, "-01-01"),
#   end = paste0(years, "-12-31"),
#   stringsAsFactors = FALSE
# )
# 
# print("Starting CIMIS data download loop...")
# 
# #  Fetch data sequentially using a safe map loop
# delta_data_list <- purrr::map2(date_ranges$start, date_ranges$end, function(s_date, e_date) {
#   Sys.sleep(1) # Polite pause to avoid hitting API rate limits
#   
#   tryCatch({
#     message(paste("Downloading:", s_date, "to", e_date))
#     
#     # Query API via cimir
#     df <- cimir::cimis_data(
#       targets = delta_stations, 
#       start.date = s_date, 
#       end.date = e_date, 
#       items = data_items,
#       measure.unit = "M" # "M" for Metric, "E" for English
#     )
#     return(df)
#   }, error = function(e) {
#     message(paste("No data found or error for period:", s_date, "to", e_date))
#     return(NULL)
#   })
# })
# 
# 
# 
# #  Bind into one clean data frame
# final_delta_data <- bind_rows(delta_data_list)
# 
# final_delta_data <-final_delta_data %>%
#   mutate(Date= as.Date(Date)) %>%
#   mutate(year_month = as.yearmon(Date)) %>%
#   group_by(year_month) %>%
#   mutate(precip_month_sum = sum(Value)) %>%
#   subset(select = c(year_month, precip_month_sum)) %>%
#   unique() 
# 
# date_sequence <- seq.Date(from = min(final_delta_data$year_month), to = max(final_delta_data$year_month), by = "month")
# date_sequence <- as.data.frame(date_sequence) %>%
#   mutate(year_month = as.yearmon(date_sequence)) %>%
#   subset(select= c(year_month))
# 
# final_delta_data <-left_join(date_sequence, final_delta_data)

#get lagged value after imputation
# final_delta_data <-final_delta_data%>%
#   ungroup() %>%
#   arrange(year_month) %>%
#   mutate(lag1_precip_month = lag(precip_month_sum, n =3)) 
#   
# 
# 
# 
# df<-left_join(df, final_delta_data)