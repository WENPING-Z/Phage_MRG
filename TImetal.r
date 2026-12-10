library(data.table)
library(readxl)
library(tidyverse)

# Source data=====================================================================================
setwd("./data/data.TImetal")

metal_index <- read.csv("metal_conc.csv", row.names = 1)

# calculate metal toxicity index TImetal #####
# (reference: 2019-Zhao-Evidence for co-selection of antibiotic resistance genes and mobile genetic elements in metal polluted urban soils) 
TIi_df <- data.frame(matrix(NA, ncol = ncol(metal_index), nrow = nrow(metal_index)))
colnames(TIi_df) <- colnames(metal_index); 
rownames(TIi_df) <- rownames(metal_index)

# prepare reference values for heavy metals
refValues_df_ppm <- cbind.data.frame(metals = c("As","Cd","Cr","Cu","THg","Ni","Pb","Zn"),
                                     sediment_lowLimits = c(12, 1.5, 80, 65, 0.5, 40, 75, 200), # Hong Kong standard ETWB TCW No. 34-2002: management of riverbed sediments, dry weight
                                     sediment_upLimits = c(42, 4, 160, 110, 1, 40, 110, 270), # Hong Kong standard ETWB TCW No. 34-2002: management of riverbed sediments, dry weight
                                     soil2018_RSV = c(30, 0.3, 250, 50, 0.5, 60, 80, 200 ), # GB 15618-2018 national standard, risk screening value, as recommended by the Technical Guidelines for Environmental Quality Evaluation of Heavy Metals in Sediments
                                     soil2018_RIV = c(200, 1.5, 800, NA, 2.0, NA, 400, NA), # GB 15618-2018 national standard, risk intervention value, as recommended by the Technical Guidelines for Environmental Quality Evaluation of Heavy Metals in Sediments
                                     soil1995_l1 = c(15, 0.2, 90, 35, 0.15, 40, 35, 100), # GB 15618-1995 Class I standard, as recommended by the Technical Guidelines for Environmental Quality Evaluation of Heavy Metals in Sediments
                                     toxiIndex = c(10, 30, 2, 5, 40, 2, 5 ,1), # Hakanson L. An ecological risk index for aquatic pollution control: a sedimentological approach. Water Research, 1980
                                     EC50_welp1999 = c(168,90,71,35,2,100,652,115), # Welp (1990), Inhibitory effects of the total and water-soluble concentrations of nine metals on ...
                                     EC50_soluble_mgL_welp1999 = c(55.5, 0.14, 0.62, 0.05, 0.003, 0.69, 0.04, 0.19),
                                     stringsAsFactors = F)

metal_df <- metal_index %>% dplyr::select(Cd, Cu, Pb, Zn) # these metals we have data


for(i in c(1:ncol(TIi_df))){
  hm = colnames(TIi_df)[i]
  TIi = refValues_df_ppm$EC50_welp1999[which(refValues_df_ppm$metals == hm)] 
  TIi_df[,i] <- metal_df[,i]/TIi
}

metal_df$TImetal <- apply(TIi_df,1,sum)
metal_df

