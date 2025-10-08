setwd('C:/IgAN/GBD/27region')
library(sos)
library(data.table)
library(reshape2)
library(brew)
library(nordpred)
library(dplyr)
library(foreach)
library(INLA)
library(ggplot2)
library(forcats)
library(BAPC)
library(Epi)
#####BAPC预测
age_standard <- read.csv('standard age.csv',header = T)
CKD <- fread('27region.csv')
####发病率数据所需年龄分层
ages <- c( "<5 years", "5-9 years","10-14 years", "15-19 years","20-24 years","25-29 years", "30-34 years", "35-39 years", "40-44 years", "45-49 years",
          "50-54 years", "55-59 years", "60-64 years", "65-69 years", "70-74 years",
          "75-79 years","80-84 years","85-89 years","90-94 years","95+ years")

####人群总数所需要的年龄分层
ages_2 <- c("<5 years", "5-9 years","10-14 years", "15-19 years","20-24 years","25-29 years", "30-34 years", "35-39 years", "40-44 years", "45-49 years",
            "50-54 years", "55-59 years", "60-64 years", "65-69 years", "70-74 years",
            "75-79 years","80-84 years","85-89 years","90-94 years","95+ years")
age_2 <- c( "<1 year","1 to 4","5 to 9","10 to 14",
            "15 to 19","20 to 24", "25 to 29", "30 to 34", 
            "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
            "55 to 59", "60 to 64", "65 to 69", "70 to 74", 
            "75 to 79", "80 to 84", "85 to 89", "90 to 94","95 plus")
age2 <- c( "<1 years","1 to 4","5 to 9","10 to 14",
           "15 to 19","20 to 24", "25 to 29", "30 to 34", 
           "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
           "55 to 59", "60 to 64", "65 to 69", "70 to 74", 
           "75 to 79", "80 to 84", "85 to 89", "90 to 94","95 plus")
###### 纳入模型
age_3 <- c("0 to 4", "5 to 9","10 to 14", "15 to 19","20 to 24", "25 to 29",
           "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54", "55 to 59",        
           "60 to 64", "65 to 69", "70 to 74", "75 to 79", "80 to 84", "85 to 89", 
           "90 to 94", "95 plus")
#####整理发病率数据
CKD_Male_incidence <- subset(CKD,age %in% ages & 
                               sex == 'Male' &
                               metric == 'Number' &
                               measure == 'Incidence' &
                               location == 'Andean Latin America')[,c(3,4,7,8)]
CKD_Male_incidence_n <- dcast(data = CKD_Male_incidence, year~age, value.var = "val")
rownames(CKD_Male_incidence_n) <- CKD_Male_incidence_n$year
CKD_Male_incidence_n <- CKD_Male_incidence_n[,-1]
colnames(CKD_Male_incidence_n) <- c( "20 to 24", "25 to 29", "30 to 34", "35 to 39", 
                                     "40 to 44", "45 to 49", "50 to 54", 
                                     "55 to 59", "60 to 64", "65 to 69", "70 to 74", 
                                     "75 to 79", "80 to 84", "85 to 89", "90 to 94","95 plus")
###补充0-19的数据
CKD_Male_incidence_n[,'0 to 4'] <- 0
CKD_Male_incidence_n[,'5 to 9'] <- 0
CKD_Male_incidence_n[,'10 to 14'] <- 0
CKD_Male_incidence_n[,'15 to 19'] <- 0
CKD_Male_incidence_n<- select(CKD_Male_incidence_n, "0 to 4", "5 to 9","10 to 14", "15 to 19","20 to 24", "25 to 29",
                              "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54", "55 to 59",        
                              "60 to 64", "65 to 69", "70 to 74", "75 to 79", "80 to 84", "85 to 89", 
                              "90 to 94", "95 plus")
CKD_Male_incidence_n <- apply(CKD_Male_incidence_n, c(1,2), as.integer) %>% as.data.frame()
CKD_Male_incidence_n <- apply(CKD_Male_incidence_n, c(1,2), round) %>% as.data.frame()
###女性
CKD_Female_incidence_n <- subset(CKD,age %in% ages & 
                                   sex == 'Female' &
                                   metric == 'Number' &
                                   measure == 'Incidence' &
                                   location == 'Andean Latin America')[,c(3,4,7,8)]
CKD_Female_incidence_n <- dcast(data = CKD_Female_incidence_n, year~age, value.var = "val")
rownames(CKD_Female_incidence_n) <- CKD_Female_incidence_n$year
CKD_Female_incidence_n <- CKD_Female_incidence_n[,-1]
colnames(CKD_Female_incidence_n) <- c("20 to 24", "25 to 29", "30 to 34", 
                                      "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                                      "55 to 59", "60 to 64", "65 to 69", "70 to 74", 
                                      "75 to 79", "80 to 84", "85 to 89", "90 to 94","95 plus")
###补充0-19的数据
CKD_Female_incidence_n[,'0 to 4'] <- 0
CKD_Female_incidence_n[,'5 to 9'] <- 0
CKD_Female_incidence_n[,'10 to 14'] <- 0
CKD_Female_incidence_n[,'15 to 19'] <- 0
CKD_Female_incidence_n<- select(CKD_Female_incidence_n, "0 to 4", "5 to 9","10 to 14", "15 to 19","20 to 24", "25 to 29",
                                "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54", "55 to 59",        
                                "60 to 64", "65 to 69", "70 to 74", "75 to 79", "80 to 84", "85 to 89", 
                                "90 to 94", "95 plus")
CKD_Female_incidence_n <- apply(CKD_Female_incidence_n, c(1,2), as.integer) %>% as.data.frame()
CKD_Female_incidence_n <- apply(CKD_Female_incidence_n, c(1,2), round) %>% as.data.frame()
####所有性别
CKD_Both_incidence_n <- subset(CKD,age %in% ages & 
                                   sex == 'Both' &
                                   metric == 'Number' &
                                   measure == 'Incidence' &
                                   location == 'Andean Latin America')[,c(3,4,7,8)]
CKD_Both_incidence_n <- dcast(data = CKD_Both_incidence_n, year~age, value.var = "val")
rownames(CKD_Both_incidence_n) <- CKD_Both_incidence_n$year
CKD_Both_incidence_n <- CKD_Both_incidence_n[,-1]
colnames(CKD_Both_incidence_n) <- c("20 to 24", "25 to 29", "30 to 34", 
                                      "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                                      "55 to 59", "60 to 64", "65 to 69", "70 to 74", 
                                      "75 to 79", "80 to 84", "85 to 89", "90 to 94","95 plus")
###补充0-19的数据
CKD_Both_incidence_n[,'0 to 4'] <- 0
CKD_Both_incidence_n[,'5 to 9'] <- 0
CKD_Both_incidence_n[,'10 to 14'] <- 0
CKD_Both_incidence_n[,'15 to 19'] <- 0
CKD_Both_incidence_n<- select(CKD_Both_incidence_n, "0 to 4", "5 to 9","10 to 14", "15 to 19","20 to 24", "25 to 29",
                                "30 to 34", "35 to 39", "40 to 44", "45 to 49", "50 to 54", "55 to 59",        
                                "60 to 64", "65 to 69", "70 to 74", "75 to 79", "80 to 84", "85 to 89", 
                                "90 to 94", "95 plus")
CKD_Both_incidence_n <- apply(CKD_Both_incidence_n, c(1,2), as.integer) %>% as.data.frame()
CKD_Both_incidence_n <- apply(CKD_Both_incidence_n, c(1,2), round) %>% as.data.frame()
####整理人口学数据
dirname <- dir("C:/IgAN/GBD/27region/populationai")  ###读取目录文件夹的文件
file <- paste0("C:/IgAN/GBD/27region/populationai/",dirname)  ### 为文件加路径
var_name <- c("location","sex","year","age","val")  ##设置所需的变量

gbd_population  <-  as.data.frame(matrix(nrow=0,ncol=length(var_name))) 
names(gbd_population)=var_name
for (a in file) {
  data <- fread(a) %>% select(var_name) %>% 
    filter(age %in% ages_2)
  gbd_population <- rbind(gbd_population,data)
}  ###循环的目的是将1990-2019的不同年龄层的数据读取出来

gbd_population <- gbd_population[!duplicated(gbd_population),]
gbd_population$age[gbd_population$age=='<5 years'] <- '0 to 4'
gbd_population$age[gbd_population$age=='5-9 years'] <- '5 to 9'
gbd_population$age[gbd_population$age=='10-14 years'] <- '10 to 14'
gbd_population$age[gbd_population$age=='15-19 years'] <- '15 to 19'
gbd_population$age[gbd_population$age=='20-24 years'] <- '20 to 24'
gbd_population$age[gbd_population$age=='25-29 years'] <- '25 to 29'
gbd_population$age[gbd_population$age=='30-34 years'] <- '30 to 34'
gbd_population$age[gbd_population$age=='35-39 years'] <- '35 to 39'
gbd_population$age[gbd_population$age=='40-44 years'] <- '40 to 44'
gbd_population$age[gbd_population$age=='45-49 years'] <- '45 to 49'
gbd_population$age[gbd_population$age=='50-54 years'] <- '50 to 54'
gbd_population$age[gbd_population$age=='55-59 years'] <- '55 to 59'
gbd_population$age[gbd_population$age=='60-64 years'] <- '60 to 64'
gbd_population$age[gbd_population$age=='65-69 years'] <- '65 to 69'
gbd_population$age[gbd_population$age=='70-74 years'] <- '70 to 74'
gbd_population$age[gbd_population$age=='75-79 years'] <- '75 to 79'
gbd_population$age[gbd_population$age=='80-84 years'] <- '80 to 84'
gbd_population$age[gbd_population$age=='85-89 years'] <- '85 to 89'
gbd_population$age[gbd_population$age=='90-94 years'] <- '90 to 94'
gbd_population$age[gbd_population$age=='95+ years'] <- '95 plus'
write.csv(gbd_population, file = 'gbd_population.csv', row.names = TRUE)
####人口预测数据整理
prediction_var_name <- c("location_name","sex","year_id","age_group_name","val")
gbd_population_prediction <- fread('IHME_POP_2017_2100_POP_REFERENCE_Y2020M05D01.csv') %>% 
  select(prediction_var_name) %>% 
  filter(age_group_name %in% age_2 & year_id %in% 2022:2032)
names(gbd_population_prediction) <- var_name
#####合并两者数据
gbd <- rbind(gbd_population,gbd_population_prediction)
#### 合并0-19岁人群数据
gbd_age4 <- gbd %>% subset(age %in% c("<1 year","1 to 4")) %>% 
  group_by(location,sex,year) %>% 
  summarize(val=sum(val))
gbd_age4$age <- '0 to 4'
gbd_age4 <- gbd_age4[,c(1:3,5,4)]
gbd <- subset(gbd, age %in% age_3[-1])
gbd <- rbind(gbd,gbd_age4)
gbd <- gbd %>% mutate(age=fct_relevel(age,age_3)) %>% 
  arrange(age)
names(gbd)
gbd <- rbind(gbd_population,gbd)
gbd <- gbd %>% mutate(age=fct_relevel(age,age_3)) %>% 
  arrange(age)
names(gbd)
write.csv(gbd, file = 'gbd.csv', row.names = TRUE)
#####################将人口数据调整成需要的格式
gbd_Global_Both <- subset(gbd,location=='Andean Latin America' & sex == 'Both')
gbd_Global_Male <- subset(gbd,location=='Andean Latin America' & sex == 'Male')
gbd_Global_Female <- subset(gbd,location=='Andean Latin America' & sex == 'Female')

gbd_Global_Both <- gbd_Global_Both[!duplicated(gbd_Global_Both),]
gbd_Global_Male <- gbd_Global_Male[!duplicated(gbd_Global_Male),]
gbd_Global_Female <- gbd_Global_Female[!duplicated(gbd_Global_Female),]

gbd_Global_Both_n <- dcast(data = gbd_Global_Both, year ~ age,value.var = c("val"))
gbd_Global_Male_n <- dcast(data = gbd_Global_Male, year ~ age,value.var = c("val"))
gbd_Global_Female_n <- dcast(data = gbd_Global_Female, year ~ age,value.var = c("val"))

rownames(gbd_Global_Both_n) <- gbd_Global_Both_n$year
rownames(gbd_Global_Male_n) <- gbd_Global_Male_n$year
rownames(gbd_Global_Female_n) <- gbd_Global_Female_n$year

gbd_Global_Both_n <- gbd_Global_Both_n[,-1]
gbd_Global_Male_n <- gbd_Global_Male_n[,-1]
gbd_Global_Female_n <- gbd_Global_Female_n[,-1]
gbd_Global_Male_n <- apply(gbd_Global_Male_n, c(1,2), as.numeric) %>% as.data.frame()
gbd_Global_Female_n <- apply(gbd_Global_Female_n, c(1,2), as.numeric) %>% as.data.frame()
gbd_Global_Male_n <- apply(gbd_Global_Male_n, c(1,2), round) %>% as.data.frame()
gbd_Global_Female_n <- apply(gbd_Global_Female_n, c(1,2), round) %>% as.data.frame()

gbd_Global_Both_n <- gbd_Global_Female_n + gbd_Global_Male_n

#补充没有发病率数据的年份
CKD_pro <- matrix(data = NA, nrow = 2032-2021, ncol = ncol(gbd_Global_Male_n)) %>% as.data.frame() 
rownames(CKD_pro) <- seq(2022,2032,1)
colnames(CKD_pro) <-  names(CKD_Male_incidence_n)

CKD_Male_incidence_n  <- rbind(CKD_Male_incidence_n , CKD_pro)
CKD_Female_incidence_n  <- rbind(CKD_Female_incidence_n , CKD_pro)
CKD_Both_incidence_n  <- rbind(CKD_Both_incidence_n , CKD_pro)
age_standard <- subset(age_standard,Age.Group %in% age2)
wstand <- c(age_standard$Precent.of.Population[1:4] %>% as.numeric() %>% sum(), 
            age_standard$Precent.of.Population[5:21] %>% as.numeric())/sum(age_standard$Precent.of.Population[1:21])
wstand2 <- c(age_standard$Precent.of.Population[1:2] %>% as.numeric() %>% sum(), 
             age_standard$Precent.of.Population[3:21] %>% as.numeric())/sum(age_standard$Precent.of.Population[1:21])
####### 模型预测
Male_esoph <- APCList(CKD_Male_incidence_n, gbd_Global_Male_n, gf = 5)
Male_bapc_result <- BAPC(Male_esoph, predict = list(npredict = 10, retro = T),
                         secondDiff = FALSE, stdweight = wstand2, verbose = F) 

Female_esoph <- APCList(CKD_Female_incidence_n, gbd_Global_Female_n, gf = 5)
Female_bapc_result <- BAPC(Female_esoph, predict = list(npredict = 10, retro = T),
                           secondDiff = FALSE, stdweight = wstand2, verbose = F) 

Both_esoph <- APCList(CKD_Both_incidence_n, gbd_Global_Both_n, gf = 5)
Both_bapc_result <- BAPC(Both_esoph, predict = list(npredict = 10, retro = T),
                           secondDiff = FALSE, stdweight = wstand2, verbose = F) 
##### 不同年龄层发病人数
Male_proj <- agespec.proj(x = Male_bapc_result) %>% as.data.frame()   ### ????Ԥ????Ⱥ
Male_proj_mean <- Male_proj[,colnames(Male_proj) %like% 'mean']
colnames(Male_proj_mean) <- age_3
write.csv(Male_proj_mean, file = 'Global_Male.csv', row.names = TRUE)
Female_proj <- agespec.proj(x = Female_bapc_result) %>% as.data.frame()   ### ????Ԥ????Ⱥ
Female_proj_mean <- Female_proj[,colnames(Female_proj) %like% 'mean']
colnames(Female_proj_mean) <- age_3
write.csv(Female_proj_mean, file = 'Global_Female.csv', row.names = TRUE)
Both_proj <- agespec.proj(x = Both_bapc_result) %>% as.data.frame()   ### ????Ԥ????Ⱥ
Both_proj_mean <- Both_proj[,colnames(Both_proj) %like% 'mean']
colnames(Both_proj_mean) <- age_3
write.csv(Both_proj_mean, file = 'Global_Both.csv', row.names = TRUE)
##### 不同该年龄层发病率
Male_rate <- agespec.rate(x = Male_bapc_result) %>% as.data.frame()
Male_rate_mean <- Male_rate[,colnames(Male_rate) %like% 'mean']*100000
colnames(Male_rate_mean) <- age_3
Male_rate_mean <- Male_rate_mean[,-(1:4)]
write.csv(Male_rate_mean, file = 'C:/IgAN/GBD/27region/GBDAI/BAPC_rate新/Andean Latin America_Male_rate.csv', row.names = TRUE)
Female_rate <- agespec.rate(x = Female_bapc_result) %>% as.data.frame()
Female_rate_mean <- Female_rate[,colnames(Female_rate) %like% 'mean']*100000
colnames(Female_rate_mean) <- age_3
write.csv(Female_rate_mean, file = 'C:/IgAN/GBD/27region/GBDAI/BAPC_rate新/Andean Latin America_Female_rate.csv', row.names = TRUE)
Both_rate <- agespec.rate(x = Both_bapc_result) %>% as.data.frame()
Both_rate_mean <- Both_rate[,colnames(Both_rate) %like% 'mean']*100000
colnames(Both_rate_mean) <- age_3
write.csv(Both_rate_mean, file = 'C:/IgAN/GBD/27region/GBDAI/BAPC_rate新/Andean Latin America_Both_rate.csv', row.names = TRUE)








###### 计算ASR
Male_ASR <- agestd.rate(x = Male_bapc_result) %>% as.data.frame()
Male_ASR$mean <- Male_ASR$mean*100000
Male_ASR$year <- rownames(Male_ASR)

Female_ASR <- agestd.rate(x =Female_bapc_result) %>% as.data.frame()
Female_ASR$mean <- Female_ASR$mean*100000
Female_ASR$year <- rownames(Female_ASR)

year_index <- 1990:2030
Both_ASR <- matrix(nrow = 0, ncol = 2) %>% as.data.frame() 
names(Both_ASR) <- c("crude.rate","adj.rate")
#i=1
for (i in 1:(2030-1989)) {
  asr = ageadjust.direct(count = Both_proj_mean[i,], pop = gbd_Global_Both_n[i,], 
                         stdpop = wstand2)
  Both_ASR[i,1:2] <- round(asr[1:2]*10^5,2)
}
Both_ASR$year <- 1990:2030


#####计算总发病人数
Male_sum_year <- apply(Male_proj_mean, 1, sum) %>% as.data.frame()
colnames(Male_sum_year) <- 'number'
Male_sum_year$year <- rownames(Male_sum_year)


Female_sum_year <- apply(Female_proj_mean, 1, sum) %>% as.data.frame()
colnames(Female_sum_year) <- 'number'
Female_sum_year$year <- rownames(Female_sum_year)

Male_sum_year <- apply(Male_sum_year, 2, as.numeric) %>% as.data.frame()
Female_sum_year <- apply(Female_sum_year, 2, as.numeric) %>% as.data.frame()
Both_proj_mean <- Female_proj_mean + Male_proj_mean
Both_sum_year <- Male_sum_year + Female_sum_year
Both_sum_year$year <- 1990:2030



####可视化
plotBAPC(Male_bapc_result, scale=10^5, type = 'ageStdProj', showdata = TRUE)
plotBAPC(Female_bapc_result, scale=10^5, type = 'ageStdRate', showdata = TRUE)