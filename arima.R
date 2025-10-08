CKD_golbal_Female1 <- subset(CKD1,age =='20-24 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female1 <- ts(CKD_golbal_Female1$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female1)
fit<-auto.arima(CKD_golbal_Female1)
fit
a <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values20 <- a[["mean"]]
mean_values20<- data.frame(
  time = time(mean_values20),  # 提取时间索引
  mean = as.numeric(mean_values20)  # 提取均值
)
colnames(mean_values20)[2] <- "20 to 24"
CKD_golbal_Female2 <- subset(CKD1,age =='25-29 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female2 <- ts(CKD_golbal_Female2$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female2)
fit<-auto.arima(CKD_golbal_Female2)
fit
b <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values25 <- b[["mean"]]
mean_values25<- data.frame(
  time = time(mean_values25),  # 提取时间索引
  mean = as.numeric(mean_values25)  # 提取均值
)
colnames(mean_values25)[2] <- "25 to 29"
CKD_golbal_Female3 <- subset(CKD1,age =='30-34 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female3 <- ts(CKD_golbal_Female3$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female3)
fit<-auto.arima(CKD_golbal_Female3)
fit
c <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values30 <- c[["mean"]]
mean_values30<- data.frame(
  time = time(mean_values30),  # 提取时间索引
  mean = as.numeric(mean_values30)  # 提取均值
)
colnames(mean_values30)[2] <- "30 to 34"
CKD_golbal_Female4 <- subset(CKD1,age =='35-39 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female4 <- ts(CKD_golbal_Female4$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female4)
fit<-auto.arima(CKD_golbal_Female4)
fit
d <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values35 <- d[["mean"]]
mean_values35<- data.frame(
  time = time(mean_values35),  # 提取时间索引
  mean = as.numeric(mean_values35)  # 提取均值
)
colnames(mean_values35)[2] <- "35 to 39"
CKD_golbal_Female5 <- subset(CKD1,age =='40-44 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female5 <- ts(CKD_golbal_Female5$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female5)
fit<-auto.arima(CKD_golbal_Female5)
fit
e <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values40 <- e[["mean"]]
mean_values40<- data.frame(
  time = time(mean_values40),  # 提取时间索引
  mean = as.numeric(mean_values40)  # 提取均值
)
colnames(mean_values40)[2] <- "40 to 44"
CKD_golbal_Female6 <- subset(CKD1,age =='45-49 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female6 <- ts(CKD_golbal_Female6$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female6)
fit<-auto.arima(CKD_golbal_Female6)
fit
f <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values45 <- f[["mean"]]
mean_values45<- data.frame(
  time = time(mean_values45),  # 提取时间索引
  mean = as.numeric(mean_values45)  # 提取均值
)
colnames(mean_values45)[2] <- "45 to 49"
CKD_golbal_Female7 <- subset(CKD1,age =='50-54 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female7 <- ts(CKD_golbal_Female7$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female7)
fit<-auto.arima(CKD_golbal_Female7)
fit
g <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values50 <- g[["mean"]]
mean_values50<- data.frame(
  time = time(mean_values50),  # 提取时间索引
  mean = as.numeric(mean_values50)  # 提取均值
)
colnames(mean_values50)[2] <- "50 to 54"
CKD_golbal_Female8 <- subset(CKD1,age =='55-59 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female8 <- ts(CKD_golbal_Female8$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female8)
fit<-auto.arima(CKD_golbal_Female8)
fit
h <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values55 <- h[["mean"]]
mean_values55<- data.frame(
  time = time(mean_values55),  # 提取时间索引
  mean = as.numeric(mean_values55)  # 提取均值
)
colnames(mean_values55)[2] <- "55 to 59"
CKD_golbal_Female9 <- subset(CKD1,age =='60-64 years' & 
                             sex == 'Female' &
                             metric == 'Rate' &
                             measure == 'Incidence' &
                             location == 'Global')[,c(7,8)]
CKD_golbal_Female9 <- ts(CKD_golbal_Female9$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female9)
fit<-auto.arima(CKD_golbal_Female9)
fit
i <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values60 <- i[["mean"]]
mean_values60<- data.frame(
  time = time(mean_values60),  # 提取时间索引
  mean = as.numeric(mean_values60)  # 提取均值
)
colnames(mean_values60)[2] <- "60 to 64"
CKD_golbal_Female10 <- subset(CKD1,age =='65-69 years' & 
                              sex == 'Female' &
                              metric == 'Rate' &
                              measure == 'Incidence' &
                              location == 'Global')[,c(7,8)]
CKD_golbal_Female10 <- ts(CKD_golbal_Female10$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female10)
fit<-auto.arima(CKD_golbal_Female10)
fit
j <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values65 <- j[["mean"]]
mean_values65<- data.frame(
  time = time(mean_values65),  # 提取时间索引
  mean = as.numeric(mean_values65)  # 提取均值
)
colnames(mean_values65)[2] <- "65 to 69"
CKD_golbal_Female11 <- subset(CKD1,age =='70-74 years' & 
                              sex == 'Female' &
                              metric == 'Rate' &
                              measure == 'Incidence' &
                              location == 'Global')[,c(7,8)]
CKD_golbal_Female11 <- ts(CKD_golbal_Female11$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female11)
fit<-auto.arima(CKD_golbal_Female11)
fit
k <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values70 <- k[["mean"]]
mean_values70<- data.frame(
  time = time(mean_values70),  # 提取时间索引
  mean = as.numeric(mean_values70)  # 提取均值
)
colnames(mean_values70)[2] <- "70 to 74"
CKD_golbal_Female12 <- subset(CKD1,age =='75-79 years' & 
                              sex == 'Female' &
                              metric == 'Rate' &
                              measure == 'Incidence' &
                              location == 'Global')[,c(7,8)]
CKD_golbal_Female12 <- ts(CKD_golbal_Female12$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female12)
fit<-auto.arima(CKD_golbal_Female12)
fit
l <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values75 <- l[["mean"]]
mean_values75<- data.frame(
  time = time(mean_values75),  # 提取时间索引
  mean = as.numeric(mean_values75)  # 提取均值
)
colnames(mean_values75)[2] <- "75 to 79"
CKD_golbal_Female13 <- subset(CKD1,age =='80-84 years' & 
                              sex == 'Female' &
                              metric == 'Rate' &
                              measure == 'Incidence' &
                              location == 'Global')[,c(7,8)]
CKD_golbal_Female13 <- ts(CKD_golbal_Female13$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female13)
fit<-auto.arima(CKD_golbal_Female13)
fit
m <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values80 <- m[["mean"]]
mean_values80<- data.frame(
  time = time(mean_values80),  # 提取时间索引
  mean = as.numeric(mean_values80)  # 提取均值
)
colnames(mean_values80)[2] <- "80 to 84"
CKD_golbal_Female14 <- subset(CKD1,age =='85-89 years' & 
                              sex == 'Female' &
                              metric == 'Rate' &
                              measure == 'Incidence' &
                              location == 'Global')[,c(7,8)]
CKD_golbal_Female14 <- ts(CKD_golbal_Female14$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female14)
fit<-auto.arima(CKD_golbal_Female14)
fit
n <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values85 <- n[["mean"]]
mean_values85<- data.frame(
  time = time(mean_values85),  # 提取时间索引
  mean = as.numeric(mean_values85)  # 提取均值
)
colnames(mean_values85)[2] <- "85 to 89"
CKD_golbal_Female15 <- subset(CKD1,age =='90-94 years' & 
                              sex == 'Female' &
                              metric == 'Rate' &
                              measure == 'Incidence' &
                              location == 'Global')[,c(7,8)]
CKD_golbal_Female15 <- ts(CKD_golbal_Female15$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female15)
fit<-auto.arima(CKD_golbal_Female15)
fit
o <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values90 <- o[["mean"]]
mean_values90<- data.frame(
  time = time(mean_values90),  # 提取时间索引
  mean = as.numeric(mean_values90)  # 提取均值
)
colnames(mean_values90)[2] <- "90 to 94"
CKD_golbal_Female16 <- subset(CKD1,age =='95+ years' & 
                              sex == 'Female' &
                              metric == 'Rate' &
                              measure == 'Incidence' &
                              location == 'Global')[,c(7,8)]
CKD_golbal_Female16 <- ts(CKD_golbal_Female16$val, start = 1990, frequency = 1)
plot(CKD_golbal_Female16)
fit<-auto.arima(CKD_golbal_Female16)
fit
p <- forecast(fit,10) #预测3年plot(forecast(fit,3),xlab="Year",ylab="Annual Flow") 
plot(forecast(fit,10),xlab="Year",ylab="Annual Flow") #绘制预测图
mean_values95 <- p[["mean"]]
mean_values95<- data.frame(
  time = time(mean_values95),  # 提取时间索引
  mean = as.numeric(mean_values95)  # 提取均值
)
colnames(mean_values95)[2] <- "95 plus"
golbal_Female_list <- list(mean_values20, mean_values25, mean_values30, mean_values35, mean_values40, mean_values45, mean_values50, mean_values55, mean_values60, mean_values65, mean_values70, mean_values75, mean_values80, mean_values85, mean_values90, mean_values95)
golbal_Female_list <- Reduce(function(x, y) merge(x, y, by = "time"), golbal_Female_list)
rownames(golbal_Female_list) <- golbal_Female_list$time
golbal_Female_list <- golbal_Female_list[,-1]
write.csv(golbal_Female_list, file = 'C:/IgAN/GBD/27region/GBDAI/arima_rate/Global_Female_rate.csv', row.names = TRUE)
