setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
coef_est=read.csv("statistic coefficients_soilcli_estimate.csv",header=T,fileEncoding = "GBK")

for(i in 2:nrow(coef_est)){
	sub=as.numeric(coef_est[i,3:101])
	est_num=length(na.omit(sub))
	coef_est[i,104]=est_num
}
colnames(coef_est)[104]=c("num_effective_value")
coef_est[1,]$num_effective_value=0
write.csv(coef_est,"statistic coefficients_soilcli_estimate_new_for figure.csv",fileEncoding = "GBK")

