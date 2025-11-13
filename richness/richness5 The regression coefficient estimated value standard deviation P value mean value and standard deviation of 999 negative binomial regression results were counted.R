setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
data=read.csv("180plots_scaled_select_data_variables_habitat_forest_type_character_new.csv",header=T,fileEncoding = "UTF-8")

fun_contri_0=function(data){
	library(MASS)
	nb_0=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type,data=data)
	coef_0=data.frame(summary(nb_0)$coefficients)
	return(coef_0)
}
sw_0=fun_contri_0(data)
write.csv(sw_0,file="statistics coefficients_0.csv",fileEncoding = "GBK")

sw_0=read.csv("statistics coefficients_0.csv",header=T,fileEncoding = "GBK")
sw_0[,2:5]="NA"
sw_0_estimate=sw_0[,c(1,2)]
sw_0_stderror=sw_0[,c(1,3)]
sw_0_pvalue=sw_0[,c(1,5)]
direct_0=dir("coefficients_0",full.names=T)

for(i in 1:length(direct_0)){
	dat=read.csv(direct_0[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_0_estimate[which(sw_0_estimate$X==rowname),i+1]=dat[j,]$Estimate
		sw_0_stderror[which(sw_0_stderror$X==rowname),i+1]=dat[j,]$Std..Error
		sw_0_pvalue[which(sw_0_pvalue$X==rowname),i+1]=dat[j,]$Pr...z..
	}
}

for(k in 1:nrow(sw_0)){
	meanvalue_estimate=mean(as.numeric(sw_0_estimate[k,-1]),na.rm=T)
	meanvalue_stderror=mean(as.numeric(sw_0_stderror[k,-1]),na.rm=T)
	meanvalue_pvalue=mean(as.numeric(sw_0_pvalue[k,-1]),na.rm=T)
	sdvalue_estimate=sd(as.numeric(sw_0_estimate[k,-1]),na.rm=T)
	sdvalue_stderror=sd(as.numeric(sw_0_stderror[k,-1]),na.rm=T)
	sdvalue_pvalue=sd(as.numeric(sw_0_pvalue[k,-1]),na.rm=T)
	sw_0_estimate[k,101]=meanvalue_estimate
	sw_0_stderror[k,101]=meanvalue_stderror
	sw_0_pvalue[k,101]=meanvalue_pvalue
	sw_0_estimate[k,102]=sdvalue_estimate
	sw_0_stderror[k,102]=sdvalue_stderror
	sw_0_pvalue[k,102]=sdvalue_pvalue
}
colnames(sw_0_estimate)[101:102]=c("meanvalue_estimate","sdvalue_estimate")
colnames(sw_0_stderror)[101:102]=c("meanvalue_stderror","sdvalue_stderror")
colnames(sw_0_pvalue)[101:102]=c("meanvalue_pvalue","sdvalue_pvalue")

write.csv(sw_0_estimate,file="statistic coefficients_0_estimate.csv",fileEncoding = "GBK")
write.csv(sw_0_stderror,file="statistic coefficients_0_stderror.csv",fileEncoding = "GBK")
write.csv(sw_0_pvalue,file="statistic coefficients_0_pvalue.csv",fileEncoding = "GBK")

fun_contri_cli=function(data){
	library(MASS)
	nb_cli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
	                Bio2+Bio3+Bio12+Bio19+PET,data=data)
	coef_cli=data.frame(summary(nb_cli)$coefficients)
	return(coef_cli)
}
sw_cli=fun_contri_cli(data)
write.csv(sw_cli,file="statistics coefficients_cli.csv",fileEncoding = "GBK")

sw_cli=read.csv("statistics coefficients_cli.csv",header=T,fileEncoding = "GBK")
sw_cli[,2:5]="NA"
sw_cli_estimate=sw_cli[,c(1,2)]
sw_cli_stderror=sw_cli[,c(1,3)]
sw_cli_pvalue=sw_cli[,c(1,5)]
direct_cli=dir("coefficients_cli",full.names=T)

for(i in 1:length(direct_cli)){
	dat=read.csv(direct_cli[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_cli_estimate[which(sw_cli_estimate$X==rowname),i+1]=dat[j,]$Estimate
		sw_cli_stderror[which(sw_cli_stderror$X==rowname),i+1]=dat[j,]$Std..Error
		sw_cli_pvalue[which(sw_cli_pvalue$X==rowname),i+1]=dat[j,]$Pr...z..
	}
}

for(k in 1:nrow(sw_cli)){
	meanvalue_estimate=mean(as.numeric(sw_cli_estimate[k,-1]),na.rm=T)
	meanvalue_stderror=mean(as.numeric(sw_cli_stderror[k,-1]),na.rm=T)
	meanvalue_pvalue=mean(as.numeric(sw_cli_pvalue[k,-1]),na.rm=T)
	sdvalue_estimate=sd(as.numeric(sw_cli_estimate[k,-1]),na.rm=T)
	sdvalue_stderror=sd(as.numeric(sw_cli_stderror[k,-1]),na.rm=T)
	sdvalue_pvalue=sd(as.numeric(sw_cli_pvalue[k,-1]),na.rm=T)
	sw_cli_estimate[k,101]=meanvalue_estimate
	sw_cli_stderror[k,101]=meanvalue_stderror
	sw_cli_pvalue[k,101]=meanvalue_pvalue
	sw_cli_estimate[k,102]=sdvalue_estimate
	sw_cli_stderror[k,102]=sdvalue_stderror
	sw_cli_pvalue[k,102]=sdvalue_pvalue
}
colnames(sw_cli_estimate)[101:102]=c("meanvalue_estimate","sdvalue_estimate")
colnames(sw_cli_stderror)[101:102]=c("meanvalue_stderror","sdvalue_stderror")
colnames(sw_cli_pvalue)[101:102]=c("meanvalue_pvalue","sdvalue_pvalue")

write.csv(sw_cli_estimate,file="statistic coefficients_cli_estimate.csv",fileEncoding = "GBK")
write.csv(sw_cli_stderror,file="statistic coefficients_cli_stderror.csv",fileEncoding = "GBK")
write.csv(sw_cli_pvalue,file="statistic coefficients_cli_pvalue.csv",fileEncoding = "GBK")

fun_contri_soil=function(data){
	library(MASS)
	nb_soil=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
	                 ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh,data=data)
	coef_soil=data.frame(summary(nb_soil)$coefficients)
	return(coef_soil)
}
sw_soil=fun_contri_soil(data)
write.csv(sw_soil,file="statistics coefficients_soil.csv",fileEncoding = "GBK")

sw_soil=read.csv("statistics coefficients_soil.csv",header=T,fileEncoding = "GBK")
sw_soil[,2:5]="NA"
sw_soil_estimate=sw_soil[,c(1,2)]
sw_soil_stderror=sw_soil[,c(1,3)]
sw_soil_pvalue=sw_soil[,c(1,5)]
direct_soil=dir("coefficients_soil",full.names=T)

for(i in 1:length(direct_soil)){
	dat=read.csv(direct_soil[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_soil_estimate[which(sw_soil_estimate$X==rowname),i+1]=dat[j,]$Estimate
		sw_soil_stderror[which(sw_soil_stderror$X==rowname),i+1]=dat[j,]$Std..Error
		sw_soil_pvalue[which(sw_soil_pvalue$X==rowname),i+1]=dat[j,]$Pr...z..
	}
}

for(k in 1:nrow(sw_soil)){
	meanvalue_estimate=mean(as.numeric(sw_soil_estimate[k,-1]),na.rm=T)
	meanvalue_stderror=mean(as.numeric(sw_soil_stderror[k,-1]),na.rm=T)
	meanvalue_pvalue=mean(as.numeric(sw_soil_pvalue[k,-1]),na.rm=T)
	sdvalue_estimate=sd(as.numeric(sw_soil_estimate[k,-1]),na.rm=T)
	sdvalue_stderror=sd(as.numeric(sw_soil_stderror[k,-1]),na.rm=T)
	sdvalue_pvalue=sd(as.numeric(sw_soil_pvalue[k,-1]),na.rm=T)
	sw_soil_estimate[k,101]=meanvalue_estimate
	sw_soil_stderror[k,101]=meanvalue_stderror
	sw_soil_pvalue[k,101]=meanvalue_pvalue
	sw_soil_estimate[k,102]=sdvalue_estimate
	sw_soil_stderror[k,102]=sdvalue_stderror
	sw_soil_pvalue[k,102]=sdvalue_pvalue
}
colnames(sw_soil_estimate)[101:102]=c("meanvalue_estimate","sdvalue_estimate")
colnames(sw_soil_stderror)[101:102]=c("meanvalue_stderror","sdvalue_stderror")
colnames(sw_soil_pvalue)[101:102]=c("meanvalue_pvalue","sdvalue_pvalue")

write.csv(sw_soil_estimate,file="statistic coefficients_soil_estimate.csv",fileEncoding = "GBK")
write.csv(sw_soil_stderror,file="statistic coefficients_soil_stderror.csv",fileEncoding = "GBK")
write.csv(sw_soil_pvalue,file="statistic coefficients_soil_pvalue.csv",fileEncoding = "GBK")

fun_contri_soil_cli=function(data){
	library(MASS)
	nb_soil_cli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
	                     ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh+
	                     Bio2+Bio3+Bio12+Bio19+PET,data=data)
	coef_soil_cli=data.frame(summary(nb_soil_cli)$coefficients)
	return(coef_soil_cli)
}
sw_soil_cli=fun_contri_soil_cli(data)
write.csv(sw_soil_cli,file="statistics coefficients_soil_cli.csv",fileEncoding = "GBK")

sw_soil_cli=read.csv("statistics coefficients_soil_cli.csv",header=T,fileEncoding = "GBK")
sw_soil_cli[,2:5]="NA"
sw_soil_cli_estimate=sw_soil_cli[,c(1,2)]
sw_soil_cli_stderror=sw_soil_cli[,c(1,3)]
sw_soil_cli_pvalue=sw_soil_cli[,c(1,5)]
direct_soil_cli=dir("coefficients_soil_cli",full.names=T)

for(i in 1:length(direct_soil_cli)){
	dat=read.csv(direct_soil_cli[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_soil_cli_estimate[which(sw_soil_cli_estimate$X==rowname),i+1]=dat[j,]$Estimate
		sw_soil_cli_stderror[which(sw_soil_cli_stderror$X==rowname),i+1]=dat[j,]$Std..Error
		sw_soil_cli_pvalue[which(sw_soil_cli_pvalue$X==rowname),i+1]=dat[j,]$Pr...z..
	}
}

for(k in 1:nrow(sw_soil_cli)){
	meanvalue_estimate=mean(as.numeric(sw_soil_cli_estimate[k,-1]),na.rm=T)
	meanvalue_stderror=mean(as.numeric(sw_soil_cli_stderror[k,-1]),na.rm=T)
	meanvalue_pvalue=mean(as.numeric(sw_soil_cli_pvalue[k,-1]),na.rm=T)
	sdvalue_estimate=sd(as.numeric(sw_soil_cli_estimate[k,-1]),na.rm=T)
	sdvalue_stderror=sd(as.numeric(sw_soil_cli_stderror[k,-1]),na.rm=T)
	sdvalue_pvalue=sd(as.numeric(sw_soil_cli_pvalue[k,-1]),na.rm=T)
	sw_soil_cli_estimate[k,101]=meanvalue_estimate
	sw_soil_cli_stderror[k,101]=meanvalue_stderror
	sw_soil_cli_pvalue[k,101]=meanvalue_pvalue
	sw_soil_cli_estimate[k,102]=sdvalue_estimate
	sw_soil_cli_stderror[k,102]=sdvalue_stderror
	sw_soil_cli_pvalue[k,102]=sdvalue_pvalue
}
colnames(sw_soil_cli_estimate)[101:102]=c("meanvalue_estimate","sdvalue_estimate")
colnames(sw_soil_cli_stderror)[101:102]=c("meanvalue_stderror","sdvalue_stderror")
colnames(sw_soil_cli_pvalue)[101:102]=c("meanvalue_pvalue","sdvalue_pvalue")

write.csv(sw_soil_cli_estimate,file="statistic coefficients_soil_cli_estimate.csv",fileEncoding = "GBK")
write.csv(sw_soil_cli_stderror,file="statistic coefficients_soil_cli_stderror.csv",fileEncoding = "GBK")
write.csv(sw_soil_cli_pvalue,file="statistic coefficients_soil_cli_pvalue.csv",fileEncoding = "GBK")

fun_contri_soilcli=function(datan){
	library(MASS)
	nb_soilcli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
	                    (ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh)*
	                    (Bio2+Bio3+Bio12+Bio19+PET),data=data)
	coef_soilcli=data.frame(summary(nb_soilcli)$coefficients)
	return(coef_soilcli)
}
sw_soilcli=fun_contri_soilcli(data)
write.csv(sw_soilcli,file="statistics coefficients_soilcli.csv",fileEncoding = "GBK")

sw_soilcli=read.csv("statistics coefficients_soilcli.csv",header=T,fileEncoding = "GBK")
sw_soilcli[,2:5]="NA"
sw_soilcli_estimate=sw_soilcli[,c(1,2)]
sw_soilcli_stderror=sw_soilcli[,c(1,3)]
sw_soilcli_pvalue=sw_soilcli[,c(1,5)]
direct_soilcli=dir("coefficients_soilcli",full.names=T)

for(i in 1:length(direct_soilcli)){
	dat=read.csv(direct_soilcli[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_soilcli_estimate[which(sw_soilcli_estimate$X==rowname),i+1]=dat[j,]$Estimate
		sw_soilcli_stderror[which(sw_soilcli_stderror$X==rowname),i+1]=dat[j,]$Std..Error
		sw_soilcli_pvalue[which(sw_soilcli_pvalue$X==rowname),i+1]=dat[j,]$Pr...z..
	}
}

for(k in 1:nrow(sw_soilcli)){
	meanvalue_estimate=mean(as.numeric(sw_soilcli_estimate[k,-1]),na.rm=T)
	meanvalue_stderror=mean(as.numeric(sw_soilcli_stderror[k,-1]),na.rm=T)
	meanvalue_pvalue=mean(as.numeric(sw_soilcli_pvalue[k,-1]),na.rm=T)
	sdvalue_estimate=sd(as.numeric(sw_soilcli_estimate[k,-1]),na.rm=T)
	sdvalue_stderror=sd(as.numeric(sw_soilcli_stderror[k,-1]),na.rm=T)
	sdvalue_pvalue=sd(as.numeric(sw_soilcli_pvalue[k,-1]),na.rm=T)
	sw_soilcli_estimate[k,101]=meanvalue_estimate
	sw_soilcli_stderror[k,101]=meanvalue_stderror
	sw_soilcli_pvalue[k,101]=meanvalue_pvalue
	sw_soilcli_estimate[k,102]=sdvalue_estimate
	sw_soilcli_stderror[k,102]=sdvalue_stderror
	sw_soilcli_pvalue[k,102]=sdvalue_pvalue
}
colnames(sw_soilcli_estimate)[101:102]=c("meanvalue_estimate","sdvalue_estimate")
colnames(sw_soilcli_stderror)[101:102]=c("meanvalue_stderror","sdvalue_stderror")
colnames(sw_soilcli_pvalue)[101:102]=c("meanvalue_pvalue","sdvalue_pvalue")

write.csv(sw_soilcli_estimate,file="statistic coefficients_soilcli_estimate.csv",fileEncoding = "GBK")
write.csv(sw_soilcli_stderror,file="statistic coefficients_soilcli_stderror.csv",fileEncoding = "GBK")
write.csv(sw_soilcli_pvalue,file="statistic coefficients_soilcli_pvalue.csv",fileEncoding = "GBK")
