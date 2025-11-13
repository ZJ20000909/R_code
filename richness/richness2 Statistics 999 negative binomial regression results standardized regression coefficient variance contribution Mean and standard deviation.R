setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
data=read.csv("180plots_scaled_select_data_variables_habitat_forest_type_character_new.csv",header=T,fileEncoding = "UTF-8")

fun_contri_0=function(datanew){
	library(MASS)
	nb_0=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type,data=datanew)
	c_0=nb_0$coefficients
	co_0=c_0[c(2:length(c_0))]
	every_0=abs(co_0)
	total_0=sum(every_0)
	contri_0=data.frame(every_0/total_0*100)
	return(contri_0)
}
sw_0=fun_contri_0(data)
write.csv(sw_0,file="statistic contribution_0.csv",fileEncoding = "GBK")

sw_0=read.csv("statistic contribution_0.csv",header=T,fileEncoding = "GBK")
sw_0[,2]="NA"

direct_0=dir("coefficients_0",full.names=T)

for(i in 1:length(direct_0)){
	dat=read.csv(direct_0[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_0[which(sw_0$X==rowname),i+1]=dat[j,2]
	}
}

for(k in 1:nrow(sw_0)){
	meanvalue=mean(as.numeric(sw_0[k,-1]),na.rm=T)
	sdvalue=sd(as.numeric(sw_0[k,-1]),na.rm=T)
	sw_0[k,101]=meanvalue
	sw_0[k,102]=sdvalue
}
colnames(sw_0)[101:102]=c("meanvalue","sdvalue")
write.csv(sw_0,file="statistic contribution_0.csv",fileEncoding = "GBK")

fun_contri_cli=function(datanew){
	library(MASS)
	nb_cli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
	                Bio2+Bio3+Bio12+Bio19+PET,data=datanew)
	c_cli=nb_cli$coefficients
	co_cli=c_cli[c(2:length(c_cli))]
	every_cli=abs(co_cli)
	total_cli=sum(every_cli)
	contri_cli=every_cli/total_cli*100
	return(contri_cli)
}
sw_cli=fun_contri_cli(data)
write.csv(sw_cli,file="statistic contribution_cli.csv",fileEncoding = "GBK")

sw_cli=read.csv("statistic contribution_cli.csv",header=T,fileEncoding = "GBK")
sw_cli[,2]="NA"

direct_cli=dir("contribution_cli",full.names=T)

for(i in 1:length(direct_cli)){
	dat=read.csv(direct_cli[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_cli[which(sw_cli$X==rowname),i+1]=dat[j,2]
	}
}

for(k in 1:nrow(sw_cli)){
	meanvalue=mean(as.numeric(sw_cli[k,-1]),na.rm=T)
	sdvalue=sd(as.numeric(sw_cli[k,-1]),na.rm=T)
	sw_cli[k,101]=meanvalue
	sw_cli[k,102]=sdvalue
}
colnames(sw_cli)[101:102]=c("meanvalue","sdvalue")
write.csv(sw_cli,file="statistic contribution_cli.csv",fileEncoding = "GBK")

fun_contri_soil=function(datanew){
	library(MASS)
	nb_soil=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
	                 ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh,data=datanew)
	c_soil=nb_soil$coefficients
	co_soil=c_soil[c(2:length(c_soil))]
	every_soil=abs(co_soil)
	total_soil=sum(every_soil)
	contri_soil=every_soil/total_soil*100
	return(contri_soil)
}
sw_soil=fun_contri_soil(data)
write.csv(sw_soil,file="statistic contribution_soil.csv",fileEncoding = "GBK")

sw_soil=read.csv("statistic contribution_soil.csv",header=T,fileEncoding = "GBK")
sw_soil[,2]="NA"

direct_soil=dir("contribution_soil",full.names=T)

for(i in 1:length(direct_soil)){
	dat=read.csv(direct_soil[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_soil[which(sw_soil$X==rowname),i+1]=dat[j,2]
	}
}

for(k in 1:nrow(sw_soil)){
	meanvalue=mean(as.numeric(sw_soil[k,-1]),na.rm=T)
	sdvalue=sd(as.numeric(sw_soil[k,-1]),na.rm=T)
	sw_soil[k,101]=meanvalue
	sw_soil[k,102]=sdvalue
}
colnames(sw_soil)[101:102]=c("meanvalue","sdvalue")
write.csv(sw_soil,file="statistic contribution_soil.csv",fileEncoding = "GBK")

fun_contri_soil_cli=function(datanew){
	library(MASS)
	nb_soil_cli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
	                     ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh+
	                     Bio2+Bio3+Bio12+Bio19+PET,data=datanew)
	c_soil_cli=nb_soil_cli$coefficients
	co_soil_cli=c_soil_cli[c(2:length(c_soil_cli))]
	every_soil_cli=abs(co_soil_cli)
	total_soil_cli=sum(every_soil_cli)
	contri_soil_cli=every_soil_cli/total_soil_cli*100
	return(contri_soil_cli)
}
sw_soil_cli=fun_contri_soil_cli(data)
write.csv(sw_soil_cli,file="statistic contribution_soil_cli.csv",fileEncoding = "GBK")

sw_soil_cli=read.csv("statistic contribution_soil_cli.csv",header=T,fileEncoding = "GBK")
sw_soil_cli[,2]="NA"

direct_soil_cli=dir("contribution_soil_cli",full.names=T)

for(i in 1:length(direct_soil_cli)){
	dat=read.csv(direct_soil_cli[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_soil_cli[which(sw_soil_cli$X==rowname),i+1]=dat[j,2]
	}
}

for(k in 1:nrow(sw_soil_cli)){
	meanvalue=mean(as.numeric(sw_soil_cli[k,-1]),na.rm=T)
	sdvalue=sd(as.numeric(sw_soil_cli[k,-1]),na.rm=T)
	sw_soil_cli[k,101]=meanvalue
	sw_soil_cli[k,102]=sdvalue
}
colnames(sw_soil_cli)[101:102]=c("meanvalue","sdvalue")
write.csv(sw_soil_cli,file="statistic contribution_soil_cli.csv",fileEncoding = "GBK")

fun_contri_soilcli=function(datanew){
	library(MASS)
	nb_soilcli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
	                    (ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh)*
	                    (Bio2+Bio3+Bio12+Bio19+PET),data=datanew)
	c_soilcli=nb_soilcli$coefficients
	co_soilcli=c_soilcli[c(2:length(c_soilcli))]
	every_soilcli=abs(co_soilcli)
	total_soilcli=sum(every_soilcli)
	contri_soilcli=every_soilcli/total_soilcli*100
	return(contri_soilcli)
}
sw_soilcli=fun_contri_soilcli(data)
write.csv(sw_soilcli,file="statistic contribution_soilcli.csv",fileEncoding = "GBK")

sw_soilcli=read.csv("statistic contribution_soilcli.csv",header=T,fileEncoding = "GBK")
sw_soilcli[,2]="NA"

direct_soilcli=dir("contribution_soilcli",full.names=T)

for(i in 1:length(direct_soilcli)){
	dat=read.csv(direct_soilcli[i],header=T,fileEncoding = "GBK")
	for(j in 1:nrow(dat)){
		rowname=dat[j,]$X
		sw_soilcli[which(sw_soilcli$X==rowname),i+1]=dat[j,2]
	}
}

for(k in 1:nrow(sw_soilcli)){
	meanvalue=mean(as.numeric(sw_soilcli[k,-1]),na.rm=T)
	sdvalue=sd(as.numeric(sw_soilcli[k,-1]),na.rm=T)
	sw_soilcli[k,101]=meanvalue
	sw_soilcli[k,102]=sdvalue
}
colnames(sw_soilcli)[101:102]=c("meanvalue","sdvalue")
write.csv(sw_soilcli,file="statistic contribution_soilcli.csv",fileEncoding = "GBK")
