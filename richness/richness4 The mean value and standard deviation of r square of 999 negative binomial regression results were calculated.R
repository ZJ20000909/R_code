setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
direct_0=dir("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data\\rs_0",full.names=T)
direct_cli=dir("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data\\rs_cli",full.names=T)
direct_soil=dir("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data\\rs_soil",full.names=T)
direct_soil_cli=dir("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data\\rs_soil_cli",full.names=T)
direct_soilcli=dir("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data\\rs_soilcli",full.names=T)


datanew=data.frame()
for(i in 1:length(direct_0)){
	data_0=read.csv(direct_0[i],header=T,fileEncoding="GBK")
	rs_0=data_0[1,2]
	data_cli=read.csv(direct_cli[i],header=T,fileEncoding="GBK")
	rs_cli=data_cli[1,2]
	data_soil=read.csv(direct_soil[i],header=T,fileEncoding="GBK")
	rs_soil=data_soil[1,2]
	data_soil_cli=read.csv(direct_soil_cli[i],header=T,fileEncoding="GBK")
	rs_soil_cli=data_soil_cli[1,2]
	data_soilcli=read.csv(direct_soilcli[i],header=T,fileEncoding="GBK")
	rs_soilcli=data_soilcli[1,2]

	datanew[i,1]=rs_0
	datanew[i,2]=rs_cli
	datanew[i,3]=rs_soil
	datanew[i,4]=rs_soil_cli
	datanew[i,5]=rs_soilcli
}
colnames(datanew)=c("rs_0","rs_cli","rs_soil","rs_soil_cli","rs_soilcli")


result=data.frame()
meanvalue_0=mean(datanew$rs_0)
sdvalue_0=sd(datanew$rs_0)

meanvalue_cli=mean(datanew$rs_cli)
sdvalue_cli=sd(datanew$rs_cli)

meanvalue_soil=mean(datanew$rs_soil)
sdvalue_soil=sd(datanew$rs_soil)

meanvalue_soil_cli=mean(datanew$rs_soil_cli)
sdvalue_soil_cli=sd(datanew$rs_soil_cli)

meanvalue_soilcli=mean(datanew$rs_soilcli)
sdvalue_soilcli=sd(datanew$rs_soilcli)

result[1,1]=meanvalue_0
result[1,2]=sdvalue_0
result[1,3]=meanvalue_cli
result[1,4]=sdvalue_cli
result[1,5]=meanvalue_soil
result[1,6]=sdvalue_soil
result[1,7]=meanvalue_soil_cli
result[1,8]=sdvalue_soil_cli
result[1,9]=meanvalue_soilcli
result[1,10]=sdvalue_soilcli
colnames(result)=c("meanvalue_0",        "sdvalue_0",
			 "meanvalue_cli",      "sdvalue_cli",
			 "meanvalue_soil",     "sdvalue_soil",
			 "meanvalue_soil_cli", "sdvalue_soil_cli",
			 "meanvalue_soilcli",  "sdvalue_soilcli")

write.csv(result,file="statistic results_rs_all.csv",fileEncoding="GBK")

