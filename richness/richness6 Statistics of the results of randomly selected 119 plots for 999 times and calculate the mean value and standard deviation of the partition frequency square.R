setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
data=read.csv("180plots_scaled_select_data_variables_habitat_forest_type_character_new.csv",header=T,fileEncoding = "UTF-8")
direct=dir("prediction_soilcli",full.names=T)

datanew=data.frame(plot=c(1:180))
for(i in 1:length(direct)){
	dat=read.csv(direct[i],header=T,fileEncoding = "GBK")
	num=dat[,1]
	for(j in 1:length(num)){
		sub=data[which(data$X==num[j]),]
		n=sub$X
		richness=sub$richness
		datanew[n,i+1]=richness
	}
}
write.csv(datanew,file="random selection results_99times.csv",fileEncoding = "GBK")

datanewnew=data.frame()
for(k in 2:ncol(datanew)){
	re=data.frame(table(cut(datanew[,k],breaks=seq(0,60,by=6))))
	fre=re$Freq
	datanewnew=rbind(datanewnew,fre)
	colnames(datanewnew)=re[,1]
}
write.csv(datanewnew,file="random selection results_999times_interval_frequency.csv",fileEncoding = "GBK")

result=data.frame()
for(j in 1:ncol(datanewnew)){
	meanvalue=mean(datanewnew[,j])
	sdvalue=sd(datanewnew[,j])
	result[j,1]=meanvalue
	result[j,2]=sdvalue
}
rownames(result)=re[,1]
colnames(result)=c("mean","sd")

write.csv(result,file="random selection results_999times_interval_frequency_meanvalue_sdvalue.csv",fileEncoding = "GBK")
#

