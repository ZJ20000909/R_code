setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
direct=dir("prediction_0",full.names=T)


all_values <- unlist(lapply(direct, function(file) {
  data <- read.csv(file, header=T, fileEncoding="GBK")
  data[,2]  
}))
range(all_values)  

datanew=data.frame()
for(i in 1:length(direct)){
	data=read.csv(direct[i],header=T,fileEncoding = "GBK")
	pre=data[,2]

	prediction=data.frame(table(cut(pre,breaks=seq(0,60,by=6))))
	fre=prediction$Freq
	datanew=rbind(datanew,fre)
	colnames(datanew)=prediction[,1]
}


result=data.frame()
for(j in 1:ncol(datanew)){
	meanvalue=mean(datanew[,j])
	sdvalue=sd(datanew[,j])
	result[j,1]=meanvalue
	result[j,2]=sdvalue
}
rownames(result)=prediction[,1]
colnames(result)=c("mean","sd")

write.csv(result,file="statistic results_prediction_0.csv",fileEncoding = "GBK")

statistics=data.frame(plot=c(1:180))
for(k in 1:length(direct)){
	data=read.csv(direct[k],header=T,fileEncoding = "GBK")
	for(h in 1:nrow(data)){
		num=data[h,]$X
		statistics[num,k+1]=data[h,2]
	}
}

for(g in 1:nrow(statistics)){
	meanvalue=mean(as.numeric(statistics[g,-1]),na.rm=T)
	sdvalue=sd(as.numeric(statistics[g,-1]),na.rm=T)
	statistics[g,101]=meanvalue
	statistics[g,102]=sdvalue
}
colnames(statistics)[101:102]=c("meanvalue","sdvalue")

write.csv(statistics,file="statistic 180 points_prediction_0.csv",fileEncoding = "GBK")

