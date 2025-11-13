setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\PD_180_data")
data=read.csv("random selection results_99times_interval_frequency_meanvalue_sdvalue.csv",header=T,fileEncoding = "GBK")

tiff(file="binomial regression_6cli_15soil_6he1.tiff", res=600, width=10000, height=6000)
layout(matrix(c(1,2,3,4,5,6), 2, 3, byrow=TRUE))

bar_color <- "#FAECBC"  
line_color <- "red"     
label_cex <- 1.8        
axis_cex <- 1.5         
title_cex <- 2          

data_0=read.csv("statistic results_prediction_0.csv",header=T,fileEncoding = "GBK")
par(mar=c(5.5,5,3,1))  

barplot(data$mean, col=bar_color, ylim=c(0,60), 
        xlab="", ylab="Frequency", xaxt="n", 
        cex.lab=label_cex, cex.axis=axis_cex)

lines((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_0$mean, col=line_color, lwd=2)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_0$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_0$mean+data_0$sd,
       lwd=2, angle=90, length=0.05, col=line_color)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_0$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_0$mean-data_0$sd,
       lwd=2, angle=90, length=0.05, col=line_color)

text((c(0:9)+0.75)*1.2, par("usr")[3], labels=data$X, srt=315, xpd=T, adj=c(0.05,1.2), cex=1.2)
text(x=1, y=55, "A", cex=2.5)
mtext("PD", side=1, line=4.2, cex=1.5)

data_soil=read.csv("statistic results_prediction_soil.csv",header=T,fileEncoding = "GBK")
par(mar=c(5.5,5,3,1))

barplot(data$mean, col=bar_color, ylim=c(0,60), 
        xlab="", ylab="", xaxt="n", 
        cex.lab=label_cex, cex.axis=axis_cex)

lines((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil$mean, col=line_color, lwd=2)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil$mean+data_soil$sd,
       lwd=2, angle=90, length=0.05, col=line_color)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil$mean-data_soil$sd,
       lwd=2, angle=90, length=0.05, col=line_color)

text((c(0:9)+0.75)*1.2, par("usr")[3], labels=data$X, srt=315, xpd=T, adj=c(0.05,1.2), cex=1.2)
text(x=1, y=55, "B", cex=2.5)
mtext("PD", side=1, line=4.2, cex=1.5)

data_cli=read.csv("statistic results_prediction_cli.csv",header=T,fileEncoding = "GBK")
par(mar=c(5.5,5,3,1))

barplot(data$mean, col=bar_color, ylim=c(0,60), 
        xlab="", ylab="", xaxt="n", 
        cex.lab=label_cex, cex.axis=axis_cex)

lines((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_cli$mean, col=line_color, lwd=2)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_cli$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_cli$mean+data_cli$sd,
       lwd=2, angle=90, length=0.05, col=line_color)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_cli$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_cli$mean-data_cli$sd,
       lwd=2, angle=90, length=0.05, col=line_color)

text((c(0:9)+0.75)*1.2, par("usr")[3], labels=data$X, srt=315, xpd=T, adj=c(0.05,1.2), cex=1.2)
text(x=1, y=55, "C", cex=2.5)
mtext("PD", side=1, line=4.2, cex=1.5)

data_soil_cli=read.csv("statistic results_prediction_soil_cli.csv",header=T,fileEncoding = "GBK")
par(mar=c(5.5,5,3,1))

barplot(data$mean, col=bar_color, ylim=c(0,60), 
        xlab="", ylab="Frequency", xaxt="n", 
        cex.lab=label_cex, cex.axis=axis_cex)

lines((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil_cli$mean, col=line_color, lwd=2)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil_cli$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil_cli$mean+data_soil_cli$sd,
       lwd=2, angle=90, length=0.05, col=line_color)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil_cli$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soil_cli$mean-data_soil_cli$sd,
       lwd=2, angle=90, length=0.05, col=line_color)

text((c(0:9)+0.75)*1.2, par("usr")[3], labels=data$X, srt=315, xpd=T, adj=c(0.05,1.2), cex=1.2)
text(x=1, y=55, "D", cex=2.5)
mtext("PD", side=1, line=4.2, cex=1.5)

data_soilcli=read.csv("statistic results_prediction_soilcli.csv",header=T,fileEncoding = "GBK")
par(mar=c(5.5,5,3,1))

barplot(data$mean, col=bar_color, ylim=c(0,60), 
        xlab="", ylab="", xaxt="n", 
        cex.lab=label_cex, cex.axis=axis_cex)

lines((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soilcli$mean, col=line_color, lwd=2)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soilcli$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soilcli$mean+data_soilcli$sd,
       lwd=2, angle=90, length=0.05, col=line_color)
arrows((1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soilcli$mean,
       (1:(length(seq(0,20,by=2))-1)-0.45)*1.2, data_soilcli$mean-data_soilcli$sd,
       lwd=2, angle=90, length=0.05, col=line_color)

text((c(0:9)+0.75)*1.2, par("usr")[3], labels=data$X, srt=315, xpd=T, adj=c(0.05,1.2), cex=1.2)
text(x=1, y=55, "E", cex=2.5)
mtext("PD", side=1, line=4.2, cex=1.5)

par(mar=c(1,1,1,1))  
plot(0,0, type="n", xaxt="n", yaxt="n", xlab="", ylab="", bty="n", xlim=c(0,20), ylim=c(0,60))
arrows(6.7,50,9.7,50, lwd=2, angle=0, length=0.05, col=line_color)
text(x=12, y=50, "Predicted species PD", cex=label_cex)
polygon(c(6.7,6.7,9.7,9.7), c(43,48,48,43), col=bar_color)
text(x=12, y=45, "Observation species PD", cex=label_cex)

text(x=7.5, y=35, "A: Basic model", cex=2, adj=0)
text(x=7.5, y=30, "B: Soil model", cex=2, adj=0)
text(x=7.5, y=25, "C: climate model", cex=2, adj=0)
text(x=7.5, y=20, "D: Soil and Climate", cex=2, adj=0)
text(x=7.5, y=15, "E: Interactive model", cex=2, adj=0)

dev.off()

