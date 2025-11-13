setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
origin=read.csv("180plots_scaled_select_data_variables_habitat_forest_type_character_new.csv",header=T,fileEncoding = "UTF-8")

CBMF=origin[which(origin$forest_type=="CBMF"),]
DBF=origin[which(origin$forest_type=="DBF"),]
DEBMF=origin[which(origin$forest_type=="DEBMF"),]
EBF=origin[which(origin$forest_type=="EBF"),]
ECF=origin[which(origin$forest_type=="ECF"),]

tiff(file="binomial regression_statistic 180 points_prediction_6he1__1.tiff", res=600, width=12000, height=8000)
layout(matrix(c(1,2,3,4,5,6), 2, 3, byrow=TRUE)) 

base_size <- 1      
sd_scale <- 1       

forest_colors <- c(
  "CBMF" = "#984EA3",  
  "DBF" = "#377EB8",   
  "DEBMF" = "#4DAF4A", 
  "EBF" = "#E41A1C",   
  "ECF" = "#FF7F00"    
)

draw_points <- function(pd, pred, color) {
  for(s in 1:nrow(pd)) {
    points(pd$richness[s], pred$meanvalue[s], col=color, pch=1, 
           cex=base_size + pred$sdvalue[s] * sd_scale)
  }
}

pre_0=read.csv("statistic 180 points_prediction_0.csv",header=T,fileEncoding = "GBK")
CBMF_pre_0=pre_0[c(CBMF$X),]
DBF_pre_0=pre_0[c(DBF$X),]
DEBMF_pre_0=pre_0[c(DEBMF$X),]
EBF_pre_0=pre_0[c(EBF$X),]
ECF_pre_0=pre_0[c(ECF$X),]
par(mar=c(10,10,2,2)) 
plot(0,0,col="white",pch=1,cex=1.5,xlim=c(0,60),ylim=c(0,60),
     xlab="Observation species PD",ylab="Predicted species PD",cex.lab=2.5,cex.axis=1.8, cex.main=2)
box(lwd=3) 

draw_points(EBF, EBF_pre_0, forest_colors["EBF"])
draw_points(DEBMF, DEBMF_pre_0, forest_colors["DEBMF"])
draw_points(DBF, DBF_pre_0, forest_colors["DBF"])
draw_points(CBMF, CBMF_pre_0, forest_colors["CBMF"])
draw_points(ECF, ECF_pre_0, forest_colors["ECF"])

lines(0:60,0:60,lwd=3,lty="dashed")
text(18,50, expression(paste(R^2," = ",0.3645)), cex=2.5)
text(50,10, "A", cex=3)

pre_soil=read.csv("statistic 180 points_prediction_soil.csv",header=T,fileEncoding = "GBK")
CBMF_pre_soil=pre_soil[c(CBMF$X),]
DBF_pre_soil=pre_soil[c(DBF$X),]
DEBMF_pre_soil=pre_soil[c(DEBMF$X),]
EBF_pre_soil=pre_soil[c(EBF$X),]
ECF_pre_soil=pre_soil[c(ECF$X),]

par(mar=c(10,10,2,2))
plot(0,0,col="white",pch=1,cex=1.5,xlim=c(0,60),ylim=c(0,60),
     xlab="Observation species PD",ylab="Predicted species PD",cex.lab=2.5,cex.axis=1.8, cex.main=2)
box(lwd=3) 

draw_points(EBF, EBF_pre_soil, forest_colors["EBF"])
draw_points(DEBMF, DEBMF_pre_soil, forest_colors["DEBMF"])
draw_points(DBF, DBF_pre_soil, forest_colors["DBF"])
draw_points(CBMF, CBMF_pre_soil, forest_colors["CBMF"])
draw_points(ECF, ECF_pre_soil, forest_colors["ECF"])

lines(0:60,0:60,lwd=3,lty="dashed")
text(18,50, expression(paste(R^2," = ",0.456)), cex=2.5)
text(50,10, "B", cex=3)

pre_cli=read.csv("statistic 180 points_prediction_cli.csv",header=T,fileEncoding = "GBK")
CBMF_pre_cli=pre_cli[c(CBMF$X),]
DBF_pre_cli=pre_cli[c(DBF$X),]
DEBMF_pre_cli=pre_cli[c(DEBMF$X),]
EBF_pre_cli=pre_cli[c(EBF$X),]
ECF_pre_cli=pre_cli[c(ECF$X),]

par(mar=c(10,10,2,2))
plot(0,0,col="white",pch=1,cex=1.5,xlim=c(0,60),ylim=c(0,60),
     xlab="Observation species PD",ylab="Predicted species PD",cex.lab=2.5,cex.axis=1.8, cex.main=2)
box(lwd=3) 

draw_points(EBF, EBF_pre_cli, forest_colors["EBF"])
draw_points(DEBMF, DEBMF_pre_cli, forest_colors["DEBMF"])
draw_points(DBF, DBF_pre_cli, forest_colors["DBF"])
draw_points(CBMF, CBMF_pre_cli, forest_colors["CBMF"])
draw_points(ECF, ECF_pre_cli, forest_colors["ECF"])

lines(0:60,0:60,lwd=3,lty="dashed")
text(18,50, expression(paste(R^2," = ",0.5129)), cex=2.5)
text(50,10, "C", cex=3)

pre_soil_cli=read.csv("statistic 180 points_prediction_soil_cli.csv",header=T,fileEncoding = "GBK")
CBMF_pre_soil_cli=pre_soil_cli[c(CBMF$X),]
DBF_pre_soil_cli=pre_soil_cli[c(DBF$X),]
DEBMF_pre_soil_cli=pre_soil_cli[c(DEBMF$X),]
EBF_pre_soil_cli=pre_soil_cli[c(EBF$X),]
ECF_pre_soil_cli=pre_soil_cli[c(ECF$X),]

par(mar=c(10,10,2,2))
plot(0,0,col="white",pch=1,cex=1.5,xlim=c(0,60),ylim=c(0,60),
     xlab="Observation species PD",ylab="Predicted species PD",cex.lab=2.5,cex.axis=1.8, cex.main=2)
box(lwd=3) 

draw_points(EBF, EBF_pre_soil_cli, forest_colors["EBF"])
draw_points(DEBMF, DEBMF_pre_soil_cli, forest_colors["DEBMF"])
draw_points(DBF, DBF_pre_soil_cli, forest_colors["DBF"])
draw_points(CBMF, CBMF_pre_soil_cli, forest_colors["CBMF"])
draw_points(ECF, ECF_pre_soil_cli, forest_colors["ECF"])

lines(0:60,0:60,lwd=3,lty="dashed")
text(18,50, expression(paste(R^2," = ",0.575)), cex=2.5)
text(50,10, "D", cex=3)

pre_soilcli=read.csv("statistic 180 points_prediction_soilcli.csv",header=T,fileEncoding = "GBK")
CBMF_pre_soilcli=pre_soilcli[c(CBMF$X),]
DBF_pre_soilcli=pre_soilcli[c(DBF$X),]
DEBMF_pre_soilcli=pre_soilcli[c(DEBMF$X),]
EBF_pre_soilcli=pre_soilcli[c(EBF$X),]
ECF_pre_soilcli=pre_soilcli[c(ECF$X),]

par(mar=c(10,10,2,2))
plot(0,0,col="white",pch=1,cex=1.5,xlim=c(0,60),ylim=c(0,60),
     xlab="Observation species PD",ylab="Predicted species PD",cex.lab=2.5,cex.axis=1.8, cex.main=2)
box(lwd=3) 

draw_points(EBF, EBF_pre_soilcli, forest_colors["EBF"])
draw_points(DEBMF, DEBMF_pre_soilcli, forest_colors["DEBMF"])
draw_points(DBF, DBF_pre_soilcli, forest_colors["DBF"])
draw_points(CBMF, CBMF_pre_soilcli, forest_colors["CBMF"])
draw_points(ECF, ECF_pre_soilcli, forest_colors["ECF"])

lines(0:60,0:60,lwd=3,lty="dashed")
text(18,50, expression(paste(R^2," = ",0.926)), cex=2.5)
text(50,10, "E", cex=3)

par(mar=c(0,0,0,0)) 
plot(0,0, type="n", xaxt="n", yaxt="n", xlab="", ylab="", bty="n", xlim=c(0,2), ylim=c(0,1))

text(x=1.2, y=0.67, "A: Basic model", cex=2.5, adj=0)
text(x=1.2, y=0.57, "B: Soil model", cex=2.5, adj=0)
text(x=1.2, y=0.47, "C: climate model", cex=2.5, adj=0)
text(x=1.2, y=0.37, "D: Soil and Climate", cex=2.5, adj=0)
text(x=1.2, y=0.27, "E: Interactive model", cex=2.5, adj=0)

legend(x=0.2, y=0.8, 
       legend=c("CBMF", "DBF", "DEBMF", "EBF", "ECMF"),
       title="forest type",
       col=forest_colors,
       pch=1, cex=3, pt.cex=4, bty="n",y.intersp=1.5,
       title.adj=0.1)  

segments(x0=1, y0=0.1, x1=1, y1=0.9, lwd=2, lty="dashed", col="gray50")
dev.off()



