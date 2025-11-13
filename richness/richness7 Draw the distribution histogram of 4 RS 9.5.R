library(RColorBrewer)

setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
rs <- read.csv("statistic results_rs_all.csv", header=TRUE, fileEncoding="GBK")
contribution_cli <- read.csv("statistic contribution_cli.csv", header=TRUE, fileEncoding="GBK")
contribution_soil <- read.csv("statistic contribution_soil.csv", header=TRUE, fileEncoding="GBK")
contribution_soil_cli <- read.csv("statistic contribution_soil_cli.csv", header=TRUE, fileEncoding="GBK")
contribution_soilcli <- read.csv("statistic contribution_soilcli.csv", header=TRUE, fileEncoding="GBK")

local_color <- "#FAECBC"   
soil_color <- "#A2D2BF"   
climate_color <- "#9AC6D9" 
inter_color <- "#FF847B"  

tiff(file="final_plot_original_scale9.18.tiff", res=600, width=3600, height=3600)

par(mar=c(8, 5, 2, 1), bg=NA, fg="black")
plot(NA, xlim=c(0.5, 5.5), ylim=c(0,1), 
     xlab="", ylab="", xaxt="n", yaxt="n", bty="o")
box(col="black")
axis(2, at=seq(0, 1, 0.2), las=1, cex.axis=1.2, tck=-0.02, col.axis="black")
mtext("The proportion of explained variation in species richness (R²)", side=2, line=3, cex=0.9, font=2)

axis(1, at=1:5, labels=FALSE, tck=0.02)
text(x=1:5, y=par("usr")[3]-0.1,
     labels=c("a", "b", "c", "d", "e"),
     adj=0.5, cex=2, xpd=NA, font=2)

bar_positions <- 1:5
bar_width <- 0.8

con_0 <- contribution_soilcli[,c(2,102)]
con_0_basic <- sum(con_0[1:10,]$meanvalue, na.rm=TRUE)/sum(con_0$meanvalue, na.rm=TRUE)
polygon(
  x=c(bar_positions[1]-bar_width/2, bar_positions[1]-bar_width/2,
      bar_positions[1]+bar_width/2, bar_positions[1]+bar_width/2),
  y=c(0, rs$meanvalue_0, rs$meanvalue_0, 0),
  col=local_color
)

con_soil <- contribution_soil[,c(2,102)]
con_soil_basic <- sum(con_soil[1:10,]$meanvalue, na.rm=TRUE)/sum(con_soil$meanvalue, na.rm=TRUE)
con_soil_soil <- sum(con_soil[11:25,]$meanvalue, na.rm=TRUE)/sum(con_soil$meanvalue, na.rm=TRUE)
polygon(
  x=c(bar_positions[2]-bar_width/2, bar_positions[2]-bar_width/2,
      bar_positions[2]+bar_width/2, bar_positions[2]+bar_width/2),
  y=c(0, rs$meanvalue_soil*con_soil_basic, 
      rs$meanvalue_soil*con_soil_basic, 0),
  col=local_color
)
polygon(
  x=c(bar_positions[2]-bar_width/2, bar_positions[2]-bar_width/2,
      bar_positions[2]+bar_width/2, bar_positions[2]+bar_width/2),
  y=c(rs$meanvalue_soil*con_soil_basic, rs$meanvalue_soil,
      rs$meanvalue_soil, rs$meanvalue_soil*con_soil_basic),
  col=soil_color
)

con_cli <- contribution_cli[,c(2,102)]
con_cli_basic <- sum(con_cli[1:10,]$meanvalue, na.rm=TRUE)/sum(con_cli$meanvalue, na.rm=TRUE)
con_cli_cli <- sum(con_cli[11:15,]$meanvalue, na.rm=TRUE)/sum(con_cli$meanvalue, na.rm=TRUE)
polygon(
  x=c(bar_positions[3]-bar_width/2, bar_positions[3]-bar_width/2,
      bar_positions[3]+bar_width/2, bar_positions[3]+bar_width/2),
  y=c(0, rs$meanvalue_cli*con_cli_basic, 
      rs$meanvalue_cli*con_cli_basic, 0),
  col=local_color
)
polygon(
  x=c(bar_positions[3]-bar_width/2, bar_positions[3]-bar_width/2,
      bar_positions[3]+bar_width/2, bar_positions[3]+bar_width/2),
  y=c(rs$meanvalue_cli*con_cli_basic, rs$meanvalue_cli,
      rs$meanvalue_cli, rs$meanvalue_cli*con_cli_basic),
  col=climate_color
)

con_soil_cli <- contribution_soil_cli[,c(2,102)]
con_soil_cli_basic <- sum(con_soil_cli[1:10,]$meanvalue, na.rm=TRUE)/sum(con_soil_cli$meanvalue, na.rm=TRUE)
con_soil_cli_soil <- sum(con_soil_cli[11:25,]$meanvalue, na.rm=TRUE)/sum(con_soil_cli$meanvalue, na.rm=TRUE)
con_soil_cli_cli <- sum(con_soil_cli[26:30,]$meanvalue, na.rm=TRUE)/sum(con_soil_cli$meanvalue, na.rm=TRUE)
polygon(
  x=c(bar_positions[4]-bar_width/2, bar_positions[4]-bar_width/2,
      bar_positions[4]+bar_width/2, bar_positions[4]+bar_width/2),
  y=c(0, rs$meanvalue_soil_cli*con_soil_cli_basic, 
      rs$meanvalue_soil_cli*con_soil_cli_basic, 0),
  col=local_color
)
polygon(
  x=c(bar_positions[4]-bar_width/2, bar_positions[4]-bar_width/2,
      bar_positions[4]+bar_width/2, bar_positions[4]+bar_width/2),
  y=c(rs$meanvalue_soil_cli*con_soil_cli_basic, 
      rs$meanvalue_soil_cli*(con_soil_cli_basic+con_soil_cli_soil),
      rs$meanvalue_soil_cli*(con_soil_cli_basic+con_soil_cli_soil),
      rs$meanvalue_soil_cli*con_soil_cli_basic),
  col=soil_color
)
polygon(
  x=c(bar_positions[4]-bar_width/2, bar_positions[4]-bar_width/2,
      bar_positions[4]+bar_width/2, bar_positions[4]+bar_width/2),
  y=c(rs$meanvalue_soil_cli*(con_soil_cli_basic+con_soil_cli_soil), 
      rs$meanvalue_soil_cli,
      rs$meanvalue_soil_cli,
      rs$meanvalue_soil_cli*(con_soil_cli_basic+con_soil_cli_soil)),
  col=climate_color
)

con_soilcli <- contribution_soilcli[,c(2,102)]
con_soilcli_basic <- sum(con_soilcli[1:10,]$meanvalue, na.rm=TRUE)/sum(con_soilcli$meanvalue, na.rm=TRUE)
con_soilcli_soil <- sum(con_soilcli[11:25,]$meanvalue, na.rm=TRUE)/sum(con_soilcli$meanvalue, na.rm=TRUE)
con_soilcli_cli <- sum(con_soilcli[26:30,]$meanvalue, na.rm=TRUE)/sum(con_soilcli$meanvalue, na.rm=TRUE)
con_soilcli_inter <- sum(con_soilcli[31:105,]$meanvalue, na.rm=TRUE)/sum(con_soilcli$meanvalue, na.rm=TRUE)
polygon(
  x=c(bar_positions[5]-bar_width/2, bar_positions[5]-bar_width/2,
      bar_positions[5]+bar_width/2, bar_positions[5]+bar_width/2),
  y=c(0, rs$meanvalue_soilcli*con_soilcli_basic, 
      rs$meanvalue_soilcli*con_soilcli_basic, 0),
  col=local_color
)
polygon(
  x=c(bar_positions[5]-bar_width/2, bar_positions[5]-bar_width/2,
      bar_positions[5]+bar_width/2, bar_positions[5]+bar_width/2),
  y=c(rs$meanvalue_soilcli*con_soilcli_basic, 
      rs$meanvalue_soilcli*(con_soilcli_basic+con_soilcli_soil),
      rs$meanvalue_soilcli*(con_soilcli_basic+con_soilcli_soil),
      rs$meanvalue_soilcli*con_soilcli_basic),
  col=soil_color
)
polygon(
  x=c(bar_positions[5]-bar_width/2, bar_positions[5]-bar_width/2,
      bar_positions[5]+bar_width/2, bar_positions[5]+bar_width/2),
  y=c(rs$meanvalue_soilcli*(con_soilcli_basic+con_soilcli_soil), 
      rs$meanvalue_soilcli*(con_soilcli_basic+con_soilcli_soil+con_soilcli_cli),
      rs$meanvalue_soilcli*(con_soilcli_basic+con_soilcli_soil+con_soilcli_cli),
      rs$meanvalue_soilcli*(con_soilcli_basic+con_soilcli_soil)),
  col=climate_color
)
polygon(
  x=c(bar_positions[5]-bar_width/2, bar_positions[5]-bar_width/2,
      bar_positions[5]+bar_width/2, bar_positions[5]+bar_width/2),
  y=c(rs$meanvalue_soilcli*(con_soilcli_basic+con_soilcli_soil+con_soilcli_cli), 
      rs$meanvalue_soilcli,
      rs$meanvalue_soilcli,
      rs$meanvalue_soilcli*(con_soilcli_basic+con_soilcli_soil+con_soilcli_cli)),
  col=inter_color
)

text_labels <- c(
  sprintf("%.3f", rs$meanvalue_0),
  sprintf("%.3f", rs$meanvalue_soil),
  sprintf("%.3f", rs$meanvalue_cli),
  sprintf("%.3f", rs$meanvalue_soil_cli),
  sprintf("%.3f", rs$meanvalue_soilcli)
)

text(x=bar_positions, y=c(rs$meanvalue_0, rs$meanvalue_soil,
                          rs$meanvalue_cli, rs$meanvalue_soil_cli,
                          rs$meanvalue_soilcli)+0.03,
     labels=text_labels, 
     col="black", cex=1.1, font=1)

legend("topleft", 
       legend=c("The plot-based basic factors", "Soil variables", "Climate variables", "Interaction"),
       fill=c(local_color, soil_color, climate_color, inter_color),
       cex=1, bty="n", inset=c(0.02, 0.02))

dev.off()