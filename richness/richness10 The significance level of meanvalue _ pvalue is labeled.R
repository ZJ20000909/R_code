setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")

data <- read.csv("statistic coefficients_soilcli_pvalue.csv", 
                 header = TRUE, 
                 na.strings = "NA", 
                 fileEncoding = "GBK")

add_significance <- function(p_values) {
  sapply(p_values, function(p) {
    if(is.na(p)) return("")
    if(p <= 0.001) "***"
    else if(p <= 0.01) "**"
    else if(p <= 0.05) "*"
    else ""
  })
}


p_value_col <- "meanvalue_pvalue"  

data$sign <- add_significance(data[[p_value_col]])

head(data[, c(p_value_col, "sign")])

output_file <- "statistic coefficients_soilcli_pvalue_new_for figure.csv"
write.csv(data, output_file, row.names = FALSE, fileEncoding = "GBK")
