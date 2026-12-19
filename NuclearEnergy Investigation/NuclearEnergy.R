library(ggplot2)
library(broom)
install.packages("ggstats")

#Data collected outside and brought in
df1 <- `Nuclear...Sheet1.(1)`
df2 <- `Copy...nuclear_generation_2015_2025.(1)`

nucleardf <- merge(df1,df2, by = "Country")
nucleardf

#The stupid things were not in numeric form for some reason
nucleardf$Opera <- as.numeric(gsub(",", "", nucleardf$Opera))
nucleardf$GDPBill <- as.numeric(gsub(",", "", nucleardf$GDPBill))
nucleardf$SQKM <- as.numeric(gsub(",", "", nucleardf$SQKM))
nucleardf$DistInci <- as.numeric(gsub(",", "", nucleardf$DistInci))
nucleardf$DC <- as.numeric(gsub(",", "", nucleardf$DC))
nucleardf$X2025_TWh <- as.numeric(gsub(",", "", nucleardf$X2025_TWh ))

#model making
model <- lm(Opera ~ GDPBill + SQKM + DistInci + DC, data = nucleardf)
summary(model)

#Graph
#Dean if you have to write other memos just come back here and copy paste this.
coef_data <- tidy(model, conf.int = TRUE)
mean(nucleardf$Opera)
max(nucleardf$Opera)

custom_names <- c(
  DC = "DataCenters",
  GDPBILL = "GDP",
  SQKM = "Country Size",
  DistInci = "IncidentDistance"
)

ggplot(coef_data[coef_data$term != "(Intercept)", ], #Because when we do coefs, we get Int, iv1, iv2, etc. 
       aes(x =estimate, y = reorder(term, estimate)))+
  geom_point() +
  scale_y_discrete(labels = custom_names)+
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2)+
  labs(title = "Regression Coefficients for Linear Regression Model",
       x = "Linear Regression Coefficients",
       y = "Independent Variables")

write.csv(nucleardf, "nucleardf.csv")