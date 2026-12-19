library(haven)
library(dplyr)
library(caret)

library(tidyverse)
library(ggplot2)
library(sf)
library(sp)
library(dplyr)
library(tibble)


df <- Complete_Dataset
#Filtering for year
df <- df[df$year==2020, ]
#Filtering for gender
df <- df[df$winner_gender %in% c("M","F") & df$second_gender %in% c("M","F"), ]

#Exporting CSV
#write.csv(df, file = "output.csv", row.names = FALSE)

df$multisex_election <- ifelse(
  df$winner_gender != df$second_gender, 1, 0
)

df2 <- output_with_primary_margin

df2 <- df2[
  (!is.na(df2$winner_gender) & df2$winner_gender == "F") |
    (!is.na(df2$second_gender) & df2$second_gender == "F"),
]
df2 <- df2[!is.na(df2$primary_margin_of_victory_pp),]

dvr <- democratic_vs_republican_votes_by_usa_state_2020
dvr$democrat <- ifelse(dvr$DEM > dvr$REP, 1, 0)
df2 <- merge(df2, dvr, by = "state", all = FALSE)
df2$democrat

#Pattern match out the part of PVI
df2$PVI<- as.numeric(sub("^[DR]\\+", "", df2$district_pvi))

df2$PVI <- ifelse(
  grepl("^D", df2$district_pvi),
  df2$PVI,
  -df2$PVI
)
df2[is.na(df2)] <- 0

df2$favored <- ifelse(df2$PVI > 0, 1, 0)

df2$disbursement <- df2$winner_disbursement - df2$second_disbursement

# One-hot encode primary_type
primary_encoded <- model.matrix(~ primary_type - 1, data = df2)

# Add encoded columns to df2
df2 <- cbind(df2, primary_encoded)
df2$winner_gender <- ifelse(df2$winner_gender == 'F', 1, 0)

df2$disbursement <- scale(df2$disbursement)
mean(df2$disbursement)
sd(df2$disbursement)

df2$PVI <- scale(df2$PVI)
df2$PVI2 <- ifelse(df2$PVI >=0, 1, 0)

model1 <- lm(
  primary_margin_of_victory_pp~
    winner_gender +
    primary_typeChallenger+ primary_typeIncumbent + `primary_typeIncumbent^` + `primary_typeNone^` + primary_typeOpen+
    PVI2 +
    favored + disbursement, data = df2
)
summary(model1)
df2$primary_margin_of_victory_pp
df2$winner_gender
summary(df2$primary_margin_of_victory_pp)

#regression 2:

df2 <- merge(df2, dvr, by = "state", all = FALSE)
df3 <- merge(df3, religiosity, by = "State")
df3$religiosoity <- as.numeric(df3$Value.x)
df3$femad_ed <- scale(df3$femad_ed)
df3$religiosoity <- scale(df3$religiosoity)
df3$earnings <- scale(df3$earnings)

model2 <- lm(wom_prim ~ femad_ed + dem + earnings + religiosoity,data = df3)

summary(model2)
#Map shit. look at memo 5 for more details.

shp$State <- c('Alabama', 'Alaska', 'Arizona', 'Arkansas', 'California', 
               'Colorado', 'Connecticut', 'Delaware', 'Florida', 'Georgia', 
               'Hawaii', 'Idaho', 'Illinois', 'Indiana', 'Iowa', 'Kansas', 'Kentucky', 
               'Louisiana', 'Maine', 'Maryland', 'Massachusetts', 'Michigan', 'Minnesota', 
               'Mississippi', 'Missouri', 'Montana', 'Nebraska', 'Nevada', 'New Hampshire', 
               'New Jersey', 'New Mexico', 'New York', 'North Carolina', 'North Dakota', 'Ohio', 
               'Oklahoma', 'Oregon', 'Pennsylvaina', 'Rhode Island', 'South Carolina', 'South Dakota',
               'Tennessee', 'Texas', 'Utah', 'Vermont', 'Virginia', 'Washington', 'West Virginia',
               'Wisconsin', 'Wyoming')

shp <- read_sf("C:\\Users\\deann\\Downloads\\us_states_hexgrid\\us_states_hexgrid.shp")
shp.withData <- merge(shp, df5, by.x = 'iso3166_2', by.y = 'iso3166_2')

pl <- ggplot(data = shp.withData) + 
  geom_sf(aes(fill = religiosity[,1])) +
  geom_sf_text(aes(geometry = geometry, label = iso3166_2)) +
  scale_fill_gradient(low = "blue", high = "red")+
  labs(x = "Longitude", y = "Latitude", 
       title = "Religiosity per State")
p2 <- ggplot(data = shp.withData) + 
  geom_sf(aes(fill = w[,1])) +
  geom_sf_text(aes(geometry = geometry, label = iso3166_2)) +
  scale_fill_gradient(low = "white", high = "green")+
  labs(x = "Longitude", y = "Latitude", 
       title = "Religiosity per State")
pl
