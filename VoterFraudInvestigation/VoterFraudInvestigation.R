library(tidyverse)
library(ggplot2)
library(sf)
library(sp)
library(dplyr)
library(tibble)

df <- merge(states, us..literacy.rates.by.state.2026, by = "state")

df$laws <- ifelse(df$Voter_ID_Laws == 1, 0, 1)
df$strict_photo <- ifelse(df$Voter_ID_Laws == 5, 1, 0)
df$non_strict_photo <- ifelse(df$Voter_ID_Laws == 4, 1, 0)
df$strict_non_photo <- ifelse(df$Voter_ID_Laws == 3, 1, 0)
df$non_strict_non_photo <- ifelse(df$Voter_ID_Laws == 2, 1, 0)
df$no_laws <- ifelse(df$Voter_ID_Laws == 1, 1, 0)

#Some SQL stuff:
#select alignment, count(Strict_Laws) from stable group by alignment. 30 Dem vs 21 Repub
#select swing, count(Strict_Laws) from stable group by swing. 44 strict laws in non-swing states.
#I mean there is class imbalance so keep that in mind. 

model <- glm(Strict_Laws ~ alignment + swing+Fraud.Cases.1982.Present+blackpop, data = df)
summary(model)

model2 <- glm(laws ~ alignment + swing+Fraud.Cases.1982.Present+blackpop, data = df)
summary(model2)

#OVR Stuff
model3 <- glm(strict_photo ~ alignment + swing+Fraud.Cases.1982.Present+blackpop, data = df)
model4 <- glm(non_strict_photo ~ alignment + swing+Fraud.Cases.1982.Present+blackpop, data = df)
model5 <- glm(strict_non_photo ~ alignment + swing+Fraud.Cases.1982.Present+blackpop, data = df)
model6 <- glm(non_strict_non_photo ~ alignment + swing+Fraud.Cases.1982.Present+blackpop, data = df)
model7 <- glm(no_laws ~ alignment + swing+Fraud.Cases.1982.Present+blackpop, data = df)

sp <- predict(model3, newdata = df[, c("alignment","swing", "Fraud.Cases.1982.Present","blackpop")], type = "response")
nsp <- predict(model4, newdata = df[, c("alignment","swing", "Fraud.Cases.1982.Present","blackpop")], type = "response")
snp <- predict(model5, newdata = df[, c("alignment","swing", "Fraud.Cases.1982.Present","blackpop")], type = "response")
nsnp <- predict(model6, newdata = df[, c("alignment","swing", "Fraud.Cases.1982.Present","blackpop")], type = "response")
nl <- predict(model7, newdata = df[, c("alignment","swing", "Fraud.Cases.1982.Present","blackpop")], type = "response")

states <- c()
prediction <- c()

probs <- cbind(sp,nsp,snp,nsnp,nl)
for(i in rownames(df)){
  dum <- (max(probs[i,"sp"],probs[i,"nsp"],probs[i,"snp"],probs[i,"nsnp"],probs[i,"nl"]))
  if (probs[i,"sp"] == dum){
    prediction <- append(prediction,5)
  }
  else if (probs[i,"nsp"] == dum){
    prediction <- append(prediction, 4)
  }
  else if (probs[i,"snp"] == dum){
    prediction <- append(prediction, 3)
  }
  else if(probs[i,"nsnp"] == dum){
    prediction <- append(prediction, 2)  
  }
  else{
    prediction <- append(prediction, 1)  
  }
}

final_predictions <- as.data.frame(cbind(df$state, prediction, df$Voter_ID_Laws))

correct <-  c()
for (i in rownames(final_predictions)){
  if (final_predictions[i,"prediction"] == final_predictions[i, "V3"]){
    correct <- append(correct, 1)
  }
  else{
    correct <- append(correct, 0)
  }
}

final_predictions <- cbind(final_predictions,correct)

sum(final_predictions$correct == 1, na.rm = TRUE)
sum(final_predictions$correct == 0, na.rm = TRUE)

##################### Second Dependent Variable
#Iv 1: Literacy Rates
#Iv 2: Dist from DC
#Iv 3: Party
#Iv 4: swing
#Iv 5: Strict laws or not
model8 <- lm(riotpercen ~ LiteracyRatesStatePctOfStudentsBelowBasicReadingLevel_2024 + 
                          dist +
                          alignment +
                          Fraud.Cases.1982.Present, data = df)
summary(model8)

summary(lm(riotpercen ~ LiteracyRatesStatePctOfStudentsBelowBasicReadingLevel_2024 + dist + Fraud.Cases.1982.Present + Strict_Laws,data = df))

#map stuff

#Would have to copy for your own path. Hopefully I've remembered to submit it. If not, go here:
#https://team.carto.com/u/andrew/tables/andrew.us_states_hexgrid/public/map

shp <- read_sf("C:\\Users\\deann\\Downloads\\us_states_hexgrid\\us_states_hexgrid.shp")
shp.withData <- merge(shp, states, by.x = 'iso3166_2', by.y = 'iso3166_2')

pl <- ggplot(data = shp.withData) + 
  geom_sf(aes(fill = riotpercen)) +
  geom_sf_text(aes(geometry = geometry, label = iso3166_2)) +
  scale_fill_gradient(low = "white", high = "red")+
  labs(x = "Longitude", y = "Latitude", 
       title = "Percentage of Rioters from States")
pl
