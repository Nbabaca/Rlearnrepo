#experimento escorpiões

library(dplyr)
library(tidyverse)
library(carData)
library(viridis)
library(glmmTMB)
library(DHARMa)
library(gridExtra)
library(MuMIn)
library(readr)
library(tidyr)
library(ggplot2)
library(ggpubr)
library(ggeffects)

#ajeitando os dados
dados <- read.csv("IC/Experimental - experimental.csv", na.strings = c("NA", "N/A", "", " "))
colSums((is.na(dados)))
dadosc <- na.omit(dados[, c("obser","tempmedia","temp", "rum", "rdois","rtres")])

head(dadosc)
dadosc <- dadosc %>%
  mutate(across(c(rum,rdois,rtres), as.factor))

         glimpse(dadosc)

         dados<- dados %>%
           mutate(across(c(rum,rdois,rtres), as.numeric))
#quiquadrado         
         
tabela1 <- table(dadosc$temp, dadosc$rum)
addmargins(tabela1)
round(prop.table(tabela1, margin = 1), 3)
teste1 <- chisq.test(tabela1)
teste1         
         
         
         
         
         
         
#glm
#mrum
mrum <-glmmTMB(data=dadosc, rum ~ temp, family = poisson)
summary(mrum)
plot(simulateResiduals(mrum))
class(mrum)

testDispersion(mrum)

mrum2<- glmmTMB(data=dadosc, rum ~ temp, family = compois )
summary(mrum2)
plot(simulateResiduals(mrum2, plot = T))

predmrum2 <- ggpredict(mrum2,terms = "temp")
plot(predmrum2)

#mrdois
mrdois <-glmmTMB(data=dadosc, rdois ~ temp, family = poisson)
summary(mrdois)
plot(simulateResiduals(mrdois, plot = T))
testDispersion(mrdois)

mrdois2<- glmmTMB(data=dadosc, rdois ~ temp, family = compois )
summary(mrdois2)
plot(simulateResiduals(mrum2, plot = T))

predmrdois2 <- ggpredict(mrdois2,terms = "temp")
plot(predmrdois2)

#mrtres
mrtres <- glmmTMB(data = dadosc, rtres ~ temp, family = compois)
summary(mrtres)
plot(simulateResiduals(mrtres,plot=T))

predmrtres <- ggpredict(mrtres,terms = "temp")
plot(predmrtres)

predmrum2_df <- as.data.frame(predmrum2)
#graficos 
#grafico da resposta um

  ggplot(data = dadosc, aes(x=temp, y=rum,color="black"))+
  geom_point()+
  geom_line(data = predmrum2_df,aes(x=x, y= predicted, color = "red"))+
  
  theme_bw()+
  labs(x = "Temperatura", y = "Frequencia de respostas de não se movimentar")
