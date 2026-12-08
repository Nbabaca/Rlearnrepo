#Monitoria Bio de Campo 2026.2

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

dados <- dados <- read.csv("IC/dados_G4_exp - atualizado.csv")
head(dados) 
attach(dados)
attach(dados_resumidos)
dados_resumidos=dados%>%
  group_by(Tratamento)%>%
  summarise(n=n(),
            media=mean(Visitação.))
View(dados_resumidos)

aov(Tratamento ~ media)


dados

m1 <- aov(Visitação. ~ Tratamento,data= dados)
summary(m1)
plot(m1)

ggplot(dados, aes(x=Tratamento, y= Visitação.,fill=Tratamento))+
  geom_boxplot()

TukeyHSD(m1)

names(dados)
m2 <- aov(Visitação. ~ Tamanho.dos.ramos)
summary(m2)

shapiro.test(Visitação.)

ggplot(dados, aes(x=Tamanho.dos.ramos, y=Visitação.))+
  geom_boxplot()

plot(m2)



