#experimento escorpiões


.libPaths()
ip <- installed.packages()
sistema <- ip[ip[, "LibPath"] %in% c("/usr/lib/R/site-library", "/usr/lib/R/library"), ]
# pacotes construídos com versão diferente do R atual
quebrados <- sistema[sistema[, "Built"] != as.character(getRversion()), "Package"]
quebrados
install.packages("data.table", lib = Sys.getenv("R_LIBS_USER"), type = "source")
find.package("data.table")
install.packages(c("proxy", "data.table", "Rcpp"),
                 lib = Sys.getenv("R_LIBS_USER"), type = "source")
install.packages("tidyverse")
library(data.table)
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
install.packages("rcompanion")
install.packages("DescTools")
install.packages("gld")
library(rcompanion)
install.packages("ghibli")
library(ghibli)

library(lsr)
install.packages("chisq.posthoc.test")
library(chisq.posthoc.test)
chisq.posthoc.test(tab, method = "bonferroni")
install.packages("proxy")
find.package("proxy")
packageVersion("proxy")
library(proxy)
install.packages(c("Rcpp", "BH"))
Sys.setenv(MAKEFLAGS = "-j1")
install.packages("DescTools")
update.packages(checkBuilt = TRUE, ask = FALSE)
=======
library(rcompanion)
install.packages("rcompanion")
install.packages("ggeffects")
>>>>>>> a8c11a9cd134182bce236bd6312b30e7f7e10ecd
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
#____________
#quiquadrado         
#____________         
tabela1 <- table(dadosc$temp, dadosc$rum)
addmargins(tabela1)
round(prop.table(tabela1, margin = 1), 3)
<<<<<<< HEAD
teste1 <- chisq.test(tabela1,correct=F)
teste1         
sum(teste1$expected < 5) / length(teste1$expected)  # proporção de células < 5
any(teste1$expected < 1)         
teste1$residuals         
teste1$stdres         
    qchisq(0.95,6)     
    n <- sum(tabela1)
    k <- min(dim(tabela1)) - 1
    V <- sqrt(as.numeric(teste1$statistic) / (n * k))
    V
cramersV(tabela1) 

linhas <- rownames(tabela1)
pares <- combn(linhas, 2, simplify = FALSE)

resultado <- do.call(rbind, lapply(pares, function(p) {
  t <- suppressWarnings(chisq.test(tabela1[p, ]))
  data.frame(comparacao = paste(p, collapse = " vs "),
             qui2 = as.numeric(t$statistic),
             gl = as.numeric(t$parameter),
             p = t$p.value)
}))

resultado$p_ajust <- p.adjust(resultado$p, method = "bonferroni")
resultado
=======

tabela1
# observed values are too litle 
teste1 <- fisher.test(tabela1)
teste1
teste1$stdres

cramerV(tabela1,type="norm")
# install.packages("rcompanion")
library(rcompanion)
teste1$stdres

# Comparações par a par entre as linhas (regiões), com correção de Bonferroni
posthoc <- pairwiseNominalIndependence(
  tabela1,
  fisher = TRUE,
  gtest  = FALSE,
  chisq  = FALSE,
  method = "bonferroni"
)
posthoc         

 
library(ggplot2)

df_plot <- as.data.frame(tabela1)
head(df_plot)


ggplot(df_plot, aes(Var1, Freq, fill = Var2)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = Freq), position = position_dodge(0.9), vjust = -0.3) +
  theme_minimal()+
  labs(x= "Temperatura",y="Frequencia do comportamento",title = "Frequência dos comportamentos em temperaturas diferentes")


# Gráfico de barras empilhadas em proporção
barplot(
  t(prop.table(tabela1, margin = 1)),
  beside = FALSE,
  legend.text = TRUE,
  main = "Satisfação por região",
  ylab = "Proporção"
)

# Mosaic plot com resíduos coloridos

plot(tabela1)

#Repetição 3
tabela3 <- table(dadosc$temp, dadosc$rtres)
addmargins(tabela3)
round(prop.table(tabela3, margin = 1), 3)

tabela3
# observed values are too litle 
teste3 <- fisher.test(tabela3)
teste3
teste3$stdres

cramerV(tabela3,type="norm")
# install.packages("rcompanion")
library(rcompanion)
teste1$stdres

# Comparações par a par entre as linhas (regiões), com correção de Bonferroni
posthoc <- pairwiseNominalIndependence(
  tabela3,
  fisher = TRUE,
  gtest  = FALSE,
  chisq  = FALSE,
  method = "bonferroni"
)
posthoc         


library(ggplot2)

df_plot3 <- as.data.frame(tabela3)
head(df_plot3)

library(ghibli)
ggplot(df_plot3, aes(Var1, Freq, fill= Var2)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = Freq), position = position_dodge(0.9), vjust = -0.3) +
  theme_minimal()+
  labs(x= "Temperatura",y="Frequencia do comportamento",
       title = "Frequência dos comportamentos em temperaturas diferentes(repetição 3)")+
  scale_colour_ghibli_d("KikiMedium", direction = -1)

#Repetição 2
tabela2 <- table(dadosc$temp, dadosc$rdois)
addmargins(tabela2)
round(prop.table(tabela2, margin = 1), 3)

tabela2
# observed values are too litle 
teste2 <- fisher.test(tabela2)
teste2
teste3$stdres

cramerV(tabela2,type="norm")
# install.packages("rcompanion")
library(rcompanion)
teste1$stdres

# Comparações par a par entre as linhas (regiões), com correção de Bonferroni
posthoc <- pairwiseNominalIndependence(
  tabela2,
  fisher = TRUE,
  gtest  = FALSE,
  chisq  = FALSE,
  method = "bonferroni"
)
posthoc         


library(ggplot2)

df_plot2 <- as.data.frame(tabela2)
head(df_plot2)


ggplot(df_plot2, aes(Var1, Freq, fill = Var2)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = Freq), position = position_dodge(0.9), vjust = -0.3) +
  theme_minimal()+
  labs(x= "Temperatura",y="Frequencia do comportamento",title = "Frequência dos comportamentos em temperaturas diferentes(repetição 2)")


>>>>>>> a8c11a9cd134182bce236bd6312b30e7f7e10ecd
         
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
