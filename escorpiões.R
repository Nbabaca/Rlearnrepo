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
install.packages("lsr")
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
