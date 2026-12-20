###Start Sequenzen####

setwd("~/Schreibtisch")
library(ggplot2)
library(grid, lib.loc = "/usr/lib/R/library")
library(gridExtra)

####Data.frame####

master <- read.csv2("p-Werte.csv")
ftzst <- subset(master, Testnummer == 1)
ziltV1 <- subset(master, Testnummer == 2)
zidklV1 <- subset(master, Testnummer == 3)
ziltV2 <- subset(master, Testnummer == 4)
zidklnV2 <- subset(master, Testnummer == 5)
ZibzstV1 <- subset(master, Testnummer == 6)
ZibzstV2 <- subset(master, Testnummer == 7)
AwV1 <- subset(master, Testnummer == 8)
AwV2 <- subset(master, Testnummer == 9)
ziltAA <- subset(master, Testnummer == 10)
zidklnAA <- subset(master, Testnummer == 11)
AWAA <- subset(master, Testnummer == 12)
AWAA <- subset(master, Testnummer == 13)

###Balkendiaramme

###Fütterungaszustand###
ggplot(data=ftzst, aes(x = X.Achse, y = P.Werte)) +
  geom_col(color = "black") +
  geom_bar(stat = "identity", fill=c("darkolivegreen2","aquamarine4","gray60","lightgoldenrod1")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))+
  labs(x="Verhaltensvariablen", y="p-Wert") + 
  geom_label(aes(label=P.Werte))

###V1Aufenthaltszeiten###
diagramm1 <- ggplot(data=ziltV1, aes(x = X.Achse, y = P.Werte)) +
  geom_col(color = "black") +
  geom_bar(stat = "identity", fill="lightgoldenrod1") +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))+
  labs(x="Verhaltensvariablen", y="p-Wert") + 
  geom_label(aes(label=P.Werte))

diagramm2 <- ggplot(data=zidklnV1, aes(x = X.Achse, y = P.Werte)) +
  geom_col(color = "black") +
  geom_bar(stat = "identity", fill="gray60") +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))+
  labs(x="Verhaltensvariablen", y="p-Wert") + 
  geom_label(aes(label=P.Werte))

grid.arrange(diagramm1, diagramm2, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))