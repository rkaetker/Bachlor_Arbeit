boxplotlicht <- ggplot(AA_K, aes(y=ZiLt., group = Fzst., x = Fzst.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Fütterungszustand", y="Zeit im beleuchteten Bereich [in sek.]")+
  xlim(labels =c("gefüttert","gehungert")) 

boxplotdunkel <- ggplot(AA_K, aes(y=ZiDkln., group = Fzst., x = Fzst.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Fütterungszustand", y="Zeit im verdunkelten Bereich [in sek.]")+
  xlim(labels =c("gefüttert","gehungert"))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Menge an wechsel###

ggplot(AA_K, aes(y=AW., group = Fzst., x = Fzst.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="darkolivegreen2", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Fütterungszustand", y="Wechsel zwischen den Bereichen der Laufbahn")+
  xlim(labels =c("gefüttert","gehungert")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))

###Zeit bis zu Start###

ggplot(AA_K, aes(y=ZebzSt., group = Fzst., x = Fzst.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="aquamarine4", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Fütterungszustand", y="Zeit bis zum Auswertungsbeginn [sek.]")+
  xlim(labels =c("gefüttert","gehungert")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))