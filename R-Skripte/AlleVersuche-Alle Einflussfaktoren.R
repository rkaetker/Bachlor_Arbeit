###Tests###

kruskal.test(AA_K$ZiLt.~AA_K$Wdh.)
wilcox.test(AA_K$ZiLt.~AA_K$LbS.)
kruskal.test(AA_K$ZiLt.~AA_K$Bth.)
kruskal.test(AA_K$ZiLt.~AA_K$Lä.)
kruskal.test(AA_K$ZiLt.~AA_K$LauA.)
kruskal.test(AA_K$ZiLt.~AA_K$LfbN.)
kruskal.test(AA_K$ZiLt.~AA_K$AW..Grp.)
kruskal.test(AA_K$ZiLt.~AA_K$ZebzSt.Gr.)

kruskal.test(AA_K$ZiDkln.~AA_K$Wdh.)
wilcox.test(AA_K$ZiDkln.~AA_K$LbS.)
kruskal.test(AA_K$ZiDkln.~AA_K$Bth.)
kruskal.test(AA_K$ZiDkln.~AA_K$Lä.)
kruskal.test(AA_K$ZiDkln.~AA_K$LauA.)
kruskal.test(AA_K$ZiDkln.~AA_K$LfbN.)
kruskal.test(AA_K$ZiDkln.~AA_K$AW..Grp.)
kruskal.test(AA_K$ZiDkln.~AA_K$ZebzSt.Gr.)

kruskal.test(AA_K$AW.~AA_K$Wdh.)
wilcox.test(AA_K$AW.~AA_K$LbS.)
kruskal.test(AA_K$AW.~AA_K$Bth.)
kruskal.test(AA_K$AW.~AA_K$Lä.)
kruskal.test(AA_K$AW.~AA_K$LauA.)
kruskal.test(AA_K$AW.~AA_K$LfbN.)
kruskal.test(AA_K$AW.~AA_K$ZebzSt.Gr.)

kruskal.test(AA_K$ZebzSt.~AA_K$Wdh.)
wilcox.test(AA_K$ZebzSt.~AA_K$LbS.)
kruskal.test(AA_K$ZebzSt.~AA_K$Bth.)
kruskal.test(AA_K$ZebzSt.~AA_K$Lä.)
kruskal.test(AA_K$ZebzSt.~AA_K$LauA.)
kruskal.test(AA_K$ZebzSt.~AA_K$LfbN.)
kruskal.test(AA_K$ZebzSt.~AA_K$AW..Grp.)

###Bosplots###
###LbS.###
boxplotlicht <- ggplot(AA_K, aes(y=ZiLt., group = LbS., x = LbS.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Lichtbedingung beim Start (LbS.)", y="Zeit im beleuchteten Teil der Laufbahn (ZiLt.) [in sek.]")+
  xlim(labels =c("hell","dunkel")) 

boxplotdunkel <- ggplot(AA_K, aes(y=ZiDkln., group = LbS., x = LbS.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Lichtbedingung beim Start (LbS.)", y="Zeit im dunkelen Teil der Laufbahn (ZiDkln.) [in sek.]")+
  xlim(labels =c("hell","dunkel")) 

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Bth###
boxplotlicht <- ggplot(AA_K, aes(y=ZiLt., group = Bth., x = Bth.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Batch (Bth.)", y="Zeit im beleuchteten Teil der Laufbahn (ZiLt.) [in sek.]")+
  xlim(labels =c("AK","R","SF","M")) 

boxplotdunkel <- ggplot(AA_K, aes(y=ZiDkln., group = Bth., x = Bth.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Batch (Bth.)", y="Zeit im dunkelen Teil der Laufbahn (ZiDkln.) [in sek.]")+
  xlim(labels =c("AK","R","SF","M")) 

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###LauA.###
boxplotlicht <- ggplot(AA_K, aes(y=ZiLt., group = LauA., x = LauA.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Art der Laufbahn (LauA.)", y="Zeit im beleuchteten Teil der Laufbahn (ZiLt.) [in sek.]")+
  xlim(labels =c("Typ 1","Typ 2","Typ 3","Typ 4","Typ 5")) 

boxplotdunkel <- ggplot(AA_K, aes(y=ZiDkln., group = LauA., x = LauA.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Art der Laufbahn (LauA.)", y="Zeit im dunkelen Teil der Laufbahn (ZiDkln.) [in sek.]")+
  xlim(labels =c("Typ 1","Typ 2","Typ 3","Typ 4","Typ 5")) 

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Anzahl an Wechsel###
boxplotlicht <- ggplot(AA_K, aes(y=ZiLt., group = AW..Grp., x = AW..Grp.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Anzahl an Wiederholungen (gruppiert) (AW.Grp.)", y="Zeit im beleuchteten Teil der Laufbahn (ZiLt.) [in sek.]")+
  xlim(labels =c("Grp. 1","Grp. 2","Grp. 3","Grp. 4","Grp. 5","Grp. 6"))

boxplotdunkel <- ggplot(AA_K, aes(y=ZiDkln., group = AW..Grp., x = AW..Grp.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Anzahl an Wiederholungen (gruppiert) (AW.Grp.)", y="Zeit im dunkelen Teil der Laufbahn (ZiDkln.) [in sek.]")+
  xlim(labels =c("Grp. 1","Grp. 2","Grp. 3","Grp. 4","Grp. 5","Grp. 6"))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Fzst. AW.###
ggplot(AA_K, aes(y=AW., group = Fzst., x = Fzst.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="darkolivegreen2", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Fütterungszustand", y="Wechsel zwischen den Bereichen der Laufbahn (AW.)")+
  xlim(labels =c("gefüttert","gehungert")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))

###LauA. AW.###
ggplot(AA_K, aes(y=AW., group = LauA., x = LauA.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="darkolivegreen2", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Art der Laufbahn (LauA.)", y="Wechsel zwischen den Bereichen der Laufbahn (AW.)")+
  xlim(labels =c("Typ 1","Typ 2","Typ 3","Typ 4","Typ 5")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))

###Wdh. zebzst###
ggplot(AA_K, aes(y=ZebzSt., group = Wdh., x = Wdh.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="aquamarine4", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Wiederholte Testung der Individuen (Wdh.)", y="Vergangene Zeit bis zum Beginn der Auswertung (ZebtSt.) [sek.]")+
  xlim(labels =c("1. Wdh.", "2. Wdh.","3. Wdh.")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))

###LBS. zebzst###
ggplot(AA_K, aes(y=ZebzSt., group = LbS., x = LbS.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="aquamarine4", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Lichtbedingung beim Start (LbS.)", y="Vergangene Zeit bis zum Beginn der Auswertung (ZebtSt.) [sek.]")+
  xlim(labels =c("hell","dunkel")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))

###lfbn. zebzst###
ggplot(AA_K, aes(y=ZebzSt., group = LfbN., x = LfbN.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="aquamarine4", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Laufbahnnummer (LfbN.)", y="Vergangene Zeit bis zum Beginn der Auswertung (ZebtSt.) [sek.]")+
  xlim(labels =c("Nr.1","Nr.2","Nr.3","Nr.4","Nr.5","Nr.6")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))