###Tests###

kruskal.test(V2_K$ZiLt.~V2_K$Wdh.)
kruskal.test(V2_K$ZiDkln.~V2_K$Wdh.)

wilcox.test(V2_K$ZiLt.~V2_K$LbS.)
wilcox.test(V2_K$ZiDkln.~V2_K$LbS.)

kruskal.test(V2_K$ZiLt.~V2_K$Bth.)
kruskal.test(V2_K$ZiDkln.~V2_K$Bth.)

kruskal.test(V2_K$ZiLt.~V2_K$BthSp.)
kruskal.test(V2_K$ZiDkln.~V2_K$BthSp.)

kruskal.test(V2_K$ZiLt.~V2_K$LäV.)
kruskal.test(V2_K$ZiDkln.~V2_K$LäV.)

kruskal.test(V2_K$ZiLt.~V2_K$LäN.)
kruskal.test(V2_K$ZiDkln.~V2_K$LäN.)

kruskal.test(V2_K$ZiLt.~V2_K$Fv.Fm)
kruskal.test(V2_K$ZiDkln.~V2_K$Fv.Fm)

kruskal.test(V2_K$ZiLt.~V2_K$Fm.Grp.)
kruskal.test(V2_K$ZiDkln.~V2_K$Fm.Grp.)

kruskal.test(V2_K$ZiLt.~V2_K$Fo.Grp.)
kruskal.test(V2_K$ZiDkln.~V2_K$Fo.Grp.)

kruskal.test(V2_K$ZiLt.~V2_K$LauA.)
kruskal.test(V2_K$ZiDkln.~V2_K$LauA.)

kruskal.test(V2_K$ZiLt.~V2_K$LfbN.)
kruskal.test(V2_K$ZiDkln.~V2_K$LfbN.)

kruskal.test(V2_K$ZiLt.~V2_K$AW..Grp.)
kruskal.test(V2_K$ZiDkln.~V2_K$AW..Grp.)

kruskal.test(V2_K$ZiLt.~V2_K$ZebzSt.)
kruskal.test(V2_K$ZiDkln.~V2_K$ZebzSt.)

kruskal.test(V2_K$ZiLt.~V2_K$GröAb.)
kruskal.test(V2_K$ZiDkln.~V2_K$GröAb.)

kruskal.test(V2_K$ZiLt.~V2_K$Lfbn.)
kruskal.test(V2_K$ZiDkln.~V2_K$Lfbn.)

###Lichbedingung zum Startzeitpunkt###

boxplotlicht <- ggplot(V2_K, aes(y=ZiLt., group = LbS., x = LbS.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Lichtbedingungen zum Startzeitpunkt", y="Zeit im beleuchteten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("hell","dunkel")) 

boxplotdunkel <- ggplot(V2_K, aes(y=ZiZiDkln., group = LbS., x = LbS.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Lichtbedingungen zum Startzeitpunkt", y="Zeit im verdunkelten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("hell","dunkel"))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Batch###

boxplotlicht <- ggplot(V2_K, aes(y=ZiLt., group = Bth., x = Bth.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Batch", y="Zeit im beleuchteten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("AK","R","SF","M")) 

boxplotdunkel <- ggplot(V2_K, aes(y=ZiZiDkln., group = Bth., x = Bth.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Batch", y="Zeit im verdunkelten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("AK","R","SF","M"))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Wiederholung###

boxplotlicht <- ggplot(V2_K, aes(y=ZiLt., group = Wdh., x = Wdh.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Wiederholung", y="Zeit im beleuchteten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("1. Wdh.","2. Wdh.","3. Wdh.")) 

boxplotdunkel <- ggplot(V2_K, aes(y=ZiZiDkln., group = Wdh., x = Wdh.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Wiederholung", y="Zeit im verdunkelten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("1. Wdh.","2. Wdh.","3. Wdh."))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Laufbahnnummer###

boxplotlicht <- ggplot(V2_K_BthSp., aes(y=ZiLt., group = LfbN., x = LfbN.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Laufbahnnummer", y="Zeit im beleuchteten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("1","2","3","4","5","6")) 

boxplotdunkel <- ggplot(V2_K, aes(y=ZiZiDkln., group = LfbN., x = LfbN.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Laufbahnnummer", y="Zeit im verdunkelten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("1","2","3","4","5","6"))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Lichtbedingung###

boxplotlicht <- ggplot(V2_K_BthSp., aes(y=ZiLt., group = LbS., x = LbS.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Lichtbedingung beim Start", y="Zeit im beleuchteten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("hell","dunkel")) 

boxplotdunkel <- ggplot(V2_K, aes(y=ZiZiDkln., group = LbS., x = LbS.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Lichtbedingung beim Start", y="Zeit im verdunkelten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("hell","dunkel"))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Wiederholte Nutzung der Laufbahn###

boxplotlicht <- ggplot(V2_K_BthSp., aes(y=ZiLt., group = Lfbn., x = Lfbn.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Wdh. Nutzung der Laufbahn", y="Zeit im beleuchteten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("Erste Nutzung","Zweite Nutzung")) 

boxplotdunkel <- ggplot(V2_K, aes(y=ZiZiDkln., group = Lfbn., x = Lfbn.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Wdh. Nutzung der Laufbahn", y="Zeit im verdunkelten Teil der Laufbahn [in sek.]")+
  xlim(labels =c("Erste Nutzung","Zweite Nutzung"))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))
