###Tests###
wilcox.test(V1_K$ZiLt.~V1_K$TP.)
wilcox.test(V1_K$ZiDkln.~V1_K$TP.)

wilcox.test(V1_K$ZiLt.~V1_K$Wdh.)
wilcox.test(V1_K$ZiDkln.~V1_K$Wdh.)

wilcox.test(V1_K$ZiLt.~V1_K$LbS.)
wilcox.test(V1_K$ZiDkln.~V1_K$LbS.)

kruskal.test(V1_K$ZiLt.~V1_K$Bth.)
kruskal.test(V1_K$ZiDkln.~V1_K$Bth.)

kruskal.test(V1_K$ZiLt.~V1_K$Lä.)
kruskal.test(V1_K$ZiDkln.~V1_K$Lä.)

kruskal.test(V1_K$ZiLt.~V1_K$Fv.Fm)
kruskal.test(V1_K$ZiDkln.~V1_K$Fv.Fm)

kruskal.test(V1_K$ZiLt.~V1_K$Fm)
kruskal.test(V1_K$ZiDkln.~V1_K$Fm)

kruskal.test(V1_K$ZiLt.~V1_K$Fo)
kruskal.test(V1_K$ZiDkln.~V1_K$Fo)

kruskal.test(V1_K$ZiLt.~V1_K$LauA.)
kruskal.test(V1_K$ZiDkln.~V1_K$LauA.)

kruskal.test(V1_K$ZiLt.~V1_K$LfbN.)
kruskal.test(V1_K$ZiDkln.~V1_K$LfbN.)

kruskal.test(V1_K$ZiLt.~V1_K$AW..Grp.)
kruskal.test(V1_K$ZiDkln.~V1_K$AW..Grp.)

kruskal.test(V1_K$ZiLt.~V1_K$ZebzSt.)
kruskal.test(V1_K$ZiDkln.~V1_K$ZebzSt.)

###Anzahl an Wechsel###
boxplotlicht <- ggplot(V1_K, aes(y=ZiLt., group = AW..Grp., x = AW..Grp.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="lightgoldenrod1", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Anzahl an Wiederholungen (gruppiert) (AW.Grp.)", y="Zeit im beleuchteten Teil der Laufbahn (ZiLt.) [in sek.]")+
  xlim(labels =c("Grp. 1","Grp. 2","Grp. 3","Grp. 4","Grp. 5","Grp. 6"))

boxplotdunkel <- ggplot(V1_K, aes(y=ZiDkln., group = AW..Grp., x = AW..Grp.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="gray60", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Anzahl an Wiederholungen (gruppiert) (AW.Grp.)", y="Zeit im dunkelen Teil der Laufbahn (ZiDkln.) [in sek.]")+
  xlim(labels =c("Grp. 1","Grp. 2","Grp. 3","Grp. 4","Grp. 5","Grp. 6"))

grid.arrange(boxplotlicht, boxplotdunkel, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))

###Fv/FM Aufenthaltszeitne###
###Anzahl an Wechsel###
diagramm1 <- ggplot(V1_K, aes(x = Fv.Fm, y = ZiLt.)) + 
  geom_point(size=3, shape="circle filled",  fill="lightgoldenrod1") +
  labs(x="Fv/Fm (gruppiert) (Fv/Fm)", y="Zeit im beleuchteten Teil der Laufbahn (ZiLt.) [in sek.]") +
  xlim(labels =c("Grp. 1","","Grp. 3","","Grp. 5","","Grp. 7","")) +
  geom_smooth(method = "lm", formula = y ~ x, col="coral4")

diagramm2 <- ggplot(V1_K, aes(x = Fv.Fm, y = ZiDkln.)) + 
  geom_point(size=3, shape="circle filled",  fill="gray60") +
  labs(x="Fv/Fm (gruppiert) (Fv/Fm)", y="Zeit im dunkelen Teilder Laufbahn (ZiDkln.) [in sek.]")+
  xlim(labels =c("","Grp. 2","","Grp. 4","","Grp. 6","","Grp. 8"))+
  geom_smooth(method = "lm", formula = y ~ x, col="coral4")

grid.arrange(diagramm1, diagramm2, ncol = 2) +
  grid.rect(width = 1, height = 1, gp = gpar(lwd = 3, col = "darkblue", fill = "NA"))