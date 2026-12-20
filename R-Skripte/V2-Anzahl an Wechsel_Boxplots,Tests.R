###Tests###
kruskal.test(V2_K$AW.~V2_K$Wdh.)

wilcox.test(V2_K$AW.~V2_K$LbS.)

kruskal.test(V2_K$AW.~V2_K$Bth.)

kruskal.test(V2_K$AW.~V2_K$BthSp.)

kruskal.test(V2_K$AW.~V2_K$LäV.)

kruskal.test(V2_K$AW.~V2_K$LäN.)

kruskal.test(V2_K$AW.~V2_K$Fv.Fm)

kruskal.test(V2_K$AW.~V2_K$Fm)

kruskal.test(V2_K$AW.~V2_K$Fo)

kruskal.test(V2_K$AW.~V2_K$LauA.)

kruskal.test(V2_K$AW.~V2_K$LfbN.)

kruskal.test(V2_K$AW.~V2_K$ZebzSt.)

kruskal.test(V2_K$AW.~V2_K$GröAb.)

kruskal.test(V2_K$AW.~V2_K$Lfbn.)

###Laufbahnutzung###

ggplot(V2_K, aes(y=AW., group = LauA.zwei, x = LauA.zwei)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="darkolivegreen2", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Art der Laufbahn (LauA.)", y="Anzahl an Wiederholungen (AW.)")+
  xlim(labels =c("Typ 4","Typ5")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))