###Tests###
wilcox.test(V1_K$ZebzSt.~V1_K$TP.)

wilcox.test(V1_K$ZebzSt.~V1_K$Wdh.)

wilcox.test(V1_K$ZebzSt.~V1_K$LbS.)

kruskal.test(V1_K$ZebzSt.~V1_K$Bth.)

kruskal.test(V1_K$ZebzSt.~V1_K$Lä.)

kruskal.test(V1_K$ZebzSt.~V1_K$Fv.Fm)

kruskal.test(V1_K$ZebzSt.~V1_K$Fm)

kruskal.test(V1_K$ZebzSt.~V1_K$Fo)

kruskal.test(V1_K$ZebzSt.~V1_K$LauA.)

kruskal.test(V1_K$ZebzSt.~V1_K$LfbN.)

kruskal.test(V1_K$ZebzSt.~V1_K$AW..Grp.)

kruskal.test(V1_K$ZebzSt.~V1_K$ZebzSt.)

###lfbn. zebzst###
ggplot(V1_K, aes(y=ZebzSt., group = LfbN., x = LfbN.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="aquamarine4", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Laufbahnnummer (LfbN.)", y="Vergangene Zeit bis zum Beginn der Auswertung (ZebtSt.) [sek.]")+
  xlim(labels =c("Nr.1","Nr.2","Nr.3","Nr.4","Nr.5","Nr.6")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))