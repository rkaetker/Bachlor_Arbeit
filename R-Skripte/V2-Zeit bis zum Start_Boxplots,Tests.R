###Tests###
wilcox.test(V2_K$ZebzSt.~V2_K$Wdh.)

wilcox.test(V2_K$ZebzSt.~V2_K$LbS.)

kruskal.test(V2_K$ZebzSt.~V2_K$Bth.)

kruskal.test(V2_K$ZebzSt.~V2_K$BthSp.)

kruskal.test(V2_K$ZebzSt.~V2_K$LäV.)

kruskal.test(V2_K$ZebzSt.~V2_K$LäN.)

kruskal.test(V2_K$ZebzSt.~V2_K$Fv.Fm)

kruskal.test(V2_K$ZebzSt.~V2_K$Fm)

kruskal.test(V2_K$ZebzSt.~V2_K$Fo)

kruskal.test(V2_K$ZebzSt.~V2_K$LauA.)

kruskal.test(V2_K$ZebzSt.~V2_K$LfbN.)

kruskal.test(V2_K$ZebzSt.~V2_K$AW..Grp.)

kruskal.test(V2_K$ZebzSt.~V2_K$GröAb.)

kruskal.test(V2_K$ZebzSt.~V2_K$Lfbn.)

###Lichbedingung zum Startzeitpunkt###

ggplot(V2_K, aes(y=ZebzSt., group = LbS., x = LbS.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="aquamarine4", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Lichtbedingungen beim Start (LbS.)", y="Vergangene Zeit bis zum Beginn der Auswertung (ZebzSt.) [sek.}")+
  xlim(labels =c("hell","dunkel")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))

###Wiederholung###

ggplot(V2_K, aes(y=ZebzSt., group = Wdh., x = Wdh.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="aquamarine4", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Wiederholte Testung der Individuen (Wdh.)", y="Vergangene Zeit bis zum Beginn der Auswertung (ZebzSt.) [sek.}")+
  xlim(labels =c("1. Wdh.","2. Wdh.", "3. Wdh.")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))

###Laufbahnutzung###

ggplot(V2_K, aes(y=ZebzSt., group = Lfbn., x = Lfbn.)) +
  stat_boxplot(geom="errorbar", width=0.5) +
  geom_boxplot(fill="aquamarine4", outlier.size = 4, outlier.shape = 18, outlier.colour = "coral4")+
  labs(x="Wiederholte Nutzung des Wassers (Lfbn.)", y="Vergangene Zeit bis zum Beginn der Auswertung (ZebzSt.) [sek.}")+
  xlim(labels =c("erste Nutzung","zweite Nutzung")) +
  theme(plot.background = element_rect(colour = "darkblue", fill=NA, size=1))