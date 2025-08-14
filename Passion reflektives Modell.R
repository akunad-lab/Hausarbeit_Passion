
load("C:/Users/aliss/Downloads/Passion_Gesamt.Rda")

View(Passion_Gesamt)

summary(Passion_Gesamt)


#Numerische Variablen erstellen
Passion_Gesamt$vall1 <- as.numeric(Passion_Gesamt$vall1) 
Passion_Gesamt$vall2 <- as.numeric(Passion_Gesamt$vall2) 
Passion_Gesamt$vall5 <- as.numeric(Passion_Gesamt$vall5) 
Passion_Gesamt$vall6 <- as.numeric(Passion_Gesamt$vall6) 
Passion_Gesamt$vall8 <- as.numeric(Passion_Gesamt$vall8) 
Passion_Gesamt$vall9 <- as.numeric(Passion_Gesamt$vall9) 
Passion_Gesamt$vall11 <- as.numeric(Passion_Gesamt$vall11) 
#
Passion_Gesamt$vall3 <- as.numeric(Passion_Gesamt$vall3) 
Passion_Gesamt$vall4 <- as.numeric(Passion_Gesamt$vall4) 
Passion_Gesamt$vall7 <- as.numeric(Passion_Gesamt$vall7) 
Passion_Gesamt$vall10 <- as.numeric(Passion_Gesamt$vall10) 
Passion_Gesamt$vall12 <- as.numeric(Passion_Gesamt$vall12) 
Passion_Gesamt$vall13 <- as.numeric(Passion_Gesamt$vall13) 
Passion_Gesamt$vall14 <- as.numeric(Passion_Gesamt$vall14) 
#
Passion_Gesamt$vall15 <- as.numeric(Passion_Gesamt$vall15) 
Passion_Gesamt$vall16 <- as.numeric(Passion_Gesamt$vall16) 
Passion_Gesamt$vall17 <- as.numeric(Passion_Gesamt$vall17) 
Passion_Gesamt$vall18 <- as.numeric(Passion_Gesamt$vall18) 
#
Passion_Gesamt$passionate <- as.numeric(Passion_Gesamt$passionate) 




library(dplyr)

EineZeileProPerson <- Passion_Gesamt %>%
  group_by(Passion_Gesamt$participant) %>%
  summarize(
    count = n(),
    vall1 = min(vall1, na.rm = TRUE),
    vall2 = min(vall2, na.rm = TRUE),
    vall3 = min(vall3, na.rm = TRUE),
    vall4 = min(vall4, na.rm = TRUE),
    vall5 = min(vall5, na.rm = TRUE),
    vall6 = min(vall6, na.rm = TRUE),
    vall7 = min(vall7, na.rm = TRUE),
    vall8 = min(vall8, na.rm = TRUE),
    vall9 = min(vall9, na.rm = TRUE),
    vall10 = min(vall10, na.rm = TRUE),
    vall11 = min(vall11, na.rm = TRUE),
    vall12 = min(vall12, na.rm = TRUE),
    vall13 = min(vall13, na.rm = TRUE),
    vall14 = min(vall14, na.rm = TRUE),
    vall15 = min(vall15, na.rm = TRUE),
    vall16 = min(vall16, na.rm = TRUE),
    vall17 = min(vall17, na.rm = TRUE),
    vall18 = min(vall18, na.rm = TRUE),
    passionate = mean(passionate, na.rm = TRUE)
  )



print(EineZeileProPerson, n=500)

EineZeileProPerson <- as.data.frame(EineZeileProPerson)

save(EineZeileProPerson,file="EineZeileProPerson.Rda")
View(EineZeileProPerson)

#Umwandlung Inf und NaN in normale NA-Werte 
EineZeileProPerson[EineZeileProPerson == "Inf"] <- NA 
EineZeileProPerson[EineZeileProPerson == "NaN"] <- NA 

View(EineZeileProPerson)



#vallERAND#S DUAL MODEL PASSION SCALE

#Harmonische Leidenschaft (HP)

#Liste der Items, die zu dieser Subskala dazugehören:
#vall1
#vall2
#vall5
#vall6
#vall8
#vall9
#vall11


#Cronbach's Alpha # Interne Konsistenz

install.packages("psych")
library(psych)

#erstellt Liste der zur Subskala gehörenden Items

Items_HP <- Passion_Gesamt[, c("vall1", "vall2", "vall5" , "vall6","vall8", "vall9", "vall11")]

#berechnet Cronbach's Alpha
Alpha_HP <- alpha(Items_HP)

#Ergebnisse ausgeben
Alpha_HP

#Skala für HP erstellen
Passion_Gesamt$HP <- rowMeans(Passion_Gesamt[c("vall1", "vall2", "vall5" , "vall6","vall8", "vall9", "vall11")], na.rm = TRUE)



#Obsessive Leidenschaft

#erstellt Liste der zur Subskala gehörenden Items
Items_OP <- Passion_Gesamt[, c("vall3", "vall4", "vall7" , "vall10","vall12", "vall13", "vall14")]


#Skala für OP erstellen
Passion_Gesamt$OP <- rowMeans(Passion_Gesamt[c("vall3", "vall4", "vall7" , "vall10","vall12", "vall13", "vall14")], na.rm = TRUE)



#Leidenschaftskriterien nach vallerand

#Liste der Items, die zu dieser Subskala dazugehören:
#vall15
#vall16
#vall17
#vall18


#Mittelwerte pro Item anzeigen lassen
summary(Passion_Gesamt$vall15)
summary(Passion_Gesamt$vall16)
summary(Passion_Gesamt$vall17)
summary(Passion_Gesamt$vall18)


Items_Leidenschaftskriterien <- Passion_Gesamt[, c("vall15", "vall16", "vall17" , "vall18")]


#berechnet Cronbach's Alpha
###############################
Alpha_Leidenschaftskriterien <- alpha(Items_Leidenschaftskriterien)

#Gibt die Ergebnisse aus
###############################
Alpha_Leidenschaftskriterien



#Skala für Leidenschaftskriterien erstellen
Passion_Gesamt$Leidenschaftskriterien <- rowMeans(Passion_Gesamt[c("vall15", "vall16", "vall17" , "vall18")], na.rm = TRUE)

summary(Passion_Gesamt$Leidenschaftskriterien)



#Streudiagramm mit HP & OP
##################################

library(ggplot2)

Streudiagramm_HP_OP <- ggplot(Passion_Gesamt, aes(x=HP, y=OP)) +
  geom_point() +
  xlim(c(1, 7)) +
  ylim(c(1, 7)) 

Streudiagramm_HP_OP


#Itemtexte
#1vallerand's_passionscale
#vall1	Dieses Studium ermöglicht mir, eine Vielfalt an Erfahrungen zu erleben.
#2vallerand's_passionscale
#vall2	Neue Dinge, die ich durch diese Studium entdecke, erlauben mir, dieses Studium noch mehr wertzuschätzen.
#3vallerand's_passionscale
#vall3	Der Drang ist so stark. Ich kann mir nicht helfen, ich muss dieses Studium ausüben.
#4vallerand's_passionscale_
#vall4	Ich bin emotional von diesem Studium abhängig.
#5vallerand's_passionscale__
#vall5	Dieses Studium ermöglicht es mir, unvergessliche Erfahrungen zu erleben.
#6vallerand's_passionscale___
#vall6	Dieses Studium zeigt mir Qualitäten auf, die ich an mir mag.
#7vallerand's_passionscale
#vall7	Ich habe Schwierigkeiten mein Bedürfnis, dieses Studium auszuüben, zu kontrollieren.
#8vallerand's_passionscale
#vall8	Dieses Studium steht in Harmonie zu anderen Tätigkeiten in meinem Leben.
#9vallerand's_passionscale_
#vall9	Für mich ist dieses Studium eine Leidenschaft, die ich kontrollieren kann.
#10vallerand's_passionscale_
#vall10	Ich habe Schwierigkeiten dabei, mein Leben ohne dieses Studium zu managen.
#11vallerand's_passionscale__
#vall11	Ich bin von diesem Studium vollkommen vereinnahmt.
#12vallerand's_passionscale
#vall12	Ich kann nicht ohne dieses Studium leben.
#13vallerand's_passionscale_
#vall13	Ich verspüre nahezu einen Zwang, dieses Studium auszuüben.
#14vallerand's_passionscale_
#vall14	Meine Stimmung ist davon abhängig, ob ich dieses Studium ausüben konnte.
#15vallerand's_passionscale__
#vall15	Ich verbringe sehr viel Zeit mit diesem Studium.
#16vallerand's_passionscale__
#vall16	Ich mag dieses Studium.
#17vallerand's_passionscale
#vall17	Dieses Studium ist mir wichtig.
#18vallerand's_passionscale
#vall18	Dieses Studium ist meine Leidenschaft.




#lavaan
install.packages("lavaan", dependencies = TRUE)

library(lavaan)



#harmonische Leidenschaft


HP.model <- ' HP =~ vall1 + vall2 + vall5 + vall6 + vall8 + vall9 #+ vall11    '

fit2 <- cfa(HP.model, data = EineZeileProPerson)

summary(fit2, fit.measures = TRUE, standardized = TRUE)



modindices(fit2, sort = TRUE)



#obsessive Leidenschaft

OP.model <- ' OP =~ vall3 + vall4 + vall7 + vall10 + vall12 + vall13 + vall14
                    '

fit3 <- cfa(OP.model, data = EineZeileProPerson)

summary(fit3, fit.measures = TRUE, standardized = TRUE)



modindices(fit3, sort = TRUE)




# Leidenschaftskriterien


Kriterien.model <- ' Kriterien =~ vall15 + vall16 + vall17 + vall18
                    '

fit4 <- cfa(Kriterien.model, data = EineZeileProPerson)

summary(fit4, fit.measures = TRUE, standardized = TRUE)

standardizedSolution(fit4)



modindices(fit4, sort = TRUE)


#Gesamtmodell

Passion.model <- '  Kriterien  =~ vall15 + vall16 + vall17 + vall18 
                    HP =~ vall1 + vall2 + vall5 + vall6 + vall8 + vall9 + vall11
                    OP  =~ vall3 + vall4 + vall7 + vall10 + vall12 + vall13 + vall14

                    '


fit <- cfa(Passion.model, data = EineZeileProPerson)

summary(fit, fit.measures = TRUE, standardized = TRUE)


modindices(fit, sort = TRUE)

standardizedSolution(fit)

fit <- cfa(Passion.model, data = Passion_Gesamt, missing = "fiml")
