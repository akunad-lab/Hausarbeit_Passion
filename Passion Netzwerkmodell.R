load("C:/Users/aliss/Downloads/Passion_Gesamt.Rda")

#nummerische Variablen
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

#Datensatz benennen
df <- data.frame (Passion_Gesamt)

# subskalen erstellen
Items_HP <- Passion_Gesamt[, c("vall1", "vall2", "vall5" , "vall6","vall8", "vall9", "vall11")]
Items_Kriterium <- Passion_Gesamt[, c("vall15", "vall16", "vall17" , "vall18")]
Items_OP <- Passion_Gesamt[, c("vall3", "vall4", "vall7" , "vall10", "vall12", "vall13", "vall14")]

df_Items <- cbind(Items_HP, Items_OP, Items_Kriterium)


#Korrelationen

#Korrelationsmatrix der Interkorrelationen für Grafik
cor_matrix <- cor(df_Items,  use = "complete.obs", method = "pearson")
print(cor_matrix)

#Grafik zur Korrelationsmatrix
#Variante 1
install.packages("corrplot")
library(corrplot)
corrplot(cor_matrix, method = "color", type = "upper", tl.col = "black", tl.cex = 0.8, addCoef.col = "black", number.cex = 0.7)

#Variante 2
install.packages("ggcorrplot")
library(ggcorrplot)
ggcorrplot(cor_matrix, lab = TRUE)


#Netzwerk

#Erster Versuch vom Netzwerk - Überkomlex
library(qgraph)
qgraph(cor_matrix, layout = "spring", labels = colnames(df_Items), label.cex = 0.7, edge.color = "black")

#Netzwerkmodell schätzen
#1 - Psychonetrics
install.packages("psychonetrics")
library(psychonetrics)
# Modell definieren
model <- ggm(data = df_Items, vars = colnames(df_Items), estimator = "ML")
# schätzen
model <- runmodel(model)
# Fit-Werte anzeigen
fit(model)

#2 - Bootnet
#install.packages("qgraph")
#install.packages("bootnet")
library(ggplot2)
library(qgraph)
library(bootnet)
#Netzwerk mit LASSO schätzen
network_model <- estimateNetwork (df_Items, default = "EBICglasso")
print(network_model)
#Grafik dazu
plot(network_model)
#Bootnet Analye zum Netzwerk
bootnet(network_model)

#Zentralitätsanalyse
centrality <- centrality(network_model)
centralityTable(network_model)




#Tests die nicht funktioniert haben

#Liste in Dataframe umwandeln
install.packages("tidyverse")
library(tidyverse)
strength_df <- do.call(rbind, strength_list)
strength_df <- as.data.frame(strength_df)
# Variablennamen zuweisen
colnames(strength_df) <- colnames(df_Items)
str(strength_list)
length(strength_list)

# Dataframe in langes Format bringen für ggplot
strength_long <- pivot_longer(strength_df, cols = everything(), names_to = "Variable", values_to = "Strength")


#Bootstrap-Stabilität
#install.packages("remotes")
remotes::install_version("bootnet", version = "1.4", repos = "http://cran.us.r-project.org")
boot_node <- bootnet::bootnet(network_model, nBoots = 1000, type = "node", nCores = 1, statistics = "strength")
#Zentralitätsstabilität
plot(boot, what = "cor", statistics = c("Strength"))
#CS-Wert
corStability(boot_node)
#funktioniert nicht

#manuelle Methode
library(bootnet)
library(qgraph)
#Anzahl Bootstrap wdhl
nBoots <- 100
sample_size <- floor(0.75 * nrow(df_Items))
#Liste zum speichern der stärkewerte
strength_list <- list()
#bootstrap schleife
set.seed(123)
for (i in 1:nBoots) {
  sample_rows <- sample(1:nrow(df_Items), size = sample_size, replace = FALSE)
  df_sub <- df_Items[sample_rows, ]
  
  net_sub <- estimateNetwork(df_sub, default = "EBICglasso")
  cen <- tryCatch(centrality_auto(net_sub), error = function(e) NULL)
  
  if (!is.null(cen)) {
    strength_list[[i]] <- cen$strength
  }
}
strength_df <- do.call(rbind, strength_list)
strength_df <- as.data.frame(strength_df)
colnames(strength_df) <- colnames(df_Items)
#funktioniert auch nicht

length(strength_list)
test_model <- estimateNetwork(df_Items, default = "EBICglasso")
test_centrality <- centrality(test_model)
names(test_centrality)
