library(readxl)
library(rgl)
library(mclust)
library(dbscan)
library(cluster)

#############    Nacitanie dat   #####################

playlist <- read_excel("playlist.xlsx")

#Konvertujeme tabulku na typ dataframe
playlist <- as.data.frame(playlist)

#charakteristiky
parameters <- c("Energy", "Valence", "Acousticness", "Instrumentalness", "Loudness")

#Histogram hodnot 
par(mfrow = c(1, 5))
for (i in parameters)
{
  hist(playlist[, i], main = names(playlist)[i], xlab="value")
}

##################  Feature ingenearing  ##############

playlist[, 9] <- playlist[, 9]/(-10)
playlist[, 11] <- playlist[, c(10, 11)]^(1/3)
playlist[, 12] <- playlist[, 12]^(1/6)

#Histogram novych hodnot 
par(mfrow = c(1, 5))
for (i in parameters)
{
  hist(playlist[, i], main = names(playlist)[i], xlab = "value")
}

#Korelacie
plot(playlist[, parameters], pch = 19, cex = 0.1)
apply(playlist[, parameters], 2, sd)

###############   Hlavne komponenty   ######################

PCA <- prcomp(playlist[, parameters], scale = TRUE)
print(summary(PCA)$importance)
PCA$center

# Lakťový diagram:
par(mfrow=c(1, 1))
atribut <- dim(playlist[, parameters])
plot(0:atribut[2], c(0, summary(PCA)$importance[3,])*100, type="b", ylim=c(0, 100), xlab = "Počet hlavných komponentov", ylab = "Kumulované pokrytie celkovej variance v [%]")

#################  Odhad zhlukov  #############3
#definujeme model
playlist.model <- Mclust(playlist[, parameters], modelName = "VVV")
playlist.model

plot(playlist.model)


##################    k-means    ########################
playlist.kmeans <- kmeans(playlist[, parameters], centers = 4, nstart = 1000)
playlist.kmeans

plot(playlist[, parameters], pch = 19, cex = 0.1, col = playlist.kmeans$cluster)
plot(prcomp(playlist[, parameters])$x[, 1:2], pch = 19, col = playlist.kmeans$cluster)

playlist[,"k_4"] <- playlist.kmeans$cluster

plot(playlist[, parameters], pch = 19, cex = 0.1, col = playlist.kmeans$cluster)

#3D obrazok
X <- prcomp(playlist[, parameters])$x[, 1:3]
plot3d(X, col = playlist.kmeans$cluster, type = "s", radius = 0.1)

#Nahodny vyber pesniciek
rand_1 <- playlist[playlist$k_4 == 1,
          c("Artist Name(s)", "Track Name", "Genres")][sample(nrow(playlist[playlist$k_4 == 1, 
          c("Artist Name(s)", "Track Name", "Genres")]), size=20), ]

rand_2 <- playlist[playlist$k_4 == 2,
          c("Artist Name(s)", "Track Name", "Genres")][sample(nrow(playlist[playlist$k_4 == 2, 
          c("Artist Name(s)", "Track Name", "Genres")]), size=20), ]

rand_3 <- playlist[playlist$k_4 == 3,
          c("Artist Name(s)", "Track Name", "Genres")][sample(nrow(playlist[playlist$k_4 == 3, 
          c("Artist Name(s)", "Track Name", "Genres")]), size=20), ]

rand_4 <- playlist[playlist$k_4 == 4,
          c("Artist Name(s)", "Track Name", "Genres")][sample(nrow(playlist[playlist$k_4 == 4, 
          c("Artist Name(s)", "Track Name", "Genres")]), size=20), ]

###############3#    Hierarhicke zhlukovanie    #######################3

######Agnes
playlist.agnes1 <- agnes(playlist[, parameters], stand = TRUE, method = "average")
playlist[,"order"] <- playlist.agnes1$order

#Hierarhicky playlist
h_playlist <- playlist[order(playlist$order), c("Artist Name(s)", "Track Name", "Genres")]

#spotify playlist
spot_playlist <- playlist[c(1, 94, 121, 55, 31, 137, 112, 86, 44, 106, 6, 124, 3, 12, 103, 9, 131, 
                            162, 116, 181, 178, 33, 68), 
                          c("Artist Name(s)", "Track Name", "Genres", "order")]