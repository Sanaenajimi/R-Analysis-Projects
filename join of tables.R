planes <-nycflights13::planes
flights <-nycflights13::flights
aerp <- nycflights13::airports

#left join :

# X %>% left_join(y, by = 'key')
jointure_planes <- flights %>% left_join(planes,by='tailnum')
#là on joins le tableau flight et planes avec la clé = 'tailnum puisque cette colonne est commune entre les deux

#Cas ou les clés sont différentes:
jointure_aer <- flights %>% left_join(aerp, by = c('dest'='faa'))

#On veut une jointure entre ce tableau : delay_dest et jointure_aer
delay_dest<- group_by(flights,dest) #on groupe par aerp
aggrg2 <- summarise(delay_dest, moyenne=mean(arr_delay,na.rm=TRUE))
jointure_dest_aer <- aggrg2 %>% left_join(aerp, by = c('dest'='faa'))

#package : maps et ggplot2

#dessiner une carte des états unis qui affiche la moyenne des retards
ggplot(data = jointure_dest_aer) +
  borders("state") + # Ajout des frontières des États-Unis
  geom_point(mapping = aes(x = lon, y = lat, colour = moyenne, size=1)) +
  geom_text(mapping = aes(x = lon, y = lat, label = dest), size = 3, vjust = -0.5, hjust = 0.5) +#Labels des points des aéroports
  scale_colour_gradient(low = "green", high = "red", name = "Moyenne des retards") + # Gradient de couleurs
  coord_quickmap(xlim = c(-125, -66), ylim = c(24, 50)) #limiter l'échelle de la carte
  +theme_minimal()

#trouver un évenement météologique le 6 juin 2013
flights_13juin <- filter(flights,month ==6, day == 13)
delay_dest2<- group_by(flights_13juin,dest) #on groupe par aerp
aggrg3 <- summarise(delay_dest2, moyenne=mean(arr_delay,na.rm=TRUE))
joint_flight13juin_aerp <- aggrg3 %>% left_join(aerp, by = c('dest' ='faa'))
ggplot(data = joint_flight13juin_aerp) +
  borders("state") + # Ajout des frontières des États-Unis
  geom_point(mapping = aes(x = lon, y = lat, colour = moyenne, size=1)) +
  geom_text(mapping = aes(x = lon, y = lat, label = dest), size = 3, vjust = -0.5, hjust = 0.5) +#Labels des points des aéroports
  scale_colour_gradient(low = "green", high = "red", name = "Moyenne des retards") + # Gradient de couleurs
  coord_quickmap(xlim = c(-125, -66), ylim = c(24, 50)) #limiter l'échelle de la carte
+theme_minimal()
