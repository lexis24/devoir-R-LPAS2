#######CHARGEMENT DES PACKAGES#######
library(tidyverse)
library(questionr)
library(dplyr)
library(data.table)
library(ggplot2)

#########Exercice1-----
#1) Reproduction des tables

a=matrix(c(1:6),ncol = 2)
row.names(a)=c(1,2,6)
a

b=matrix(c(1:8),ncol = 2)
row.names(b)=c(3,4,5,7)
b

##2)Combinaison des deux tables

##Question3
Maladie=c("Infarctus","Hépatite","Cancer du poumon")
Facteur_de_risque=factor(c("tabac","tabac"),labels = c("alcool","tabac"))
levels(Facteur_de_risque)
tmp=data.frame(x=Maladie,y=Facteur_de_risque)
tmp

######Exercice2------
###Question 1
library(readxl)
base <- read_excel("devoir_R/nutrition (1).xls")
View(base)

##Question2
q2=base
as.factor(q2$situation)
as.factor(q2$chocol)
as.factor(q2$taille)
###Vu que le mode est la valeur qui apparait le plus, on tabule chaque variable et on recupere la modalité avec le plus d'observation
levels(table(q2$situation))

mode=function(x){
  as.factor(x)
  table(x)
  return((max(table(x))))
}

###Question 3
median_chocol=median(base$chocol,na.rm = TRUE)
median_chocol

###Question 4
q4=base
tri_chocol=table(as.factor(q4$chocol))
tri_chocol

tri_fruit=table(as.factor(q4$fruit_crus))
tri_fruit

###Question 5
mylist=list(taille=base$taille,poids=base$poids,age=base$age)
means=sapply(mylist,mean)
means

###Question6
etendu=max(base$poids)-min(base$poids)
etendu

###Question 7
boxplot(base$poids)
ggplot(base)+
  geom_boxplot(aes(y=poids))

###Question 8 
ecart_type=sd(base$taille)
ecart_type

##########Exercice3#######

########Chargement des données
library(nycflights13)
data("flights")
data("airports")
data("airlines")
library(dplyr)

###Question1: création des deux variabless
Q1=mutate(flights,distance_km=distance*1.609344,vitesse_km=distance_km/(air_time/60))##En se référant à l'aide, on constate que la distance est en miles et air_time en minutes, or 1 miles vaut 1,609344 km, d'où cette procedure
Q1%>%
  select(distance_km,"vitesse_km")
###Question2: variable des retards

Q2=mutate(flights,retard=case_when(dep_delay >0 & arr_delay>0 ~ "Retard au départ et à l'arrivee",
                                     dep_delay>0 & arr_delay<0 ~ "Retard au départ uniquement",
                                     dep_delay<0 & arr_delay>0 ~"Retard à larrivee uniquement",
                                     dep_delay<0 & arr_delay<0 ~ "Aucun_retard"))
Q2%>%
  select(retard)

###Question3
Q3=flights%>%
  filter(arr_delay>=5)%>%
  nrow()

print("Le nombre de vol avec un retard à l'arrivée d'au moins 5 mn est de:")
Q3
#####Qestion4
Q4=nrow(filter(flights, dep_delay<0))
Q4                                          
#####Question 5
Q5=nrow(filter(flights, arr_delay<0))
Q5

###Question 6
Q6=flights
Q6$month=recode_factor(flights$month,"1"="Jan", "2" = "Feb",
                               "3" = "Mar",
                               "4" = "Apr",
                               "5" = "May",
                               "6" = "Jun",
                               "7" = "Jul",
                               "8" = "Aug",
                               "9" = "Sep",
                               "10" = "Oct",
                               "11" = "Nov",
                               "12" = "Dec")
select(Q6,month)
###Question7

Q7=Q6 %>%
  group_by(month) %>%
  summarise(retard_moy=mean(dep_delay,na.rm = TRUE),retard_max=max(dep_delay,na.rm = TRUE),retard_min=min(dep_delay,na.rm = TRUE))
Q7

###Question8
###Ecart

Q8=flights %>%
  mutate(a = lead(dep_delay),
         ecart = a-dep_delay) %>%
  select(a, dep_delay,ecart)
Q8


########Exercice4


N=matrix(c(1650,1800,1700,700,780,670),ncol = 3)
res=chisq.test(N)

"Non identique au seuil de 5%"