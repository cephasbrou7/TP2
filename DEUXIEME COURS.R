# Partie : TIDYVERSE ----


library(tidyverse)

## READR ----

df <- read_csv2(
  "C:/Users/DELL/Desktop/COURS/LANGAGE R/BaseExcel.csv",
  col_names = TRUE,
  col_types = "iffcfff",        #explique "iffcfff" 
  col_select = NULL)
df
df2 <- df[sample(1:4950 , 10),]   #SELECTIONNER TOUTES LES COLONNES 
df2
write_csv(
  df2,
  "C:/Users/DELL/Desktop/COURS/LANGAGE R/BaseExcel2.csv")

## TIDYR et DYPLR ----

df %>% filter(s17a_bis == "50.000 f") %>%    #EXPLIQUE MOI  ca %>% 
  separate_wider_delim(s17a_bis , delim = " ", names= c("salaire" , "devise"))      # ctrl + shift + m
df
sapply(df , function(v) sum(is.na(v)))    #sapply c'est un apply qui renvoie un vecteur
df$sexe[sample(1:nrow(df),10)] <- NA 
df
drop_na(df , sexe)
which(is.na(df$sexe))
df3 <- fill(df , sexe)
df3


## SS . Dplyr ----
modalite_age <- unique(df$age_cse)

table(df$age_cse)
df<- df %>% 
  mutate(age = if_else(age_cse == modalite_age[1] , 17 , NA)) %>% 
  mutate(age = if_else(age_cse == modalite_age[2] , 25 , age)) %>% 
  mutate(age = if_else(age_cse == modalite_age[3] , 40 , age ))

modalite_age
df
table <- df %>% 
  group_by(s20b , segment) %>% 
  summarize(moyenne = mean(age))
table

df %>% 
  count(age)
df %>% 
  group_by(age) %>% 
  summarize(effectif = n() ) %>% 
  ungroup() %>% 
  mutate(prop = effectif /sum(effectif))
# proportion des femmes 
df %>% 
  group_by(sexe) %>% 
  summarize(n = n()) %>% 
  mutate(prop = n /sum(n)) %>% 
  filter(sexe==2)
df %>% 
  group_by(s20b , sexe) %>% 
  summarize(n =n()) %>% 
  print(n=100)
## ggplot2 ----

library(ggplot2)
ggplot(df) + 
  geom_bar(aes(segment), fill ="blue")

ggplot(df) +
  geom_boxplot

df <- df %>% 
  mutate(fakeage = rnorm(n(), mean = 25 , 5))   # n() compte le nombre de ligne 
ggplot(df) +
  geom_density(aes(fakeage), kernel = "gaussian")



  













