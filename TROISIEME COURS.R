# TRAVAUX PRATIQUE ----
library(tidyverse)
## Importations de packages et  données ----

packages <- c("skimr", "sp", "tidyverse", "tidymodels", "janitor", "caret", "pROC", "glmnet", "MLmetrics","yardstick")
for(pckgs in packages){
  if (!requireNamespace(pckgs, quietly = TRUE)) {
    install.packages(pckgs)
  }
  library(pckgs, character.only = TRUE)
}
df <- read_csv("C:/Users/DELL/Desktop/COURS/LANGAGE R/Data_YT/Data_YT/df_syn_eng.csv",
               col_types ="iDiciiiicccciccdccddii")     # ctrl + f pour rechercher et remplacer des elements
df
df <-  df %>% 
  janitor::clean_names()
df
## Organisation de données ----
df <- df |> 
  janitor::clean_names()   # Arrange le nom des variables en respectant les pep


glimpse(df)
df <- df |>
  mutate_at(.vars = c("office_id", "process_type", "import_type", "import_use",
                      "payment_type", "mode_of_transport", "country_of_departure",
                      "country_of_origin", "tax_type", "country_of_origin_indicator",
                      "fraud", "critical_fraud"), .funs = as.factor)
df
glimpse(df)

tibble(1:ncol(df))|>
  mutate(
    Name = names(map_chr(df, function(x) names(data.frame(x)))),
    Type = map_chr(df, typeof),
    Mean = map_dbl(df, function(x){
      if(is.numeric(x)){
        mean(x, na.rm = T)
      }else{
        NA
      }
    }
    ),
    Prop_miss = map_dbl(df, function(x) mean(is.na(x)))
  ) |>
  print(n =ncol(df))

skimr::skim(df)
df <- df|>
  group_by(importer_id)|>
  fill(seller_id, .direction="downup")|>
  ungroup()
df

f1 <- df %>% 
  arrange(importer_id , seller_id) %>% 
  filter(is.na(seller_id)) %>% 
  select(importer_id)


d1 <-  unique(f1)
d1
d2 <-  c(d1)
d2


df %>% 
  group_by(importer_id) %>% 
  mutate(nb_na = sum(is.na(seller_id)) ,
         nb_dl = n()) %>% 
  filter(nb_na >0 ) %>% 
  arrange(importer_id , seller_id) %>% 
  select(declaration_id , importer_id , seller_id , nb_dl , nb_na)

#suprimer les doublons

df |>
  distinct(declaration_id, .keep_all = TRUE)

#renommer des variables 

df |>
  rename(total_mass = net_mass)


df|>
  mutate(year = lubridate::year(date)) |>
  mutate(month = lubridate::month(date)) |>
  group_by(year, month)|>
  summarize(count=n())|>
  mutate(ym = lubridate::make_date(year, month)) |>
  ggplot(aes(x=ym, y=count)) +
  geom_bar(stat="identity") +
  theme_bw() +
  labs(x = "time",
       y = "nombre de declaration")



# If not installed, install the package
if (!requireNamespace("rnaturalearth", quietly = TRUE)) {
  install.packages("rnaturalearth")
}

if (!requireNamespace("rnaturalearthdata", quietly = TRUE)) {
  install.packages("rnaturalearthdata")
}

library("rnaturalearth")
library("rnaturalearthdata")

df1 <- df|>
  mutate(country_of_departure = if_else(country_of_departure=="ZZ", "US",
                                        country_of_departure)) |>
  group_by(country_of_departure)|>
  summarize(declaration = n())
world <- ne_countries(scale = "medium", returnclass = "sf") |>
  left_join(df1, by = join_by(iso_a2 == country_of_departure))
ggplot(data = world) +
  geom_sf(aes(fill = declaration)) +
  scale_fill_viridis_c(option = "D", direction = -1, na.value = "white") +
  theme_light() +
  xlab("Longitude") + ylab("Latitude") +
  ggtitle("World map", subtitle = paste0("(", length(unique(world$name)), " countries)"))



df|>
  group_by(critical_fraud)|>
  summarize(n = n()) |>
  mutate(freq = n * 100/ sum(n))

df|>
  group_by(critical_fraud)|>
  summarize(n = n()) |>
  ggplot(aes(x="", y=n, fill=critical_fraud)) +
  geom_bar(stat="identity", width=1) +
  coord_polar("y", start=0)



sp_df <- df |>
  mutate(hscode = hs6_code%/%10000) |>
  
  #select(-any_of(c("importer_id", "seller_id", "date", "hs6_code", "courier_id"))) |>
  
  select(-any_of(c("declarant_id", "importer_id", "seller_id", "date", "hs6_code", "courier_id")))













