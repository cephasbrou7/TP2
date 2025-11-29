# TRAVAUX PRATIQUE ----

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
