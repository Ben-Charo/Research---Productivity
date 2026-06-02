#Load relevant packages and dataset
library(tidyverse)
library(rfishprod)
raw_fish <- read_csv("raw/raw_fish.csv")
sst <- read_csv("raw/MUR_SST.csv")


#Data Exploration 
view(raw_fish)
summary(raw_fish) 
unique(raw_fish$Observer) #Three total observers 
unique(raw_fish$Trophic.Group) #trophic groups in dataset match levels in Bellwood, but position relative to reef is missing 


#Filtering by lutjanidae and lethrinidae 
cooked_fish <- raw_fish |>
  filter(str_detect(Name, "Lutjanus|Lethrinus"))

list_cooked <- unique(cooked_fish$Name) #14 species

#Renaming columns to match db
cooked_fish <- cooked_fish |>
  rename(MaxSizeTL = Max.Length..cm., Size = Size_cm_checked, a = Biomass.Constant.A, b = Biomass.Constant.B, Diet = Trophic.Group, Species = Name)

#Adding position from db for species in the db database and removing species that are not 
db_deduped <- db |>
  distinct(Species, .keep_all = TRUE)

cooked_fish1 <- cooked_fish |> 
  left_join(
    db_deduped |> 
      select(Species, Position),
    by = "Species"
  )

sst <- sst |>
  rename(SiteCode = siteid)

cooked_fish1 <- cooked_fish |> 
  left_join(
    sst |> 
      select(SiteCode, mean_sst),
    by = "SiteCode"
  )
#for tomorrow: rename mean_sst to sst, then see about running prod! 

cooked_fish1 <- na.omit(cooked_fish1) #removes 5 species that do not have position in Morais/Bellwood dataset 


#Adding otolth for all methods (note: this is an assumption/knowledge gap that will have to be resolved eventually)
cooked_fish1$Method = "Otolth"

#Adds mean SST values per site 


#Applies tidytrait function, we're now ready for productivity calcs   
cooked_fish_tidy <-tidytrait(cooked_fish1,db)



