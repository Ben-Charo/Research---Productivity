dat1 <- readRDS("pos1.rds")
dat2 <- readRDS("pos2(Diet).rds")
dat3 <- readRDS("pos3(Position).rds") 
dat4 <- readRDS("pos4(Diet_Position).rds")



cooked_fish |>
  ggplot(aes(x=individual_biomass_g))  + 
  geom_histogram(binwidth = .1) + 
  theme_bw() 
