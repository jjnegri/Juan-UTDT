# clean memory
rm(list = ls())
file_Name1="hdidemiso_plus.RDS"
mergedData=readRDS(file_Name1) # setwd?


## display frequency table of Regime type
table(mergedData$Regimetype)

barplot(table(mergedData$Regimetype))


## table of summary statistics for numerical columns
AllNumericNames=names(Filter(is.numeric, mergedData))
originalNumeric=AllNumericNames[!grepl('mM',AllNumericNames)]

summary(mergedData[,originalNumeric])

# boxplot for them
scaledNumeric=AllNumericNames[grepl('mM',AllNumericNames)]
DataForBox=reshape2::melt(mergedData[,scaledNumeric])
boxplot(mergedData[,scaledNumeric])


## prepare regressions
h1=formula(HumanDevelopmentIndex~Functioningofgovernment)
regre1=glm(h1,data=mergedData,family = "gaussian")
summary(regre1)

h2=formula(HumanDevelopmentIndex~Functioningofgovernment + Politicalparticipation)
regre2=glm(h2,data=mergedData,family = "gaussian")
summary(regre2)


# maps
file_Name2="MapSeattle.geojson"
file_Name3="calls911_geo.geojson"

#opening data
library(sf)
cityMap=read_sf(file_Name2)
eventsLocations=read_sf(file_Name3)

#one map
library(ggplot2)
ggplot(cityMap) + 
  geom_sf(color = "gray55", fill = "white") + 
  theme_void()

#another map on top

base <- ggplot(cityMap) + 
  geom_sf(color = "gray55", fill = "white") + 
  theme_void()

base + 
  geom_bin_2d(
    data = eventsLocations,
    aes(
      x = sf::st_coordinates(eventsLocations)[,1],
      y = sf::st_coordinates(eventsLocations)[,2]
    ),
    bins = 30,
    alpha = 0.7
  ) +
  scale_fill_viridis_c(option = "magma", name = "Event Count", direction = -1) +
  facet_grid(~nightTime)
