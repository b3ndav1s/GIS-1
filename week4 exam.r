library(sf)
library(here)
library(tidyverse)
library(tmap)
library(janitor)
library(countrycode)
w_countries <- st_read(here("World_Countries_(Generalized)_-573431906301700955","World_Countries_Generalized.shp")) %>%
  clean_names()
head(shape,5)
data <- read_csv("HDR25_Composite_indices_complete_time_series.csv",na="N/A")%>%
  clean_names()
data_gii <- data %>%
  select(contains("iso3"),
         contains("country"),
         contains("gii_2010"),
         contains("gii_2019"))%>%
  mutate(diff=gii_2010-gii_2019)
head(data_gii,5)
w_gii <- w_countries%>%
  mutate(iso3=countrycode(iso,"iso2c","iso3c"))%>%
  left_join(data_gii,by=c("iso3"="iso3","country"="country"))%>%
  select(iso3,country,gii_2010,gii_2019,diff)
plot(w_gii["diff"], 
     pal = hcl.colors(9, "viridis"),
     main = "Diference in inequality index of the years 2010 and 2019")  

---
#Practice Fork – b3ndav1s

tmap_mode("plot")

GII_Map <- tm_shape(w_gii) +
  tm_polygons(
    fill = "diff", 
    palette = "viridis", 
    fill.legend = tm.legend("Inequality Index"),
    style = "quantile") +
  tm_title("Difference in GII between 2010 and 2019",)

GII_Map
---

