library(tidyverse)
library(sf)
library(terra)
library(extrafont)

#Read shapefile
iran <- st_read("F:\\30DayMapChallenge\\Iran-Shpfile\\gadm41_IRN_0.shp")
x11(width = 12, height = 10)
#Read NetCDF
r <- rast("CNRM-CM6-1-HR.nc")
temp <- r[["var_1"]]
iran <- st_transform(iran, crs(temp))

temp_ir <- crop(temp, vect(iran)) |> mask(vect(iran))

print(summary(temp_ir))
grd <- st_make_grid(iran, n = c(60,60), what="polygons") |>
  st_sf() |> mutate(id = row_number())
cent <- st_centroid(grd)
temp_vals <- terra::extract(temp_ir, vect(cent))
cent$temperature <- temp_vals[,2]


clean <- grd |> 
  left_join(st_drop_geometry(cent), by="id") |>
  mutate(
    clss = case_when(
      temperature < 5 ~ "1",
      temperature < 10 ~ "2",
      temperature < 15 ~ "3",
      temperature < 20 ~ "4",
      temperature < 25 ~ "5",
      TRUE ~ "6"
    )
  )

pal <- c("#bb3e03","#ee9b00","#e9d8a6","#94d2bd","#0a9396","#005f73")
bck <- "#001219"

theme_custom <- theme_void() +
  theme(
    plot.background = element_rect(fill=bck,color=NA),
 legend.position = "bottom",
    legend.title = element_text(color="white", face="bold", family = "Times New Roman"),
    legend.text = element_text(color="white", face="bold", family = "Times New Roman")
  )

map <- ggplot() +
  geom_sf(data = clean |> drop_na(temperature),
          aes(fill = clss)) +
  labs(
    title = "CNRM-CM6-1-HR\n (1976-2005)",
    fill = "(°C)"
  ) +
  scale_fill_manual(
    values = rev(pal),
    labels = c(
      "< 5°C",
      "5–10°C",
      "10–15°C",
      "15–20°C",
      "20–25°C",
      "≥ 25°C"
    )
  ) +
  
  theme_custom +
  theme(
    plot.title = element_text(color="white", size=25, face="bold", family = "Times New Roman",
                              hjust=0.5,
                              margin = margin(t = 20)))
plot(map)

 ggsave("cell.png", map, width=26, height=24, units="cm",
        bg = "#001219", device="png")
 
