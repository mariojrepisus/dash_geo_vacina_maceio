# Puxando o mapa

## aqui foi quando comecei a puxar o mapa de maceio. Mais pra histórico mesmo

install.packages('devtools')

utils::remove.packages('geobr')
devtools::install_github("ipeaGIT/geobr", subdir = "r-package")

library(geobr)

maceio <- read_neighborhood(year = 2010)|>
  filter(code_muni == 2704302)

doses_bairros <- doses_georef |>
  select(bairros,n)|>
  group_by(bairros) |>
  summarise(
    "n" = sum(n)
  ) |>
  rename("name_neighborhood" = bairros)

mapa_bairros <- left_join(maceio,doses_bairros)

pop_bairros <- pop_bairros |>
  filter(name_neighborhood != "")

mapa_bairros <- left_join(mapa_bairros,pop_bairros)|>
  mutate("dens_dose" = n/total_pop) |>
  filter(name_neighborhood != "Centro")
names(mapa_bairros)

mapa_resumo <- mapa_bairros |>
  select(name_neighborhood, name_subdistrict, total_pop,
         `< 1  ano`,`1 ano`,`2 anos`,`3 anos`, `4 anos`,
         `6 anos`,`7 anos`, `8 anos`, `9 anos`, `10 anos`, 
         `11 anos`, `12 anos`, `13 anos`, `14 anos`)|>
  rename("bairro" = name_neighborhood) 


doses_cob_bairro <- left_join(mapa_resumo,Doses_para_georef_relaçoes)

doses_cob_bairro <-doses_cob_bairro|>
  rename("Unidade" = nome_sipni)
  
write_csv(doses_cob_bairro,"doses_cob_bairro.csv")

leaflet(mapa_bairros)|>
  addTiles()|>
  addPolygons(weight = 1, 
              fillOpacity = 0.5,
              fillColor = pallette_doses(mapa_bairros$dens_dose)) |>
  addLegend(
    "bottomleft",
    pal = pallette_doses,
    values = mapa_bairros$dens_dose,
    title = "Densidade de doses por hab."
  )
