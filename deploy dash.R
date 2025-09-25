## comece a ler o dash por aqui se for só pra rodar
## esse pacote é massa pra instalar e ler pacotes
install.packages("pacman")

pacman::p_load(flexdashboard,tidyverse,leaflet,geobr,plotly,rsconnect,shiny)

## aqui ta o login onde o georef está instalado (shinyapps.io)
rsconnect::setAccountInfo(name='',
                          token='', 
                          secret='')

## aqui vc faz o deploy do dashboard pela pasta de trabalho já setada
rsconnect::deployApp("dash geo.rmd")

