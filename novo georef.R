library(tidyverse)
## vamo lá. Esse é o arquivo principal pra tratar os dados do sipniweb pra o dashgeo 

## começando as leituras
## o arquivo de rotina é grande e dividi por ano pra ficar mais fácil
## renomeei o cabeçalho pelo bloco de notas pra ficar assim:
## "Vacinado","Produto","Dose","Laboratorio","Lote","Estrategia","Motivo Indicacao","Especialidade","Grupo de Atendimento","Situacao","RA","Idade","Data de Nascimento","Data de Aplicacao","Bairro","Municipio","Pais","Municipio1","Pais1","CNES","Inadvertida","Unidade de Saude"
## abre o bloco de notas e coloca esse cabecalho pra ter menos dor de cabeça (pq o cabeçalho e os dados ficaram em codificação diferente)
rotina_22 <- read_csv("rotina_22.csv", 
                      locale = locale(encoding = "WINDOWS-1252"))|>
  ## aqui tive que tirar essas duas colunas pq elas vieram a mais na rotina, não me pergunte o porque
  select(-Municipio1,-Pais1)|>
  ## aqui tive que colocar todas as informações do cnes como caracter, pq alguns tavam convertendo como dbl (numérico)
  mutate(CNES = as.character(CNES))

rotina_21 <- read_csv("rotina_21.csv", 
                      locale = locale(encoding = "WINDOWS-1252"))|>
  select(-Municipio1,-Pais1)|>
  mutate(CNES = as.character(CNES))


## aqui nas proximas leituras ta mais tranquilo de ler, mas vc tambem pode colocar o cabeçalho pelo bloco de notas pra ficar desse jeito aqui:
## "Vacinado","Produto","Dose","Laboratorio","Lote","Estrategia","Motivo Indicacao","Especialidade","Grupo de Atendimento","Situacao","RA","Idade","Data de Nascimento","Data de Aplicacao","Bairro","Municipio","Pais","CNES","Inadvertida","Unidade de Saude"
bloqueio_21_22 <- read_csv("bloqueio_21_22.csv", 
                      locale = locale(encoding = "WINDOWS-1252"))|>
  ## sempre transformando cnes em caracter (string)
  mutate(CNES = as.character(CNES))

campanha_21_22 <- read_csv("campanha_21_22.csv", 
                           locale = locale(encoding = "WINDOWS-1252"))|>
  mutate(CNES = as.character(CNES))

especial_21_22 <- read_csv("especial_21_22.csv", 
                           locale = locale(encoding = "WINDOWS-1252"))|>
  mutate(CNES = as.character(CNES))

intensif_21_22 <- read_csv("intensif_21_22.csv", 
                           locale = locale(encoding = "WINDOWS-1252"))|>
  mutate(CNES = as.character(CNES))

mrv_21_22 <- read_csv("mrv_21_22.csv", 
                           locale = locale(encoding = "WINDOWS-1252"))|>
  mutate(CNES = as.character(CNES))

privado_21_22 <- read_csv("privado_21_22.csv", 
                      locale = locale(encoding = "WINDOWS-1252"))|>
  mutate(CNES = as.character(CNES))

## essas relações é pra dizer o distrito, bairro e coordenadas das unidades. 
## se for expandir isso pra outras cidades, precisa coletar essas informações
Doses_para_georef_relacoes <- read_csv("Doses para georef - relacoes.csv")|>
  rename("Unidade" = nome_sipni)

## aqui vou dar um bind_rows pra juntar todas as tabelas de doses
doses_21_22 <- bind_rows(rotina_21,rotina_22,bloqueio_21_22,campanha_21_22,
                         especial_21_22,intensif_21_22,mrv_21_22,privado_21_22)

## vendo se nao tem alguma aberração nos dados
unique(doses_21_22$Produto)

## gosto de tratar as datas e outras informações como caracter (string),
## acho que dá menos problemas pra analisar
## ai coloquei essas informações em caracter
doses_21_22 <- doses_21_22 %>%
  mutate(`Data de Nascimento` = as.character(`Data de Nascimento`))%>%
  mutate(`Data de Aplicacao`= as.character(`Data de Aplicacao`)) %>%
  mutate(CNES =  as.character(CNES)) %>%
  mutate(Especialidade = as.character(Especialidade)) %>%
  mutate(Situacao = as.character(Situacao))

## mudança rapida no nome do cabeçalho (por que não fiz antes, não sei)
doses_21_22 = doses_21_22|>
  rename("Unidade" = `Unidade de Saude`)

## vendo o estado final do banco das doses
glimpse(doses_21_22)

## aqui separo informações da data de aplicação como o ano de aplicação
dados_comp_data <- doses_21_22%>%
  mutate("mes_aplicacao" = substr(`Data de Aplicacao`,4,5))%>%
  mutate("ano_aplic" = substr(`Data de Aplicacao`,7,10)) %>%
  ## e aqui separo a idade do cidadão pela idade que o sistema deu (tudo por string)
  ## pego os primeiros dois digitos da coluna idade (por extenso) e transformo em numerico
  mutate("idade_anos" = as.numeric(
    str_replace(
      str_replace(
        substr(
          Idade,
          1,3
        ),
      pattern = " ",
      replacement = ""
  ),
  pattern = "a",
  replacement = "")))

## separando as faixas etária pra ficar mais fácil tratar os dados depois
## a divisão das faixas foi um tanto arbitraria aqui pensando nas faixas de cobertura 
## já pensando que no futuro pode ser automatizado por aqui mesmo esse calculo
dados_mes_cob <- dados_comp_data %>%
  mutate("faixa_etaria" = case_when(
    idade_anos == 0 ~ "< 1 ano",
    idade_anos == 1 ~ "1 ano",
    idade_anos == 2 ~ "2 anos",
    idade_anos == 3 ~ "3 anos",
    idade_anos == 4 ~ "4 anos",
    idade_anos == 5 ~ "5 anos",
    idade_anos >= 6 | idade_anos <= 8  ~ "6 - 8 anos",
    idade_anos >= 9 | idade_anos <= 10  ~ "9 - 10 anos",
    idade_anos >= 11 | idade_anos <= 12  ~ "11 - 12 anos",
    idade_anos >= 13 | idade_anos <= 14  ~ "13 - 14 anos",
    idade_anos >= 15 | idade_anos <= 29  ~ "15 - 29 anos",
    idade_anos >= 30 | idade_anos <= 39  ~ "30 - 39 anos",
    idade_anos >= 40 | idade_anos <= 49  ~ "40 - 49 anos",
    idade_anos >= 50 | idade_anos <= 59  ~ "50 - 59 anos",
    idade_anos >= 60 ~ "60+ anos",
  ))

## selecionando vacina, dose, unidade, mes_aplic, ano_aplic e sumarizando
doses_georef_21_22 = dados_mes_cob |>
  select(Unidade,ano_aplic,mes_aplicacao,idade_anos,Produto,Dose)|>
  group_by(Unidade,ano_aplic,mes_aplicacao,idade_anos,Produto,Dose)|>
  summarise(
    'n' = n()
  )

## selecionando o essencial do arquivo de relações (é como se fosse um .def ou .cnv do tabwin)
relacoes_georef = Doses_para_georef_relacoes|>
  select(Unidade,nome_google,ds,bairros,lat,long)

## juntando as informações das doses com as relações com georreferenciamento
doses_georef_21_22_coords = left_join(doses_georef_21_22,relacoes_georef)

glimpse(doses_georef_21_22_coords)
unique(doses_georef_21_22_coords$Unidade)

## exportando os dados para usar no mapa
write_csv(doses_georef_21_22_coords,"doses_georef_21_22_coords.csv")

