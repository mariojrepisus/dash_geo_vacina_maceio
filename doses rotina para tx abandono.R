### esse foi o código que usei para fazer a sumarização das doses para cálculo das taxas de abandono
## agora ele ta trabalhando com banco de doses que fiz la no "novo georef.R" fazendo o bind_rows

library(tidyverse)

## dando uma verificada nos dados
unique(doses_21_22$Produto)

## selecionando essenciais
doses_2 <- doses_21_22|>
  select(Produto, Dose,`Data de Aplicacao`)|>
  mutate("ano" = substr(`Data de Aplicacao`,7,10))
## sumarizando os dados
doses_3 <- doses_2 |>
  group_by(Produto,Dose,ano)|>
  summarise(
    "n" = n()
  )|>
  ## fazendo um pivot_wider pra deixar a tabela mais visualizavel
  ## não fiz calculo de taxa de abandono aqui. Esses dados vc entrega pra o Pni pra ele cálcular a taxa de abandono lá,
  ## pq as vezes tem mudança no calendário, então é melhor elas te entregarem esse dado.
  pivot_wider(
    names_from = Dose,
    values_from = n
  )

## exportando pra entregar pra elas
write.csv2(doses_3, 
           "C:/Users/sms/OneDrive/Documentos/r para vacina/doses rotina/rotina para txab.csv")