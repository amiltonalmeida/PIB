
# Pacotes -----------------------------------------------------------------

install.packages("readr")
install.packages("vroom")
install.packages("dplyr")
install.packages("ggplot2")

# Carrega pacotes
library(readr)
library(dplyr)
library(ggplot2)
library(tsibble)
library(lubridate)
library(vroom)



# Dados -------------------------------------------------------------------

# Importa dados
dados <- read_csv(file = "https://aluno.analisemacro.com.br/download/47784/?tmstv=1678715174") # arquivo dados.csv

#class(dados)

# Regressão linear --------------------------------------------------------

# Estima modelo
#Formula LM (importante formula e data)

modelo <- lm(formula = y ~ tempo, data = dados)

# Extrai o ajuste do modelo (fitted resolve a equação)
ajuste <- fitted(modelo)

# Cria nova coluna com os valores de ajuste e transforma coluna data para YYYY-MM-DD
dados <- mutate(
  dados,
  tendencia = ajuste,
  data      = as_date(yearquarter(data))
  )

# Cria gráfico de linha (valores observados e reta de ajuste)
ggplot(data = dados) +
  aes(x = data) +
  geom_line(mapping = aes(y = y, color = "PIB"), size = 1) +
  geom_line(mapping = aes(y = tendencia, color = "Tendência linear"), size = 1) +
  scale_color_manual(values = c("#282f6b", "#b22200")) +
  theme(legend.position = "bottom") +
  labs(
    title    = "PIB do Brasil",
    subtitle = "Preços de mercado, nº índice sazonalmente ajustado (média de 1995 = 100)",
    y        = "Índice",
    x        = NULL,
    color    = NULL,
    caption  = "Dados: IBGE | Elaboração Própria"
    )
