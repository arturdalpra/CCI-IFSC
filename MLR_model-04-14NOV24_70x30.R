
# Modelo MLR
# Artur Antonio Dal Pra
# Treino 70% vs Teste 30%

# atualizacoes relevantes 
# dados embarabalhados (sample), visto que havia ordenacao na base amostral
# calculo das metricas funcionando
# generico: divisao treino x teste

set.seed(123)
# carregamento de bibliotecas uteis
library(readr)
library(ggplot2)
require(hnp)
library(readxl)
library(tidyverse)

# carregamento da tabela inicial
#?read.table
setwd("E:/artur--/ESP-computa_cientifica/projetoIntegrador/modelos")
?read.table
tabelaCarregada <- read.table("08-baseTrindade.txt", header=TRUE,sep="\t", na.strings="NA", dec=",", strip.white=TRUE)
head(tabelaCarregada)

tabelaEntrada <- tabelaCarregada[sample(nrow(tabelaCarregada)), ]
head(tabelaEntrada)

# para verificar se leu o arquivo corretamente
dim(tabelaEntrada)  # ok, 71 linhas de dados e 12 colunas (cabecalho nao conta)

str(tabelaEntrada)
tabelaEntrada$renda <- as.numeric(tabelaEntrada$renda)
summary(tabelaEntrada)

# Excluindo variaveis desnecessarias

tabelaEntrada$Elemento <- NULL
tabelaEntrada$nSuites <- NULL
tabelaEntrada$X <- NULL
tabelaEntrada$nBWCs <- NULL
tabelaEntrada$ano <- NULL
tabelaEntrada$preco <- NULL
tabelaEntrada$residuos_padronizados <- NULL
tabelaEntrada$classes <- NULL

str(tabelaEntrada)


plot(tabelaEntrada$aPriva, tabelaEntrada$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: area privativa", ylab = "Eixo Y: valor unitario", main = "Gráfico de dispersão")
# Adicionar os numeros dos elementos ao lado dos pontos
text(tabelaEntrada$aPriva, tabelaEntrada$vUnitario, labels = seq_along(tabelaEntrada$aPriva), 
     pos = 4, cex = 0.8, col = "red")

# o grafico tem aspecto de aleatoriedade (correlacao nula), entao a variavel aPriva sozinha
# nao explica a VD

summary(tabelaEntrada)

# Tratando variaveis categoricas
#tabelaEntrada$nDorm <- factor(tabelaEntrada$nDorm)
#tabelaEntrada$nBWCs <- factor(tabelaEntrada$nBWCs)

summary(tabelaEntrada)#verificando novamente

# ETAPA DE MODELO

plot(tabelaEntrada,pch=20,cex=1.5)
?plot

# verificacao se existem valores NA
sum(is.na(tabelaEntrada))
# resultado zero significa que nao tem 

# removendo elementos do dataset com valores missing
#tabelaEntrada <- na.omit(tabelaEntrada)

summary(tabelaEntrada)


### ETAPA DE USO TREINO X TESTE
### O modelo foi ajustado com as variaveis:
### vUnitario ~ nDorm + nBWCs + nVagas + padrao + aPriva + idade 
### a partir do dataset tabelaEntrada



library(caret) # para usar a funcao createDataPartition

str(tabelaEntrada)
tabelaEntrada$log_nDorm <- NULL
# nao serao transformadas
#tabelaEntrada$log_nDorm = log(tabelaEntrada$nDorm)
#tabelaEntrada$log_nBWCs = log(tabelaEntrada$nBWCs)
#tabelaEntrada$exp_nVagas = exp(tabelaEntrada$nVagas)
#tabelaEntrada$inv_aPriva = 1/(tabelaEntrada$aPriva)

#View(tabelaEntrada)
# Dividindo o dataset em conjunto de treino e teste
?createDataPartition
particao <- createDataPartition(tabelaEntrada$vUnitario, p = 0.83, list = FALSE)
#View(particao) # usar p=0.67, 0.75, 0.83
# informado a VD para haver uma distribuicao semelhante entre treino e teste
# informado list = FALSE para ter somente os indices

treino <- NULL
treino <- NULL
treino <- tabelaEntrada[particao, c("nDorm", "nVagas", "tipologia", "renda", "aPriva", "idade", "vUnitario")]
teste <- tabelaEntrada[-particao, c("nDorm", "nVagas", "tipologia", "renda", "aPriva", "idade", "vUnitario")]

# Proporção treino x teste:
nrow(treino)/(nrow(treino)+nrow(teste))

str(treino) #xx elementos para 0.70 x 0.30
str(teste)  #xx elementos para 0.70 x 0.30
# a soma resulta o total de elementos


# Renomeando as colunas de treino e teste
#colnames(treino) <- c("aPriva", "nVagas", "padraoAcab", "precoUnitario")
#colnames(teste) <- c("aPriva", "nVagas", "padraoAcab", "precoUnitario")

# Criando a tabelaTesteTreino a partir de treino e teste
tabelaTesteTreino <- rbind(treino, teste) #rbind une por linhas

str(tabelaTesteTreino)

#modeloTreinoInicial <- lm(vUnitario ~ nDorm + nVagas + CUB + renda + aPriva + idade, data = tabelaEntrada)
#summary(modeloTreinoInicial)

#modeloTreinoInicial2 <- lm(vUnitario ~ log_nDorm + log_nBWCs + exp_nVagas + padrao + inv_aPriva + idade, data = tabelaEntrada)
#summary(modeloTreinoInicial2)

## Entrada de dados
# Usa a notacao de subconjunto de dados para selecionar 
# as primeiras linhas da coluna selecionada e salva no dataset treinar
data.train <- tabelaTesteTreino[1: (length(particao)), ]
#View(data.train)
#data.train<-NULL
# selecionando apenas as primeiras colunas (variaveis independentes) desse dataframe
# e criando um novo dataframe a partir dessas colunas.
data.fit <- data.train[, 1 : 6]

# selecionando as linhas de restantes e as colunas de 1 a 3 do dataframe original
#e armazena-as no novo dataframe
data.tst <- tabelaTesteTreino[(length(particao)+1) : nrow(tabelaTesteTreino), 1 : 6]

real.val <- matrix(tabelaTesteTreino[(length(particao)+1) : nrow(tabelaTesteTreino), 7], ncol = 1)


modeloTreino <- lm(vUnitario ~ nDorm + nVagas + tipologia + renda + aPriva + idade, data = data.train)
summary(modeloTreino) #r2 ajustado = 88,45%
# p-valor das Var Independ todos conforme NBR 14.653-2

# investigando se existem outliers pelo grafico dos residuos padronizados:

# residuos do modelo 
residuos_padronizados <- rstandard(modeloTreino)

# Teste de normalidade - Shapiro-Wilk
# interpretação: p-valor > 0.05 significa que não há evidências suficientes p\
# rejeitar a hipótese nula. Portanto, os dados podem ser considerados normais.
residuos <- residuals(modeloTreino)
resultado_teste <- shapiro.test(residuos)
print(resultado_teste)

# grafico dos residuos

limite_inferior <- -5
limite_superior <- +5

plot(residuos_padronizados, ylim = c(limite_inferior, limite_superior), ylab = "Residuos padronizados", xlab = "elementos")
abline(h = 0, col = "black", lty = 2)
abline(h = -2, col = "blue", lty = 2)
abline(h = +2, col = "blue", lty = 2)

# Adicionando os numeros de observacao no grafico
text(x = 1:length(residuos_padronizados), 
     y = residuos_padronizados, 
     labels = 1:length(residuos_padronizados), pos = 3)


# averiguando a correlacao entre variaveis (pacote corrplot())
#install.packages("corrplot")
library(corrplot)


## ajuste do modelo usando dados de treino 
result.fit <- predict(modeloTreino, data.fit)

## predicao com os dados de teste
result.test <- predict(modeloTreino, data.tst)


## Comparando entre precos unitarios preditos e os dados observados 
op <- par(mfrow = c(2, 1))

result.fit <- cbind(data.train[, 7], result.fit)
result.fit

x1 <- seq(from = 1, to = nrow(result.fit))

result.test <- cbind(real.val, result.test)

plot(x1, result.fit[, 1], col="red", main = "Etapa de ajuste (dados de treino (vermelho) vs preditos (azul))", type = "l", ylab = "precoUnitario", ylim = c(0, max(result.test)))
lines(x1, result.fit[, 2], col="blue")




x2 <- seq(from = 1, to = nrow(result.test))
plot(x2, result.test[, 1], col="red", main = "Etapa de predicao (dados observados (vermelho) vs preditos (azul))", type = "l", ylab = "precoUnitario", ylim = c(0, max(result.test)))
lines(x2, result.test[, 2], col="blue", type = "l")

par(op)



## Comparando entre precos unitarios preditos e os dados observados 
op <- par(mfrow = c(2, 1))
#op <- par(mfrow = c(1, 1))
# COMPARACAO GRAFICA PELA ADERENCIA A BISSETRIZ 
# Criando data frame com os valores observados e preditos
df <- data.frame(vUnitario = result.fit[,1], predito = result.fit[,2])
df

# criando o grafico de dispersao: observados x preditos, com o nro do elemento
# PODER DE PREDICAO DO MODELO


# Função para gerar gráfico de preços observados vs preditos => 17JUL25
gerar_grafico <- function(df, nome_arquivo = "grafico.svg", tipo="ADD") {
  #install.packages("svglite")
  library(svglite)
  library(ggplot2)
  
  df_1000 <- df/1000 # Converter valores para /1000
  
  # Abre dispositivo gráfico SVG com tamanho 1000x1000 pixels
  svglite(nome_arquivo, width = 1000 / 96, height = 1000 / 96)  # 96 dpi padrão
  
  p <- ggplot(df_1000, aes(x = vUnitario, y = predito)) +
    geom_point(color = "blue", size = 1) +
    labs(x = "Preço unitário observado / 1000", y = "Preço unitário predito / 1000") +
    ggtitle(paste0(tipo, ": Preços observados x preditos")) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
    geom_text(aes(label = rownames(df_1000)), hjust = -0.2, vjust = 0.5, size = 3) + # Tamanho fixo para os rótulos
    coord_equal() +
    theme_bw() +
    coord_cartesian(xlim = c(6, 16), ylim = c(6, 16)) +  # Valores ajustados para /1000
    theme(
      plot.margin = unit(c(5, 5, 5, 5), "cm"),
      text = element_text(size = 24),  # Tamanho para todos os textos do tema (dobrado, o padrao era 12)
      axis.title = element_text(size = 24),  # Tamanho específico para títulos dos eixos
      plot.title = element_text(size = 24)   # Tamanho específico para título do gráfico
    )
  
  print(p)
  
  # no comando acima, coord_equal() conserva a proporcionalidade entre os eixos
  # e assim o grafico nao sai distorcido
  p <- NULL
  df_1000 <- NULL
  dev.off()
}

gerar_grafico(df,"grafico.svg", "TREINO")

df2 <- data.frame(vUnitario = result.test[,1], predito = result.test[,2])
gerar_grafico(df2,"grafico.svg", "TESTE")

op <- par(mfrow = c(2, 2))
plot(modeloTreino, which = 1:4, cex = 1.2, pch = 20)


# aplicando as metricas
desempenho <- NULL
y.pred <- NULL


## calculando do erro
y.pred <- result.test[,2]
y.real <- real.val
# unindo as colunas
# y.pred contem as previsoes feitas pelo modelo e
# y.real contem os valores reais da variavel vUnitario. 
# Ao juntar essas duas colunas em uma unica matriz (dataframe), sera possivel 
# comparar e avaliar a precisao do modelo.

desempenho <- cbind(y.pred, y.real)
colnames(desempenho) <- c("pred_val", "real_val")
desempenho
print("Comparacao preditos pelo modelo Vs dados observados")
print(desempenho)
#real.val#valores observados

residuals <- (y.real - y.pred)
residuals
(residuals)^2

str(residuals)
# note que residuals é uma matriz numérica

MSE <- mean(residuals^2)
MAE <- mean(abs(residuals))
MAPE <- mean(abs(residuals)/abs(y.real))
RMSE <- sqrt(mean(residuals^2))

MSE
MAE
MAPE
RMSE

# Visualizando os conjuntos:
y.real
y.pred

# vide definicoes:
# MSE: penaliza erros grandes, nao usar somente esta metrica
# MAE: nao penaliza erros grandes, escolhe-se o menor MAE
# MAPE: admite interpretacao em percentual, escolhe-se o menor MAPE
# RMSE: melhor que MSE, escolhe-se o menor RMSE



# Função para calcular o MSE (Mean Squared Error)
mse <- function(y_real, y_pred) {
  return(mean((y_real - y_pred)^2))
}

# Função para calcular o MAE (Mean Absolute Error)
mae <- function(y_real, y_pred) {
  return(mean(abs(y_real - y_pred)))
}

# Função para calcular o MAPE (Mean Absolute Percentage Error)
mape <- function(y_real, y_pred) {
  mean(abs((y_real - y_pred) / y_real))
}

# Função para calcular o RMSE (Root Mean Squared Error)
rmse <- function(y_real, y_pred) {
  return(sqrt(mean((y_real - y_pred)^2)))
}


# Calculando as mÃ©tricas
mse_value <- mse(y.real, y.pred)      # Mean Squared Error
mae_value <- mae(y.real, y.pred)      # Mean Absolute Error
mape_value <- mape(y.real, y.pred)    # Mean Absolute Percentage Error
rmse_value <- rmse(y.real, y.pred)    # Root Mean Squared Error

# Mostrando os resultados
print(paste("MSE:", round(mse_value,3)))
print(paste("MAE:", round(mae_value,3)))
print(paste("MAPE:", round(mape_value,4)))
print(paste("RMSE:", round(rmse_value,3)))

