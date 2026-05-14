
# Modelo MLR
# Artur Antonio Dal Pra
# LOO

# atualizacoes relevantes
# dados embarabalhados (sample), visto que havia ordenação na base amostral
# calculo das metricas funcionando
# generico: divisao treino x teste

# MLR_model-07-14NOV24_LOO.R
# A partir desta versao utiliza-se a base amostral sem studio e sem elementos de idade = 1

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
tabelaEntrada <- NULL
tabelaEntrada <- tabelaCarregada[sample(nrow(tabelaCarregada)), ]
head(tabelaEntrada)

# para verificar se leu o arquivo corretamente
dim(tabelaEntrada)  # ok, 71 linhas de dados e 12 colunas (cabecalho nao conta)

str(tabelaEntrada)
tabelaEntrada$renda <- as.numeric(tabelaEntrada$renda)

summary(tabelaEntrada)

# Excluindo variaveis desnecessarias

#tabelaEntrada$nDorm <- NULL
tabelaEntrada$Elemento <-NULL
tabelaEntrada$nSuites <- NULL
tabelaEntrada$X <- NULL
tabelaEntrada$nBWCs <- NULL
#tabelaEntrada$idade <- NULL
tabelaEntrada$preco <- NULL
tabelaEntrada$ano <- NULL
tabelaEntrada$residuos_padronizados <- NULL
tabelaEntrada$classes <- NULL

str(tabelaEntrada)
dim(tabelaEntrada)

par(mfrow=c(1,1))

plot(tabelaEntrada$aPriva, tabelaEntrada$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: área privativa", ylab = "Eixo Y: valor unitário", main = "Gráfico de dispersão")
# Adicionar os números dos elementos ao lado dos pontos
text(tabelaEntrada$aPriva, tabelaEntrada$vUnitario, labels = seq_along(tabelaEntrada$aPriva), 
     pos = 4, cex = 0.8, col = "red")


plot(tabelaEntrada$renda, tabelaEntrada$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: renda", ylab = "Eixo Y: valor unitÃ¡rio", main = "GrÃ¡fico de dispersÃ£o")
# Adicionar os nÃºmeros dos elementos ao lado dos pontos
text(tabelaEntrada$renda, tabelaEntrada$vUnitario, labels = seq_along(tabelaEntrada$renda), 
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

dim(tabelaEntrada)


#library(caret) # para usar a funcao createDataPartition

str(tabelaEntrada)

# nÃ£o transformei
#tabelaEntrada$log_nDorm = log(tabelaEntrada$nDorm)
#tabelaEntrada$log_nBWCs = log(tabelaEntrada$nBWCs)
#tabelaEntrada$exp_nVagas = exp(tabelaEntrada$nVagas)
#tabelaEntrada$inv_aPriva = 1/(tabelaEntrada$aPriva)




dim(tabelaEntrada)
head(tabelaEntrada)


# vide definicoes:
# MSE: penaliza erros grandes, nao usar somente esta metrica
# MAE: nao penaliza erros grandes, escolhe-se o menor MAE
# MAPE: admite interpretacao em percentual, escolhe-se o menor MAPE
# RMSE: melhor que MSE, escolhe-se o menor RMSE

# Funcao para calcular o MSE (Mean Squared Error)
mse <- function(y_real, y_pred) {
  return(mean((y_real - y_pred)^2))
}

# Funcao para calcular o MAE (Mean Absolute Error)
mae <- function(y_real, y_pred) {
  return(mean(abs(y_real - y_pred)))
}

# Definindo a funcao para calcular o MAPE
mape <- function(y_real, y_pred) {
  mean(abs((y_real - y_pred) / y_real))
}

# Funcao para calcular o RMSE (Root Mean Squared Error)
rmse <- function(y_real, y_pred) {
  return(sqrt(mean((y_real - y_pred)^2)))
}

str(tabelaEntrada)

# Criar o dataframe 'data.train' com as variÃ¡veis na ordem desejada
dados_para_treino <- data.frame(
  nDorm = tabelaEntrada$nDorm,
  nVagas = tabelaEntrada$nVagas,
  tipologia = tabelaEntrada$tipologia,
  renda = tabelaEntrada$renda,
  aPriva = tabelaEntrada$aPriva,
  idade = tabelaEntrada$idade,
  vUnitario = tabelaEntrada$vUnitario
)


# dados_para_treino <- data.frame(
#   log_nDorm = tabelaEntrada$log_nDorm,
#   log_nBWCs = tabelaEntrada$log_nBWCs,
#   exp_nVagas = tabelaEntrada$exp_nVagas,
#   renda = tabelaEntrada$renda,
#   inv_aPriva = tabelaEntrada$inv_aPriva,
#   idade = tabelaEntrada$idade,
#   vUnitario = tabelaEntrada$vUnitario
# )

# Exibir as primeiras linhas de 'data.train' para verificar
head(dados_para_treino)



# Inicializando as variÃ¡veis de erro e a prediÃ§Ã£o
somaMSE <- 0
somaMAE <- 0
somaRMSE <- 0
somaMAPE <- 0
predicao <- matrix(0, nrow = nrow(dados_para_treino), ncol = 1)
str(predicao)

########################## LOOP PARA O LOO ##########################

for (i in 1:nrow(dados_para_treino)) {
  data.train <- NULL
  data.test <- NULL
  
  # Dividindo o dataset em conjunto de treino e teste
  data.train <- dados_para_treino[-i,] #todos os dados, exceto o dado do loop
  data.train <- na.omit(data.train)
  dim(data.train)
  #data.train eh um dataframe que contém os dados de treino
  str(data.train)
  #data.fit <- data.train[, 1 : 6] #tem 6 variáveis independentes e não tem a saída
  #head(data.fit)
  #str(data.fit)
  #data.fit <- na.omit(data.fit)
  
  data.tst <- dados_para_treino[i,1:6,drop=FALSE] #somente o dado do loop
  #como o teste sera apenas uma linha, o drop garante que nao se torne 
  #um vetor contendo os dados para prediÃ§Ã£o (continua sendo um dataframe)
  #data.tst <- na.omit(data.tst)
  data.tst

  real.val <- matrix(dados_para_treino[i, 7], ncol = 1)#valor real da variÃ¡vel dependente
  real.val # Ã© uma matriz numÃ©rica com apenas um elemento
  str(real.val)
  
  str(data.train)
  modeloTreino <- lm(vUnitario ~ nDorm + nVagas + tipologia + renda + aPriva + idade, data = dados_para_treino)
  summary(modeloTreino)

  # p-valor das Var Independ todos conforme NBR 14.653-2

  ## predicao com O UNICO dado de teste
  y.pred <- predict(modeloTreino, data.tst)
  y.pred
  
  # Acumula a soma da predicao
  predicao[i] <- y.pred
  predicao
  
  # resíduos
  residuals <- real.val - y.pred
  residuals
  
  # Calculando as métricas
  mse_value <- mse(real.val, y.pred)      # Mean Squared Error
  mae_value <- mae(real.val, y.pred)      # Mean Absolute Error
  mape_value <- mape(real.val, y.pred)    # Mean Absolute Percentage Error
  rmse_value <- rmse(real.val, y.pred)    # Root Mean Squared Error
  
  # Mostrando os resultados
  print(paste("Resultado para elemento", i))
  print(paste("MSE:", round(mse_value,3)))
  print(paste("MAE:", round(mae_value,3)))
  print(paste("MAPE:", round(mape_value,4)))
  print(paste("RMSE:", round(rmse_value,3)))
  print("--------------------------------")
  
  # Acumulando as metricas dentro do loop
  somaMSE <- somaMSE + mse_value
  somaMAE <- somaMAE + mae_value
  somaMAPE <- somaMAPE + mape_value
  somaRMSE <- somaRMSE + rmse_value
  
} #END FOR


summary(modeloTreino)

# Exibe o resultado das predições
print(predicao)

# Exibindo os resultados
head(dados_para_treino$vUnitario)
head(predicao)

# Converte dados_para_treino$vUnitario para uma matriz com 1 coluna
vUnitario_matriz <- matrix(dados_para_treino$vUnitario, ncol = 1)
vUnitario_matriz

# Verificar o resultado
head(vUnitario_matriz)

real.val <- NULL
real.val <- vUnitario_matriz
real.val

y.pred <- NULL
y.pred <- predicao
y.pred

# Criar uma matriz para armazenar real.val e y.pred
matriz_resultados <- matrix(nrow = length(real.val), ncol = 2)
colnames(matriz_resultados) <- c("real.val", "y.pred")

# Preencher a matriz com os valores reais e preditos
matriz_resultados[, 1] <- real.val
matriz_resultados[, 2] <- y.pred

# Exibir a matriz para verificar
print(matriz_resultados)

mse_value <- mse(real.val, y.pred)      # Mean Squared Error
mae_value <- mae(real.val, y.pred)      # Mean Absolute Error
mape_value <- mape(real.val, y.pred)    # Mean Absolute Percentage Error
rmse_value <- rmse(real.val, y.pred)    # Root Mean Squared Error

# Mostrando os resultados
print(paste("MSE:", round(mse_value,3)))
print(paste("MAE:", round(mae_value,3)))
print(paste("MAPE:", round(mape_value,4)))
print(paste("RMSE:", round(rmse_value,3)))

########################## GRAPHS ##########################
par(mfrow=c(1,1))

# COMPARACAO GRAFICA PELA ADERENCIA A BISSETRIZ 
# Criando data frame com os valores observados e preditos
df <- data.frame(vUnitario = real.val, predito = y.pred)
df

# criando o grafico de dispersao: observados x preditos, com o nro do elemento
# PODER DE PREDICAO DO MODELO
library(ggplot2)
ggplot(df, aes(x = vUnitario, y = predito)) +
  geom_point(color = "blue") +
  labs(x = "Preço unitário observado", y = "Preço unitário predito") +
  ggtitle("LOO: Preços observados x preditos") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  geom_text(aes(label = rownames(df)), hjust = -0.2, vjust = 0.5) + coord_equal()+theme_bw()

# no comando acima, coord_equal() conserva a proporcionalidade entre os eixos
# e assim o grafico nao sai distorcido 


#View(df)


# Ordena o dataframe 'df' pela coluna 'vUnitario' do menor para o maior
df_ordenado <- df[order(df$vUnitario), ]

# Verificar o resultado
head(df_ordenado)

par(mfrow = c(1, 1))

ggplot(df_ordenado, aes(x = vUnitario, y = predito)) +
  geom_point(color = "blue") +
  labs(x = "Preco unitário observado", y = "Preco unitário predito") +
  ggtitle("MLR LOO: Preços observados x preditos") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  geom_text(aes(label = rownames(df)), hjust = -0.2, vjust = 0.5) + coord_equal()

