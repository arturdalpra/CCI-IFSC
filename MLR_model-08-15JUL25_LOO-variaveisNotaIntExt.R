
# Modelo MLR
# Artur Antonio Dal Pra
# LOO

# atualizacoes relevantes
# dados embarabalhados (sample), visto que havia ordenação na base amostral
# cálculo das métricas funcionando
# genérico: divisão treino x teste

# MLR_model-06-06NOV24_LOO.R
# A partir desta versão utiliza-se a base amostral sem studio e sem elementos de idade = 1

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


tabelaEntrada$X <- NULL

# eliminando os espaços em branco
#tabelaDePartida$preco <- gsub("\\s+", "", tabelaDePartida$vUnitario, fixed = FALSE)
str(tabelaEntrada)

# procurando NA:
which(is.na(tabelaEntrada$vUnitario))

str(tabelaEntrada)
#View(tabelaDePartida)
tabelaEntrada$Elemento <- NULL
tabelaEntrada$nBWCs <- NULL
tabelaEntrada$ano <- NULL
tabelaEntrada$preco <- NULL

tabelaEntrada$renda <- as.numeric(tabelaEntrada$renda)

str(tabelaEntrada)
tabelaEntrada$nDorm <- as.numeric(tabelaEntrada$nDorm)
tabelaEntrada$nSuites <- as.numeric(tabelaEntrada$nSuites)
tabelaEntrada$nVagas <- as.numeric(tabelaEntrada$nVagas)


# Criando a tabela para aplicar o metodo MLR
tabelaMLR <- tabelaEntrada[, c(1,2,3,4,5,6,7,8)]
# 1-nDorm, 2-nSuites, 3-nVagas, 4-tipologia, 5-renda, 6-aPriva, 7-idade, 8-vUnitario
tabelaMLR <- na.omit(tabelaMLR) # removendo elementos do dataset com valores missing

head(tabelaMLR)
str(tabelaMLR)
#View(tabelaMLR)


# procurando valores missing
sum(is.na(tabelaMLR))

# conferindo se deu certo
sum(is.na(tabelaMLR))

########################## PREPARANDO NOTAS ##########################

# Pesos atribuídos a cada variável pela correlação
peso_dormitorios <- (cor(tabelaMLR$nDorm, tabelaMLR$vUnitario))
peso_dormitorios
peso_tipologia <- abs(cor(tabelaMLR$tipologia, tabelaMLR$vUnitario))
peso_tipologia
peso_vagas <- abs(cor(tabelaMLR$nVagas, tabelaMLR$vUnitario))
peso_vagas
peso_renda <- abs(cor(tabelaMLR$renda, tabelaMLR$vUnitario))
peso_renda


#Padronização das variáveis quantitativas categóricas
tabelaMLR$nDorm_pad <- (tabelaMLR$nDorm - mean(tabelaMLR$nDorm)) / sd(tabelaMLR$nDorm)
tabelaMLR$nDorm_pad
tabelaMLR$nVagas_pad <- (tabelaMLR$nVagas - mean(tabelaMLR$nVagas)) / sd(tabelaMLR$nVagas)


# Normalização MIN-MÁX das variáveis
tabelaMLR$tipologia_norm <- (tabelaMLR$tipologia - min(tabelaMLR$tipologia)) / (max(tabelaMLR$tipologia) - min(tabelaMLR$tipologia))
tabelaMLR$renda_norm <- (tabelaMLR$renda - min(tabelaMLR$renda)) / (max(tabelaMLR$renda) - min(tabelaMLR$renda))

# Cálculo da NOTA: abordagem da soma
tabelaMLR$NOTA1_soma <- (
  tabelaMLR$nDorm * peso_dormitorios +
    tabelaMLR$nVagas * peso_vagas
)
tabelaMLR$NOTA1_soma

tabelaMLR$NOTA2_soma <- (
  tabelaMLR$tipologia * peso_tipologia +
    tabelaMLR$renda * peso_renda
)

# Cálculo da NOTA: abordagem da multiplicação
tabelaMLR$NOTA1_mult <- (
  tabelaMLR$nDorm^peso_dormitorios *
    tabelaMLR$nVagas^peso_vagas
)

tabelaMLR$NOTA2_mult <- (
  tabelaMLR$tipologia^peso_tipologia *
    tabelaMLR$renda^peso_renda
)




# Instalar o pacote randomForest (se ainda não instalado)
# install.packages("randomForest")
library(randomForest)

# Random RANDOM FOREST => Ajustando o modelo Random Forest
rf_model <- randomForest(vUnitario ~ nDorm + tipologia + renda + nVagas + aPriva + idade, data = tabelaMLR)

# Random RANDOM FOREST => importancia das variaveis
var_importance <- importance(rf_model)
var_importance

# Random RANDOM FOREST => Exibicao da matriz de importancia
print(var_importance)

# Random RANDOM FOREST => Extração da importância das variáveis
peso_dormitorios <- var_importance["nDorm", "IncNodePurity"]
peso_tipologia <- var_importance["tipologia", "IncNodePurity"]
peso_vagas <- var_importance["nVagas", "IncNodePurity"]
peso_renda <- var_importance["renda", "IncNodePurity"]

# Random RANDOM FOREST => Cálculo da NOTA usando os pesos derivados da importância
tabelaMLR$NOTA1_randomForest <- (
  tabelaMLR$nDorm * peso_dormitorios +
    tabelaMLR$nVagas * peso_vagas
)

tabelaMLR$NOTA2_randomForest <- (
  tabelaMLR$tipologia * peso_tipologia +
    tabelaMLR$renda * peso_renda
)

# Exibir as primeiras linhas da nova coluna "NOTA"
head(tabelaMLR$NOTA_randomForest)



dados_para_treino <- data.frame(
  nota1 = tabelaMLR$NOTA1_randomForest,
  nota2 = tabelaMLR$NOTA2_randomForest,
  aPriva = tabelaMLR$aPriva,                   
  idade = tabelaMLR$idade,
  vUnitario = tabelaMLR$vUnitario
)


par(mfrow=c(2,1))

plot(dados_para_treino$nota1, dados_para_treino$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: nota1", ylab = "Eixo Y: valor unitário", main = "Gráfico de dispersão")
# Adicionar os numeros dos elementos ao lado dos pontos
text(dados_para_treino$nota1, dados_para_treino$vUnitario, labels = seq_along(dados_para_treino$nota1), 
     pos = 4, cex = 0.8, col = "red")


plot(dados_para_treino$nota2, dados_para_treino$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: nota2", ylab = "Eixo Y: valor unitário", main = "Gráfico de dispersão")
# Adicionar os numeros dos elementos ao lado dos pontos
text(dados_para_treino$nota2, dados_para_treino$vUnitario, labels = seq_along(dados_para_treino$nota2), 
     pos = 4, cex = 0.8, col = "red")



########################## DEFINICAO DAS METRICAS ##########################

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

# Função para calcular o MAPE
mape <- function(y_real, y_pred) {
  mean(abs((y_real - y_pred) / y_real))
}

# Função para calcular o RMSE (Root Mean Squared Error)
rmse <- function(y_real, y_pred) {
  return(sqrt(mean((y_real - y_pred)^2)))
}



########################## PREPARANDO FIS ##########################

str(tabelaMLR)
head(tabelaMLR)

#tabelaWMtotal <- tabelaMLR[,c("nDorm", "nBWCs", "nVagas", "tipologia", "aPriva", "idade", "vUnitario")]
dados_para_treino <- NULL
dados_para_treino <- data.frame(
  nota1 = tabelaMLR$NOTA1_randomForest,
  nota2 = tabelaMLR$NOTA2_randomForest,
  aPriva = tabelaMLR$aPriva,                   
  idade = tabelaMLR$idade,
  vUnitario = tabelaMLR$vUnitario
)

#dados_para_treino <- NULL
head(dados_para_treino)

# Definindo o range para usar no modelo
range.data <- matrix(c(min(dados_para_treino$nota1), max(dados_para_treino$nota1), 
                       min(dados_para_treino$nota2), max(dados_para_treino$nota2),                        
                       min(dados_para_treino$aPriva), max(dados_para_treino$aPriva),                        
                       min(dados_para_treino$idade), max(dados_para_treino$idade), 
                       min(dados_para_treino$vUnitario), max(dados_para_treino$vUnitario)), nrow=2)

# procurando valores missing
sum(is.na(dados_para_treino))



# removendo elementos do dataset com valores missing
#dados_para_treino <- na.omit(dados_para_treino)


# conferindo se deu certo
sum(is.na(dados_para_treino))


head(dados_para_treino)





# Inicializando as variaveis de erro e a predicao
somaMSE <- 0
somaMAE <- 0
somaRMSE <- 0
somaMAPE <- 0
predicao <- matrix(0, nrow = nrow(dados_para_treino), ncol = 1)
str(predicao)




head(dados_para_treino)

########################## LOOP PARA O LOO ########################## Linha 275

for (i in 1:nrow(dados_para_treino)) {
  data.train <- NULL
  data.test <- NULL
  
  # Dividindo o dataset em conjunto de treino e teste
  data.train <- dados_para_treino[-i,] #todos os dados, exceto o dado do loop
  data.train <- na.omit(data.train)
  dim(data.train)
  #data.train é um dataframe que contém os dados de treino
  str(data.train)
  #data.fit <- data.train[, 1 : 6] #tem 6 variáveis independentes e não tem a saída
  #head(data.fit)
  #str(data.fit)
  #data.fit <- na.omit(data.fit)
  
  data.tst <- dados_para_treino[i,1:4,drop=FALSE] #somente o dado do loop
  #como o teste sera apenas uma linha, o drop garante que nao se torne 
  #um vetor contendo os dados para predicao (continua sendo um dataframe)
  #data.tst <- na.omit(data.tst)
  data.tst

  real.val <- matrix(dados_para_treino[i, 5], ncol = 1)#valor real da variável dependente
  real.val # eh uma matriz numérica com apenas um elemento
  str(real.val)
  
  str(data.train)
  modeloTreino <- lm(vUnitario ~ nota1 + nota2 + aPriva + idade, data = dados_para_treino)
  summary(modeloTreino)

  # p-valor das Var Independ todos conforme NBR 14.653-2

  ## predicao com o UNICO dado de teste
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


########################## RESULTADOS POS LOOP ##########################



# Exibe o resultado das predicoes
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



########################## GRAFICOS ##########################
par(mfrow=c(1,1))

# COMPARACAO GRAFICA PELA ADERENCIA A BISSETRIZ 
# Criando data frame com os valores observados e preditos
df <- data.frame(vUnitario = real.val, predito = y.pred)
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

# como é LOO, então não houve partição com dados de teste e não faz sentido 
# falar sobre df2 e muito menos falar sobre geração de gráficos de TESTE

