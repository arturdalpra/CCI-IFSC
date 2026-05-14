
# Artur Antonio Dal Pra
# Modelo Mamdani via WM
# Método Leave-One-Out Cross-Validation (LOOCV)

# O metodo WM trata-se de uma funcao interna que implementa o modelo proposto por
# L. X. Wang and J. M. Mendel, sendo usado para resolver tarefas de regressao

# Trata-se de pacote para aprendizado automático de regras 


# Este modelo teve por base o exemplo que esta no manual da biblioteca
# https://cran.r-project.org/web/packages/frbs/frbs.pdf

set.seed(123)

# alterando o diretorio de trabalho
setwd("E:/artur--/ESP-computa_cientifica/projetoIntegrador/modelos")

# carregando as bibliotecas usadas
library(frbs)

# carregando os dados
#?read.table
tabelaDePartida <- read.table("04-baseSaneada.txt", header=TRUE,sep="\t", na.strings="NA", dec=",", strip.white=TRUE)

#opcao sem setwd:
#tabelaDePartida <- read.table("E:/artur--/ESP-computa_cientifica/projetoIntegrador/modelos/04-baseSaneada.txt", header=TRUE,sep="/t", na.strings="NA", dec=",", strip.white=TRUE)

#View(tabelaDePartida)

tabelaDePartida$X <- NULL

# eliminando os espaços em branco
#tabelaDePartida$preco <- gsub("\\s+", "", tabelaDePartida$vUnitario, fixed = FALSE)
#str(tabelaDePartida)

# procurando NA:
which(is.na(tabelaDePartida$vUnitario))

str(tabelaDePartida)
head(tabelaDePartida)

range(tabelaDePartida$nVagas)
table(tabelaDePartida$nVagas)

# Filtro para manter no dataset somente nVagas diferente de zero
tabelaDePartida <- tabelaDePartida[tabelaDePartida$nVagas != 0, ]

# conferindo:
dim(tabelaDePartida)
#View(tabelaDePartida)



# Criando a tabela para aplicar o metodo WM
tabelaWM <- tabelaDePartida[, c(4,5,6,7,9)]

head(tabelaWM)
str(tabelaWM)
#View(tabelaWM)


# procurando valores missing
sum(is.na(tabelaWM))

# removendo elementos do dataset com valores missing
tabelaWM <- na.omit(tabelaWM)

# conferindo se deu certo
sum(is.na(tabelaWM))


library(caret) # para usar a funcao createDataPartition

n <- nrow(tabelaWM)  # nro total de observações

# Inicializando as variaveis de erro e a predicao
somaMSE <- 0
somaMAE <- 0
somaRMSE <- 0
somaMAPE <- 0
somaPredicao <- matrix(0, nrow = n, ncol = 1)

# Definindo o range para usar no FIS
# range.data <- matrix(c(min(tabelaWM$nDorm), max(tabelaWM$nDorm), 
#                        min(tabelaWM$nBWCs), max(tabelaWM$nBWCs),
#                        min(tabelaWM$nVagas), max(tabelaWM$nVagas), 
#                        min(tabelaWM$padrao), max(tabelaWM$padrao), 
#                        min(tabelaWM$aPriva), max(tabelaWM$aPriva),                        
#                        min(tabelaWM$idade), max(tabelaWM$idade), 
#                        min(tabelaWM$vUnitario), max(tabelaWM$vUnitario)), nrow=2)

range.data <- matrix(c(min(tabelaWM$nVagas), max(tabelaWM$nVagas),
                       min(tabelaWM$padrao), max(tabelaWM$padrao),
                       min(tabelaWM$aPriva), max(tabelaWM$aPriva),
                       min(tabelaWM$idade), max(tabelaWM$idade),
                       min(tabelaWM$vUnitario), max(tabelaWM$vUnitario)), nrow=2)

head(tabelaWM)



## Set the method and its parameters
method.type <- "WM"

control <- list(num.labels = 2, type.mf = "TRIANGLE", type.defuz = "WAM", type.tnorm = "MIN", type.snorm = "MAX", type.implication.func = "ZADEH", name="Trindade70") 

# 2 termos linguísticos para coincidir com as possibilidades de nVagas




#num.labels = 5 significa 5 termos linguísticos
#type.mf = TRIANGLE ou GAUSSIAN ou TRAPEZOID ou SIGMOID ou BELL
#type.defuz = "WAM" método da média ponderada
#           = MEAN.MAX a média das máximas
#           = COG centro de gravidade


#tabelaWMtotal <- tabelaWM[,c("nDorm", "nBWCs", "nVagas", "padrao", "aPriva", "idade", "vUnitario")]

tabelaWMtotal <- tabelaWM[,c("nVagas", "padrao", "aPriva", "idade", "vUnitario")]

str(tabelaWM)

for (i in 1:n) {

  data.train <- NULL
  data.test <- NULL
  
  # Dividindo o dataset em conjunto de treino e teste
  data.train <- tabelaWMtotal[-i,] #todos os dados, exceto o dado do loop

  data.fit <- data.train[, 1 : 4] #tem 4 variaveis independentes
  
  data.tst <- tabelaWMtotal[i,1:4,drop=FALSE] #somente o dado do loop
  #como o teste sera apenas uma linha, o drop garante que nao se torne 
  #um vetor, mas que continue sendo um dataframe

  real.val <- matrix(tabelaWMtotal[i, 5], ncol = 1)#valor real da variável dependente
  
  #View(control)
  ## Generate fuzzy model
  object <- frbs.learn(data.train, range.data, method.type, control)
#summary(object)
  #View(object)
  options(max.print = 10000)  # Defina um valor maior que o número de linhas que você espera
 # plotMF(object) #redimensionar para ter espaço para caber a plotagem
  #print(object)
  # Agora faça o summary novamente
  # summary(object)
  
  # Depois de visualizar o summary, poderei retornar o valor original de max.print se desejar
  #options(max.print = 1000) 
  
  ## ajuste do modelo usando dados de treino 
  result.fit <- predict(object, data.fit)

  ## predicao com os dados de teste
  result.test <- predict(object, data.tst)

 # Acumulando as predições
  somaPredicao[i] <- somaPredicao[i] + result.test
  
  # resíduos
  residuals <- real.val - result.test
 
  #métricas
 MSE <- mean(residuals^2)
 MAE <- mean(abs(residuals))
 MAPE <- mean(abs(residuals)/abs(real.val))
 RMSE <- sqrt(mean(residuals^2))

 # Acumulando as metricas dentro do loop
 somaMSE <- somaMSE + MSE
 somaMAE <- somaMAE + MAE
 somaRMSE <- somaRMSE + RMSE
 somaMAPE <- somaMAPE + MAPE
 
}

#summary(object)
#View(somaPredicao)

# Predição média
predicao_media <- matrix(0, nrow = n, ncol = 1)
for (i in 1:n) {
 predicao_media[i] <- mean(somaPredicao[i])
 
}



#View(predicao_media)

# Calculando as medias das metricas
MSE_medio <- somaMSE / n
MAE_medio <- somaMAE / n
RMSE_medio <- somaRMSE / n
MAPE_medio <- somaMAPE / n



# Exibindo os resultados
err <-NULL
err <- c(MSE_medio, MAE_medio, RMSE_medio, MAPE_medio)
names(err) <- c("MSE", "MAE", "RMSE", "MAPE")

# analisando o último modelo calculado (02OUT24)
print(object)

print("Modelo: média das métricas de erro (LOOCV):")
print(err)

# vide nomenclatura abaixo
# MSE: penaliza erros grandes, nao usar somente esta metrica
# MAE: nao penaliza erros grandes, escolhe-se o menor MAE
# MAPE: admite interpretacao em percentual, escolhe-se o menor MAPE
# RMSE: melhor que MSE, escolhe-se o menor RMSE

MSE_medio
MAE_medio
MAPE_medio
RMSE_medio


#Orientação 15AGO24.
#Obter os resultados individuais (de cada iteração). 
#Registrar qual é o elemento de teste x valor_do_erro (rastreabilidade).
#Trabalhar com o histograma dos erros, em número ímpar.
#A média pode enganar.

# 19SET24 (quinta): gerando gráficos comparativos
## valores calculados: result.fit
## valores observados: tabelaWMtotal[-i,7]
##
### Criando matriz para posteriormente ordenar e gerar o gráfico:
### Criando a primeira coluna com números sequenciais de 1 até o comprimento dos dados
### Criando a segunda coluna, com os valores observados
### Criando a terceira coluna com os valores calculados
### Combinando as colunas em uma matriz


   # alterando para corrigir para predição média em 02OUT24
   result_matriz <- cbind(1:(nrow(result.fit)),  tabelaWMtotal[-i, 5], predicao_media[-i,1])
   # antes:    result_matriz <- cbind(1:(nrow(result.fit)),  tabelaWMtotal[-i, 7], result.fit)
   
   
   #View(result_matriz)
   
   ### Exibindo a matriz
   print(result_matriz)

### Ordenando a matriz com base na segunda coluna (tabelaWMtotal[-i, 7]) para gerar o gráfico
   matriz_ordenada_observados <- result_matriz[order(result_matriz[, 2]), ]
### Exibindo a matriz ordenada
#   View(matriz_ordenada_observados)
 #  View(matriz_ordenada_observados)
   par(mfrow = c(1, 1))
   plot(matriz_ordenada_observados[,2], matriz_ordenada_observados[,3], 
        xlab = "Valores Observados", 
        ylab = "Valores Calculados", 
        main = "Gráfico de Valores Observados vs Calculados",
        pch = 19,       # Define o tipo de ponto
        col = "blue",
        asp = 1,
        xlim = c(4000, max(tabelaWMtotal[-i, 5])),  # Limites para o eixo x
        ylim = c(4000, max(predicao_media[-i,1])))            # Limites para o eixo y)   # Cor dos pontos
   
   # Adicionar uma linha diagonal com inclinação 1 e intercepto 0
   abline(0, 1, col = "red", lwd = 2)  # lwd = espessura da linha  
   
   # Adicionar grid tracejado 
   grid(nx = NULL, ny = NULL, 
        col = "gray",      # Cor das linhas do grid
        lty = "dashed",    # Linhas tracejadas
        lwd = 0.5,         # Espessura das linhas
        equilogs = TRUE)   # Mantém a proporção igual nos eixos x e y

   #impressão das funções
   object <- frbs.learn(data.train, range.data, method.type, control)
   summary(object)
   #View(object)
   options(max.print = 10000)  # Defina um valor maior que o número de linhas que você espera
   plotMF(object) #redimensionar para ter espaço para caber a plotagem
   summary(object)
   
   