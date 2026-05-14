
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

# conferindo:
dim(tabelaDePartida)
#View(tabelaDePartida)

table(tabelaDePartida$padrao)

str(tabelaDePartida)

# vUnitario

plot(tabelaDePartida$nDorm, tabelaDePartida$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: nDorm", ylab = "Eixo Y: vUnitario", main = "Grafico de Linha")
text(tabelaDePartida$nDorm, tabelaDePartida$vUnitario, labels = seq_along(tabelaDePartida$nDorm), 
     pos = 4, cex = 0.8, col = "red")

table(tabelaDePartida$nDorm)
plot(table(tabelaDePartida$nDorm))

# idade

plot(tabelaDePartida$idade, tabelaDePartida$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: idade", ylab = "Eixo Y: vUnitario", main = "Grafico de Linha")
text(tabelaDePartida$idade, tabelaDePartida$vUnitario, labels = seq_along(tabelaDePartida$idade), 
     pos = 4, cex = 0.8, col = "red")

table(tabelaDePartida$idade)
plot(table(tabelaDePartida$idade))

# aPriva

plot(tabelaDePartida$aPriva, tabelaDePartida$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: aPriva", ylab = "Eixo Y: vUnitario", main = "Grafico de Linha")
text(tabelaDePartida$aPriva, tabelaDePartida$vUnitario, labels = seq_along(tabelaDePartida$aPriva), 
     pos = 4, cex = 0.8, col = "red")

table(tabelaDePartida$aPriva)
plot(table(tabelaDePartida$aPriva))

summary(tabelaDePartida$idade)

# aPriva vs idade
plot(tabelaDePartida$aPriva, tabelaDePartida$idade, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: aPriva", ylab = "Eixo Y: idade", main = "Grafico de Linha")
text(tabelaDePartida$aPriva, tabelaDePartida$idade, labels = seq_along(tabelaDePartida$idade), 
     pos = 4, cex = 0.8, col = "red")

table(tabelaDePartida$aPriva)
plot(table(tabelaDePartida$aPriva))


# nBWCs

plot(tabelaDePartida$nBWCs, tabelaDePartida$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: nBWCs", ylab = "Eixo Y: vUnitario", main = "Grafico de Linha")
text(tabelaDePartida$nBWCs, tabelaDePartida$vUnitario, labels = seq_along(tabelaDePartida$nBWCs), 
     pos = 4, cex = 0.8, col = "red")

table(tabelaDePartida$nBWCs)
plot(table(tabelaDePartida$nBWCs))


tabelaDePartida$nVagas

plot(tabelaDePartida$nVagas, tabelaDePartida$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: nVagas", ylab = "Eixo Y: vUnitario", main = "Grafico de Linha")
text(tabelaDePartida$nVagas, tabelaDePartida$vUnitario, labels = seq_along(tabelaDePartida$nVagas), 
     pos = 4, cex = 0.8, col = "red")

table(tabelaDePartida$nVagas)
plot(table(tabelaDePartida$nVagas))


# Filtros:
# nBWCs = 4
# aPriva > 131
# nDorm = 4


hist(tabelaDePartida$vUnitario, 
     breaks = 15,
     main = "Histograma de tabelaDePartida$vUnitario", 
     xlab = "valUnitario", 
     ylab = "Frequência", 
     col = "blue", 
     border = "black")


# Criando a tabela para aplicar o metodo WM
str(tabelaDePartida)
tabelaWM <- NULL

tabelaWM <- tabelaDePartida[, c(1,6,7,9)] # nDorm, aPriva, idade, vUnitario


tabelaWM <- tabelaWM[tabelaWM$vUnitario <= 12000, ]



#tabelaWM <- NULL
head(tabelaWM)
str(tabelaWM)
#View(tabelaWM)

# explorando aPriva
table(tabelaWM$aPriva)

# Agrupar a variável aPriva em 7 classes
tabelaWM$classes_aPriva <- cut(tabelaWM$aPriva, 
                               breaks = 7, 
                               labels = paste("Classe", 1:7), 
                               include.lowest = TRUE)

# Contar as ocorrências em cada classe
frequencias <- table(tabelaWM$classes_aPriva)

# Exibir as frequências
print(frequencias)

plot(frequencias)

tabelaWM <- tabelaWM[tabelaWM$aPriva < 131, ]




hist(tabelaWM$vUnitario, 
     breaks = 15,
     main = "Histograma de tabelaWM$vUnitario", 
     xlab = "valUnitario", 
     ylab = "Frequência", 
     col = "blue", 
     border = "black")


# Explorando os dados:

str(tabelaWM)




plot(tabelaWM$idade, tabelaWM$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: idade", ylab = "Eixo Y: unitario", main = "Grafico de Linha")
# Adicionar os números dos elementos ao lado dos pontos
text(tabelaWM$idade, tabelaWM$vUnitario, labels = seq_along(tabelaWM$idade), 
     pos = 4, cex = 0.8, col = "red")

plot(tabelaWM$nDorm, tabelaWM$vUnitario, type = "p", col = "blue", lwd = 2, 
     xlab = "Eixo X: nDorm", ylab = "Eixo Y: vUnitario", main = "Grafico de Linha")
text(tabelaWM$nDorm, tabelaWM$vUnitario, labels = seq_along(tabelaWM$idade), 
     pos = 4, cex = 0.8, col = "red")



# Removendo de tabelaWM os elementos 64,43,29,24,10,8
tabelaWM <- tabelaWM[-c(61, 40, 36, 26, 21, 10, 9), ]



hist(tabelaWM$vUnitario, 
     breaks = 15,
     main = "Histograma de tabelaWM$vUnitario", 
     xlab = "valUnitario", 
     ylab = "Frequência", 
     col = "blue", 
     border = "black")



# MANTENDO 2/3 dos elementos com vUnitario entre 8000 e 8500
# filtrando:
subset_vUnitario <- tabelaWM[tabelaWM$vUnitario >= 8000 & tabelaWM$vUnitario <= 8500, ]

# Determinar o número de elementos a manter (1/2)
n_manter <- floor(1/2 * nrow(subset_vUnitario))

# Fazer o sorteio aleatório de 1/2 dos elementos
indices_sorteados <- sample(seq_len(nrow(subset_vUnitario)), size = n_manter)

# Criar uma nova tabela com os 1/2 sorteados
subset_sorteado <- subset_vUnitario[indices_sorteados, ]

# Substituir na tabela original os valores sorteados
tabelaWM <- rbind(
  tabelaWM[tabelaWM$vUnitario < 8000 | tabelaWM$vUnitario > 8500, ],  # Manter fora do intervalo
  subset_sorteado  # Adicionar os sorteados
)


hist(tabelaWM$vUnitario, 
     breaks = 15,
     main = "Histograma de tabelaWM$vUnitario", 
     xlab = "valUnitario", 
     ylab = "Frequência", 
     col = "blue", 
     border = "black")




# Cria uma tabela de contagem das combinações entre tabelaWM$nDorm e tabelaWM$idade
contagem <- table(tabelaWM$nDorm, tabelaWM$idade)

# Carregar a biblioteca para gerar o heatmap
library(ggplot2)

# Converter a tabela de contagem para um data frame adequado
df_contagem <- as.data.frame(as.table(contagem))

# Gerar o heatmap usando ggplot2
ggplot(df_contagem, aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(x = "Padrão", y = "Idade", fill = "Frequência") +
  ggtitle("Heatmap de Padrão vs Idade") +
  theme_minimal()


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

str(tabelaWM)
# Definindo o range para usar no FIS
# range.data <- matrix(c(min(tabelaWM$nDorm), max(tabelaWM$nDorm), 
#                        min(tabelaWM$nBWCs), max(tabelaWM$nBWCs),
#                        min(tabelaWM$nVagas), max(tabelaWM$nVagas), 
#                        min(tabelaWM$padrao), max(tabelaWM$padrao), 
#                        min(tabelaWM$aPriva), max(tabelaWM$aPriva),                        
#                        min(tabelaWM$idade), max(tabelaWM$idade), 
#                        min(tabelaWM$vUnitario), max(tabelaWM$vUnitario)), nrow=2)

range.data <- matrix(c(min(tabelaWM$aPriva), max(tabelaWM$aPriva),
                       min(tabelaWM$idade), max(tabelaWM$idade),
                       min(tabelaWM$vUnitario), max(tabelaWM$vUnitario)), nrow=2)

head(tabelaWM)



## Set the method and its parameters
method.type <- "WM"

control <- list(num.labels = 2, type.mf = "GAUSSIAN", type.defuz = "WAM", type.tnorm = "MIN", type.snorm = "MAX", type.implication.func = "ZADEH", name="Trindade70") 

#num.labels = 5 significa 5 termos linguísticos
#type.mf = TRIANGLE ou GAUSSIAN ou TRAPEZOID ou SIGMOID ou BELL
#type.defuz = "WAM" método da média ponderada
#           = MEAN.MAX a média das máximas
#           = COG centro de gravidade


#tabelaWMtotal <- tabelaWM[,c("nDorm", "nBWCs", "nVagas", "padrao", "aPriva", "idade", "vUnitario")]

tabelaWMtotal <- NULL
tabelaWMtotal <- tabelaWM[,c("aPriva", "idade", "vUnitario")]

str(tabelaWMtotal)

for (i in 1:n) {

  data.train <- NULL
  data.test <- NULL
  
  # Dividindo o dataset em conjunto de treino e teste
  data.train <- tabelaWMtotal[-i,] #todos os dados, exceto o dado do loop

  data.fit <- data.train[, 1 : 2] #tem 3 variaveis independentes
  
  data.tst <- tabelaWMtotal[i,1:2,drop=FALSE] #somente o dado do loop
  #como o teste sera apenas uma linha, o drop garante que nao se torne 
  #um vetor, mas que continue sendo um dataframe

  real.val <- matrix(tabelaWMtotal[i, 3], ncol = 1)#valor real da variável dependente
  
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

str(tabelaWM)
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
   result_matriz <- cbind(1:(nrow(result.fit)),  tabelaWMtotal[-i, 3], predicao_media[-i,1])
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
        xlim = c(4000, max(tabelaWMtotal[-i, 3])),  # Limites para o eixo x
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
   
   
   