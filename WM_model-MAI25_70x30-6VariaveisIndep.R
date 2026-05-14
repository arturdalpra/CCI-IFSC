
# Artur Antonio Dal Pra
# Modelo Mamdani via WM
# Treino 70% vs Teste 30%

# Este script também foi usado para os testes de overfitting (17MAI25) 

# O metodo WM trata-se de uma funcao interna que implementa o modelo proposto por
# L. X. Wang and J. M. Mendel, sendo usado para resolver tarefas de regressao

# Trata-se de pacote para aprendizado automatico de regras 


# Este modelo teve por base o exemplo que esta no manual da biblioteca
# https://cran.r-project.org/web/packages/frbs/frbs.pdf

set.seed(123)

# alterando o diretorio de trabalho
setwd("E:/artur--/ESP-computa_cientifica/projetoIntegrador/modelos")

# carregando as bibliotecas usadas
library(frbs)


########################## CARGA DOS DADOS ##########################

# carregamento da tabela inicial
#?read.table
tabelaCarregada <- read.table("08-baseTrindade.txt", header=TRUE,sep="\t", na.strings="NA", dec=",", strip.white=TRUE)
head(tabelaCarregada)


#tabelaCarregada <- na.omit(tabelaCarregada)

tabelaEntrada <- tabelaCarregada[sample(nrow(tabelaCarregada)), ]
#tabelaEntrada <- na.omit(tabelaEntrada)
head(tabelaEntrada)

#opcao sem setwd:
#tabelaDePartida <- read.table("E:/artur--/ESP-computa_cientifica/projetoIntegrador/modelos/04-baseSaneada.txt", header=TRUE,sep="/t", na.strings="NA", dec=",", strip.white=TRUE)

#View(tabelaDePartida)

tabelaEntrada$X <- NULL
tabelaEntrada$Elemento <- NULL

# eliminando os espaços em branco
#tabelaDePartida$preco <- gsub("\\s+", "", tabelaDePartida$vUnitario, fixed = FALSE)
str(tabelaEntrada)

# procurando NA:
which(is.na(tabelaEntrada$vUnitario))

str(tabelaEntrada)
#View(tabelaDePartida)


# Criando a tabela para aplicar o metodo WM
tabelaWM <- tabelaEntrada[, c(1,4,5,6,7,9,11)]
# 1-nDorm, 3-nBWCs, 4-nVagas, 5-tipologia, 6-renda, 7-aPriva, 9-idade, 11-vUnitario
tabelaWM <- na.omit(tabelaWM) # removendo elementos do dataset com valores missing

head(tabelaWM)
str(tabelaWM)
#View(tabelaWM)


# procurando valores missing
sum(is.na(tabelaWM))

# conferindo se deu certo
sum(is.na(tabelaWM))

########################## METRICS DEFINITION ##########################

# vide definições:
# MSE: penaliza erros grandes, nao usar somente esta metrica
# MAE: nao penaliza erros grandes, escolhe-se o menor MAE
# MAPE: admite interpretacao em percentual, escolhe-se o menor MAPE
# RMSE: melhor que MSE, escolhe-se o menor RMSE


# Function para calcular o MSE (Mean Squared Error)
mse <- function(y_real, y_pred) {
  return(mean((y_real - y_pred)^2))
}

# Function para calcular o MAE (Mean Absolute Error)
mae <- function(y_real, y_pred) {
  return(mean(abs(y_real - y_pred)))
}

# Function para calcular o MAPE (Mean Absolute Percentage Error)
mape <- function(y_real, y_pred) {
  mean(abs((y_real - y_pred) / y_real))
}

# Function para calcular o RMSE (Root Mean Squared Error)
rmse <- function(y_real, y_pred) {
  return(sqrt(mean((y_real - y_pred)^2)))
}


########################## PREPARANDO FIS ##########################

str(tabelaWM)
head(tabelaWM)

#tabelaWMtotal <- tabelaWM[,c("nDorm", "nVagas", "tipologia", "renda", "aPriva", "idade", "vUnitario")]

dados_para_treino <- data.frame(
  nDorm = tabelaWM$nDorm,
  nVagas = tabelaWM$nVagas,
  tipologia = tabelaWM$tipologia,
  renda = tabelaWM$renda,
  aPriva = tabelaWM$aPriva,                   
  idade = tabelaWM$idade,
  vUnitario = tabelaWM$vUnitario
)
#dados_para_treino <- NULL
head(dados_para_treino)

# Definindo o range para usar no FIS
range.data <- matrix(c(min(dados_para_treino$nDorm), max(dados_para_treino$nDorm), 
                       min(dados_para_treino$nVagas), max(dados_para_treino$nVagas),
                       min(dados_para_treino$tipologia), max(dados_para_treino$tipologia), 
                       min(dados_para_treino$renda), max(dados_para_treino$renda), 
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

## Configurando o metodo e seus parametros
method.type <- "WM"

# Inicializando as variaveis de erro e a predicao
somaMSE <- 0
somaMAE <- 0
somaRMSE <- 0
somaMAPE <- 0
predicao <- matrix(0, nrow = nrow(dados_para_treino), ncol = 1)
str(predicao)




library(caret) # para usar a funcao createDataPartition

# Dividindo o dataset em conjunto de treino e teste
particao <- createDataPartition(tabelaWM$vUnitario, p = 0.70, list = FALSE)
treino <- NULL
teste <- NULL
treino <- tabelaWM[particao, c("nDorm", "nVagas", "tipologia", "renda", "aPriva", "idade", "vUnitario")]
teste <- tabelaWM[-particao, c("nDorm", "nVagas", "tipologia", "renda", "aPriva", "idade", "vUnitario")]

#View(teste)
str(treino) #51 elementos
str(teste)  #20 elementos
# a soma resulta o total 71 elementos
51/71

# Criando a tabelaTesteTreino a partir de treino e teste
tabelaTesteTreino <-NULL
tabelaTesteTreino <- rbind(treino, teste) #rbind une por linhas

str(tabelaTesteTreino)



## Entrada de dados
# Usa a notacao de subconjunto de dados para selecionar 
# as primeiras linhas da coluna selecionada e salva no dataset treinar
data.train <- tabelaTesteTreino[1: (length(particao)), ]
#View(data.train)


# selecionando apenas as primeiras colunas (variaveis independentes) desse dataframe
# e criando um novo dataframe a partir dessas colunas.
data.fit <- data.train[, 1 : 6]

# selecionando as linhas de restantes e as colunas de 1 a 3 do dataframe original
#e armazena-as no novo dataframe
data.tst <- tabelaTesteTreino[(length(particao)+1) : nrow(tabelaTesteTreino), 1 : 6]
real.val <- NULL
real.val <- matrix(tabelaTesteTreino[(length(particao)+1) : nrow(tabelaTesteTreino), 7], ncol = 1)

data.train


## Set the method and its parameters
method.type <- "WM"

control <- list(num.labels = 5, type.mf = "GAUSSIAN", type.defuz = "WAM", type.tnorm = "MIN", type.snorm = "MAX", type.implication.func = "ZADEH", name="Trindade70") 

#num.labels = 5 significa 5 termos linguisticos
#type.mf = TRIANGLE ou GAUSSIAN ou TRAPEZOID ou SIGMOID ou BELL
#type.defuz = "WAM" método da média ponderada
#           = MEAN.MAX a média das máximas
#           = COG centro de gravidade

#n <- nrow(dados_para_treino)  # nro total de observações

#OBS em 30JUL24
#num.labels = 5 significa 5 termos linguísticos
#type.mf = TRIANGLE ou GAUSSIAN ou TRAPEZOID ou SIGMOID ou BELL
#type.defuz = "WAM" método da média ponderada
#           = MEAN.MAX a média das máximas
#           = COG centro de gravidade


#View(control)
## Generate fuzzy model
object <- frbs.learn(data.train, range.data, method.type, control)

#plotMF(object)
#?plotMF
summary(object) #49 regras
#View(object)

result.fit <- NULL
## ajuste do modelo usando dados de treino 
result.fit <- predict(object, data.fit)

result.test <- NULL
## predicao com os dados de teste
result.test <- predict(object, data.tst)
#View(data.tst)

## Comparando entre valores preditos e os dados observados 
op <- par(mfrow = c(2, 1))
data.train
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



## Comparando entre valores preditos e os dados observados 
op <- par(mfrow = c(2, 1))

# COMPARACAO GRAFICA PELA ADERENCIA A BISSETRIZ 
# Criando data frame com os valores observados e preditos
df <- data.frame(vUnitario = result.fit[,1], predito = result.fit[,2])
df

op <- par(mfrow = c(1, 1))

# criando o grafico de dispersao: observados x preditos, com o nro do elemento
# PODER DE PREDIÇÃO DO MODELO

# Instale o pacote svglite se ainda não estiver instalado
#install.packages("svglite")
library(svglite)


# Esta plotagem abaixo é da versão JUL24:
ggplot(df, aes(x = vUnitario, y = predito)) +
  geom_point(color = "blue") +
  labs(x = "vUnitario Observado", y = "vUnitario Predito") +
  ggtitle("TREINO: Precos observados x preditos") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed")
#geom_text(aes(label = rownames(df)), hjust = -0.2, vjust = 0.5)# + coord_equal()


# Abre dispositivo gráfico SVG com tamanho 1000x1000 pixels
svglite("grafico.svg", width = 1000 / 96, height = 1000 / 96)  # 96 dpi padrão

ggplot(df, aes(x = vUnitario, y = predito)) +
  geom_point(color = "blue") +
  labs(x = "Preço unitário observado", y = "Preço unitário predito") +
  ggtitle("TREINO: Preços observados x preditos") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  coord_equal()+theme_bw()+
  coord_cartesian(xlim = c(6000, 20000), ylim = c(6000, 20000)) +
  theme(plot.margin = unit(c(5, 5, 5, 5), "cm"))
  #geom_text(aes(label = rownames(df)), hjust = -0.2, vjust = 0.5)
# no comando acima, coord_equal() conserva a proporcionalidade entre os eixos
# e assim o grafico nao sai distorcido 

dev.off()
dev.off()

op <- par(mfrow = c(1, 1))


df2 <- data.frame(vUnitario = result.test[,1], predito = result.test[,2])
df2

#op <- par(mfrow = c(1, 1))

# Esta plotagem abaixo é da versão JUL24:
# criando o grafico de dispersao: observados x preditos, com o nro do elemento
# PODER DE PREDICAO DO MODELO
ggplot(df2, aes(x = vUnitario, y = predito)) +
  geom_point(color = "blue") +
  labs(x = "Preco Unitario Observado", y = "Preco Unitario Predito") +
  ggtitle("TESTE: Precos observados x preditos") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  coord_equal()
  #geom_text(aes(label = rownames(df2)), hjust = -0.2, vjust = 0.5)


# Abre dispositivo gráfico SVG com tamanho 1000x1000 pixels
svglite("grafico.svg", width = 1000 / 96, height = 1000 / 96)  # 96 dpi padrão

# criando o grafico de dispersao: observados x preditos, com o nro do elemento
# PODER DE PREDICAO DO MODELO
ggplot(df2, aes(x = vUnitario, y = predito)) +
  geom_point(color = "blue") +
  labs(x = "Preço unitário observado", y = "Preço unitário predito") +
  ggtitle("TESTE: Preços observados x preditos") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  coord_equal() + theme_bw()+
  coord_cartesian(xlim = c(6000, 20000), ylim = c(6000, 20000)) +
  theme(plot.margin = unit(c(5, 5, 5, 5), "cm"))
  #geom_text(aes(label = rownames(df2)), hjust = -0.2, vjust = 0.5) + 

dev.off()


op <- par(mfrow = c(2, 2))


# aplicando as metricas
desempenho <- NULL
y.pred <- NULL


## calculando do erro
y.pred <- result.test[,2]
y.real <- real.val
# unindo as colunas
# y.pred contem as previsoes feitas pelo modelo e
# y.real contem os valores reais da variavel vUnitario 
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



MSE <- mean(residuals^2)
MAE <- mean(abs(residuals))
MAPE <- mean(abs(residuals)/abs(y.real))
RMSE <- sqrt(mean(residuals^2))

err <-NULL

y.real
y.pred

err <- c(MSE, MAE, RMSE, MAPE)

# vide nomenclatura abaixo
# MSE: penaliza erros grandes, nao usar somente esta metrica
# MAE: nao penaliza erros grandes, escolhe-se o menor MAE
# MAPE: admite interpretacao em percentual, escolhe-se o menor MAPE
# RMSE: melhor que MSE, escolhe-se o menor RMSE

MSE
MAE
MAPE
RMSE

print(object)

names(err) <- c("MSE", "MAE", "RMSE", "MAPE")
print("Modelo: medida do erro: ")
print(err)

# conclusao:
# Muitas variaveis, entao muitas regras

