
# Artur Antonio Dal Pra
# Modelo Mamdani via WM
# Metodo Leave-One-Out Cross-Validation (LOOCV)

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


########################## CARGA DOS DADOS ##########################

#?read.table
tabelaCarregada <- read.table("08-baseTrindade.txt", header=TRUE,sep="\t", na.strings="NA", dec=",", strip.white=TRUE)

#tabelaCarregada <- na.omit(tabelaCarregada)

tabelaEntrada <- tabelaCarregada[sample(nrow(tabelaCarregada)), ]
tabelaEntrada <- na.omit(tabelaEntrada)
head(tabelaEntrada)

#opcao sem setwd:
#tabelaDePartida <- read.table("E:/artur--/ESP-computa_cientifica/projetoIntegrador/modelos/04-baseSaneada.txt", header=TRUE,sep="/t", na.strings="NA", dec=",", strip.white=TRUE)

#View(tabelaDePartida)

tabelaEntrada$X <- NULL

# eliminando os espa?os em branco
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

# Criando a tabela para aplicar o metodo WM
tabelaWM <- tabelaEntrada[, c(1,2,3,4,5,6,7,8)]
# 1-nDorm, 2-nSuites, 3-nVagas, 4-tipologia, 5-renda, 6-aPriva, 7-idade, 8-vUnitario
tabelaWM <- na.omit(tabelaWM) # removendo elementos do dataset com valores missing

head(tabelaWM)
str(tabelaWM)
#View(tabelaWM)


# procurando valores missing
sum(is.na(tabelaWM))

# conferindo se deu certo
sum(is.na(tabelaWM))

########################## PREPARANDO NOTAS ##########################

# Pesos atribuídos a cada variável pela correlação
peso_dormitorios <- abs(cor(tabelaWM$nDorm, tabelaWM$vUnitario))
peso_suites <- abs(cor(tabelaWM$nSuites, tabelaWM$vUnitario))
peso_tipologia <- abs(cor(tabelaWM$tipologia, tabelaWM$vUnitario))
peso_vagas <- abs(cor(tabelaWM$nVagas, tabelaWM$vUnitario))
peso_renda <- abs(cor(tabelaWM$renda, tabelaWM$vUnitario))

# Normalização MIN-MÁX das variáveis
tabelaWM$nDorm_norm <- (tabelaWM$nDorm - min(tabelaWM$nDorm)) / (max(tabelaWM$nDorm) - min(tabelaWM$nDorm))
tabelaWM$nSuites_norm <- (tabelaWM$nSuites - min(tabelaWM$nSuites)) / (max(tabelaWM$nSuites) - min(tabelaWM$nSuites))
tabelaWM$tipologia_norm <- (tabelaWM$tipologia - min(tabelaWM$tipologia)) / (max(tabelaWM$tipologia) - min(tabelaWM$tipologia))
tabelaWM$nVagas_norm <- (tabelaWM$nVagas - min(tabelaWM$nVagas)) / (max(tabelaWM$nVagas) - min(tabelaWM$nVagas))
tabelaWM$renda_norm <- (tabelaWM$renda - min(tabelaWM$renda)) / (max(tabelaWM$renda) - min(tabelaWM$renda))

# Cálculo da NOTA: abordagem da soma
tabelaWM$NOTA1_soma <- (
    tabelaWM$nDorm_norm * peso_dormitorios +
    tabelaWM$nSuites_norm * peso_suites +
    tabelaWM$nVagas_norm * peso_vagas
)

tabelaWM$NOTA2_soma <- (
    tabelaWM$tipologia_norm * peso_tipologia +
    tabelaWM$renda_norm * peso_renda
)

# Cálculo da NOTA: abordagem da multiplicação
tabelaWM$NOTA1_mult <- (
    tabelaWM$nDorm_norm^peso_dormitorios *
    tabelaWM$nSuites_norm^peso_suites *
    tabelaWM$nVagas_norm^peso_vagas
)

tabelaWM$NOTA2_mult <- (
    tabelaWM$tipologia_norm^peso_tipologia *
    tabelaWM$renda_norm^peso_renda
)




# Instalar o pacote randomForest (se ainda não instalado)
# install.packages("randomForest")
library(randomForest)

# Random RANDOM FOREST => Ajustando o modelo Random Forest
rf_model <- randomForest(vUnitario ~ nDorm + nSuites + tipologia + renda + nVagas + aPriva + idade, data = tabelaWM)

# Random RANDOM FOREST => importancia das variaveis
var_importance <- importance(rf_model)
var_importance

# Random RANDOM FOREST => Exibicao da matriz de importancia
print(var_importance)

# Random RANDOM FOREST => Extração da importância das variáveis
peso_dormitorios <- var_importance["nDorm", "IncNodePurity"]
peso_suites <- var_importance["nSuites", "IncNodePurity"]
peso_tipologia <- var_importance["tipologia", "IncNodePurity"]
peso_vagas <- var_importance["nVagas", "IncNodePurity"]
peso_renda <- var_importance["renda", "IncNodePurity"]

# Random RANDOM FOREST => Cálculo da NOTA usando os pesos derivados da importância
tabelaWM$NOTA1_randomForest <- (
    tabelaWM$nDorm_norm * peso_dormitorios +
    tabelaWM$nSuites_norm * peso_suites +
    tabelaWM$nVagas_norm * peso_vagas
)

tabelaWM$NOTA2_randomForest <- (
    tabelaWM$tipologia_norm * peso_tipologia +
    tabelaWM$renda_norm * peso_renda
)

# Exibir as primeiras linhas da nova coluna "NOTA"
head(tabelaWM$NOTA_randomForest)

dados_para_treino <- NULL
dados_para_treino <- data.frame(
  nota1 = tabelaWM$NOTA1_mult,
  nota2 = tabelaWM$NOTA2_mult,
  aPriva = tabelaWM$aPriva,                   
  idade = tabelaWM$idade,
  vUnitario = tabelaWM$vUnitario
)


par(mfrow=c(1,1))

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

# vide defini??es:
# MSE: penaliza erros grandes, nao usar somente esta metrica
# MAE: nao penaliza erros grandes, escolhe-se o menor MAE
# MAPE: admite interpretacao em percentual, escolhe-se o menor MAPE
# RMSE: melhor que MSE, escolhe-se o menor RMSE


# Fun??o para calcular o MSE (Mean Squared Error)
mse <- function(y_real, y_pred) {
  return(mean((y_real - y_pred)^2))
}

# Fun??o para calcular o MAE (Mean Absolute Error)
mae <- function(y_real, y_pred) {
  return(mean(abs(y_real - y_pred)))
}

# Definindo a fun??o para calcular o MAPE
mape <- function(y_real, y_pred) {
  mean(abs((y_real - y_pred) / y_real))
}

# Fun??o para calcular o RMSE (Root Mean Squared Error)
rmse <- function(y_real, y_pred) {
  return(sqrt(mean((y_real - y_pred)^2)))
}



########################## PREPARANDO FIS ##########################

str(tabelaWM)
head(tabelaWM)

#tabelaWMtotal <- tabelaWM[,c("nDorm", "nBWCs", "nVagas", "tipologia", "aPriva", "idade", "vUnitario")]
dados_para_treino <- NULL
dados_para_treino <- data.frame(
   nota1 = tabelaWM$NOTA1_mult,
   nota2 = tabelaWM$NOTA2_mult,
   aPriva = tabelaWM$aPriva,                   
   idade = tabelaWM$idade,
   vUnitario = tabelaWM$vUnitario
)

#dados_para_treino <- NULL
head(dados_para_treino)

# Definindo o range para usar no FIS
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

## Configurando o metodo e seus parametros
method.type <- "WM"

control <- list(num.labels = 5, type.mf = "GAUSSIAN", type.defuz = "WAM", type.tnorm = "MIN", type.snorm = "MAX", type.implication.func = "ZADEH", name="Trindade70") 

#num.labels = 5 significa 5 termos linguísticos
#type.mf = TRIANGLE ou GAUSSIAN ou TRAPEZOID ou SIGMOID ou BELL
#type.defuz = "WAM" metodo da media ponderada
#           = MEAN.MAX a media das maximas
#           = COG centro de gravidade

#n <- nrow(dados_para_treino)  # nro total de observações

# Inicializando as variaveis de erro e a predicao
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
  #data.train ? um dataframe que cont?m os dados de treino
  str(data.train)
  #data.fit <- data.train[, 1 : 6] #tem 6 vari?veis independentes e n?o tem a sa?da
  #head(data.fit)
  #str(data.fit)
  #data.fit <- na.omit(data.fit)
  
  data.tst <- dados_para_treino[i,1:4,drop=FALSE] #somente o dado do loop
  #como o teste sera apenas uma linha, o drop garante que nao se torne 
  #um vetor contendo os dados para predi??o (continua sendo um dataframe)
  #data.tst <- na.omit(data.tst)
  data.tst
  
  real.val <- matrix(dados_para_treino[i, 5], ncol = 1)#valor real da vari?vel dependente
  real.val # ? uma matriz num?rica com apenas um elemento
  str(real.val)
  
  #View(control)
  ## Generate fuzzy model
  object <- frbs.learn(data.train, range.data, method.type, control)
#summary(object)
  #View(object)
  options(max.print = 10000)  # Defina um valor maior que o n?mero de linhas que voc? espera
 # plotMF(object) #redimensionar para ter espa?o para caber a plotagem
  #print(object)
  # Agora fa?a o summary novamente
  # summary(object)
  
  # Depois de visualizar o summary, poderei retornar o valor original de max.print se desejar
  #options(max.print = 1000) 
  
  ## ajuste do modelo usando dados de treino 
  #result.fit <- predict(object, data.fit)
  #dim(result.fit)
  #str(result.fit)
  #View(result.fit)

    ## predicao com O ?NICO dado de teste
  y.pred <- predict(object, data.tst)
  y.pred

  # Acumula a soma da predicao
  predicao[i] <- y.pred
  predicao
  
  # residuos
  residuals <- real.val - y.pred
  residuals
  
  # Calculando as metricas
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

summary(object)

# Exibe o resultado das predi??es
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
library(ggplot2)
ggplot(df, aes(x = vUnitario, y = predito)) +
  geom_point(color = "blue") +
  labs(x = "Preço unitário observado", y = "Preço unitário predito") +
  ggtitle("LOO: Preços observados x preditos") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  geom_text(aes(label = rownames(df)), hjust = -0.2, vjust = 0.5) + 
  coord_equal() + 
  theme_bw()  # Altera o fundo para branco

# no comando acima, coord_equal() conserva a proporcionalidade entre os eixos
# e assim o grafico nao sai distorcido 
summary(object)

#View(df)


# Ordena o dataframe 'df' pela coluna 'vUnitario' do menor para o maior
df_ordenado <- df[order(df$vUnitario), ]

# Verificar o resultado
head(df_ordenado)

par(mfrow = c(1, 1))

ggplot(df_ordenado, aes(x = vUnitario, y = predito)) +
  geom_point(color = "blue") +
  labs(x = "Preco unit?rio observado", y = "Preco unit?rio predito") +
  ggtitle("LOO ordenado: Pre?os observados x preditos") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed")  + coord_equal()


#Orientacao 15AGO24.
#Obter os resultados individuais (de cada iteracao). 
#Registrar qual eh o elemento de teste x valor_do_erro (rastreabilidade).
#Trabalhar com o histograma dos erros, em numero impar.
#A media pode enganar.

# 19SET24 (quinta): gerando gr?ficos comparativos
## valores calculados: result.fit
## valores observados: tabelaWMtotal[-i,7]
##
### Criando matriz para posteriormente ordenar e gerar o gr?fico:
### Criando a primeira coluna com n?meros sequenciais de 1 at? o comprimento dos dados
### Criando a segunda coluna, com os valores observados
### Criando a terceira coluna com os valores calculados
### Combinando as colunas em uma matriz

