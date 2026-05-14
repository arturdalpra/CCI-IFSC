
# Artur Antonio Dal Pra
# Modelo Mamdani via WM
# Method: Leave-One-Out Cross-Validation (LOOCV)

# O metodo WM trata-se de uma funcao interna que implementa o modelo proposto por
# L. X. Wang and J. M. Mendel, sendo usado para resolver tarefas de regressao

# Trata-se de pacote para aprendizado automatico de regras 

# MLR_model-04-30OUT24_LOO.R
# A partir desta versão utiliza-se a base amostral sem studio e sem elementos de idade = 1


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

str(tabelaEntrada)

#opcao sem setwd:
#tabelaDePartida <- read.table("E:/artur--/ESP-computa_cientifica/projetoIntegrador/modelos/04-baseSaneada.txt", header=TRUE,sep="/t", na.strings="NA", dec=",", strip.white=TRUE)

#View(tabelaDePartida)

tabelaEntrada$X <- NULL
tabelaEntrada$Elemento <- NULL

# eliminando os espacos em branco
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

control <- list(num.labels = 5, type.mf = "GAUSSIAN", type.defuz = "WAM", type.tnorm = "MIN", type.snorm = "MAX", type.implication.func = "ZADEH", name="Trindade70") 

#num.labels = 5 significa 5 termos linguisticos
#type.mf = TRIANGLE ou GAUSSIAN ou TRAPEZOID ou SIGMOID ou BELL
#type.defuz = "WAM" método da média ponderada
#           = MEAN.MAX a média das máximas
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
  #data.train: o dataframe que contem os dados de treino
  str(data.train)
  #data.fit <- data.train[, 1 : 6] #tem 6 variaveis independentes e nao tem a saída
  #head(data.fit)
  #str(data.fit)
  #data.fit <- na.omit(data.fit)
  
  data.tst <- dados_para_treino[i,1:(ncol(dados_para_treino)-1),drop=FALSE] #somente o dado do loop
  #como o teste sera apenas uma linha, o drop garante que nao se torne 
  #um vetor contendo os dados para predição (continua sendo um dataframe)
  #data.tst <- na.omit(data.tst)
  data.tst
  
  real.val <- matrix(dados_para_treino[i, (ncol(dados_para_treino))], ncol = 1)#valor real da variável dependente
  real.val # é uma matriz numérica com apenas um elemento
  str(real.val)
  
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
  #result.fit <- predict(object, data.fit)
  #dim(result.fit)
  #str(result.fit)
  #View(result.fit)

    ## predicao com O UNICO dado de teste
  y.pred <- predict(object, data.tst)
  y.pred

  # Acumula a soma da predição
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

########################## RESULTADOS PÓS LOOP ##########################

summary(object)

graficoMF <- plotMF(object)

# Função para exportar o gráfico das funções de pertinência (membership functions)
# 12OUT25
exportar_plotMF_svg <- function(object, nome_arquivo = "plotMF.svg") {
  # Carregar pacote necessário
  library(svglite)
  
  # Abre dispositivo gráfico SVG com tamanho 1000x1000 pixels (96 dpi padrão)
  svglite(nome_arquivo, width = 1000 / 96, height = 1000 / 96)
  
  # Gera o gráfico das funções de pertinência
  plotMF(object)
  
  # Fecha o dispositivo gráfico, salvando o arquivo
  dev.off()
  
  cat("Gráfico salvo em:", nome_arquivo, "\n")
}

exportar_plotMF_svg(object)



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



########################## GRAFICOS ##########################
par(mfrow=c(1,1))

# COMPARACAO GRAFICA PELA ADERÊNCIA A BISSETRIZ 
# Criando data frame com os valores observados e preditos
df <- data.frame(vUnitario = real.val, predito = y.pred)
df

# criando o gráfico de dispersão: observados x preditos, com o nro do elemento
# PODER DE PREDIÇÃO DO MODELO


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
    ggtitle(paste0(tipo, ": Preços obs x preditos")) +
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



gerar_grafico(df,"grafico.svg", "LOO")

# como é LOO, então não houve partição com dados de teste e não faz sentido 
# falar sobre df2 e muito menos falar sobre geração de gráficos de TESTE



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




# 13MAR26 => GERANDO GRÁFICOS DESNORMALIZADOS
# Função para calcular pertinência gaussiana
gaussian_mf <- function(x, media, desvio) {
  exp(-0.5 * ((x - media) / desvio)^2)
}

# Extraindo parâmetros do modelo (a estrutura interna do frbs é como uma cxa preta)
# então é aproximado

# precisa ver onde o frbs armazena os centros das MFs
# Geralmente está em object$rule ou object$model

# Nomes das variáveis 
nomes_variaveis <- c("nDorm", "nVagas", "tipologia", "renda", "aPriva", "idade", "vUnitario")

nomes_variaveis


# essa parte abaixo da geração lado a lado não deu certo
# então depois precisarei rever
# Configurar área de plotagem: 4 linhas e 2 colunas
par(mfrow = c(4, 2), mar = c(4, 4, 3, 1), oma = c(2, 2, 4, 2))
grid() # criando o grid

# Para cada variável (exceto a última que farei separado)
for (v in 1:(length(nomes_variaveis)-1)) {
  
  # Valores originais da variável (desnormalizados)
  min_original <- range.data[1, v]
  max_original <- range.data[2, v]
  
  # Criar sequência de valores (original, ou seja, inverso do range)
  x_original <- seq(min_original, max_original, length.out = 200)
  
  # Normalizar para obter os centros das MFs (que estão entre 0 e 1)
  x_norm <- (x_original - min_original) / (max_original - min_original)
  
  # Como são CINCO termos linguísticos e os centros estão espaçados
  # igualmente entre 0 e 1
  # (0, 0.25, 0.5, 0.75, 1) para 5 labels
  centros_norm <- seq(0, 1, length.out = 5)
  
  # Desvio padrão aproximado (calculado para que as curvas se sobreponham)
  # Para gaussianas no WM, geralmetne o desvio é 0.2 a 0.3 do intervalo
  desvio_norm <- 0.2  # Ajuste conforme necessário
  
  # Converter centros para escala original
  centros_original <- min_original + centros_norm * (max_original - min_original)
  
  # Calcular pertinências para cada termo linguístico
  # Os desvios também precisam ser convertidos para a escala original
  desvio_original <- desvio_norm * (max_original - min_original)
  
  # Criar dataframe para ggplot
  df_plot <- data.frame(x = x_original)
  
  # Nomes dos termos (ajuste conforme sua preferência)
  nomes_termos <- c("Muito Baixo", "Baixo", "Médio", "Alto", "Muito Alto")
  
  # Calcular pertinência para cada termo
  for (t in 1:5) {
    df_plot[[paste0("termo", t)]] <- gaussian_mf(x_original, centros_original[t], desvio_original)
  }
  
  # Plotar com ggplot2
  library(ggplot2)
  library(tidyr)
  
  df_long <- pivot_longer(df_plot, cols = starts_with("termo"), 
                          names_to = "Termo", values_to = "Pertinencia")
  
  # Mapear nomes dos termos
  df_long$Termo <- factor(df_long$Termo, 
                          levels = paste0("termo", 1:5),
                          labels = nomes_termos)
  
  p <- ggplot(df_long, aes(x = x, y = Pertinencia, color = Termo)) +
    geom_line(size = 1) +
    labs(title = paste("Funções de Pertinência -", nomes_variaveis[v]),
         x = nomes_variaveis[v],
         y = "Grau de Pertinência") +
    theme_minimal() +
    theme(legend.position = "bottom") +
    scale_color_brewer(palette = "Set1")
  
  print(p)
  
  # Salvar (se desejar)opcional)
  # ggsave(paste0("plot_", nomes_variaveis[v], ".png"), p, width = 8, height = 6)
}


# 13MAR26: agora para a variável de saída, que é a última coluna
v_saida <- length(nomes_variaveis)
min_saida <- range.data[1, v_saida]
max_saida <- range.data[2, v_saida]

x_saida_original <- seq(min_saida, max_saida, length.out = 200)

# Os centros da saída também estão igualmente espaçados
centros_saida_norm <- seq(0, 1, length.out = 5)
centros_saida_original <- min_saida + centros_saida_norm * (max_saida - min_saida)
desvio_saida_original <- 0.2 * (max_saida - min_saida)

df_saida <- data.frame(x = x_saida_original)

for (t in 1:5) {
  df_saida[[paste0("termo", t)]] <- gaussian_mf(x_saida_original, centros_saida_original[t], desvio_saida_original)
}

df_saida_long <- pivot_longer(df_saida, cols = starts_with("termo"),
                              names_to = "Termo", values_to = "Pertinencia")

df_saida_long$Termo <- factor(df_saida_long$Termo,
                              levels = paste0("termo", 1:5),
                              labels = c("Muito Baixo", "Baixo", "Médio", "Alto", "Muito Alto"))

p_saida <- ggplot(df_saida_long, aes(x = x, y = Pertinencia, color = Termo)) +
  geom_line(size = 1) +
  labs(title = "Funções de Pertinência - Valor Unitário (R$)",
       x = "Valor Unitário (R$)",
       y = "Grau de Pertinência") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  scale_color_brewer(palette = "Set1")

print(p_saida)
