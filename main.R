# Questão 1
# Definição dos parâmetros
p_Q1 <- 0.36
n_Q1 <- 50
k_Q1 <- 0:n_Q1

# Cálculo da PMF
PMF_Q1 <- dbinom(x=k_Q1, size = n_Q1, prob = p_Q1)

# Plotagem da PMF
plot(x = k_Q1, y = PMF_Q1,
     type = "h",              # Desenha hastes verticais
     lwd = 3,                 # Espessura das hastes
     col = "steelblue",       # Cor das hastes
     main = "PMF - Binomial(n=50, p=0.36)", # Título
     xlab = "Número de Sucessos (k)",            # Legenda eixo X
     ylab = "Probabilidade Pontual",    # Legenda eixo Y
     ylim = c(0, max(PMF_Q1) + 0.05), # Margem superior no eixo Y 
     xaxt = "n")              # Suprime o eixo X 

axis(1, at = k_Q1)

# Cálculo da CDF

CDF_Q1 <- pbinom(q=k_Q1, size = n_Q1, prob = p_Q1)

# Plotagem da CDF
plot(x = k_Q1, y = CDF_Q1,
     type = "s",              # cria uma função escada 
     lwd = 2.5,
     col = "darkred",
     main = "CDF - Binomial(n=50, p=0.36)",
     xlab = "Número Máximo de Sucessos (k)",
     ylab = "Probabilidade Acumulada",
     ylim = c(0, 1.05),
     xaxt = "n")

# Customização do eixo X, pontos de salto e linhas de referência
axis(1, at = k_Q1)
abline(h = c(0, 1), lty = 3, col = "gray50") # Limites teóricos [0, 1]

# Item 4 

prob_a = 1-sum(PMF_Q1[1:20])
prob_b = sum(PMF_Q1[32:43])
prob_c = PMF_Q1[32]

# Item 5
set.seed(581562)
amostraQ1 <- rbinom(n= n_Q1, size = 1, p= p_Q1)

mean(amostraQ1)

# Questão 2
# Item 3
set.seed(581562)
m_Q1 <- n_Q1 * p_Q1                        # E[X] = 18
c_Q1 <- sqrt(n_Q1 * p_Q1 * (1 - p_Q1))     # DP(X) = sqrt(11.52)

N_Q2 <- round(m_Q1 * 10^6)                 # 18.000.000 requisições/dia
p_alerta <- c_Q1 / N_Q2                    # Probabilidade de alerta por requisição

# Item 3: Simulação de 10.000 dias, Binomial x PMF de Poisson
n_dias <- 10000

#Simulação da distribuição Binomial exata Y ~ Bin(N, p_alerta)
Y_sim <- rbinom(n = n_dias, size = N_Q2, prob = p_alerta)

#Suporte observado e frequências relativas
k_Q2 <- 0:max(Y_sim)
freq_rel_Q2 <- as.numeric(prop.table(table(factor(Y_sim, levels = k_Q2))))

#PMF da aproximação de Poisson (lambda = c_Q1)
PMF_Pois_Q2 <- dpois(x = k_Q2, lambda = c_Q1)

#Gráfico comparativo
pos_barras <- barplot(freq_rel_Q2,
                      names.arg = k_Q2,
                      col = "steelblue",
                      border = "white",
                      ylim = c(0, max(c(freq_rel_Q2, PMF_Pois_Q2)) + 0.05),
                      main = "Simulação Binomial (10.000 dias) x PMF Poisson",
                      xlab = "Número Diário de Alertas Críticos (k)",
                      ylab = "Probabilidade / Frequência Relativa")
#estilização das linhas
lines(x = pos_barras,
      y = PMF_Pois_Q2,
      type = "b",         # Desenha pontos e linhas conectadas
      pch = 19,         # Estilo dos marcadores
      lwd = 2.5,         # Espessura da linha
      col = "darkred")    
#estilização da legenda
legend("topright",
       legend = c("Frequência Relativa (Binomial)", "PMF Teórica (Poisson)"),
       fill = c("steelblue", NA),
       border = c("white", NA),
       lty = c(NA, 1),
       pch = c(NA, 19),
       lwd = c(NA, 2.5),
       col = c(NA, "darkred"),
       bty = "n")

#Questão 3
# Item 1

#declaração de m: valor de E[x], prob. fixa e n de tentativas, respectivamente (estabelecido na questão 1)
m_Q1 <- 18
p_Q1 <- 0.36
n_Q1 <- 50

#declaração da temperatura, média e desvio padrão estabelecidos (em graus Celcius) e o numero de temperaturas (equação (2)), respectivamente
TempMedia <- 62
TempDP <- 3.5
nT <- round(100 * m_Q1)

gerar_normal <- function(n, media=0, dp = 1){
  #geração das variáveis aleatórias independentes e das variaveis resultados da transformação de Box-Muller (itens a e b)
  U1 <- runif(n = nT, min = 0, max = 1)
  U2 <- runif(n = nT, min = 0, max = 1)
  
  Z1 <- sqrt(-2 * log(U1)) * cos(2 * pi * U2)
  Z2 <- sqrt(-2 * log(U1)) * sin(2 * pi * U2)
  
  # Combinação e corte para o comprimento nT
  Z <- c(Z1, Z2)[1:nT]
  
  # Ajuste de média e desvio padrão
  return(media + dp*Z)
}

#com todas as variáveis estabelecidas, prossegue-se com a conversão dos valores em Temperaturas
#será utilizado TempBM para relacionar com o conjunto gerado com Box-Muller e para não causar conflito com a função T

# Item 2
set.seed(581562)
TempBM <- gerar_normal(nT, TempMedia, TempDP)

#gerando temperaturas utilizando o gerador padrão do R, diferente das geradas pela Box-Muller criada no item 1 
TempR <-rnorm(n = nT, mean = TempMedia, sd = TempDP)

# Item 3
#cálculo de r (binomial, questão 1)

r <- pbinom(q = m_Q1-1, #calcula a probabilidade acumulada (distribuição binomial)
            size = n_Q1 <- 50,
            prob = p_Q1, 
            lower.tail = FALSE) #inverte a diferenciação <= para >

Tcrit <- qnorm(r, mean = TempMedia, sd = TempDP, lower.tail = FALSE) #mostra a temperatura crítica

#resultado dos itens (a) à (C), tanto na transformação de Box-muller quanto no gerador nativo do R, respectivamente

mediaTempBM <- mean(TempBM) #média amostral
mediaTempR <- mean(TempR) 

dpTempBM <- sd(TempBM) #desvio padrão amostral
dpTempR <- sd(TempR)

minTempBM <- min(TempBM) #valores mínimo e máximo observados (Box-Muller e  nativo do R, respectivamente)
maxTempBM <- max(TempBM)

minTempR <- min(TempR)
maxTempR <- max(TempR)

#probabilidades Teóricas e Empiricas dos eventos: P(T > 68) e p(60 < T < 65) com os dois conjuntos gerados (item d):
#cálculo das probabilidades teóricas:

p_teo_Maior68 <- pnorm(q = 68, mean = TempMedia, sd = TempDP, lower.tail = FALSE) #normalização do evento P(T > 68)
p_teo_Entre60e65 <- pnorm(q = 65, mean = TempMedia, sd = TempDP) - pnorm(q = 60, mean = TempMedia, sd = TempDP)
  
#cálculo das probabilidades empiricas (valores do conjunto Box-Muller):

BM_p_empMaior68 <- mean(TempBM > 68)
BM_p_empEntre60e65 <- mean(TempBM > 60 & TempBM < 65)
  
#cálculo das probabilidades empíricas (valores do conjunto nativo do R):

R_p_empMaior68 <- mean(TempR > 68)
R_p_empEntre60e65 <- mean(TempR > 60 & TempR < 65)

#cálculo das probabilidades empíricas de P(T > T_crit) (item e)

BM_p_maiorTcrit  <- mean(TempBM > Tcrit) #Box-Muller
R_p_maiorTcrit <- mean(TempR > Tcrit) #nativo do R

#------------------------------------ item 4 ---------------------------------------------

#representação visual dos resultados obtidos para compreensão da questão (histogramas)

par(mfrow = c(1, 2)) #separa a janela em 2 para ver ambos os gráficos lado a lado

#histograma do conjunto Box-Muller

hist(TempBM,
      freq = FALSE, #plot da PDF
      breaks = 30, #faz 30 intervalos de largura em equilibrio para não quebrar a representação da amostra
       
      col = "lightgreen", #cor e legenda do gráfico
      main = "Temperatura X Normal (conjunto Box-Muller)",
      xlab = "Temperatura (Celsius)",
      ylab = "Densidade",
       
      xlim = c(48, 76), #padronização das escalas x e y para englobar os dados sem cortar o gráfico
      ylim = c(0, 0.14))

curve(dnorm(x, mean = TempMedia, sd = TempDP), #mostra a PDF da Normal teórica por meio da linha no histograma
      from = 48, #ponto inicial da curva
      to = 76, #ponto final da curva
      add = TRUE, #sobreposição da curva no histograma
      col = "red",
      lwd = 2.5) #espessura da linha
  
legend("topright",      #cria legenda do gráfico de temperaturas e da curva normal
      legend = c("Temperaturas", "Normal Teórica"),
      col = c("lightgreen", "red"),
      wd = c(10, 5),
      bty = "n", #remove o contorno da legenda
      cex = 0.85) #tamanho da fonte

#histograma do conjunto nativo do R (segue o mesmo modelo do histograma anterior)

hist(TempR,
    freq = FALSE,
    breaks = 30,
    col = "lightblue",
    main = "Temperatura X Normal (Conjunto Nativo do R)",
    xlab = "Temperatura (Celsius)",
    ylab = "Densidade",
    xlim = c(48, 76),
    ylim = c(0, 0.14))
  
curve(dnorm(x, mean = TempMedia, sd = TempDP),
      from = 48,
      to = 76,
      add = TRUE,
      col = "red",
      lwd = 2.5)
  
legend("topright",
      legend = c("Temperaturas", "Normal Teórica"),
      col = c("lightblue", "red"),
      lwd = c(10, 5),
      bty = "n",
      cex = 0.85)

TempBM_Q4 <- gerar_normal(n_Q4, TempMedia, TempDP)

# Questão 4
# Item 1
n_Q4 <- 100
set.seed(581562)

# Geração da binomial
rbinom_Q4 <- rbinom(n= n_Q4, size = 50, p=p_Q1)

# Geração da normal
TempBM_Q4 <- gerar_normal(n_Q4, TempMedia, TempDP)[1:n_Q4]

# Emparelhamento das variáveis
dados_Q4 <- data.frame(X = rbinom_Q4, T = TempBM_Q4)

# Item 2
# Gráfico de dispersão
plot(x = rbinom_Q4, y = TempBM_Q4,
     main = "Dispersão: Temperatura da CPU vs. Requisições",
     xlab = "Número de Requisições com Processamento Adicional (X)",
     ylab = "Temperatura da CPU (°C)",
     pch = 19,
     col = "steelblue")

# Coeficiente de Pearson
coef <- cor(rbinom_Q4, TempBM_Q4)

# Item 3
# Modelo de regressão linear simples (OLS)
modelo_ols <- lm(TempBM_Q4 ~ rbinom_Q4)

# Exibe os coeficientes estimados (Intercepto beta0 e Inclinação beta1)
coef(modelo_ols)

# Gráfico de dispersão com a reta ajustada
plot(x = rbinom_Q4, y = TempBM_Q4,
     main = "Regressão Linear: Temperatura vs. Requisições",
     xlab = "Número de Requisições com Processamento Adicional (X)",
     ylab = "Temperatura da CPU (°C)",
     pch = 19,
     col = "steelblue")

# Sobrepõe a reta de mínimos quadrados ao gráfico
abline(modelo_ols, col = "darkred", lwd = 2.5)

# Item 4
resumo <- summary(modelo_ols)
residuos <- resid(modelo_ols)

# Análise numérica dos resíduos
summary(residuos)          
sd(residuos)               # Desvio padrão residual 
shapiro.test(residuos)
