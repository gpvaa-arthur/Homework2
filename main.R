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

# Cálculo da CMF

CMF_Q1 <- pbinom(q=k_Q1, size = n_Q1, prob = p_Q1)

# Plotagem da CMF
plot(x = k_Q1, y = CMF_Q1,
     type = "s",              # cria uma função escada 
     lwd = 2.5,
     col = "darkred",
     main = "CMF - Binomial(n=50, p=0.36)",
     xlab = "Número Máximo de Sucessos (k)",
     ylab = "Probabilidade Acumulada",
     ylim = c(0, 1.05),
     xaxt = "n")

# Customização do eixo X, pontos de salto e linhas de referência
axis(1, at = k_Q1)
abline(h = c(0, 1), lty = 3, col = "gray50") # Limites teóricos [0, 1]

# Item 4 

prob_a = 1-sum(PMF_Q1[1:19])
prob_b = sum(PMF_Q1[31:42])
prob_c = PMF_Q1[31]

# Item 5
set.seed(581562)
amostraQ1 <- rbinom(n= n_Q1, size = 1, p= p_Q1)

mean(amostraQ1)

# Questão 2
# Item 3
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
