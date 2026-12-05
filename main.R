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
