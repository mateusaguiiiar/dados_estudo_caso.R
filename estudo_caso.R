# ==============================================================================
# UNIVERSIDADE DE PERNAMBUCO (UPE) - CAMPUS GARANHUNS
# Disciplina: Estatística 2 (SOF0027G) | Prof. Dr. Lucas Silva do Amaral
# Estudo de Caso no R - Rede de Supermercados Serra Verde
# Nível de significância adotado: alpha = 0.05
# ==============================================================================

library(BSDA)

# Cria a pasta 'graficos' caso não exista
if (!dir.exists("graficos")) dir.create("graficos")

alpha <- 0.05

# ==============================================================================
# ETAPA 1: VALOR GASTO POR COMPRA (R$)
# ==============================================================================
cat("\n==================== ETAPA 1 ====================\n")

centro <- c(128.97, 168.19, 181.26, 180.99, 206.17, 135.67, 165.41, 136.28, 102.40, 125.48,
            152.36, 118.71, 141.87, 183.85, 166.25, 166.31, 159.04, 142.39,  88.23, 179.73)

helio  <- c( 80.80, 132.48, 122.75, 130.12, 133.57, 115.98, 153.03,  87.45, 149.76,  75.24,
            161.59, 110.73, 137.22, 171.24,  61.12, 116.56, 143.20, 152.98)

# (a) Medidas descritivas: média, mediana e desvio padrão
cat("\n--- 1(a) Medidas Descritivas ---\n")
print(sapply(list(Centro = centro, Heliopolis = helio),
             function(x) c(Media = mean(x), Mediana = median(x), DP = sd(x))))

# (b) Teste Z para duas médias (sigma1 = 32, sigma2 = 30)
# H0: mu_Centro <= mu_Helio  vs  H1: mu_Centro > mu_Helio
cat("\n--- 1(b) Teste Z (Variâncias Conhecidas) ---\n")
print(z.test(centro, helio, alternative = "greater", sigma.x = 32, sigma.y = 30))
cat(sprintf("Valor crítico Z_crit (unilateral, alpha=0.05): %.4f\n", qnorm(1 - alpha)))

# (c) Teste F para igualdade de variâncias
# H0: sigma1^2 = sigma2^2  vs  H1: sigma1^2 != sigma2^2
cat("\n--- 1(c) Teste F ---\n")
print(var.test(centro, helio))
cat("Valores críticos F_crit (gl1=19, gl2=17): ",
    round(qf(c(alpha / 2, 1 - alpha / 2), 19, 17), 4), "\n")

# (d) Teste t com variância combinada (var.equal = TRUE, pois não rejeitamos H0 em 1c)
# H0: mu_Centro <= mu_Helio  vs  H1: mu_Centro > mu_Helio
cat("\n--- 1(d) Teste t com Variância Combinada ---\n")
print(t.test(centro, helio, alternative = "greater", var.equal = TRUE))
cat(sprintf("Valor crítico t_crit (gl=36, unilateral): %.4f\n", qt(1 - alpha, 20 + 18 - 2)))


# ==============================================================================
# ETAPA 2: TEMPO DE ESPERA NA FILA DO CAIXA (MINUTOS)
# ==============================================================================
cat("\n==================== ETAPA 2 ====================\n")

c2 <- c(8.4, 9.2, 4.4, 7.0, 8.3, 8.7, 7.9, 8.8, 7.5, 7.8, 7.4, 6.0, 6.3, 7.6, 6.6)
h2 <- c(12.6, 12.6, 14.1, 8.8, 12.9, 6.3, 6.5, 9.1, 9.7, 4.3, 3.9, 9.9, 6.4, 12.4, 10.0, 9.8)

# (a) Medidas descritivas e diagrama de caixa (boxplot)
cat("\n--- 2(a) Medidas Descritivas ---\n")
print(sapply(list(Centro = c2, Heliopolis = h2),
             function(x) c(Media = mean(x), Mediana = median(x), DP = sd(x), IIQ = IQR(x))))

png("graficos/etapa2_boxplot.png", width = 800, height = 550, res = 120)
boxplot(c2, h2, names = c("Centro", "Heliópolis"),
        main = "Tempo de Espera na Fila do Caixa",
        ylab = "Tempo de espera (min)", col = c("lightblue", "lightgreen"))
dev.off()

# (b) Teste F para igualdade de variâncias
cat("\n--- 2(b) Teste F ---\n")
print(var.test(c2, h2))
cat("Valores críticos F_crit (gl1=14, gl2=15): ",
    round(qf(c(alpha / 2, 1 - alpha / 2), 14, 15), 4), "\n")

# (c) Teste t de Welch (variâncias diferentes -> var.equal = FALSE)
# H0: mu_Centro = mu_Helio  vs  H1: mu_Centro != mu_Helio
cat("\n--- 2(c) Teste t de Welch ---\n")
res_welch <- t.test(c2, h2, alternative = "two.sided", var.equal = FALSE)
print(res_welch)

# (d) Graus de liberdade de Welch (nu) vs parte inteira
v1 <- var(c2); v2 <- var(h2); n1 <- length(c2); n2 <- length(h2)
nu <- (v1 / n1 + v2 / n2)^2 / ((v1 / n1)^2 / (n1 - 1) + (v2 / n2)^2 / (n2 - 1))
cat("\n--- 2(d) Graus de Liberdade de Welch ---\n")
cat(sprintf("nu exato = %.4f  -> t_crit = +/- %.4f\n", nu, qt(1 - alpha / 2, nu)))
cat(sprintf("floor(nu) = %d    -> t_crit = +/- %.4f\n", floor(nu), qt(1 - alpha / 2, floor(nu))))


# ==============================================================================
# ETAPA 3: PREÇOS DA CESTA BÁSICA (AMOSTRAS PAREADAS)
# ==============================================================================
cat("\n==================== ETAPA 3 ====================\n")

cen3 <- c(27.90, 8.49, 9.98, 16.90, 7.99, 5.79, 6.49, 4.29, 9.49, 2.99, 2.49, 24.90)
hel3 <- c(27.49, 8.29, 9.79, 16.49, 8.19, 5.49, 6.29, 4.19, 9.29, 2.89, 2.59, 24.39)

# (b) Diferenças d_i = Centro_i - Heliópolis_i
d <- cen3 - hel3
cat("\n--- 3(b) Diferenças Pareadas ---\n")
cat("Diferenças d_i:", d, "\n")
cat(sprintf("Média das diferenças (d_barra): %.4f | Desvio padrão (s_d): %.4f\n", mean(d), sd(d)))

# (c) Teste t pareado bilateral
# H0: mu_D = 0  vs  H1: mu_D != 0
cat("\n--- 3(c) Teste t Pareado ---\n")
print(t.test(cen3, hel3, paired = TRUE))
cat(sprintf("Valor crítico t_crit (gl=11, bilateral): +/- %.4f\n", qt(1 - alpha / 2, 11)))


# ==============================================================================
# ETAPA 4: TESTE A/B DO PROGRAMA DE FIDELIDADE (DUAS PROPORÇÕES)
# ==============================================================================
cat("\n==================== ETAPA 4 ====================\n")

x <- c(92, 68); n <- c(400, 400)

# (a) Proporções amostrais e condições de validade
p <- x / n
pc <- sum(x) / sum(n)
cat("\n--- 4(a) Proporções e Validade ---\n")
cat(sprintf("p_A = %.4f | p_B = %.4f | p_combinado = %.4f\n", p[1], p[2], pc))
cat("Valores esperados n*p e n*(1-p):", c(n * pc, n * (1 - pc)), "(todos >= 5)\n")

# (b) Teste Z para duas proporções sem correção de continuidade
# H0: p_A <= p_B  vs  H1: p_A > p_B
cat("\n--- 4(b) Teste Z para Duas Proporções ---\n")
print(prop.test(x, n, alternative = "greater", correct = FALSE))
z_obs <- (p[1] - p[2]) / sqrt(pc * (1 - pc) * (1 / n[1] + 1 / n[2]))
cat(sprintf("Z_obs = %.4f | Z_crit = %.4f | valor-p = %.5f\n",
            z_obs, qnorm(1 - alpha), pnorm(z_obs, lower.tail = FALSE)))


# ==============================================================================
# ETAPA 5: PREÇO DO FRANGO E QUANTIDADE VENDIDA (CORRELAÇÃO E REGRESSÃO)
# ==============================================================================
cat("\n==================== ETAPA 5 ====================\n")

preco <- c(9.90, 10.50, 11.20, 11.90, 12.50, 12.90, 13.50, 13.90, 10.90, 11.50, 12.20, 13.20)
qtd   <- c(412, 385, 378, 345, 338, 322, 309, 288, 370, 372, 340, 318)

mod <- lm(qtd ~ preco)

# (a) Diagrama de dispersão com reta ajustada
png("graficos/etapa5_dispersao.png", width = 800, height = 550, res = 120)
plot(preco, qtd, pch = 19, main = "Preço Promocional vs. Quantidade Vendida",
     xlab = "Preço (R$/kg)", ylab = "Quantidade vendida (kg)")
abline(mod, col = "red", lwd = 2)
dev.off()

# (b) Correlação linear de Pearson
cat("\n--- 5(b) Correlação de Pearson ---\n")
print(cor.test(preco, qtd))

# (c), (d), (e) Regressão linear simples e tabela ANOVA
cat("\n--- 5(c) e 5(e) Resumo da Regressão ---\n")
print(summary(mod))
cat(sprintf("Valor crítico t_crit para os parâmetros (gl=10, bilateral): +/- %.4f\n", qt(1 - alpha / 2, 10)))

cat("\n--- 5(d) Tabela ANOVA ---\n")
tab_anova <- anova(mod)
print(tab_anova)
SQR <- tab_anova[1, 2]; SQE <- tab_anova[2, 2]; SQT <- SQR + SQE
sigma2 <- SQE / (length(qtd) - 2)
cat(sprintf("SQR = %.2f | SQE = %.2f | SQT = %.2f | sigma_hat^2 = %.4f\n", SQR, SQE, SQT, sigma2))

# (f) Estimativa pontual para R$ 12,00/kg
cat("\n--- 5(f) Previsão para R$ 12,00/kg ---\n")
print(predict(mod, data.frame(preco = 12), interval = "confidence"))

# (g) Gráfico dos resíduos vs valores ajustados
png("graficos/etapa5_residuos.png", width = 800, height = 550, res = 120)
plot(fitted(mod), resid(mod), pch = 19, main = "Resíduos vs. Valores Ajustados",
     xlab = "Valores ajustados", ylab = "Resíduos")
abline(h = 0, lty = 2, col = "red")
dev.off()

# (h) Extrapolação para R$ 20,00/kg
cat("\n--- 5(h) Extrapolação para R$ 20,00/kg ---\n")
cat("Intervalo observado de preços:", range(preco), "\n")
cat(sprintf("Previsão para R$ 20,00/kg: %.2f kg\n", predict(mod, data.frame(preco = 20))))