# ==============================================================================
# Análise Estatística - Rede de Supermercados Serra Verde (Garanhuns - PE)
# Disciplina: Estatística 2 (SOF0027G) - UPE Campus Garanhuns
# Prof. Dr. Lucas Silva do Amaral
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Preparação do ambiente
# ------------------------------------------------------------------------------
# Caso o pacote BSDA ainda não esteja instalado, execute uma vez no console:
# install.packages("BSDA")

library(BSDA)

# Carregar a base de dados (deve estar na mesma pasta deste script)
source("dados_estudo_caso.R")

# Garantir que a pasta de gráficos exista
if (!dir.exists("graficos")) {
  dir.create("graficos", recursive = TRUE)
}

# Nível de significância padrão adotado no estudo
alpha <- 0.05


# ==============================================================================
# ETAPA 1 - Valor gasto por compra (Centro vs. Heliópolis)
# ==============================================================================
cat("\n==================== ETAPA 1: VALOR GASTO POR COMPRA ====================\n")

# ------------------------------------------------------------------------------
# (a) Média, mediana e desvio padrão em cada loja
# ------------------------------------------------------------------------------
n1_e1 <- length(valor_centro)
n2_e1 <- length(valor_heliopolis)

resumo_etapa1 <- data.frame(
  Loja = c("Centro", "Heliópolis"),
  n = c(n1_e1, n2_e1),
  Media = c(mean(valor_centro), mean(valor_heliopolis)),
  Mediana = c(median(valor_centro), median(valor_heliopolis)),
  Desvio_Padrao = c(sd(valor_centro), sd(valor_heliopolis)),
  Variancia = c(var(valor_centro), var(valor_heliopolis))
)
cat("\n--- Etapa 1(a): Estatísticas Descritivas ---\n")
print(resumo_etapa1, row.names = FALSE)

# ------------------------------------------------------------------------------
# (b) Teste Z para duas médias (variâncias populacionais conhecidas)
# sigma_1 = 32 (Centro), sigma_2 = 30 (Heliópolis)
# H0: mu_Centro = mu_Heliopolis  (mu_1 - mu_2 = 0)
# H1: mu_Centro > mu_Heliopolis  (mu_1 - mu_2 > 0)  [unilateral à direita]
# ------------------------------------------------------------------------------
teste_z_e1 <- z.test(
  x = valor_centro,
  y = valor_heliopolis,
  sigma.x = 32,
  sigma.y = 30,
  alternative = "greater",
  conf.level = 1 - alpha
)
z_crit_e1 <- qnorm(1 - alpha)

cat("\n--- Etapa 1(b): Teste Z para duas médias (variâncias conhecidas) ---\n")
print(teste_z_e1)
cat(sprintf("Valor crítico (z_crit, unilateral à direita, alpha = %.2f): %.4f\n", alpha, z_crit_e1))

# ------------------------------------------------------------------------------
# (c) Teste F para igualdade das variâncias populacionais
# H0: sigma_1^2 = sigma_2^2  (sigma_1^2 / sigma_2^2 = 1)
# H1: sigma_1^2 != sigma_2^2 (sigma_1^2 / sigma_2^2 != 1) [bilateral]
# ------------------------------------------------------------------------------
teste_f_e1 <- var.test(
  x = valor_centro,
  y = valor_heliopolis,
  alternative = "two.sided",
  conf.level = 1 - alpha
)
f_crit_inf_e1 <- qf(alpha / 2, df1 = n1_e1 - 1, df2 = n2_e1 - 1)
f_crit_sup_e1 <- qf(1 - alpha / 2, df1 = n1_e1 - 1, df2 = n2_e1 - 1)

cat("\n--- Etapa 1(c): Teste F para igualdade de variâncias ---\n")
print(teste_f_e1)
cat(sprintf(
  "Valores críticos (F_inf, F_sup) com gl1 = %d e gl2 = %d (alpha = %.2f): [%.4f ; %.4f]\n",
  n1_e1 - 1, n2_e1 - 1, alpha, f_crit_inf_e1, f_crit_sup_e1
))

# ------------------------------------------------------------------------------
# (d) Teste t adequado com base no item (c) para as mesmas hipóteses de (b)
# Como o teste F não rejeita H0 (variâncias populacionais homogêneas),
# aplica-se o teste t de Student com variância combinada (pooled: var.equal = TRUE).
# H0: mu_Centro = mu_Heliopolis
# H1: mu_Centro > mu_Heliopolis  [unilateral à direita]
# ------------------------------------------------------------------------------
teste_t_e1 <- t.test(
  x = valor_centro,
  y = valor_heliopolis,
  alternative = "greater",
  var.equal = TRUE,
  conf.level = 1 - alpha
)
gl_e1 <- n1_e1 + n2_e1 - 2
t_crit_e1 <- qt(1 - alpha, df = gl_e1)

cat("\n--- Etapa 1(d): Teste t com variância combinada (pooled) ---\n")
print(teste_t_e1)
cat(sprintf("Valor crítico (t_crit, unilateral à direita, gl = %d, alpha = %.2f): %.4f\n", gl_e1, alpha, t_crit_e1))

# ------------------------------------------------------------------------------
# (e) Comparação das conclusões dos itens (b) e (d)
# ------------------------------------------------------------------------------
comparacao_e1 <- data.frame(
  Teste = c("Teste Z (variâncias conhecidas)", "Teste t (variância combinada)"),
  Estatistica_Obs = c(unname(teste_z_e1$statistic), unname(teste_t_e1$statistic)),
  Valor_Critico = c(z_crit_e1, t_crit_e1),
  Valor_p = c(teste_z_e1$p.value, teste_t_e1$p.value),
  Decisao = ifelse(c(teste_z_e1$p.value, teste_t_e1$p.value) <= alpha, "Rejeita H0", "Não rejeita H0")
)
cat("\n--- Etapa 1(e): Comparação Teste Z vs. Teste t ---\n")
print(comparacao_e1, row.names = FALSE)


# ==============================================================================
# ETAPA 2 - Tempo de espera na fila do caixa (Centro vs. Heliópolis)
# ==============================================================================
cat("\n==================== ETAPA 2: TEMPO DE ESPERA NA FILA ====================\n")

# ------------------------------------------------------------------------------
# (a) Medidas descritivas e diagramas de caixa (boxplots)
# ------------------------------------------------------------------------------
n1_e2 <- length(tempo_centro)
n2_e2 <- length(tempo_heliopolis)

resumo_etapa2 <- data.frame(
  Loja = c("Centro", "Heliópolis"),
  n = c(n1_e2, n2_e2),
  Media = c(mean(tempo_centro), mean(tempo_heliopolis)),
  Mediana = c(median(tempo_centro), median(tempo_heliopolis)),
  Desvio_Padrao = c(sd(tempo_centro), sd(tempo_heliopolis)),
  Variancia = c(var(tempo_centro), var(tempo_heliopolis)),
  Minimo = c(min(tempo_centro), min(tempo_heliopolis)),
  Q1 = c(quantile(tempo_centro, 0.25), quantile(tempo_heliopolis, 0.25)),
  Q3 = c(quantile(tempo_centro, 0.75), quantile(tempo_heliopolis, 0.75)),
  Maximo = c(max(tempo_centro), max(tempo_heliopolis)),
  IIQ = c(IQR(tempo_centro), IQR(tempo_heliopolis))
)
cat("\n--- Etapa 2(a): Medidas Descritivas ---\n")
print(resumo_etapa2, row.names = FALSE)

# Construção e salvamento dos diagramas de caixa (boxplots)
png(filename = "graficos/etapa2_boxplot_fila.png", width = 800, height = 550, res = 120)
boxplot(
  tempo_centro, tempo_heliopolis,
  names = c("Centro (n = 15)", "Heliópolis (n = 16)"),
  main = "Tempo de Espera na Fila do Caixa por Loja",
  ylab = "Tempo de espera (minutos)",
  xlab = "Unidade - Rede Serra Verde",
  col = c("#4C9BE8", "#E8834C"),
  border = "#2C3E50",
  las = 1
)
grid(nx = NA, ny = NULL, col = "lightgray", lty = "dotted")
dev.off()
cat("Gráfico salvo em: graficos/etapa2_boxplot_fila.png\n")

# ------------------------------------------------------------------------------
# (b) Teste F para igualdade das variâncias populacionais
# H0: sigma_1^2 = sigma_2^2  (sigma_1^2 / sigma_2^2 = 1)
# H1: sigma_1^2 != sigma_2^2 (sigma_1^2 / sigma_2^2 != 1) [bilateral]
# ------------------------------------------------------------------------------
teste_f_e2 <- var.test(
  x = tempo_centro,
  y = tempo_heliopolis,
  alternative = "two.sided",
  conf.level = 1 - alpha
)
f_crit_inf_e2 <- qf(alpha / 2, df1 = n1_e2 - 1, df2 = n2_e2 - 1)
f_crit_sup_e2 <- qf(1 - alpha / 2, df1 = n1_e2 - 1, df2 = n2_e2 - 1)

cat("\n--- Etapa 2(b): Teste F para igualdade de variâncias ---\n")
print(teste_f_e2)
cat(sprintf(
  "Valores críticos (F_inf, F_sup) com gl1 = %d e gl2 = %d (alpha = %.2f): [%.4f ; %.4f]\n",
  n1_e2 - 1, n2_e2 - 1, alpha, f_crit_inf_e2, f_crit_sup_e2
))

# ------------------------------------------------------------------------------
# (c) Teste t de Welch (variâncias heterogêneas)
# Como o teste F rejeita H0, aplica-se o teste t de Welch (var.equal = FALSE).
# H0: mu_Centro = mu_Heliopolis
# H1: mu_Centro != mu_Heliopolis [bilateral]
# ------------------------------------------------------------------------------
teste_t_e2 <- t.test(
  x = tempo_centro,
  y = tempo_heliopolis,
  alternative = "two.sided",
  var.equal = FALSE,
  conf.level = 1 - alpha
)
nu_r_e2 <- unname(teste_t_e2$parameter)
t_crit_exato_e2 <- qt(1 - alpha / 2, df = nu_r_e2)

cat("\n--- Etapa 2(c): Teste t de Welch (bilateral) ---\n")
print(teste_t_e2)
cat(sprintf(
  "Valor crítico bilateral (+/- t_crit, nu = %.4f, alpha = %.2f): +/- %.4f\n",
  nu_r_e2, alpha, t_crit_exato_e2
))

# ------------------------------------------------------------------------------
# (d) Fórmula dos graus de liberdade de Welch (nu) e comparação de valores críticos
# ------------------------------------------------------------------------------
s1_sq_e2 <- var(tempo_centro)
s2_sq_e2 <- var(tempo_heliopolis)

nu_formula_e2 <- ((s1_sq_e2 / n1_e2) + (s2_sq_e2 / n2_e2))^2 / (
  ((s1_sq_e2 / n1_e2)^2 / (n1_e2 - 1)) + ((s2_sq_e2 / n2_e2)^2 / (n2_e2 - 1))
)
nu_inteiro_e2 <- floor(nu_formula_e2)
t_crit_inteiro_e2 <- qt(1 - alpha / 2, df = nu_inteiro_e2)

cat("\n--- Etapa 2(d): Graus de Liberdade de Welch (nu exato vs. parte inteira) ---\n")
cat(sprintf("nu calculado pela fórmula de Welch: %.4f (R informou: %.4f)\n", nu_formula_e2, nu_r_e2))
cat(sprintf("Parte inteira floor(nu): %d\n", nu_inteiro_e2))
cat(sprintf("Valor crítico com nu exato (%.4f):   +/- %.4f\n", nu_formula_e2, t_crit_exato_e2))
cat(sprintf("Valor crítico com floor(nu) (%d):     +/- %.4f\n", nu_inteiro_e2, t_crit_inteiro_e2))
cat(sprintf("Diferença absoluta nos valores críticos: %.4f\n", abs(t_crit_inteiro_e2 - t_crit_exato_e2)))


# ==============================================================================
# ETAPA 3 - Preços da cesta básica (amostras pareadas)
# ==============================================================================
cat("\n==================== ETAPA 3: PREÇOS DA CESTA BÁSICA ====================\n")

# ------------------------------------------------------------------------------
# (a) Justificativa do pareamento:
# As amostras são pareadas (dependentes) porque cada observação na loja Centro
# está diretamente ligada à observação do MESMO produto (mesma especificação/peso)
# cotado na MESMA data na loja Heliópolis. A fonte do pareamento é o próprio
# produto da cesta básica cotado simultaneamente nas duas unidades, eliminando a
# enorme variação natural de preço entre itens diferentes (ex.: sal vs. arroz 5 kg).
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# (b) Diferenças d_i = x_Centro,i - x_Heliopolis,i, média d_barra e desvio padrão s_D
# ------------------------------------------------------------------------------
d_e3 <- preco_centro - preco_heliopolis
n_e3 <- length(d_e3)
d_barra_e3 <- mean(d_e3)
s_d_e3 <- sd(d_e3)

tabela_e3 <- data.frame(
  Produto = cesta_basica$produto,
  Centro = preco_centro,
  Heliopolis = preco_heliopolis,
  Diferenca_di = d_e3
)
cat("\n--- Etapa 3(b): Tabela de Diferenças (d_i = Centro - Heliópolis) ---\n")
print(tabela_e3, row.names = FALSE)
cat(sprintf("\nNúmero de pares (n): %d\n", n_e3))
cat(sprintf("Média das diferenças (d_barra): R$ %.4f\n", d_barra_e3))
cat(sprintf("Desvio padrão das diferenças (s_D): R$ %.4f\n", s_d_e3))

# ------------------------------------------------------------------------------
# (c) Teste t para amostras pareadas (bilateral)
# H0: mu_D = 0  (não há diferença entre os preços médios das duas lojas)
# H1: mu_D != 0 (há diferença entre os preços médios das duas lojas)
# ------------------------------------------------------------------------------
teste_t_e3 <- t.test(
  x = preco_centro,
  y = preco_heliopolis,
  paired = TRUE,
  alternative = "two.sided",
  conf.level = 1 - alpha
)
gl_e3 <- n_e3 - 1
t_crit_e3 <- qt(1 - alpha / 2, df = gl_e3)

cat("\n--- Etapa 3(c): Teste t para amostras pareadas ---\n")
print(teste_t_e3)
cat(sprintf(
  "Valor crítico bilateral (+/- t_crit, gl = %d, alpha = %.2f): +/- %.4f\n",
  gl_e3, alpha, t_crit_e3
))


# ==============================================================================
# ETAPA 4 - Teste A/B do programa de fidelidade
# ==============================================================================
cat("\n==================== ETAPA 4: TESTE A/B DO PROGRAMA DE FIDELIDADE ====================\n")

# ------------------------------------------------------------------------------
# (a) Proporções amostrais e verificação das condições da aproximação normal
# Abordagem A: convite verbal pelo operador de caixa
# Abordagem B: entrega de folheto explicativo
# ------------------------------------------------------------------------------
p_hat_A <- adesoes_A / n_A
p_hat_B <- adesoes_B / n_B

# Proporção combinada (pooled), usada na estatística Z sob H0: p_A = p_B
p_hat_comb <- (adesoes_A + adesoes_B) / (n_A + n_B)

resumo_etapa4 <- data.frame(
  Abordagem = c("A (convite verbal)", "B (folheto)"),
  n = c(n_A, n_B),
  Adesoes = c(adesoes_A, adesoes_B),
  Proporcao = c(p_hat_A, p_hat_B)
)
cat("\n--- Etapa 4(a): Proporções Amostrais de Adesão ---\n")
print(resumo_etapa4, row.names = FALSE)
cat(sprintf("Proporção combinada (p_hat = (x_A + x_B) / (n_A + n_B)): %.4f\n", p_hat_comb))

# Condições de validade da aproximação normal: n*p >= 5 e n*(1 - p) >= 5
# (verificadas com as proporções amostrais e com a proporção combinada)
condicoes_e4 <- data.frame(
  Condicao = c(
    "n_A * p_hat_A", "n_A * (1 - p_hat_A)",
    "n_B * p_hat_B", "n_B * (1 - p_hat_B)",
    "n_A * p_hat", "n_A * (1 - p_hat)",
    "n_B * p_hat", "n_B * (1 - p_hat)"
  ),
  Valor = c(
    n_A * p_hat_A, n_A * (1 - p_hat_A),
    n_B * p_hat_B, n_B * (1 - p_hat_B),
    n_A * p_hat_comb, n_A * (1 - p_hat_comb),
    n_B * p_hat_comb, n_B * (1 - p_hat_comb)
  )
)
condicoes_e4$Atende_5 <- ifelse(condicoes_e4$Valor >= 5, "Sim", "Não")

cat("\n--- Etapa 4(a): Condições da Aproximação Normal (>= 5) ---\n")
print(condicoes_e4, row.names = FALSE)
if (all(condicoes_e4$Valor >= 5)) {
  cat("Todas as condições são atendidas: a aproximação normal é válida.\n")
} else {
  cat("ATENÇÃO: alguma condição não é atendida; a aproximação normal é questionável.\n")
}

# ------------------------------------------------------------------------------
# (b) Teste Z para duas proporções SEM correção de continuidade
# H0: p_A = p_B  (p_A - p_B = 0)
# H1: p_A > p_B  (p_A - p_B > 0)  [unilateral à direita]
# Estatística: Z = (p_hat_A - p_hat_B) / sqrt(p_hat * (1 - p_hat) * (1/n_A + 1/n_B))
# ------------------------------------------------------------------------------
cat("\n--- Etapa 4(b): Teste Z para duas proporções (sem correção de continuidade) ---\n")
cat("H0: p_A = p_B\n")
cat("H1: p_A > p_B  [unilateral à direita]\n")

# Cálculo direto da estatística Z (conforme as notas de aula)
erro_padrao_e4 <- sqrt(p_hat_comb * (1 - p_hat_comb) * (1 / n_A + 1 / n_B))
z_obs_e4 <- (p_hat_A - p_hat_B) / erro_padrao_e4
z_crit_e4 <- qnorm(1 - alpha)
p_valor_e4 <- pnorm(z_obs_e4, lower.tail = FALSE)

# Conferência com prop.test (correct = FALSE): X-squared = z_obs^2
teste_prop_e4 <- prop.test(
  x = c(adesoes_A, adesoes_B),
  n = c(n_A, n_B),
  alternative = "greater",
  conf.level = 1 - alpha,
  correct = FALSE
)
print(teste_prop_e4)

cat(sprintf("Erro padrão (com p_hat combinada): %.4f\n", erro_padrao_e4))
cat(sprintf("Estatística observada (z_obs): %.4f\n", z_obs_e4))
cat(sprintf("Conferência: sqrt(X-squared do prop.test) = %.4f\n", sqrt(unname(teste_prop_e4$statistic))))
cat(sprintf("Valor crítico (z_crit, unilateral à direita, alpha = %.2f): %.4f\n", alpha, z_crit_e4))
cat(sprintf("Valor-p (cálculo direto): %.4f | Valor-p (prop.test): %.4f\n", p_valor_e4, teste_prop_e4$p.value))

if (z_obs_e4 > z_crit_e4) {
  cat(sprintf(
    "Conclusão: z_obs = %.4f > z_crit = %.4f (valor-p = %.4f <= %.2f) -> Rejeita-se H0.\n",
    z_obs_e4, z_crit_e4, p_valor_e4, alpha
  ))
  cat("Há evidência estatística, ao nível de 5%, de que a proporção de adesão ao programa de\n")
  cat("fidelidade com o convite verbal (A) é superior à obtida com o folheto (B).\n")
} else {
  cat(sprintf(
    "Conclusão: z_obs = %.4f <= z_crit = %.4f (valor-p = %.4f > %.2f) -> Não se rejeita H0.\n",
    z_obs_e4, z_crit_e4, p_valor_e4, alpha
  ))
  cat("Não há evidência estatística, ao nível de 5%, de que a proporção de adesão com o convite\n")
  cat("verbal (A) seja superior à obtida com o folheto (B).\n")
}


# ==============================================================================
# ETAPA 5 - Preço promocional do frango e quantidade vendida
# ==============================================================================
cat("\n==================== ETAPA 5: PREÇO DO FRANGO VS. QUANTIDADE VENDIDA ====================\n")

# x = preço promocional (R$/kg) | y = quantidade vendida (kg) | n = 12 semanas
n_e5 <- length(preco_frango)

# Modelo de regressão linear simples (ajustado aqui para reutilizar a reta no gráfico do item (a))
modelo_e5 <- lm(qtd_frango ~ preco_frango)

# ------------------------------------------------------------------------------
# (a) Diagrama de dispersão com a reta ajustada
# ------------------------------------------------------------------------------
png(filename = "graficos/etapa5_dispersao_frango.png", width = 800, height = 550, res = 120)
plot(
  x = preco_frango,
  y = qtd_frango,
  main = "Preço Promocional do Frango vs. Quantidade Vendida (Loja Centro)",
  xlab = "Preço do frango congelado (R$/kg)",
  ylab = "Quantidade vendida (kg)",
  pch = 19,
  col = "#4C9BE8",
  las = 1,
  cex.main = 0.95
)
abline(modelo_e5, col = "#E8834C", lwd = 2)
grid(col = "lightgray", lty = "dotted")
legend(
  "topright",
  legend = c("Semanas observadas", "Reta de regressão ajustada"),
  pch = c(19, NA), lty = c(NA, 1), lwd = c(NA, 2),
  col = c("#4C9BE8", "#E8834C"),
  bty = "n", cex = 0.8
)
invisible(dev.off())

cat("\n--- Etapa 5(a): Diagrama de Dispersão ---\n")
cat("Gráfico salvo em: graficos/etapa5_dispersao_frango.png\n")
cat("Descrição: os pontos se distribuem em torno de uma reta (forma LINEAR), com a quantidade\n")
cat("vendida diminuindo à medida que o preço aumenta (sentido NEGATIVO/decrescente) e pouca\n")
cat("dispersão em torno da reta (intensidade FORTE; ver coeficiente de correlação no item (b)).\n")

# ------------------------------------------------------------------------------
# (b) Coeficiente de correlação linear de Pearson e classificação
# Escala adotada para |r|: 0 nula; (0; 0,3) fraca; [0,3; 0,6) moderada;
# [0,6; 0,9) forte; [0,9; 1) muito forte; 1 perfeita
# ------------------------------------------------------------------------------
r_e5 <- cor(preco_frango, qtd_frango)

classificar_correlacao <- function(r) {
  r_abs <- abs(r)
  intensidade <- if (r_abs == 0) {
    "nula"
  } else if (r_abs < 0.3) {
    "fraca"
  } else if (r_abs < 0.6) {
    "moderada"
  } else if (r_abs < 0.9) {
    "forte"
  } else if (r_abs < 1) {
    "muito forte"
  } else {
    "perfeita"
  }
  sentido <- if (r > 0) "positiva" else if (r < 0) "negativa" else ""
  trimws(paste("correlação linear", intensidade, sentido))
}

cat("\n--- Etapa 5(b): Coeficiente de Correlação Linear de Pearson ---\n")
cat(sprintf("r = %.4f\n", r_e5))
cat(sprintf("Classificação: %s\n", classificar_correlacao(r_e5)))

# ------------------------------------------------------------------------------
# (c) Regressão linear simples y_hat = a_hat * x + b_hat
# No R: coeficiente "preco_frango" = a_hat (inclinação); "(Intercept)" = b_hat (intercepto)
# ------------------------------------------------------------------------------
resumo_modelo_e5 <- summary(modelo_e5)
b_hat_e5 <- unname(coef(modelo_e5)["(Intercept)"])
a_hat_e5 <- unname(coef(modelo_e5)["preco_frango"])

cat("\n--- Etapa 5(c): Modelo de Regressão Linear Simples ---\n")
print(resumo_modelo_e5)
cat(sprintf("a_hat (inclinação, linha 'preco_frango'):  %.4f\n", a_hat_e5))
cat(sprintf("b_hat (intercepto, linha '(Intercept)'):   %.4f\n", b_hat_e5))
cat(sprintf("Reta ajustada: y_hat = %.4f * x + %.4f\n", a_hat_e5, b_hat_e5))
cat(sprintf(
  "Interpretação de a_hat: a cada aumento de R$ 1,00 no preço do quilo do frango, a quantidade\nvendida semanal %s, em média, cerca de %.2f kg (e, a cada R$ 0,10, cerca de %.2f kg).\n",
  ifelse(a_hat_e5 < 0, "diminui", "aumenta"), abs(a_hat_e5), abs(a_hat_e5) / 10
))

# ------------------------------------------------------------------------------
# (d) Coeficiente de determinação (R^2) e tabela ANOVA
# SQT = SQR + SQE ; sigma^2_hat = QME = SQE / (n - 2)
# ------------------------------------------------------------------------------
r2_e5 <- resumo_modelo_e5$r.squared
anova_e5 <- anova(modelo_e5)

sqr_e5 <- anova_e5["preco_frango", "Sum Sq"]  # Soma de quadrados da regressão
sqe_e5 <- anova_e5["Residuals", "Sum Sq"]     # Soma de quadrados dos erros (resíduos)
sqt_e5 <- sqr_e5 + sqe_e5                     # Soma de quadrados total
sigma2_hat_e5 <- sqe_e5 / (n_e5 - 2)

cat("\n--- Etapa 5(d): R^2 e Tabela ANOVA ---\n")
print(anova_e5)
cat(sprintf("SQR (regressão, linha 'preco_frango'): %.4f\n", sqr_e5))
cat(sprintf("SQE (erro, linha 'Residuals'):         %.4f\n", sqe_e5))
cat(sprintf("SQT = SQR + SQE:                       %.4f\n", sqt_e5))
cat(sprintf("Conferência SQT = sum((y - y_barra)^2): %.4f\n", sum((qtd_frango - mean(qtd_frango))^2)))
cat(sprintf("sigma^2_hat = SQE / (n - 2) = %.4f / %d = %.4f\n", sqe_e5, n_e5 - 2, sigma2_hat_e5))
cat(sprintf("R^2 = SQR / SQT = %.4f (conferência: r^2 = %.4f)\n", r2_e5, r_e5^2))
cat(sprintf(
  "Interpretação: cerca de %.2f%% da variabilidade da quantidade vendida de frango é explicada\npela relação linear com o preço promocional; os %.2f%% restantes devem-se a outros fatores.\n",
  100 * r2_e5, 100 * (1 - r2_e5)
))

# ------------------------------------------------------------------------------
# (e) Testes t para os parâmetros do modelo (bilaterais, gl = n - 2)
# Inclinação:  H0: a = 0  vs.  H1: a != 0
# Intercepto:  H0: b = 0  vs.  H1: b != 0
# ------------------------------------------------------------------------------
coefs_e5 <- resumo_modelo_e5$coefficients
gl_e5 <- n_e5 - 2
t_crit_e5 <- qt(1 - alpha / 2, df = gl_e5)

testes_t_e5 <- data.frame(
  Parametro = c("a (inclinação)", "b (intercepto)"),
  H0 = c("a = 0", "b = 0"),
  H1 = c("a != 0", "b != 0"),
  Estimativa = coefs_e5[c("preco_frango", "(Intercept)"), "Estimate"],
  Erro_Padrao = coefs_e5[c("preco_frango", "(Intercept)"), "Std. Error"],
  t_obs = coefs_e5[c("preco_frango", "(Intercept)"), "t value"],
  Valor_p = coefs_e5[c("preco_frango", "(Intercept)"), "Pr(>|t|)"]
)
testes_t_e5$Decisao <- ifelse(abs(testes_t_e5$t_obs) > t_crit_e5, "Rejeita H0", "Não rejeita H0")

cat("\n--- Etapa 5(e): Testes t para os parâmetros a e b ---\n")
print(testes_t_e5, row.names = FALSE)
cat(sprintf(
  "Valor crítico bilateral (+/- t_crit, gl = %d, alpha = %.2f): +/- %.4f\n",
  gl_e5, alpha, t_crit_e5
))
cat(sprintf(
  "Conclusão (a): %s -> %s\n", testes_t_e5$Decisao[1],
  ifelse(testes_t_e5$Decisao[1] == "Rejeita H0",
         "o preço tem efeito linear significativo sobre a quantidade vendida.",
         "não há evidência de efeito linear do preço sobre a quantidade vendida.")
))
cat(sprintf(
  "Conclusão (b): %s -> %s\n", testes_t_e5$Decisao[2],
  ifelse(testes_t_e5$Decisao[2] == "Rejeita H0",
         "o intercepto é significativamente diferente de zero.",
         "não há evidência de que o intercepto seja diferente de zero.")
))

# ------------------------------------------------------------------------------
# (f) Estimativa da quantidade média vendida para preço = R$ 12,00/kg
# ------------------------------------------------------------------------------
y_hat_12_e5 <- unname(predict(modelo_e5, newdata = data.frame(preco_frango = 12)))

cat("\n--- Etapa 5(f): Previsão Pontual para R$ 12,00/kg ---\n")
cat(sprintf(
  "y_hat(12) = %.4f * 12 + %.4f = %.2f kg\n", a_hat_e5, b_hat_e5, y_hat_12_e5
))
cat(sprintf(
  "Estima-se que, em uma semana com preço de R$ 12,00/kg, sejam vendidos em média cerca de %.2f kg.\n",
  y_hat_12_e5
))

# ------------------------------------------------------------------------------
# (g) Resíduos vs. valores ajustados e pressuposto de homocedasticidade (S2)
# ------------------------------------------------------------------------------
ajustados_e5 <- fitted(modelo_e5)
residuos_e5 <- residuals(modelo_e5)

png(filename = "graficos/etapa5_residuos.png", width = 800, height = 550, res = 120)
plot(
  x = ajustados_e5,
  y = residuos_e5,
  main = "Resíduos vs. Valores Ajustados - Regressão do Frango",
  xlab = "Valores ajustados (kg)",
  ylab = "Resíduos (kg)",
  pch = 19,
  col = "#4C9BE8",
  las = 1
)
abline(h = 0, col = "#E8834C", lwd = 2, lty = "dashed")
grid(col = "lightgray", lty = "dotted")
invisible(dev.off())

cat("\n--- Etapa 5(g): Análise de Resíduos (Homocedasticidade - S2) ---\n")
cat("Gráfico salvo em: graficos/etapa5_residuos.png\n")
print(data.frame(
  Semana = frango$semana,
  Preco = preco_frango,
  Observado = qtd_frango,
  Ajustado = round(ajustados_e5, 2),
  Residuo = round(residuos_e5, 2)
), row.names = FALSE)
cat(sprintf(
  "Amplitude dos resíduos: [%.2f ; %.2f] kg | desvio padrão residual (sigma_hat): %.2f kg\n",
  min(residuos_e5), max(residuos_e5), sqrt(sigma2_hat_e5)
))
cat("Avaliação descritiva: os resíduos se distribuem aleatoriamente em torno de zero, sem padrão\n")
cat("sistemático (curvatura) e sem formato de funil (a dispersão não cresce nem diminui com os\n")
cat("valores ajustados). Assim, não há indícios de violação do pressuposto de homocedasticidade\n")
cat("(S2), ressalvando-se que, com apenas 12 observações, a avaliação gráfica é limitada.\n")

# ------------------------------------------------------------------------------
# (h) Discussão sobre extrapolação para preço = R$ 20,00/kg
# ------------------------------------------------------------------------------
y_hat_20_e5 <- unname(predict(modelo_e5, newdata = data.frame(preco_frango = 20)))

cat("\n--- Etapa 5(h): Extrapolação para R$ 20,00/kg ---\n")
cat(sprintf(
  "Faixa de preços observada: R$ %.2f a R$ %.2f por kg.\n", min(preco_frango), max(preco_frango)
))
cat(sprintf(
  "Valor que o modelo forneceria para R$ 20,00/kg: y_hat(20) = %.2f kg (apenas ilustrativo).\n",
  y_hat_20_e5
))
cat("Discussão: R$ 20,00/kg está muito acima do maior preço observado (R$ 13,90), configurando\n")
cat("EXTRAPOLAÇÃO. O modelo só foi validado dentro da faixa de R$ 9,90 a R$ 13,90; nada garante\n")
cat("que a relação continue linear fora dela (a demanda pode cair de forma não linear, clientes\n")
cat("podem migrar para concorrentes ou substitutos, e a reta pode levar a valores irreais).\n")
cat("Portanto, o modelo NÃO é adequado para estimar a quantidade vendida a R$ 20,00/kg; essa\n")
cat("previsão não deve embasar decisões gerenciais sem coleta de dados nessa faixa de preço.\n")
