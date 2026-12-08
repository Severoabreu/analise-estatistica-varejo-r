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
# (a) Diagrama de dispersão (salvar em graficos/)

# (b) Coeficiente de correlação linear de Pearson e classificação

# (c) Regressão linear simples y_hat = a_hat * x + b_hat

# (d) R^2, tabela ANOVA (SQR, SQE, SQT) e estimativa de sigma^2

# (e) Testes t para H0: a = 0 e H0: b = 0

# (f) Estimativa da quantidade média vendida para preço = R$ 12,00/kg

# (g) Gráfico de resíduos vs. valores ajustados (salvar em graficos/) e homocedasticidade (S2)

# (h) Discussão sobre extrapolação para preço = R$ 20,00/kg
