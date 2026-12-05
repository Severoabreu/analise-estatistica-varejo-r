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
# (a) Medidas descritivas e diagramas de caixa (salvar em graficos/)

# (b) Teste F para igualdade das variâncias populacionais

# (c) Teste t bilateral (Welch) com base no resultado do item (b)

# (d) Graus de liberdade (fórmula de Welch) e comparação de valores críticos (nu exato vs. floor(nu))


# ==============================================================================
# ETAPA 3 - Preços da cesta básica (amostras pareadas)
# ==============================================================================
# (a) Justificativa do pareamento (no relatório/comentários)

# (b) Diferenças d_i = x_Centro,i - x_Heliopolis,i, média d_barra e desvio padrão s_D

# (c) Teste t para amostras pareadas (bilateral)


# ==============================================================================
# ETAPA 4 - Teste A/B do programa de fidelidade
# ==============================================================================
# (a) Proporções amostrais e verificação das condições da aproximação normal

# (b) Teste Z para duas proporções sem correção de continuidade (H1: p_A > p_B)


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
