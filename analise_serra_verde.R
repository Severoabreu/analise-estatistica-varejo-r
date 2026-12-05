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
# (a) Média, mediana e desvio padrão em cada loja

# (b) Teste Z para duas médias (sigma_1 = 32, sigma_2 = 30; H1: mu_Centro > mu_Heliopolis)

# (c) Teste F para igualdade das variâncias populacionais

# (d) Teste t adequado com base no item (c) para as mesmas hipóteses do item (b)

# (e) Comparação das conclusões dos itens (b) e (d)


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
