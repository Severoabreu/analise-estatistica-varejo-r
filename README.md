# 📊 Análise Estatística e Inferência no Varejo em R

Estudo de caso aplicado em **R** com foco em procedimentos de **inferência estatística para duas populações** e **análise de relação entre variáveis quantitativas**, desenvolvido para a disciplina de **Estatística 2 (SOF0027G)** da Universidade de Pernambuco (UPE — Campus Garanhuns).

---

## 🎯 Contexto do Problema

A **Rede de Supermercados Serra Verde** mantém duas unidades no município de Garanhuns (PE): a loja **Centro** e a loja **Heliópolis**. Visando o planejamento operacional para o primeiro semestre de 2027, a gerência solicitou uma análise estatística baseada em dados coletados em outubro de 2026, avaliando cinco frentes estratégicas:

1. Ticket médio (valor gasto por compra)
2. Tempo de espera nas filas dos caixas
3. Comparativo de preços da cesta básica
4. Eficácia de abordagem no programa de fidelidade (Teste A/B)
5. Elasticidade/relação entre preço promocional e volume de vendas

---

## 🧪 Estrutura e Metodologia do Estudo

Todas as análises adotam o nível de significância padrão de **$\alpha = 0,05$**, contemplando formulação formal de hipóteses ($H_0$ e $H_1$), estatística de teste observada, valor crítico, *valor-p* e interpretação gerencial.

| Etapa | Foco da Análise | Técnicas e Testes Estatísticos Aplicados |
| :--- | :--- | :--- |
| **Etapa 1** | Valor gasto por compra (Centro vs. Heliópolis) | Estatística descritiva, Teste $Z$ para duas médias ($\sigma$ conhecidos), Teste $F$ para igualdade de variâncias e Teste $t$ com variância combinada (*pooled*) |
| **Etapa 2** | Tempo de espera na fila do caixa | Medidas de dispersão, *Boxplots*, Teste $F$ e Teste $t$ de Welch (variâncias heterogêneas e análise de graus de liberdade $\nu$) |
| **Etapa 3** | Cotação de preços da cesta básica (12 itens) | Teste $t$ para amostras pareadas ($d_i = \text{Centro}_i - \text{Heliópolis}_i$) |
| **Etapa 4** | Adesão ao programa de fidelidade | Teste $A/B$ (Teste $Z$ para duas proporções sem correção de continuidade) e validação da aproximação normal |
| **Etapa 5** | Preço promocional do frango vs. Volume vendido | Diagrama de dispersão, Correlação linear de Pearson ($r$), Regressão Linear Simples ($\hat{y} = \hat{a}x + \hat{b}$), ANOVA ($R^2$, $SQR$, $SQE$, $SQT$), testes $t$ dos parâmetros e análise de resíduos (homocedasticidade) |

---

## 📁 Organização do Repositório

```text
├── Docs/
│   └── estudo_caso_R (1).pdf         # Enunciado oficial do estudo de caso
├── graficos/
│   ├── etapa2_boxplot_fila.png       # Boxplots do tempo de espera na fila (Etapa 2)
│   ├── etapa5_dispersao_frango.png   # Dispersão preço vs. quantidade com reta ajustada (Etapa 5)
│   └── etapa5_residuos.png           # Resíduos vs. valores ajustados (Etapa 5)
├── dados_estudo_caso.R               # Base de dados estruturada das 5 etapas
├── analise_serra_verde.R             # Script principal comentado com os testes e gráficos
├── relatorio_final.pdf               # Relatório completo com saídas do R, gráficos e conclusões
├── .gitignore                        # Arquivos temporários do R/RStudio/VS Code ignorados
└── README.md                         # Documentação do projeto
```

---

## ⚙️ Como Executar

1. Instale o **R** (https://cran.r-project.org/) e o pacote obrigatório `BSDA`:
   ```r
   install.packages("BSDA")
   ```
2. Execute o script principal a partir da raiz do repositório:
   ```bash
   Rscript analise_serra_verde.R
   ```
