library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)
library(survey)
library(srvyr)
library(ggplot2)
library(scales)
library(purrr)

# ==============================================================================
# PREPARAÇÃO DOS DADOS E DESENHO AMOSTRAL
# ==============================================================================
options(survey.lonely.psu = "adjust")

pof_composicional <- read_csv("data/pof_composicional.csv", show_col_types = FALSE)

vars_gasto <- c(
  "gasto_alimentacao", "gasto_habitacao", "gasto_vestuario",
  "gasto_transporte", "gasto_higiene", "gasto_saude",
  "gasto_educacao", "gasto_recreacao", "gasto_servicos_pessoais",
  "gasto_fumo", "gasto_despesas_diversas"
)

pof_prep <- pof_composicional %>%
  mutate(
    across(
      all_of(vars_gasto),
      ~ ifelse(renda_total > 0, .x / renda_total, NA_real_),
      .names = "prop_{.col}"
    )
  )

diagnostico_suporte <- pof_prep %>%
  select(starts_with("prop_gasto_")) %>%
  pivot_longer(everything(), names_to = "categoria", values_to = "prop") %>%
  group_by(categoria) %>%
  summarise(
    n_total  = n(),
    n_na     = sum(is.na(prop)),
    pct_zero = mean(prop == 0, na.rm = TRUE) * 100,
    pct_0_1  = mean(prop > 0 & prop < 1, na.rm = TRUE) * 100,
    pct_ge_1 = mean(prop >= 1, na.rm = TRUE) * 100,
    max_val  = max(prop, na.rm = TRUE),
    .groups  = "drop"
  )

desenho_pof <- pof_prep %>%
  as_survey_design(
    ids     = COD_UPA,
    strata  = estrato_pof,
    weights = peso_final,
    nest    = TRUE
  )

# ==============================================================================
# 0. TEMA E PALETA PADRONIZADOS PARA PUBLICAÇÃO
# ==============================================================================
paleta_pof <- c(
  azul_escuro = "#1B365D",
  azul_medio  = "#2B6CB0",
  verde_agua  = "#2C7A7B",
  laranja     = "#DD6B20",
  vinho       = "#9B2C2C",
  cinza_texto = "#2D3748",
  cinza_grade = "#E2E8F0"
)

theme_pof <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      text               = element_text(color = paleta_pof["cinza_texto"]),
      plot.title         = element_text(face = "bold", size = base_size + 2, margin = margin(b = 4)),
      plot.subtitle      = element_text(color = "#4A5568", size = base_size - 1, margin = margin(b = 12)),
      plot.caption       = element_text(color = "#718096", size = base_size - 3, hjust = 0, margin = margin(t = 10)),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = paleta_pof["cinza_grade"], linewidth = 0.4),
      axis.title         = element_text(face = "bold", size = base_size - 1),
      axis.text          = element_text(color = "#4A5568"),
      strip.text         = element_text(face = "bold", size = base_size - 1, color = paleta_pof["azul_escuro"]),
      strip.background   = element_rect(fill = "#EDF2F7", color = NA),
      legend.position    = "bottom",
      legend.title       = element_text(face = "bold", size = base_size - 1)
    )
}

# Dicionário de rótulos limpos para as categorias de gasto
rotulos_gastos <- c(
  "prop_gasto_alimentacao"       = "Alimentação",
  "prop_gasto_habitacao"         = "Habitação",
  "prop_gasto_transporte"        = "Transporte",
  "prop_gasto_saude"             = "Saúde",
  "prop_gasto_educacao"          = "Educação",
  "prop_gasto_vestuario"         = "Vestuário",
  "prop_gasto_higiene"           = "Higiene e Cuidados",
  "prop_gasto_recreacao"         = "Recreação e Cultura",
  "prop_gasto_servicos_pessoais" = "Serviços Pessoais",
  "prop_gasto_fumo"              = "Fumo",
  "prop_gasto_despesas_diversas" = "Despesas Diversas"
)

# ==============================================================================
# GRÁFICO 1: DIAGNÓSTICO DE SUPORTE (ZEROS vs. (0,1) vs. >= 1)
# Essencial para justificar a modelagem Beta Bessel e o tratamento de fronteira
# ==============================================================================
g1_suporte <- diagnostico_suporte %>%
  mutate(categoria_nome = recode(categoria, !!!rotulos_gastos)) %>%
  select(categoria_nome, `Zero` = pct_zero, `Entre 0 e 1` = pct_0_1, `Um` = pct_ge_1) %>%
  pivot_longer(-categoria_nome, names_to = "faixa", values_to = "percentual") %>%
  mutate(
    faixa = factor(faixa, levels = c("Entre 0 e 1", "Zero", "Um")),
    categoria_nome = fct_reorder(categoria_nome, percentual * (faixa == "Entre 0 e 1"), .fun = sum)
  ) %>%
  ggplot(aes(x = categoria_nome, y = percentual / 100, fill = faixa)) +
  geom_col(width = 0.72, alpha = 0.92) +
  geom_text(
    aes(label = ifelse(percentual >= 4, sprintf("%.1f%%", percentual), "")),
    position = position_stack(vjust = 0.5),
    color = "white", fontface = "bold", size = 3.2
  ) +
  coord_flip() +
  scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.02))) +
  scale_fill_manual(
    values = c(
      "Entre 0 e 1" = unname(paleta_pof["azul_medio"]),
      "Zero"     = "#A0AEC0",
      "Um" = unname(paleta_pof["vinho"])
    )
  ) +
  labs(
    title    = "Composição do Suporte das Proporções de Gasto na Renda Total",
    x        = NULL,
    y        = "Percentual de Unidades de Consumo",
    fill     = "Proporção de Unidades com Valores Extremos ou Médios"
  ) +
  theme_pof() +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = paleta_pof["cinza_grade"]))

print(g1_suporte)

# ==============================================================================
# GRÁFICO 2: PAINEL DE DENSIDADES PONDERADAS (SMALL MULTIPLES)
# Mostra assimetria e caudas pesadas das principais categorias em (0, 1)
# ==============================================================================
cats_principais <- c(
  "prop_gasto_alimentacao", "prop_gasto_habitacao",
  "prop_gasto_transporte", "prop_gasto_saude",
  "prop_gasto_educacao", "prop_gasto_vestuario"
)

g2_densidades <- pof_prep %>%
  select(peso_final, all_of(cats_principais)) %>%
  pivot_longer(-peso_final, names_to = "categoria", values_to = "prop") %>%
  filter(!is.na(prop), prop > 0, prop < 1) %>%
  mutate(categoria_nome = recode(categoria, !!!rotulos_gastos)) %>%
  ggplot(aes(x = prop, weight = peso_final)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40, fill = paleta_pof["azul_medio"], alpha = 0.35) +
  geom_density(color = paleta_pof["azul_escuro"], linewidth = 0.9) +
  facet_wrap(~ categoria_nome, scales = "free_y", ncol = 3) +
  scale_x_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  labs(
    title    = "Distribuição Ponderada das Proporções de Gasto",
    x        = "Proporção da Renda Total",
    y        = "Densidade Estimada",
    caption  = "Nota: Exclui valores nulos (y = 0) e proporções >= 100% da renda."
  ) +
  theme_pof()

print(g2_densidades)

# ==============================================================================
# GRÁFICO 3: CURVA DE ENGEL PONDERADA (PROPORÇÃO DE GASTO POR DECIL DE RENDA)
# Compara simultaneamente 4 categorias essenciais ao longo da distribuição de renda
# ==============================================================================

cats_engel <- c(
  "prop_gasto_alimentacao", "prop_gasto_habitacao",
  "prop_gasto_transporte", "prop_gasto_saude"
)

dados_engel <- map_dfr(cats_engel, function(var) {
  desenho_pof %>%
    filter(!is.na(decil_renda), !is.na(.data[[var]]), .data[[var]] > 0, .data[[var]] < 1) %>%
    group_by(decil_renda) %>%
    summarise(
      mediana = survey_median(.data[[var]], vartype = "ci"),
      .groups = "drop"
    ) %>%
    mutate(categoria = var)
}) %>%
  mutate(categoria_nome = recode(categoria, !!!rotulos_gastos))

g3_engel <- dados_engel %>%
  ggplot(aes(x = factor(decil_renda), y = mediana, color = categoria_nome, group = categoria_nome)) +
  geom_ribbon(aes(ymin = mediana_low, ymax = mediana_upp, fill = categoria_nome), alpha = 0.12, color = NA) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_color_manual(values = c("#1B365D", "#2C7A7B", "#DD6B20", "#9B2C2C")) +
  scale_fill_manual(values = c("#1B365D", "#2C7A7B", "#DD6B20", "#9B2C2C")) +
  labs(
    title    = "Curvas de Engel Empíricas: Mediana Ponderada do Gasto por Decil de Renda",
    x        = "Decil de Renda Per Capita",
    y        = "Proporção Mediana da Renda",
    color    = "Categoria:",
    fill     = "Categoria:",
    caption  = "Fonte: POF/IBGE (estimativas ponderadas pelo desenho amostral)."
  ) +
  theme_pof()

print(g3_engel)

# ==============================================================================
# GRÁFICO 4: HETEROCEDASTICIDADE / DISPERSÃO POR REGIÃO E SITUAÇÃO (URBANO/RURAL)
# Útil para justificar covariadas no submodelo de dispersão da Beta Bessel
# ==============================================================================
g4_box_regiao <- pof_prep %>%
  filter(prop_gasto_alimentacao > 0, prop_gasto_alimentacao < 1, !is.na(regiao), !is.na(situacao)) %>%
  ggplot(aes(x = regiao, y = prop_gasto_alimentacao, fill = situacao, weight = peso_final)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.85, width = 0.65, position = position_dodge(0.75)) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 0.75)) +
  scale_fill_manual(values = c(unname(paleta_pof["azul_medio"]), unname(paleta_pof["laranja"]))) +
  labs(
    title    = "Proporção de Gasto com Alimentação por Região e Situação do Domicílio",
    x        = "Macrorregião",
    y        = "Proporção da Renda Total",
    fill     = "Situação:",
    caption  = "Nota: Outliers extremos omitidos visualmente"
  ) +
  theme_pof()

print(g4_box_regiao)

# ==============================================================================
# GRÁFICO 5: OUTRAS VARIÁVEIS — INSEGURANÇA ALIMENTAR E DIFICULDADE NO FIM DO MÊS
# Relaciona indicadores subjetivos de vulnerabilidade com o orçamento
# ==============================================================================
dados_vuln <- desenho_pof %>%
  filter(prop_gasto_alimentacao > 0, prop_gasto_alimentacao < 1, !is.na(inseguranca_alimentar)) %>%
  group_by(inseguranca_alimentar) %>%
  summarise(
    mediana = survey_median(prop_gasto_alimentacao, vartype = "ci"),
    quartis = survey_quantile(prop_gasto_alimentacao, quantiles = c(0.25, 0.75), vartype = NULL),
    .groups = "drop"
  )

g5_vulnerabilidade <- dados_vuln %>%
  ggplot(aes(x = fct_reorder(inseguranca_alimentar, mediana), y = mediana)) +
  geom_linerange(aes(ymin = quartis_q25, ymax = quartis_q75), color = paleta_pof["azul_medio"], linewidth = 3, alpha = 0.35) +
  geom_errorbar(aes(ymin = mediana_low, ymax = mediana_upp), width = 0.15, color = paleta_pof["azul_escuro"], linewidth = 0.8) +
  geom_point(size = 3.5, color = paleta_pof["laranja"]) +
  geom_text(aes(label = percent(mediana, accuracy = 0.1)), vjust = -1.2, fontface = "bold", size = 3.5) +
  coord_flip() +
  scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0.05, 0.15))) +
  labs(
    title    = "Comprometimento da Renda com Alimentação por Grau de Insegurança Alimentar",
    subtitle = "Ponto laranja: mediana ponderada | Barra azul clara: intervalo interquartil | Haste: IC 95%",
    x        = NULL,
    y        = "Proporção da Renda Total"
  ) +
  theme_pof() +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = paleta_pof["cinza_grade"]))

print(g5_vulnerabilidade)

# ==============================================================================
# GRÁFICO 6: COMPOSIÇÃO DAS FONTES DE RENDA POR DECIL (COVARIADAS ECONÔMICAS)
# Ajuda a explorar as variáveis de rendimento (rend_trab_*, rend_transf_*, etc.)
# ==============================================================================

# 1. Criar as proporções das fontes de renda no objeto survey
desenho_fontes <- desenho_pof %>%
  filter(rend_monetario_total > 0, !is.na(decil_renda)) %>%
  mutate(
    fonte_trabalho      = (rend_trab_empregado + rend_trab_empregador) / rend_monetario_total,
    fonte_conta_propria = rend_trab_conta_propria / rend_monetario_total,
    fonte_previdencia   = (rend_transf_inss + rend_transf_prev_publica + rend_transf_prev_privada) / rend_monetario_total,
    fonte_sociais       = rend_transf_prog_sociais / rend_monetario_total,
    fonte_outras        = (rend_transf_pensao_doacao + rend_transf_outras + rend_aluguel + rend_outras_rendas) / rend_monetario_total
  )

rotulos_fontes <- c(
  "fonte_trabalho"      = "Trabalho (Empregado/Empregador)",
  "fonte_conta_propria" = "Trabalho por Conta Própria",
  "fonte_previdencia"   = "Previdência (INSS/Púb./Priv.)",
  "fonte_sociais"       = "Programas Sociais",
  "fonte_outras"        = "Outras Fontes"
)

# 2. Calcular a média ponderada de cada fonte por decil e empilhar
dados_fontes_renda <- map_dfr(names(rotulos_fontes), function(var) {
  desenho_fontes %>%
    group_by(decil_renda) %>%
    summarise(
      media_pond = survey_mean(.data[[var]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(fonte = recode(var, !!!rotulos_fontes))
})

# 3. Gerar o Gráfico 6
g6_fontes_renda <- dados_fontes_renda %>%
  ggplot(aes(x = factor(decil_renda), y = media_pond, fill = fonte)) +
  geom_col(position = "fill", width = 0.78, alpha = 0.92) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "Composição Média da Renda Monetária por Decil Per Capita",
    subtitle = "Participação relativa das fontes de rendimento das unidades de consumo",
    x        = "Decil de Renda Per Capita",
    y        = "Participação na Renda Monetária"
  ) +
  theme_pof()

print(g6_fontes_renda)

# ==============================================================================
# 7. ANÁLISE DESCRITIVA COMPLETA DOS 11 CAMPOS DE GASTO (TABELA + GRÁFICO)
# ==============================================================================

props_gasto <- names(rotulos_gastos)

# Função auxiliar para assimetria ponderada (evita dependência externa)
assimetria_pond <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  x <- x[ok]; w <- w[ok] / sum(w[ok])
  mu <- sum(w * x)
  sd_w <- sqrt(sum(w * (x - mu)^2))
  sum(w * ((x - mu) / sd_w)^3)
}

# 7.1 Tabela descritiva ponderada completa para os 11 campos em (0, 1)
tabela_descritiva_11_campos <- map_dfr(props_gasto, function(var) {
  
  # Percentuais de suporte (ponderados pelo peso_final)
  suporte <- desenho_pof %>%
    filter(!is.na(.data[[var]])) %>%
    summarise(
      n_amostral   = unweighted(n()),
      pct_zero     = survey_mean(.data[[var]] == 0, vartype = NULL) * 100,
      pct_interval = survey_mean(.data[[var]] > 0 & .data[[var]] < 1, vartype = NULL) * 100,
      pct_ge_1     = survey_mean(.data[[var]] >= 1, vartype = NULL) * 100
    )
  
  # Estatísticas contínuas no suporte aberto (0, 1)
  stats_cont <- desenho_pof %>%
    filter(!is.na(.data[[var]]), .data[[var]] > 0, .data[[var]] < 1) %>%
    summarise(
      n_validos_01 = unweighted(n()),
      media        = survey_mean(.data[[var]], vartype = "se"),
      dp           = survey_sd(.data[[var]]),
      quartis      = survey_quantile(.data[[var]], quantiles = c(0.25, 0.50, 0.75), vartype = NULL)
    )
  
  # Assimetria ponderada
  dados_filt <- pof_prep %>% filter(!is.na(.data[[var]]), .data[[var]] > 0, .data[[var]] < 1)
  assim <- assimetria_pond(dados_filt[[var]], dados_filt$peso_final)
  
  bind_cols(
    tibble(categoria = recode(var, !!!rotulos_gastos)),
    suporte,
    stats_cont,
    tibble(assimetria = assim)
  )
}) %>%
  mutate(
    iiq = quartis_q75 - quartis_q25
  ) %>%
  select(
    Categoria        = categoria,
    `n (0,1)`        = n_validos_01,
    `Zeros (%)`      = pct_zero,
    `Em (0,1) (%)`   = pct_interval,
    `>= 1 (%)`       = pct_ge_1,
    `Média`          = media,
    `EP(Média)`      = media_se,
    `DP`             = dp,
    `P25`            = quartis_q25,
    `Mediana`        = quartis_q50,
    `P75`            = quartis_q75,
    `IIQ`            = iiq,
    `Assimetria`     = assimetria
  ) %>%
  arrange(desc(Mediana))

print(tabela_descritiva_11_campos, n = 11, width = Inf)

# ==============================================================================
# GRÁFICO 7: SÍNTESE COMPARATIVA DOS 11 CAMPOS DE GASTO (MEDIANA, IIQ E MÉDIA)
# ==============================================================================
g7_sintese_campos <- tabela_descritiva_11_campos %>%
  mutate(Categoria = fct_reorder(Categoria, Mediana)) %>%
  ggplot(aes(x = Categoria)) +
  geom_linerange(aes(ymin = P25, ymax = P75), color = paleta_pof["azul_medio"], linewidth = 3.5, alpha = 0.35) +
  geom_point(aes(y = Mediana, color = "Mediana"), size = 3.5) +
  geom_point(aes(y = `Média`, color = "Média"), size = 3, shape = 18) +
  geom_text(
    aes(y = P75, label = sprintf("Med: %s", percent(Mediana, accuracy = 0.1))),
    hjust = -0.15, size = 3.1, color = paleta_pof["cinza_texto"], fontface = "bold"
  ) +
  coord_flip() +
  scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0.02, 0.22))) +
  scale_color_manual(
    name = "Medida de Posição:",
    values = c("Mediana" = unname(paleta_pof["azul_escuro"]), "Média" = unname(paleta_pof["laranja"]))
  ) +
  labs(
    title    = "Comprometimento da Renda por Categoria de Gasto",
    subtitle = "Barra azul: intervalo interquartil | Ponto azul: mediana | Losango laranja: média",
    x        = NULL,
    y        = "Proporção da Renda Total"
  ) +
  theme_pof() +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = paleta_pof["cinza_grade"]))

print(g7_sintese_campos)