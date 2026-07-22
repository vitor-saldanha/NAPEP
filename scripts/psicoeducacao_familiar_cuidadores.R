# Carregando os pacotes necessários
library(tidyverse)
library(rstatix)
library(ggpubr)
library(patchwork)

# ==============================================================================
# PASSO 1: IMPORTAÇÃO E CONVERSÃO DOS TIPOS DE DADOS
# ==============================================================================

colunas_categoricas <- c(
  "sexo",
  "ocupacao",
  "parentesco_paciente",
  "conhecimento_ep",
  "conhecimento_tratamento_ep",
  "conhecimento_medicacoes_ep"
)

dados_inicial <- read_csv("dados/cuidadores/inicial.csv") %>%
  mutate(
    id = as.numeric(id),
    across(any_of(colunas_categoricas), as.factor),
    momento = "Inicial"
  ) %>%
  mutate(data_nasc_familiar = dmy(data_nasc_familiar))

dados_final <- read_csv("dados/cuidadores/final.csv") %>%
  mutate(
    id = as.numeric(id),
    across(any_of(colunas_categoricas), as.factor),
    momento = "Final"
  )

dados_cuidadores <- bind_rows(dados_inicial %>% select(-c(sexo, data_nasc_familiar, interesse_saber_ep, desejo_categoria)),
                              dados_final) %>%
  mutate(momento = factor(momento, levels = c("Inicial", "Final")))

# ==============================================================================
# PASSO 2: PREPARAÇÃO DO TEMA E DOS DADOS PAREADOS
# ==============================================================================

meu_tema_graficos <- theme_minimal() +
  theme(
    axis.title.x = element_text(face = "bold", margin = margin(t = 12)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 12)),
    axis.text = element_text(size = 11, color = "gray30"),
    plot.caption = element_text(color = "gray50", face = "italic", size = 9, margin = margin(t = 15)),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "none"
  )

ids_completos <- dados_cuidadores %>%
  drop_na(gad7_total, phq9_total) %>%
  count(id) %>%
  filter(n == 2) %>% # O cuidador precisa ter 2 linhas (Inicial e Final)
  pull(id)

banco_pareado <- dados_cuidadores %>%
  filter(id %in% ids_completos)

library(tidyverse)
library(rstatix)
library(ggpubr)
library(patchwork)

# ==============================================================================
# 1. CÁLCULOS ESTATÍSTICOS (Teste Pareado nos Bastidores)
# ==============================================================================
# O teste continua sendo pareado para garantir o rigor estatístico correto
stat_gad <- banco_pareado %>%
  t_test(gad7_total ~ momento, paired = TRUE) %>%
  add_significance() %>%
  add_xy_position(x = "momento")

stat_phq <- banco_pareado %>%
  t_test(phq9_total ~ momento, paired = TRUE) %>%
  add_significance() %>%
  add_xy_position(x = "momento")

# ==============================================================================
# 2. PLOTAGEM DOS BOXPLOTS (Estilo Limpo e Sólido)
# ==============================================================================
cores_escalas <- c("Inicial" = "#f6aa1c", "Final" = "#588157")

# Gráfico para o GAD-7 (Ansiedade)
grafico_gad_box <- ggboxplot(
  banco_pareado,
  x = "momento",
  y = "gad7_total",
  fill = "momento",
  palette = cores_escalas,
  width = 0.6,
  size = 0.8, # Deixa as bordas da caixa mais grossas e definidas, como na sua referência
  xlab = FALSE,
  ylab = "Pontuação Total do GAD-7",
  legend = "none"
) +
  stat_pvalue_manual(
    stat_gad,
    label = "p.signif",
    tip.length = 0.02,
    size = 6
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  meu_tema_graficos +
  theme(axis.title.x = element_blank())

# Gráfico para o PHQ-9 (Depressão)
grafico_phq_box <- ggboxplot(
  banco_pareado,
  x = "momento",
  y = "phq9_total",
  fill = "momento",
  palette = cores_escalas,
  width = 0.6,
  size = 0.8,
  xlab = FALSE,
  ylab = "Pontuação Total do PHQ-9",
  legend = "none"
) +
  stat_pvalue_manual(
    stat_phq,
    label = "p.signif",
    tip.length = 0.02,
    size = 6
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  meu_tema_graficos +
  theme(axis.title.x = element_blank())

# ==============================================================================
# 3. EXIBIÇÃO COMBINADA
# ==============================================================================
grafico_gad_box + grafico_phq_box

banco_pareado_fbis <- banco_pareado %>%
  mutate(
    # SEÇÃO A (Assistência na Vida Diária)
    secao_a_obj = rowMeans(select(., fbis_a1a, fbis_a2a, fbis_a3a, fbis_a4a, fbis_a5a, fbis_a6a, fbis_a7a, fbis_a8a, fbis_a9a), na.rm = TRUE),
    secao_a_subj = rowMeans(select(., fbis_a1b, fbis_a2b, fbis_a3b, fbis_a4b, fbis_a5b, fbis_a6b, fbis_a7b, fbis_a8b, fbis_a9b), na.rm = TRUE),
    # SEÇÃO B (Supervisão de Comportamentos)
    secao_b_obj = rowMeans(select(., fbis_b1a, fbis_b2a, fbis_b3a, fbis_b4a, fbis_b5a, fbis_b6a, fbis_b7a, fbis_b8a), na.rm = TRUE),
    secao_b_subj = rowMeans(select(., fbis_b1b, fbis_b2b, fbis_b3b, fbis_b4b, fbis_b5b, fbis_b6b, fbis_b7b, fbis_b8b), na.rm = TRUE),
    # SEÇÃO D (Impacto na Rotina - Objetiva)
    secao_d_obj = rowMeans(select(., fbis_d1a, fbis_d1b, fbis_d1c, fbis_d1d, fbis_d2, fbis_d3a, fbis_d3b, fbis_d3c, fbis_d3d, fbis_d3e, fbis_d3f), na.rm = TRUE),
    # SEÇÃO E (Preocupações com o Futuro - Subjetiva)
    secao_e_subj = rowMeans(select(., fbis_e1, fbis_e2, fbis_e3, fbis_e4, fbis_e5, fbis_e6, fbis_e7), na.rm = TRUE),
    # TOTAIS GERAIS
    total_geral_obj = rowMeans(select(.,
                                      fbis_a1a, fbis_a2a, fbis_a3a, fbis_a4a, fbis_a5a, fbis_a6a, fbis_a7a, fbis_a8a, fbis_a9a,
                                      fbis_b1a, fbis_b2a, fbis_b3a, fbis_b4a, fbis_b5a, fbis_b6a, fbis_b7a, fbis_b8a,
                                      fbis_d1a, fbis_d1b, fbis_d1c, fbis_d1d, fbis_d2, fbis_d3a, fbis_d3b, fbis_d3c, fbis_d3d, fbis_d3e, fbis_d3f
    ), na.rm = TRUE),
    total_geral_subj = rowMeans(select(.,
                                       fbis_a1b, fbis_a2b, fbis_a3b, fbis_a4b, fbis_a5b, fbis_a6b, fbis_a7b, fbis_a8b, fbis_a9b,
                                       fbis_b1b, fbis_b2b, fbis_b3b, fbis_b4b, fbis_b5b, fbis_b6b, fbis_b7b, fbis_b8b,
                                       fbis_e1, fbis_e2, fbis_e3, fbis_e4, fbis_e5, fbis_e6, fbis_e7
    ), na.rm = TRUE)
  )

# =====================================================================
# PASSO 2: Sumarizar a média da amostra por "Momento" para o Gráfico
# =====================================================================
resumo_fbis <- banco_pareado_fbis %>%
  group_by(momento) %>%
  summarise(
    total_geral_obj = mean(total_geral_obj, na.rm = TRUE),
    total_geral_subj = mean(total_geral_subj, na.rm = TRUE),
    secao_a_obj = mean(secao_a_obj, na.rm = TRUE),
    secao_a_subj = mean(secao_a_subj, na.rm = TRUE),
    secao_b_obj = mean(secao_b_obj, na.rm = TRUE),
    secao_b_subj = mean(secao_b_subj, na.rm = TRUE),
    secao_d_obj = mean(secao_d_obj, na.rm = TRUE),
    secao_e_subj = mean(secao_e_subj, na.rm = TRUE),
    .groups = "drop"
  )

# ==============================================================================
# PASSO 1: ENGENHARIA DE DADOS (Transformar para formato longo e categorizar)
# ==============================================================================

cores_fbis <- c(
  "Inicial - Obj"  = "#E31A1C",
  "Final - Obj"    = "#FB9A99",
  "Inicial - Subj" = "#004B79",
  "Final - Subj"   = "#00A0F0"
)

# 2. Executando o Teste T Pareado para cada dimensão
resultados_stats <- banco_pareado_fbis %>%
  select(id, momento, secao_a_obj, secao_a_subj, secao_b_obj, secao_b_subj, secao_d_obj, secao_e_subj) %>%
  pivot_longer(cols = starts_with("secao"), names_to = "variavel", values_to = "escore") %>%
  group_by(variavel) %>%
  t_test(escore ~ momento, paired = TRUE) %>%
  add_significance() %>%
  select(variavel, p.signif)

alturas_maximas <- resumo_fbis %>%
  select(-starts_with("total")) %>%
  pivot_longer(cols = starts_with("secao"), names_to = "variavel", values_to = "escore") %>%
  group_by(variavel) %>%
  summarise(y_max = max(escore, na.rm = TRUE))

dados_chaves <- banco_pareado_fbis %>%
  select(id, momento, secao_a_obj, secao_a_subj, secao_b_obj, secao_b_subj, secao_d_obj, secao_e_subj) %>%
  pivot_longer(cols = starts_with("secao"), names_to = "variavel", values_to = "escore") %>%
  group_by(variavel) %>%
  t_test(escore ~ momento, paired = TRUE) %>%
  add_significance() %>%
  filter(p.signif != "ns") %>% # Remove essa linha se quiser desenhar chaves com "ns" também
  left_join(alturas_maximas, by = "variavel") %>%
  mutate(
    secao = str_extract(variavel, "secao_[a-z]"),
    tipo = str_extract(variavel, "obj|subj"),

    # Criamos o nome igual ao do gráfico para servir de guia
    secao_nome = case_when(
      secao == "secao_a" ~ "A - Assistência na vida diária",
      secao == "secao_b" ~ "B - Supervisão de comportamentos",
      secao == "secao_d" ~ "D - Impacto na rotina familiar",
      secao == "secao_e" ~ "E - Preocupações com o futuro"
    ),

    # Mapeia cada seção para um número no eixo X (1 a 4)
    x_base = as.numeric(factor(secao_nome, levels = c(
      "A - Assistência na vida diária",
      "B - Supervisão de comportamentos",
      "D - Impacto na rotina familiar",
      "E - Preocupações com o futuro"
    ))),

    # Matemática geométrica do position_dodge(0.9) com 4 barras
    # Encontra o centro exato das barras de "Objetiva" e "Subjetiva"
    xmin = if_else(tipo == "obj", x_base - 0.3375, x_base + 0.1125),
    xmax = if_else(tipo == "obj", x_base - 0.1125, x_base + 0.3375),

    # Define a altura da chave adicionando 0.3 acima do maior valor daquela dupla
    y.position = y_max + 0.4
  )

dados_grafico_limpo <- resumo_fbis %>%
  select(-starts_with("total")) %>%
  mutate(secao_d_subj = NA_real_, secao_e_obj = NA_real_) %>%
  pivot_longer(cols = starts_with("secao"), names_to = "variavel", values_to = "escore") %>%
  mutate(
    secao = str_extract(variavel, "secao_[a-z]"),
    tipo = str_extract(variavel, "obj|subj"),
    categoria = factor(
      paste(momento, "-", str_to_title(tipo)),
      levels = c("Inicial - Obj", "Final - Obj", "Inicial - Subj", "Final - Subj")
    ),
    secao_nome = factor(case_when(
      # O \n foi inserido estrategicamente no meio das frases
      secao == "secao_a" ~ "A - Assistência\nna vida diária",
      secao == "secao_b" ~ "B - Supervisão\nde comportamentos",
      secao == "secao_d" ~ "D - Impacto na\nrotina familiar",
      secao == "secao_e" ~ "E - Preocupações\ncom o futuro"
    ), levels = c(
      # Os levels devem ter a escrita exatamente idêntica com o \n
      "A - Assistência\nna vida diária",
      "B - Supervisão\nde comportamentos",
      "D - Impacto na\nrotina familiar",
      "E - Preocupações\ncom o futuro"
    ))
  )

# Separando os dados para os dois gráficos distintos
dados_subescalas <- dados_graficos_fbis %>% filter(secao != "total_geral")
dados_globais <- dados_graficos_fbis %>% filter(secao == "total_geral")

# ==============================================================================
# PASSO 2: GRÁFICO 1 - SUBESCALAS (A, B, D, E)
# ==============================================================================

#grafico_fbis_subescalas <-

ggplot(dados_grafico_limpo, aes(x = secao_nome, y = escore, fill = categoria)) +
  geom_col(position = position_dodge(width = 0.9), width = 0.9, alpha = 0.8) +
  geom_text(aes(label = round(escore, 2)),
            position = position_dodge(width = 0.9),
            vjust = -0.5, size = 4, na.rm = TRUE) +
  stat_pvalue_manual(
    dados_chaves,
    label = "p.signif",
    tip.length = 0.02, # Tamanho da "perninha" da chave descendo
    size = 6,          # Tamanho dos asteriscos
    vjust = 0.5        # Ajuste fino da proximidade do asterisco à linha
  ) +
  scale_fill_manual(values = cores_fbis) +
  scale_y_continuous(limits = c(0, 4.8), breaks = seq(0, 4.5, by = 0.5)) +
  labs(x = NULL,y = "Média de Pontuação da Subescala FBIS",) +
  meu_tema_graficos +
  theme(legend.position = "right",
        legend.title = element_blank())

# ==============================================================================
# PASSO 3: GRÁFICO 2 - ESCORE GLOBAL
# ==============================================================================

alturas_maximas_global <- resumo_fbis %>%
  select(starts_with("total")) %>%
  pivot_longer(cols = everything(), names_to = "variavel", values_to = "escore") %>%
  group_by(variavel) %>%
  summarise(y_max = max(escore, na.rm = TRUE))

dados_chaves_global <- banco_pareado_fbis %>%
  select(id, momento, total_geral_obj, total_geral_subj) %>%
  pivot_longer(cols = starts_with("total"), names_to = "variavel", values_to = "escore") %>%
  group_by(variavel) %>%
  t_test(escore ~ momento, paired = TRUE) %>%
  add_significance() %>%
  filter(p.signif != "ns") %>%
  left_join(alturas_maximas_global, by = "variavel") %>%
  mutate(
    tipo = str_extract(variavel, "obj|subj"),
    secao_nome = "Global",
    x_base = 1, # Como só temos a categoria "Global" no eixo X, o centro é 1

    # Mesma matemática geométrica do position_dodge(0.9) com 4 barras
    xmin = if_else(tipo == "obj", x_base - 0.3375, x_base + 0.1125),
    xmax = if_else(tipo == "obj", x_base - 0.1125, x_base + 0.3375),

    y.position = y_max + 0.3
  )

dados_grafico_global <- resumo_fbis %>%
  select(momento, starts_with("total")) %>%
  pivot_longer(cols = starts_with("total"), names_to = "variavel", values_to = "escore") %>%
  mutate(
    tipo = str_extract(variavel, "obj|subj"),
    categoria = factor(
      paste(momento, "-", str_to_title(tipo)),
      levels = c("Inicial - Obj", "Final - Obj", "Inicial - Subj", "Final - Subj")
    ),
    secao_nome = "Global"
  )

# 3. Plotagem com a estética corrigida
grafico_fbis_global <- ggplot(dados_grafico_global, aes(x = secao_nome, y = escore, fill = categoria)) +
  geom_col(position = position_dodge(width = 0.9), width = 0.9, alpha = 0.8) +
  geom_text(aes(label = round(escore, 2)),
            position = position_dodge(width = 0.9),
            vjust = -0.5, size = 4) +
  stat_pvalue_manual(
    dados_chaves_global,
    label = "p.signif",
    tip.length = 0.02,
    size = 6,
    vjust = 0.5
  ) +
  scale_fill_manual(values = cores_fbis) +
  scale_y_continuous(limits = c(0, 3.5), breaks = seq(0, 3, by = 0.5)) +
  labs(
    x = NULL,
    y = "Média Global por Seção do FBIS",
    fill = NULL
  ) +
  meu_tema_graficos +
  theme(
    legend.position = "right",
    legend.title = element_blank(),
    axis.text.x = element_blank()
  )

grafico_fbis_global

library(tidyverse)

# ==============================================================================
# 1. TRATAMENTO DOS DADOS (Desdobramento e Contagem)
# ==============================================================================
# Substitua 'seu_banco_de_dados' pelo nome do seu dataframe atual
temas_frequencia <- dados_inicial %>%
  # Remove as linhas vazias (NAs) da coluna de interesse
  drop_na(desejo_categoria) %>%

  # O PULO DO GATO: separa a string toda vez que encontrar uma vírgula seguida de espaço
  separate_rows(desejo_categoria, sep = ",\\s*") %>%

  # Padronização de segurança: remove espaços sobrando nas pontas e
  # deixa só a 1ª letra maiúscula para evitar que "Tratamento" e "tratamento" sejam contados separados
  mutate(desejo_categoria = str_to_sentence(str_trim(desejo_categoria))) %>%

  # Conta a frequência de cada tema isolado
  count(desejo_categoria, name = "frequencia") %>%

  # Ordena do maior para o menor
  arrange(desc(frequencia))

# ==============================================================================
# 2. PLOTAGEM DO GRÁFICO (Barras Horizontais)
# ==============================================================================
grafico_temas <- ggplot(temas_frequencia, aes(x = reorder(desejo_categoria, frequencia), y = frequencia)) +
  # Criando as barras sólidas com a estética dos seus gráficos anteriores
  geom_col(fill = "#3a5a40", width = 0.75, alpha = 0.9) +

  # Adicionando o número exato ao lado de cada barra
  geom_text(aes(label = frequencia), hjust = -0.5, size = 4.5, fontface = "bold") +

  # Inverte os eixos para que os nomes dos temas fiquem deitados e legíveis
  coord_flip() +

  # Expande o limite superior do eixo Y para o texto dos números não ser cortado
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +

  labs(
    title = "Temas Mais Desejados Pelos Familiares",
    x = NULL, # Oculta o título do eixo X pois os nomes já são autoexplicativos
    y = "Frequência Absoluta"
  ) +
  meu_tema_graficos +
  theme(
    # Reforça a leitura das categorias
    axis.text.y = element_text(size = 12, color = "black"),
    # Como é um gráfico de barras simples, removemos a linha de base para ficar mais limpo
    panel.grid.major.y = element_blank()
  )

grafico_temas

