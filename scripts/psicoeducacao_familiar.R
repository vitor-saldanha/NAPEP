######################################################
########## IMPORTS BÁSICOS ###########################
######################################################

library(tidyverse)
library(lubridate)
library(patchwork)

inicial_bruto <- read_tsv("dados/PEP HUOL - Inicial Total.tsv")

inicial_labels <- tibble(
  variable = as.character(inicial_bruto[1, ]),
  label = names(inicial_bruto)
)

inicial_bruto <- inicial_bruto %>%
  janitor::row_to_names(row_number = 1)

limpar_numeros_flexivel <- function(x) {
  # Se a string contém vírgula, assume padrão BR (ex: 1.500,00 ou 9,4?)
  if (any(str_detect(x, ","), na.rm = TRUE)) {
    x <- str_replace_all(x, "\\.", "") # Remove ponto de milhar
    x <- str_replace_all(x, ",", ".")  # Troca vírgula por ponto decimal
  }

  # Extrai o número mantendo o ponto decimal (se houver) e remove interrogações/textos
  x <- str_extract(x, "[-+]?[0-9]*\\.?[0-9]+")
  as.numeric(x)
}

inicial <- inicial_bruto %>%
  # IDENTIFICADORES E TEXTOS PUROS
  mutate(across(c(id_redcap, id_prontuario, ends_with("_tipo"), ends_with("_causa"), ends_with("_desc"), ocupacao, exame_fisico_outros, exames_outros), as.character)) %>%

  # DATAS
  mutate(across(c(data_atendimento, data_nascimento, internacao_previa_data, prodromo_data), ~ dmy(.x))) %>%

  # VARIÁVEIS DICOTÔMICAS / BINÁRIAS
  mutate(across(c(ends_with("_fator"), starts_with("med_outras"), starts_with("hist_familiar_"),
                  starts_with("substancia_psicoativa_"), starts_with("trauma_"), maconha_antes_psicose, familia_gemeo_tipo,
                  starts_with("prodromo_sintoma_")), as.factor)) %>%

  # CATEGÓRICAS
  mutate(across(c(id_form, sexo, estado_civil, etnia, religiao, residencia, diagnostico_sindromico, diagnostico_especifico,
                  maconha_n, ocupacao, migracao_n, internacoes_psiq_n,
                  antipsicotico_nome), as.factor)) %>%

  # NÚMEROS INTEIROS (Mudamos str_extract para limpar_numeros_flexivel antes de virar integer)
  mutate(across(c(
    escolaridade_anos, migracao_idade, familia_irmaos_n, dup_semanas, antipsicotico_uso_dias,
    starts_with("bprs"), starts_with("ecde"), starts_with("phq9"), starts_with("gad7"), gaf,
    exame_fisico_fc, exame_fisico_circ_abdominal, tabaco_idade_inicio, tabaco_tentativa_cessacao_n, starts_with("fangerstrom"),
    maconha_n_baseado_semana, maconha_ultima_vez, internacao_previa_dias, psicose_inicio_idade, dup_semanas, ep_previo_duracao
  ), ~ as.integer(round(limpar_numeros_flexivel(.x))))) %>%

  # NÚMEROS DECIMAIS E EXAMES (Double)
  mutate(across(c(
    renda_sm, renda_valor, exame_fisico_altura, exame_fisico_peso, exame_fisico_imc, ap_dose,
    starts_with("exames_") & !c(exames_antihiv, exames_vdrl, exames_hbsag, exames_antihbc, exames_outros)
  ), ~ map_dbl(.x, limpar_numeros_flexivel))) %>%

  # EXAMES SOROLÓGICOS
  mutate(across(c(exames_antihiv, exames_vdrl, exames_hbsag, exames_antihbc), as.factor)) %>%

  # CRIAR COLUNAS
  mutate(idade = time_length(data_atendimento - data_nascimento, "years") %>% floor()) %>%
  separate(exame_fisico_pa, into = c("pa_sistolica", "pa_diastolica"), sep = "[xX*]", convert = TRUE)

seguimento_bruto <- read_tsv("dados/PEP HUOL - Seguimento Total.tsv")

seguimento_labels <- tibble(
  variable = as.character(seguimento_bruto[1, ]),
  label = names(seguimento_bruto)
)

seguimento_bruto <- seguimento_bruto %>%
  janitor::row_to_names(row_number = 1)


seguimento <- seguimento_bruto %>%

  # 1. IDENTIFICADORES E TEXTOS PUROS
  mutate(across(c(
    id_redcap, medicacao1, medicacao2, medicacao3, medicacao4,
    ends_with("_caractere"), psicoterapia_familia, terapia_ocupacional, dieta
  ), as.character)) %>%

  # 2. DATAS DO SEGUIMENTO
  mutate(across(c(
    data_atendimento, medicacao1_data, remissao_data, exames_data,
    matches("novo_ep_data") # Usa matches devido ao caractere especial/zero no nome
  ), ~ dmy(.x))) %>%

  # 3. VARIÁVEIS DICOTÔMICAS / BINÁRIAS (0 e 1 de comorbidades e traumas)
  mutate(across(c(
    id_form, # v4
    starts_with("comorbidades_organicas_") & !ends_with("_caractere"),
    starts_with("comorbidades_psiq_") & !ends_with("_caractere"),
    starts_with("substancia_psicoativa_") & !c(substancia_psicoativa_frequencia),
    starts_with("trauma_"),
    psicoterapia_atual, psicoterapia_passado, exercicio,
    matches("novo_ep_fator")
  ), as.factor)) %>%

  # 4. CATEGÓRICAS DO SEGUIMENTO (Textos longos de resposta ou escalas de fatores)
  mutate(across(c(
    matches("diagnostico_sindromico"), matches("diagnostico_especifico"), # captura com o erro "0"
    remissao_fator, internacao_fator, compotamentos_suicidas, medicacao_pot_clozapina, substancia_psicoativa_frequencia,
    psicoterapia_familia, terapia_ocupacional,dieta, id_prontuario,
    starts_with("mg_") & !mg_total # Escala Morisky-Green ("Sim"/"Não")
  ), as.factor)) %>%

  # 5. NÚMEROS INTEIROS (Escalas de Sintomas e Contagens)
  mutate(across(c(
    remissao_semanas, mg_total, gaf,
    starts_with("bprs"), starts_with("ecde"), starts_with("phq9"), starts_with("gad7"),
    exame_fisico_circ_abdominal
  ), ~ as.integer(round(limpar_numeros_flexivel(.x))))) %>%

  # 6. NÚMEROS DECIMAIS (Doses e Métricas Físicas)
  mutate(across(c(
    medicacao1_dose, medicacao2_dose, medicacao3_dose, medicacao4_dose,
    exame_fisico_peso, exame_fisico_altura, exame_fisico_imc, # Mantendo grafia original caso haja
    starts_with("exame_fisico_"), # Captura variações como exame_fisico_peso
    starts_with("exames_") & !exames_data
  ), ~ map_dbl(.x, limpar_numeros_flexivel)))

rm(limpar_numeros_flexivel, inicial_bruto, seguimento_bruto)



######################################################
########## ESTATÍSTICA DESCRITICA ####################
######################################################

escalas_inicial <- inicial %>%
  select(id_prontuario,
         data_atendimento,
         bprs_inicial = bprs_total,
         gaf_inicial = gaf,
         ecde_inicial = ecde_total)

escalas_seguimento <- seguimento %>%
  select(id_prontuario,
         data_atendimento,
         psicoterapia_familia,
         bprs_seguimento = bprs_total,
         gaf_seguimento = gaf,
         ecde_seguimento = ecde_total)

escalas_seguimento <- escalas_seguimento %>%
  group_by(id_prontuario) %>%
  mutate(psicoterapia_familia = case_when(

    # REGRAS 1 e 2 (Prioridade Máxima):
    # O R procura em todas as linhas do paciente. Se achar UM único "completo",
    # ele muda TODAS as linhas desse paciente para completo e ignora o resto do código.
    any(psicoterapia_familia == "Sim - fez completo.", na.rm = TRUE) ~ "Sim - fez completo.",

    # Condição intermediária:
    # O R só chega nessa linha se NÃO ACHOU o completo.
    # Então, se achar algum incompleto (escrevi as duas formas que você citou por segurança),
    # todas as linhas viram incompleto.
    any(psicoterapia_familia == "Sim - porém incompleto." |
          psicoterapia_familia == "Sim - fez incompleto", na.rm = TRUE) ~ "Sim - porém incompleto.",

    # REGRA 3 (A sobra):
    # Se o paciente não bateu em nenhum "Sim" lá em cima,
    # é porque ele realmente nunca fez. Então padronizamos para "Não realizou."
    TRUE ~ "Não realizou."

  )) %>%
  ungroup()

bprs_delta <- escalas_seguimento %>%
  select(id_prontuario, data_atendimento, psicoterapia_familia, bprs_seguimento) %>%
  drop_na(psicoterapia_familia, bprs_seguimento) %>%
  group_by(id_prontuario) %>%
  filter(data_atendimento == max(data_atendimento)) %>% # Isso faz com que procuremos o último registro completo
  ungroup() %>%
  inner_join(escalas_inicial %>% select(id_prontuario, bprs_inicial), by = "id_prontuario") %>%
  mutate(delta_bprs = bprs_seguimento - bprs_inicial) %>%
  drop_na() %>%
  filter(!psicoterapia_familia == "Sim - porém incompleto.")

ecde_delta <- escalas_seguimento %>%
  select(id_prontuario, data_atendimento, psicoterapia_familia, ecde_seguimento) %>%
  drop_na(psicoterapia_familia, ecde_seguimento) %>%
  group_by(id_prontuario) %>%
  filter(data_atendimento == max(data_atendimento)) %>% # Isso faz com que procuremos o último registro completo
  ungroup() %>%
  inner_join(escalas_inicial %>% select(id_prontuario, ecde_inicial), by = "id_prontuario") %>%
  mutate(delta_ecde = ecde_seguimento - ecde_inicial) %>%
  drop_na()

gaf_delta <- escalas_seguimento %>%
  select(id_prontuario, data_atendimento, psicoterapia_familia, gaf_seguimento) %>%
  drop_na(psicoterapia_familia, gaf_seguimento) %>%
  group_by(id_prontuario) %>%
  filter(data_atendimento == max(data_atendimento)) %>% # Isso faz com que procuremos o último registro completo
  ungroup() %>%
  inner_join(escalas_inicial %>% select(id_prontuario, gaf_inicial), by = "id_prontuario") %>%
  mutate(delta_gaf = gaf_seguimento - gaf_inicial) %>%
  drop_na() %>%
  filter(!psicoterapia_familia == "Sim - porém incompleto.")

dados_deltas <- bprs_delta %>%
  select(id_prontuario, psicoterapia_familia, delta_bprs) %>%
  full_join(
    gaf_delta %>% select(id_prontuario, psicoterapia_familia, delta_gaf),
    by = c("id_prontuario", "psicoterapia_familia")
  ) %>%
  full_join(
    ecde_delta %>% select(id_prontuario, psicoterapia_familia, delta_ecde),
    by = c("id_prontuario", "psicoterapia_familia")
  )

dados_deltas %>%
  filter(psicoterapia_familia %in% c("Sim - fez completo.", "Não realizou.")) %>%
  pivot_longer(
    cols = c(delta_bprs, delta_gaf, delta_ecde),
    names_to = "variavel",
    values_to = "valor"
  ) %>%
  drop_na(valor) %>%
  group_by(variavel, psicoterapia_familia) %>%
  summarise(
    n = n(),
    mean = mean(valor),
    median = median(valor),
    sd = sd(valor),
    cv_num = (sd / abs(mean)) * 100,
    .groups = "drop"
  )

######################################################
########## PRESSUPOSTOS ESTATÍSTICOS #################
######################################################
library(ggpubr)
library(rstatix)

bprs_long <- bprs_delta %>%
  select(id_prontuario, psicoterapia_familia, bprs_inicial, bprs_seguimento) %>%
  pivot_longer(cols = c(bprs_inicial, bprs_seguimento),
               names_to = "tempo",
               values_to = "score")

gaf_long <- gaf_delta %>%
  select(id_prontuario, psicoterapia_familia, gaf_inicial, gaf_seguimento) %>%
  pivot_longer(cols = c(gaf_inicial, gaf_seguimento),
               names_to = "tempo",
               values_to = "score")

ecde_long <- ecde_delta %>%
  select(id_prontuario, psicoterapia_familia, ecde_inicial, ecde_seguimento) %>%
  pivot_longer(cols = c(ecde_inicial, ecde_seguimento),
               names_to = "tempo",
               values_to = "score")

# 1 Outliers
bprs_long %>%
  group_by(psicoterapia_familia, tempo) %>%
  identify_outliers(score) # Sem outlier

gaf_long %>%
  group_by(psicoterapia_familia, tempo) %>%
  identify_outliers(score) # COM outlier e SEM extreme

ecde_long %>%
  group_by(psicoterapia_familia, tempo) %>%
  identify_outliers(score) # COM outlier e extreme


# 2. Normalidade
bprs_long %>%
  group_by(psicoterapia_familia, tempo) %>%
  shapiro_test(score) #Um grupo não é normal

gaf_long %>%
  group_by(psicoterapia_familia, tempo) %>%
  shapiro_test(score) #Um grupo não é normal

ecde_long %>%
  group_by(psicoterapia_familia, tempo) %>%
  shapiro_test(score) #Dois grupos não são normal

ggqqplot(bprs_long, "score", ggtheme = theme_bw()) +
  facet_grid(tempo ~ psicoterapia_familia)

ggqqplot(gaf_long, "score", ggtheme = theme_bw()) +
  facet_grid(tempo ~ psicoterapia_familia)

# 3. Homogeneidade da Variância
bprs_long %>%
  group_by(tempo) %>%
  levene_test(score ~ psicoterapia_familia)

gaf_long %>%
  group_by(tempo) %>%
  levene_test(score ~ psicoterapia_familia)

ecde_long %>%
  group_by(tempo) %>%
  levene_test(score ~ psicoterapia_familia)

# 4. Homogeneidade das Covariâncias
box_m(bprs_long[, "score", drop = FALSE], bprs_long$psicoterapia_familia)
box_m(gaf_long[, "score", drop = FALSE], gaf_long$psicoterapia_familia)
box_m(ecde_long[, "score", drop = FALSE], ecde_long$psicoterapia_familia)


######################################################
########## TESTES ESTATÍSTICOS #######################
######################################################
res_bprs <- anova_test(
  data = bprs_long, dv = score, wid = id_prontuario,
  between = psicoterapia_familia, within = tempo
)
get_anova_table(res_bprs)


res_gaf <- anova_test(
  data = gaf_long, dv = score, wid = id_prontuario,
  between = psicoterapia_familia, within = tempo
)
get_anova_table(res_gaf)

res_ecde <- anova_test(
  data = ecde_long, dv = score, wid = id_prontuario,
  between = psicoterapia_familia, within = tempo
)
get_anova_table(res_gaf)

######################################################
########## AVALIAÇÃO DO INTERVALO ####################
######################################################

consulta_um <- escalas_inicial %>%
  select(id_prontuario, data_atendimento, bprs = bprs_inicial, gaf = gaf_inicial) %>%
  mutate(consulta_num = 1) # Define como a primeira consulta

consultas_seguimento <- escalas_seguimento %>%
  select(id_prontuario, psicoterapia_familia, data_atendimento, bprs = bprs_seguimento, gaf = gaf_seguimento) %>%
  arrange(id_prontuario, data_atendimento) %>%
  group_by(id_prontuario) %>%
  mutate(consulta_num = row_number() + 1) %>%
  ungroup()

consultas_total <- bind_rows(consulta_um, consultas_seguimento) %>%
  group_by(id_prontuario) %>%
  fill(psicoterapia_familia, .direction = "updown") %>%
  ungroup()

###
### Avaliação do BPRS
###

### 1. BPRS Inicio vs. última
consultas_brps_filtradas <- consultas_total %>%
  drop_na(bprs) %>%
  group_by(consulta_num) %>%
  filter(n() >= 3) %>%
  ungroup()

resumo_bprs <- consultas_total %>%
  drop_na(bprs) %>%
  group_by(consulta_num) %>%
  summarise(
    media_bprs = mean(bprs),
    median_bprs = median(bprs),
    n_pacientes = n(),
    .groups = "drop"
  ) %>%
  filter(n_pacientes >= 3)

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

mean_bprs <- ggplot(resumo_bprs, aes(x = consulta_num, y = media_bprs)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  geom_text(aes(label = round(media_bprs, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_bprs$consulta_num):max(resumo_bprs$consulta_num)) +
  labs(x = "Número da Consulta",
       y = "Média do BPRS Total") +
  meu_tema_graficos

mean_bprs_violin <- ggplot(consultas_brps_filtradas, aes(x = factor(consulta_num), y = bprs)) +
  geom_violin(fill = "#3a5a40", color = "#3a5a40", alpha = 0.2, trim = FALSE) +
  geom_jitter(color = "#3a5a40", alpha = 0.5, width = 0.15, size = 2) +
  stat_summary(fun = mean, geom = "line", aes(group = 1), color = "#3a5a40", linewidth = 1.2) +
  stat_summary(fun = mean, geom = "point", color = "#1b4332", size = 3.5) +
  stat_summary(fun = mean, geom = "text", aes(label = round(..y.., 1)),
               vjust = -1.5, size = 3.5, fontface = "bold", color = "#1b4332") +
  labs(x = "Número da Consulta",
       y = "Pontuação do BPRS Total") +
  meu_tema_graficos

median_bprs <- ggplot(resumo_bprs, aes(x = consulta_num, y = median_bprs)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  geom_text(aes(label = round(media_bprs, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_bprs$consulta_num):max(resumo_bprs$consulta_num)) +
  labs(x = "Número da Consulta",
       y = "Mediana do BPRS Total") +
  meu_tema_graficos

mean_bprs / median_bprs / mean_bprs_violin

###  2. Investigação Temporal
banco_temporal <- consultas_total %>%
  mutate(data_atendimento = as.Date(data_atendimento)) %>%
  group_by(id_prontuario) %>%
  mutate(
    data_inicial = min(data_atendimento, na.rm = TRUE),
    dias_decorridos = as.numeric(data_atendimento - data_inicial),
    semanas_decorridas = dias_decorridos / 7,
    mes_decorrido = ceiling(semanas_decorridas / 4)
  ) %>%
  ungroup()

tabela_meses <- banco_temporal %>%
  mutate(mes_decorrido = ceiling(semanas_decorridas / 4)) %>%
  count(mes_decorrido, name = "n_consultas")
tabela_meses %>% print(n = 20)

grafico_histograma <- ggplot(banco_temporal, aes(x = semanas_decorridas)) +
  geom_histogram(binwidth = 4, fill = "#3a5a40", color = "white", alpha = 0.8) +
  labs(x = "Tempo Decorrido desde a Primeira Consulta (Semanas)",
       y = "Número Absoluto de Consultas") +
  meu_tema_graficos
grafico_histograma

grafico_area_meses <- ggplot(tabela_meses, aes(x = mes_decorrido, y = n_consultas)) +
  geom_area(fill = "#3a5a40", color = "#3a5a40", alpha = 0.4) +
  geom_line(color = "#3a5a40", linewidth = 1) +
  scale_x_continuous(breaks = min(tabela_meses$mes_decorrido):max(tabela_meses$mes_decorrido)) +
  labs(x = "Tempo Decorrido desde a Primeira Consulta (Meses)",
       y = "Número Absoluto de Consultas Realizadas") +
  meu_tema_graficos
grafico_area_meses

###  3. BPRS por Mês

# ======= Total ================== #
resumo_bprs_meses <- banco_temporal %>%
  drop_na(bprs) %>%
  group_by(mes_decorrido) %>%
  summarise(
    media_bprs = mean(bprs),
    median_bprs = median(bprs),
    n_pacientes = n(),
    .groups = "drop"
  ) %>%
  filter(n_pacientes >= 3)

banco_brps_filtrado <- banco_temporal %>%
  drop_na(bprs) %>%
  filter(mes_decorrido %in% resumo_bprs_meses$mes_decorrido)

mean_bprs <- ggplot(resumo_bprs_meses, aes(x = mes_decorrido, y = media_bprs)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  geom_text(aes(label = round(media_bprs, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_bprs_meses$mes_decorrido):max(resumo_bprs_meses$mes_decorrido)) +
  labs(x = "Mês de Seguimento",
       y = "Média do BPRS Total") +
  meu_tema_graficos

median_bprs <- ggplot(resumo_bprs_meses, aes(x = mes_decorrido, y = median_bprs)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  geom_text(aes(label = round(median_bprs, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_bprs_meses$mes_decorrido):max(resumo_bprs_meses$mes_decorrido)) +
  labs(x = "Mês de Seguimento",
       y = "Mediana do BPRS Total") +
  meu_tema_graficos

mean_bprs_violin <- ggplot(banco_brps_filtrado, aes(x = factor(mes_decorrido), y = bprs)) +
  geom_violin(fill = "#3a5a40", color = "#3a5a40", alpha = 0.2, trim = FALSE) +
  geom_jitter(color = "#3a5a40", alpha = 0.5, width = 0.15, size = 2) +
  stat_summary(fun = mean, geom = "line", aes(group = 1), color = "#3a5a40", linewidth = 1.2) +
  stat_summary(fun = mean, geom = "point", color = "#1b4332", size = 3.5) +
  stat_summary(fun = mean, geom = "text", aes(label = round(after_stat(y), 1)),
               vjust = -1.5, size = 3.5, fontface = "bold", color = "#1b4332") +
  labs(x = "Mês de Seguimento",
       y = "Pontuação do BPRS Total") +
  meu_tema_graficos

mean_bprs / median_bprs / mean_bprs_violin

# ======= Grupos ================== #

resumo_bprs_grupos <- banco_temporal %>%
  drop_na(bprs, psicoterapia_familia) %>%
  filter(psicoterapia_familia %in% c("Não realizou.", "Sim - fez completo.")) %>%
  group_by(psicoterapia_familia, mes_decorrido) %>%
  summarise(
    media_bprs = mean(bprs),
    median_bprs = median(bprs),
    n_pacientes = n(),
    .groups = "drop"
  ) %>%
  filter(n_pacientes >= 3)

banco_bprs_filtrado_grupos <- banco_temporal %>%
  drop_na(bprs, psicoterapia_familia) %>%
  filter(psicoterapia_familia %in% c("Não realizou.", "Sim - fez completo.")) %>%
  semi_join(resumo_bprs_grupos, by = c("psicoterapia_familia", "mes_decorrido"))

cores_grupos <- c("Não realizou." = "#bc4749", "Sim - fez completo." = "#3a5a40")

mean_bprs_grupos <- ggplot(resumo_bprs_grupos, aes(x = mes_decorrido, y = media_bprs, color = psicoterapia_familia, group = psicoterapia_familia)) +
  geom_line(linewidth = 1.2, alpha = 0.7, position = pd) +
  geom_point(size = 3.5, position = pd) +
  geom_text(aes(label = round(media_bprs, 1)), position = pd, vjust = -1.5, size = 3.5, fontface = "bold", show.legend = FALSE) +
  geom_text(aes(label = paste0("n=", n_pacientes)), position = pd, vjust = 2.5, size = 3, color = "gray50", show.legend = FALSE) +
  scale_x_continuous(breaks = min(resumo_bprs_grupos$mes_decorrido):max(resumo_bprs_grupos$mes_decorrido)) +
  scale_color_manual(values = cores_grupos) +
  labs(x = "Mês de Seguimento",y = "Média do BPRS Total") +
  meu_tema_graficos +
  theme(legend.position = "nome")

median_bprs_grupos <- ggplot(resumo_bprs_grupos, aes(x = mes_decorrido, y = median_bprs, color = psicoterapia_familia, group = psicoterapia_familia)) +
  geom_line(linewidth = 1.2, alpha = 0.7, position = pd) +
  geom_point(size = 3.5, position = pd) +
  geom_text(aes(label = round(median_bprs, 1)), position = pd, vjust = -1.5, size = 3.5, fontface = "bold", show.legend = FALSE) +
  geom_text(aes(label = paste0("n=", n_pacientes)), position = pd, vjust = 2.5, size = 3, color = "gray50", show.legend = FALSE) +
  scale_x_continuous(breaks = min(resumo_bprs_grupos$mes_decorrido):max(resumo_bprs_grupos$mes_decorrido)) +
  scale_color_manual(values = cores_grupos) +
  labs(x = "Mês de Seguimento",y = "Mediana do BPRS Total") +
  meu_tema_graficos +
  theme(legend.position = "nome")

pd_violin <- position_dodge(width = 0.75)

mean_bprs_violin_grupos <- ggplot(banco_bprs_filtrado_grupos, aes(x = mes_decorrido, y = bprs,
                                                                  fill = psicoterapia_familia, color = psicoterapia_familia)) +
  geom_violin(aes(group = interaction(mes_decorrido, psicoterapia_familia)),
              alpha = 0.2, trim = FALSE, position = pd_violin) +
  geom_jitter(alpha = 0.5, size = 1.5, position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.75)) +
  stat_summary(fun = mean, geom = "line", aes(group = psicoterapia_familia), linewidth = 1.2, position = pd_violin, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", size = 3.5, position = pd_violin, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "text", aes(label = round(after_stat(y), 1)),
               vjust = -1.5, size = 3.5, fontface = "bold", position = pd_violin, show.legend = FALSE) +
  scale_fill_manual(values = cores_grupos) +
  scale_color_manual(values = cores_grupos) +
  scale_x_continuous(breaks = min(resumo_bprs_grupos$mes_decorrido):max(resumo_bprs_grupos$mes_decorrido)) +
  labs(
    x = "Mês de Seguimento",
    y = "Pontuação do BPRS Total"
  ) +
  meu_tema_graficos +
  theme(legend.position = "bottom",
        legend.title = element_blank())

mean_bprs_grupos / median_bprs_grupos / mean_bprs_violin_grupos + plot_layout(axis_titles = "collect")

# ======= Análise Paralela: Adesão ================== #

engajamento_pacientes <- consultas_total %>%
  drop_na(psicoterapia_familia) %>%
  filter(psicoterapia_familia %in% c("Não realizou.", "Sim - fez completo.")) %>%
  group_by(id_prontuario, psicoterapia_familia) %>%
  summarise(
    total_consultas = max(consulta_num), # Pega o maior número de consulta daquele paciente
    .groups = "drop"
  )

engajamento_pacientes %>%
  group_by(psicoterapia_familia) %>%
  get_summary_stats(total_consultas, type = "median_iqr")

cores_grupos <- c("Não realizou." = "#bc4749", "Sim - fez completo." = "#3a5a40")

ggboxplot(engajamento_pacientes,x = "psicoterapia_familia",
                                 y = "total_consultas", color = "psicoterapia_familia",
                                 palette = cores_grupos, add = "jitter",
                                 add.params = list(alpha = 0.5)) +
  labs(x = "Psicoterapia Familiar", y = "Número Total de Consultas (Adesão)") +
  meu_tema_graficos +
  theme(legend.position = "none")

grafico_engajamento

engajamento_pacientes %>%
  wilcox_test(total_consultas ~ psicoterapia_familia) %>%
  add_significance()

###
### Avaliação do GAF
###


# 1. GAF: Inicio vs. última

consultas_gaf_filtradas <- consultas_total %>%
  drop_na(gaf) %>%
  group_by(consulta_num) %>%
  filter(n() >= 3) %>%
  ungroup()

resumo_gaf <- consultas_total %>%
  drop_na(gaf) %>%
  group_by(consulta_num) %>%
  summarise(
    media_gaf = mean(gaf),
    median_gaf = median(gaf),
    n_pacientes = n(),
    .groups = "drop"
  ) %>%
  filter(n_pacientes >= 3)

mean_gaf <- ggplot(resumo_gaf, aes(x = consulta_num, y = media_gaf)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  geom_text(aes(label = round(media_gaf, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_gaf$consulta_num):max(resumo_gaf$consulta_num)) +
  labs(x = "Número da Consulta",
       y = "Média do GAF Total") +
  meu_tema_graficos

mean_gaf_violin <- ggplot(consultas_gaf_filtradas, aes(x = factor(consulta_num), y = gaf)) +
  geom_violin(fill = "#3a5a40", color = "#3a5a40", alpha = 0.2, trim = FALSE) +
  geom_jitter(color = "#3a5a40", alpha = 0.5, width = 0.15, size = 2) +
  stat_summary(fun = mean, geom = "line", aes(group = 1), color = "#3a5a40", linewidth = 1.2) +
  stat_summary(fun = mean, geom = "point", color = "#1b4332", size = 3.5) +
  stat_summary(fun = mean, geom = "text", aes(label = round(after_stat(y), 1)),
               vjust = -1.5, size = 3.5, fontface = "bold", color = "#1b4332") +
  labs(x = "Número da Consulta",
       y = "Pontuação do GAF Total") +
  meu_tema_graficos

median_gaf <- ggplot(resumo_gaf, aes(x = consulta_num, y = median_gaf)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  geom_text(aes(label = round(median_gaf, 1)), vjust = -1.5, size = 3.5, fontface = "bold") + # Corrigido para median_gaf
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_gaf$consulta_num):max(resumo_gaf$consulta_num)) +
  labs(x = "Número da Consulta",
       y = "Mediana do GAF Total") +
  meu_tema_graficos

mean_gaf / median_gaf / mean_gaf_violin

# 2. GAF por Mês (Análise Temporal)
resumo_gaf_meses <- banco_temporal %>%
  drop_na(gaf) %>%
  group_by(mes_decorrido) %>%
  summarise(
    media_gaf = mean(gaf),
    median_gaf = median(gaf),
    n_pacientes = n(),
    .groups = "drop"
  ) %>%
  filter(n_pacientes >= 3)

banco_gaf_filtrado <- banco_temporal %>%
  drop_na(gaf) %>%
  filter(mes_decorrido %in% resumo_gaf_meses$mes_decorrido)

# ======= Total ================== #

mean_gaf_meses <- ggplot(resumo_gaf_meses, aes(x = mes_decorrido, y = media_gaf)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  geom_text(aes(label = round(media_gaf, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_gaf_meses$mes_decorrido):max(resumo_gaf_meses$mes_decorrido)) +
  labs(x = "Mês de Seguimento",
       y = "Média do GAF Total") +
  meu_tema_graficos

median_gaf_meses <- ggplot(resumo_gaf_meses, aes(x = mes_decorrido, y = median_gaf)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  geom_text(aes(label = round(median_gaf, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_gaf_meses$mes_decorrido):max(resumo_gaf_meses$mes_decorrido)) +
  labs(x = "Mês de Seguimento",
       y = "Mediana do GAF Total") +
  meu_tema_graficos

mean_gaf_violin_meses <- ggplot(banco_gaf_filtrado, aes(x = factor(mes_decorrido), y = gaf)) +
  geom_violin(fill = "#3a5a40", color = "#3a5a40", alpha = 0.2, trim = FALSE) +
  geom_jitter(color = "#3a5a40", alpha = 0.5, width = 0.15, size = 2) +
  stat_summary(fun = mean, geom = "line", aes(group = 1), color = "#3a5a40", linewidth = 1.2) +
  stat_summary(fun = mean, geom = "point", color = "#1b4332", size = 3.5) +
  stat_summary(fun = mean, geom = "text", aes(label = round(after_stat(y), 1)),
               vjust = -1.5, size = 3.5, fontface = "bold", color = "#1b4332") +
  labs(x = "Mês de Seguimento",
       y = "Pontuação do GAF Total") +
  meu_tema_graficos

mean_gaf_meses / median_gaf_meses / mean_gaf_violin_meses

# ======= Grupos ================== #
resumo_gaf_grupos <- banco_temporal %>%
  drop_na(gaf, psicoterapia_familia) %>%
  filter(psicoterapia_familia %in% c("Não realizou.", "Sim - fez completo.")) %>%
  group_by(psicoterapia_familia, mes_decorrido) %>%
  summarise(
    media_gaf = mean(gaf),
    median_gaf = median(gaf),
    n_pacientes = n(),
    .groups = "drop"
  ) %>%
  filter(n_pacientes >= 3)

banco_gaf_filtrado_grupos <- banco_temporal %>%
  drop_na(gaf, psicoterapia_familia) %>%
  filter(psicoterapia_familia %in% c("Não realizou.", "Sim - fez completo.")) %>%
  semi_join(resumo_gaf_grupos, by = c("psicoterapia_familia", "mes_decorrido"))

mean_gaf_grupos <- ggplot(resumo_gaf_grupos, aes(x = mes_decorrido, y = media_gaf, color = psicoterapia_familia, group = psicoterapia_familia)) +
  geom_line(linewidth = 1.2, alpha = 0.7, position = pd) +
  geom_point(size = 3.5, position = pd) +
  geom_text(aes(label = round(media_gaf, 1)), position = pd, vjust = -1.5, size = 3.5, fontface = "bold", show.legend = FALSE) +
  geom_text(aes(label = paste0("n=", n_pacientes)), position = pd, vjust = 2.5, size = 3, color = "gray50", show.legend = FALSE) +
  scale_x_continuous(breaks = min(resumo_gaf_grupos$mes_decorrido):max(resumo_gaf_grupos$mes_decorrido)) +
  scale_color_manual(values = cores_grupos) +
  labs(x = "Mês de Seguimento", y = "Média do GAF Total") +
  meu_tema_graficos +
  theme(legend.position = "none")

median_gaf_grupos <- ggplot(resumo_gaf_grupos, aes(x = mes_decorrido, y = median_gaf, color = psicoterapia_familia, group = psicoterapia_familia)) +
  geom_line(linewidth = 1.2, alpha = 0.7, position = pd) +
  geom_point(size = 3.5, position = pd) +
  geom_text(aes(label = round(median_gaf, 1)), position = pd, vjust = -1.5, size = 3.5, fontface = "bold", show.legend = FALSE) +
  geom_text(aes(label = paste0("n=", n_pacientes)), position = pd, vjust = 2.5, size = 3, color = "gray50", show.legend = FALSE) +
  scale_x_continuous(breaks = min(resumo_gaf_grupos$mes_decorrido):max(resumo_gaf_grupos$mes_decorrido)) +
  scale_color_manual(values = cores_grupos) +
  labs(x = "Mês de Seguimento", y = "Mediana do GAF Total") +
  meu_tema_graficos +
  theme(legend.position = "none")

mean_gaf_violin_grupos <- ggplot(banco_gaf_filtrado_grupos, aes(x = mes_decorrido, y = gaf,
                                                                fill = psicoterapia_familia, color = psicoterapia_familia)) +
  geom_violin(aes(group = interaction(mes_decorrido, psicoterapia_familia)),
              alpha = 0.2, trim = FALSE, position = pd_violin) +
  geom_jitter(alpha = 0.5, size = 1.5, position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.75)) +
  stat_summary(fun = mean, geom = "line", aes(group = psicoterapia_familia), linewidth = 1.2, position = pd_violin, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", size = 3.5, position = pd_violin, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "text", aes(label = round(after_stat(y), 1)),
               vjust = -1.5, size = 3.5, fontface = "bold", position = pd_violin, show.legend = FALSE) +
  scale_fill_manual(values = cores_grupos) +
  scale_color_manual(values = cores_grupos) +
  scale_x_continuous(breaks = min(resumo_gaf_grupos$mes_decorrido):max(resumo_gaf_grupos$mes_decorrido)) +
  labs(
    x = "Mês de Seguimento",
    y = "Pontuação do GAF Total"
  ) +
  meu_tema_graficos +
  theme(legend.position = "bottom",
        legend.title = element_blank())

mean_gaf_grupos / median_gaf_grupos / mean_gaf_violin_grupos + plot_layout(axis_titles = "collect")
