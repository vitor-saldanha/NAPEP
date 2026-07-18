library(tidyverse)
library(lubridate)
library(naniar)

setwd("~/R Files/PEP")

###############################
######### INICIAL #############
###############################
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

glimpse(inicial)

###################################
########### SEGUIMENTO ############
###################################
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


glimpse(seguimento)

#######################################
##### Análise de Dados Faltantes ######
#######################################

### Inicial
inicial_miss <- inicial %>% 
  miss_var_summary() %>%
  right_join(
    inicial_labels %>%
      select(variable, label), 
    by = "variable"
  ) %>%
  filter(n_miss >= 1) %>%
  select(variable, label, n_miss, pct_miss) %>%
  rename("Variável" = variable, "Rótulo" =  label, "Células Faltantes" = n_miss, "Porcentagem Faltante" = pct_miss)
  

vis_miss(inicial) +
  theme(
    axis.text.x.top = element_text(
      angle = 90,   
      hjust = 0,    
      vjust = 0.5   
    )
  )

### Seguimento
seguimento_miss <- seguimento %>% 
  miss_var_summary() %>%
  right_join(
    seguimento_labels %>%
      select(variable, label), 
    by = "variable"
  ) %>%
  filter(n_miss >= 1) %>%
  select(variable, label, n_miss, pct_miss) %>%
  rename("Variável" = variable, "Rótulo" =  label, "Células Faltantes" = n_miss, "Porcentagem Faltante" = pct_miss)

vis_miss(seguimento) +
  theme(
    axis.text.x.top = element_text(
      angle = 90,   # Deixa o texto em pé (ou mude para 45 se preferir)
      hjust = 0,    # A MÁGICA ESTÁ AQUI: Puxa a âncora do texto para o início da palavra
      vjust = 0.5   # Centraliza a palavra na marcação do eixo
    )
  )

################################
##### Análise Transversal ######
################################

##### 1. Variáveis Categóricas

### a) 1 Variável
tabela_simples_percentual <- function(dados, coluna) {
  dados %>%
    count({{ coluna }}) %>%
    mutate(pct = n / sum(n) * 100) %>%
    mutate(label = paste0(n, " (", round(pct, 1), "%)")) %>%
    select(-n, -pct) %>%
    pivot_wider(names_from = {{ coluna }}, values_from = label)
}

inicial %>% tabela_simples_percentual(sexo)
inicial %>% tabela_simples_percentual(diagnostico_sindromico)
inicial %>% tabela_simples_percentual(diagnostico_especifico)
inicial %>% tabela_simples_percentual(etnia)
inicial %>% tabela_simples_percentual(religiao)
inicial %>% tabela_simples_percentual(escolaridade_fator)
inicial %>% tabela_simples_percentual(residencia)

### b) 2 Variáveis
tabela_cruzada_pct <- function(dados, var_linha, var_coluna) {
  dados %>%
    # Conta a combinação das duas variáveis
    count({{ var_linha }}, {{ var_coluna }}) %>%
    # Calcula a % sobre o total geral
    mutate(pct = n / sum(n) * 100) %>%
    # Cria a etiqueta formatada
    mutate(label = paste0(n, " (", round(pct, 1), "%)")) %>%
    # Remove as colunas auxiliares
    select(-n, -pct) %>%
    # Transforma em formato largo (tabela de contingência)
    pivot_wider(names_from = {{ var_coluna }}, values_from = label)
}

inicial %>% 
  tabela_cruzada_pct(sexo, diagnostico_sindromico) %>%
  mutate(across(everything(), ~replace_na(.x, "0 (0%)")))
  
inicial %>% tabela_cruzada_pct(sexo, diagnostico_especifico)
inicial %>% tabela_cruzada_pct(diagnostico_sindromico, diagnostico_especifico)


###### 2. Variáveis Contínuas
resumo_continuas <- function(dados, ...) {
  dados %>%
    summarise(across(
      .cols = c(...), 
      .fns = list(
        # Troquei n() por sum(!is.na(.x)) para contar apenas os valores válidos (sem NA)
        n = ~sum(!is.na(.x)), 
        mean = ~mean(.x, na.rm = TRUE),
        median = ~median(.x, na.rm = TRUE),
        sd = ~sd(.x, na.rm = TRUE)
      ),
      # A MÁGICA ESTÁ AQUI: forçamos o separador a ser ___ (3 underlines)
      .names = "{.col}___{.fn}" 
    )) %>%
    pivot_longer(
      cols = everything(),
      names_to = c("variavel", ".value"),
      # E avisamos o pivot_longer para cortar apenas onde tem 3 underlines
      names_sep = "___" 
    ) %>%
    mutate(cv = scales::label_percent(accuracy = 0.1)(sd / mean))
}

inicial %>% resumo_continuas(idade, bprs_total, escolaridade_anos, renda_valor)


#################################
##### Análise Longitudinal ######
#################################

# BPRS: seguimento x seguimento
mg_bprs_seguimento <- seguimento %>%
  select(id_prontuario, mg_total, bprs_total) %>%
  drop_na() %>%
  group_by(id_prontuario) %>%
  summarise(mg_media = mean(mg_total),
            bprs_media = mean(bprs_total),
            .groups = "drop")

cor(mg_bprs_seguimento$mg_media, mg_bprs_seguimento$bprs_media)

mg_bprs_inicial <- seguimento %>%
  select(id_prontuario, mg_total) %>%
  drop_na() %>%
  group_by(id_prontuario) %>%
  summarise(mg_media = mean(mg_total),
            .groups = "drop") %>%
  right_join(
    inicial %>%
      select(id_prontuario, bprs_total), 
    by = "id_prontuario"
  ) %>%
  drop_na()

cor(mg_bprs_inicial$mg_media, mg_bprs_inicial$bprs_total)
cor.test(mg_bprs_inicial$mg_media, mg_bprs_inicial$bprs_total)


mg_bprs_inicial %>%
  drop_na() %>%
  ggplot(aes(y = mg_media, x = bprs_total)) +
  geom_point() +
  labs(x = "Total de Escala BPRS", y = "Total de Escala de Morisky Green", color = "") + 
  theme_classic() + 
  theme(
    legend.position = "bottom"
  )

# GAF: seguimento x seguimento
mg_gaf_inicial <- seguimento %>%
  select(id_prontuario, mg_total) %>%
  drop_na() %>%
  group_by(id_prontuario) %>%
  summarise(mg_media = mean(mg_total),
            .groups = "drop") %>%
  right_join(
    inicial %>%
      select(id_prontuario, gaf), 
    by = "id_prontuario"
  ) %>%
  drop_na()

cor(mg_gaf_inicial$mg_media, mg_gaf_inicial$gaf)
cor.test(mg_gaf_inicial$mg_media, mg_gaf_inicial$gaf)

########################################
#########################################
#########################################
library(dplyr)

# A. Isolar os dados iniciais importantes
escalas_inicial <- inicial %>%
  select(id_prontuario,
         bprs_inicial = bprs_total, 
         gaf_inicial = gaf,
         ecde_inicial = ecde_total)

# B. Processar o seguimento: pegar a ÚLTIMA consulta de cada paciente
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
  # Selecionamos a COLUNA delta_bprs da TABELA bprs_delta
  select(id_prontuario, psicoterapia_familia, delta_bprs) %>%
  
  full_join(
    gaf_delta %>% select(id_prontuario, psicoterapia_familia, delta_gaf), 
    by = c("id_prontuario", "psicoterapia_familia")
  ) %>%
  
  full_join(
    ecde_delta %>% select(id_prontuario, psicoterapia_familia, delta_ecde), 
    by = c("id_prontuario", "psicoterapia_familia")
  )

# Gráfico para Evolução do BPRS
# 1. Definindo as cores e o tema padrão para não precisar repetir código!
cores_grupos <- c("#3a5a40", "#ca6702") # Verde escuro e Laranja/Ocre

meu_tema_graficos <- theme_minimal() +
  theme(
    axis.title.x = element_text(face = "bold", margin = margin(t = 12)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 12)),
    axis.text = element_text(size = 11, color = "gray30"),
    plot.caption = element_text(color = "gray50", face = "italic", size = 9, margin = margin(t = 15)),
    panel.grid.minor = element_blank(),       # Remove linhas de grade fracas
    panel.grid.major.x = element_blank(),     # Remove linhas verticais (deixa mais limpo)
    legend.position = "none"                  # Remove a legenda lateral
  )

# ---------------------------------------------------------
# Gráfico 1: Evolução do BPRS
# ---------------------------------------------------------
ggplot(bprs_delta, aes(x = psicoterapia_familia, y = delta_bprs, fill = psicoterapia_familia)) +
  geom_boxplot(alpha = 0.7, width = 0.4, outlier.shape = NA, color = "gray20") +
  geom_jitter(width = 0.15, size = 2.5, alpha = 0.8, aes(color = psicoterapia_familia)) +
  scale_fill_manual(values = cores_grupos) +
  scale_color_manual(values = cores_grupos) +
  labs(
    x = "Grupo de Intervenção Familiar",
    y = "Diferença no BPRS (Seguimento - Inicial)",
    caption = "Valores negativos indicam redução de sintomas (melhora)."
  ) +
  meu_tema_graficos


# ---------------------------------------------------------
# Gráfico 2: Evolução do GAF
# ---------------------------------------------------------
ggplot(gaf_delta, aes(x = psicoterapia_familia, y = delta_gaf, fill = psicoterapia_familia)) +
  geom_boxplot(alpha = 0.7, width = 0.4, outlier.shape = NA, color = "gray20") +
  geom_jitter(width = 0.15, size = 2.5, alpha = 0.8, aes(color = psicoterapia_familia)) +
  scale_fill_manual(values = cores_grupos) +
  scale_color_manual(values = cores_grupos) +
  labs(
    x = "Grupo de Intervenção Familiar",
    y = "Diferença no GAF (Seguimento - Inicial)",
    # ATENÇÃO CLÍNICA: No GAF, valores negativos indicam perda de funcionalidade!
    caption = "Valores negativos indicam redução da funcionalidade (piora)." 
  ) +
  meu_tema_graficos


# ---------------------------------------------------------
# Gráfico 3: Evolução do ECDE
# ---------------------------------------------------------
ggplot(ecde_delta, aes(x = psicoterapia_familia, y = delta_ecde, fill = psicoterapia_familia)) +
  geom_boxplot(alpha = 0.7, width = 0.4, outlier.shape = NA, color = "gray20") +
  geom_jitter(width = 0.15, size = 2.5, alpha = 0.8, aes(color = psicoterapia_familia)) +
  scale_fill_manual(values = cores_grupos) +
  scale_color_manual(values = cores_grupos) +
  labs(
    x = "Grupo de Intervenção Familiar",
    y = "Diferença no ECDE (Seguimento - Inicial)",
    caption = "Valores negativos indicam redução de sintomas (melhora)."
  ) +
  meu_tema_graficos

##########################################
##########################################
##########################################
# 1. Preparar a linha de base (Consulta 1)
df_inicial <- escalas_inicial %>%
  select(id_prontuario, bprs = bprs_inicial, gaf = gaf_inicial) %>%
  mutate(consulta_num = 1) # Define como a primeira consulta

# 2. Preparar o seguimento (Consulta 2 em diante)
df_seguimento <- escalas_seguimento %>%
  select(id_prontuario, data_atendimento, bprs = bprs_seguimento, gaf = gaf_seguimento) %>%
  # Crucial: Ordenar por paciente e pela data (da mais antiga para a mais recente)
  arrange(id_prontuario, data_atendimento) %>%
  group_by(id_prontuario) %>%
  # row_number() conta as linhas (1, 2, 3...). Somamos 1 porque a inicial já ocupou o número 1
  mutate(consulta_num = row_number() + 1) %>% 
  ungroup() %>%
  select(-data_atendimento) # Removemos a data para as colunas ficarem iguais ao df_inicial

x <- df_seguimento %>%
  arrange(id_prontuario, consulta_num) %>%
  filter(id_prontuario == "10033280")
  
y <- escalas_seguimento %>%
  arrange(id_prontuario, data_atendimento) %>% 
  filter(id_prontuario == "10033280")

# 3. Empilhar (unir) os dados iniciais e de seguimento
df_evolucao <- bind_rows(df_inicial, df_seguimento)

# Calcula as médias do BPRS por número da consulta
resumo_bprs <- df_evolucao %>%
  drop_na(bprs) %>% # Remove NAs para não quebrar a conta
  group_by(consulta_num) %>%
  summarise(
    media_bprs = mean(bprs),
    n_pacientes = n(),
    .groups = "drop"
  ) %>%
  # Opcional: Filtra para mostrar apenas consultas que tenham pelo menos 3 pacientes
  filter(n_pacientes >= 3) 

# Gera o Gráfico
ggplot(resumo_bprs, aes(x = consulta_num, y = media_bprs)) +
  geom_line(color = "#3a5a40", linewidth = 1.2, alpha = 0.7) +
  geom_point(color = "#3a5a40", size = 3.5) +
  # Rótulo com o valor da média em cima do ponto
  geom_text(aes(label = round(media_bprs, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  # Rótulo com o 'n' de pacientes embaixo do ponto
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_bprs$consulta_num):max(resumo_bprs$consulta_num)) +
  labs(
    title = "Evolução Temporal dos Sintomas (BPRS)",
    x = "Número da Consulta",
    y = "Média do BPRS Total",
    caption = "Nota: 'n' indica o número de pacientes avaliados naquela consulta."
  ) +
  meu_tema_graficos # Usando o tema limpo que criamos anteriormente

# Calcula as médias do GAF por número da consulta
resumo_gaf <- df_evolucao %>%
  drop_na(gaf) %>%
  group_by(consulta_num) %>%
  summarise(
    media_gaf = mean(gaf),
    n_pacientes = n(),
    .groups = "drop"
  ) %>%
  filter(n_pacientes >= 3) 

# Gera o Gráfico
ggplot(resumo_gaf, aes(x = consulta_num, y = media_gaf)) +
  geom_line(color = "#ca6702", linewidth = 1.2, alpha = 0.7) + # Cor laranja para diferenciar
  geom_point(color = "#ca6702", size = 3.5) +
  geom_text(aes(label = round(media_gaf, 1)), vjust = -1.5, size = 3.5, fontface = "bold") +
  geom_text(aes(label = paste0("n=", n_pacientes)), vjust = 2.5, size = 3, color = "gray50") +
  scale_x_continuous(breaks = min(resumo_gaf$consulta_num):max(resumo_gaf$consulta_num)) +
  labs(
    title = "Evolução Temporal da Funcionalidade (GAF)",
    x = "Número da Consulta",
    y = "Média do GAF Total",
    caption = "Nota: Valores maiores indicam melhora da funcionalidade."
  ) +
  meu_tema_graficos
