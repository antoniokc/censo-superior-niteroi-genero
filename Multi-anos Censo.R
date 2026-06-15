# =============================================================================
# CENSO DA EDUCAÇÃO SUPERIOR - NITERÓI
# ANÁLISE MULTI-ANOS: 2015 a 2024
# Inclui: IFRJ Campus Niterói + Ingressantes e Concluintes por Curso
# =============================================================================

library(tidyverse)
library(writexl)
library(stringi)

# =============================================================================
# 1. CONFIGURAÇÃO DE CAMINHOS (2015–2024)
# =============================================================================

anos <- 2015:2024

# Função auxiliar: monta o caminho automaticamente dado o padrão do MEC.
# Ajuste BASE_DIR para a sua pasta raiz.
BASE_DIR <- "C:/Users/antonioc/Downloads/SUPER CENSO 15-24"

caminhos <- list(
  "2015" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2015/Microdados do Censo da Educação Superior 2015/dados/MICRODADOS_CADASTRO_CURSOS_2015.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2015/Microdados do Censo da Educação Superior 2015/dados/MICRODADOS_CADASTRO_IES_2015.CSV")
  ),
  "2016" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2016/Microdados do Censo da Educação Superior 2016/dados/MICRODADOS_CADASTRO_CURSOS_2016.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2016/Microdados do Censo da Educação Superior 2016/dados/MICRODADOS_CADASTRO_IES_2016.CSV")
  ),
  "2017" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2017/Microdados do Censo da Educação Superior 2017/dados/MICRODADOS_CADASTRO_CURSOS_2017.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2017/Microdados do Censo da Educação Superior 2017/dados/MICRODADOS_CADASTRO_IES_2017.CSV")
  ),
  "2018" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2018/Microdados do Censo da Educação Superior 2018/dados/MICRODADOS_CADASTRO_CURSOS_2018.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2018/Microdados do Censo da Educação Superior 2018/dados/MICRODADOS_CADASTRO_IES_2018.CSV")
  ),
  "2019" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2019/Microdados do Censo da Educação Superior 2019/dados/MICRODADOS_CADASTRO_CURSOS_2019.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2019/Microdados do Censo da Educação Superior 2019/dados/MICRODADOS_CADASTRO_IES_2019.CSV")
  ),
  "2020" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2020/Microdados do Censo da Educação Superior 2020/dados/MICRODADOS_CADASTRO_CURSOS_2020.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2020/Microdados do Censo da Educação Superior 2020/dados/MICRODADOS_CADASTRO_IES_2020.CSV")
  ),
  "2021" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2021/Microdados do Censo da Educação Superior 2021/dados/MICRODADOS_CADASTRO_CURSOS_2021.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2021/Microdados do Censo da Educação Superior 2021/dados/MICRODADOS_CADASTRO_IES_2021.CSV")
  ),
  "2022" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2022/microdados_educação_superior_2022/dados/MICRODADOS_CADASTRO_CURSOS_2022.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2022/microdados_educação_superior_2022/dados/MICRODADOS_ED_SUP_IES_2022.CSV")
  ),
  "2023" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2023/microdados_censo_da_educacao_superior_2023/dados/MICRODADOS_CADASTRO_CURSOS_2023.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2023/microdados_censo_da_educacao_superior_2023/dados/MICRODADOS_ED_SUP_IES_2023.CSV")
  ),
  "2024" = list(
    cursos = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2024/microdados_censo_da_educacao_superior_2024/dados/MICRODADOS_CADASTRO_CURSOS_2024.CSV"),
    ies    = file.path(BASE_DIR, "microdados_censo_da_educacao_superior_2024/microdados_censo_da_educacao_superior_2024/dados/MICRODADOS_ED_SUP_IES_2024.CSV")
  )
)

# =============================================================================
# 2. FUNÇÃO PRINCIPAL DE PROCESSAMENTO
# Retorna os cursos presenciais de Niterói com matrículas,
# ingressantes e concluintes.
# =============================================================================

processar_ano <- function(caminho_cursos, caminho_ies, ano) {
  
  message(paste0("\n>>> Processando ano: ", ano, " ..."))
  
  # --- 2.1 Carregar IES (sigla + nome completo) ---
  ies_nomes <- read_delim(
    caminho_ies,
    delim = ";",
    locale = locale(encoding = "latin1"),
    show_col_types = FALSE
  ) %>%
    select(CO_IES, SG_IES, NO_IES)
  
  # --- 2.2 Carregar cursos ---
  df_raw <- read_delim(
    caminho_cursos,
    delim = ";",
    locale = locale(encoding = "latin1"),
    show_col_types = FALSE
  )
  
  # Detecta nome da coluna de município (varia entre anos)
  col_municipio <- intersect(
    c("NO_MUNICIPIO", "NO_MUNICIPIO_CURSO"),
    colnames(df_raw)
  )[1]
  
  if (is.na(col_municipio)) {
    stop(paste("Coluna de município não encontrada no arquivo de", ano))
  }
  
  # --- 2.3 Filtrar Niterói + Presencial ---
  # TP_MODALIDADE_ENSINO: 1 = Presencial, 2 = EaD
  df_niteroi <- df_raw %>%
    filter(
      toupper(stri_trans_general(.data[[col_municipio]], "Latin-ASCII")) == "NITEROI",
      TP_MODALIDADE_ENSINO == 1
    ) %>%
    left_join(ies_nomes, by = "CO_IES")
  
  # ==========================================================================
  # NOTA SOBRE INGRESSANTES E CONCLUINTES
  # --------------------------------------------------------------------------
  # O Censo codifica ingressantes e concluintes nas seguintes colunas:
  #
  # INGRESSANTES (total):
  #   QT_ING       → total de ingressantes no ano
  #   QT_ING_FEM   → ingressantes femininas
  #   QT_ING_MASC  → ingressantes masculinos
  #
  # CONCLUINTES (total):
  #   QT_CONC      → total de concluintes no ano
  #   QT_CONC_FEM  → concluintes femininas
  #   QT_CONC_MASC → concluintes masculinos
  #
  # MATRÍCULAS (total):
  #   QT_MAT       → total de matrículas (alunos ativos)
  #
  # Nem todas as colunas existem em todos os anos.
  # O código abaixo verifica a existência antes de selecionar.
  # ==========================================================================
  
  # Colunas que queremos, verificando quais existem no arquivo
  colunas_desejadas <- c(
    "SG_IES", "NO_IES", "NO_CURSO", "TP_GRAU_ACADEMICO",
    # Matrículas
    "QT_MAT", "QT_MAT_FEM", "QT_MAT_MASC",
    "QT_MAT_BRANCA", "QT_MAT_PRETA", "QT_MAT_PARDA",
    "QT_MAT_AMARELA", "QT_MAT_INDIGENA",
    "QT_MAT_0_17", "QT_MAT_18_24", "QT_MAT_25_29", "QT_MAT_30_34",
    "QT_MAT_35_39", "QT_MAT_40_49", "QT_MAT_50_59", "QT_MAT_60_MAIS",
    # Ingressantes
    "QT_ING", "QT_ING_FEM", "QT_ING_MASC",
    # Concluintes
    "QT_CONC", "QT_CONC_FEM", "QT_CONC_MASC"
  )
  
  colunas_presentes <- intersect(colunas_desejadas, colnames(df_niteroi))
  colunas_faltantes <- setdiff(colunas_desejadas, colnames(df_niteroi))
  
  if (length(colunas_faltantes) > 0) {
    message(paste0("    ℹ Colunas ausentes em ", ano, ": ",
                   paste(colunas_faltantes, collapse = ", ")))
  }
  
  df_sel <- df_niteroi %>%
    select(all_of(colunas_presentes))
  
  # --- 2.4 Enriquecimento: CAMPUS, ENDEREÇO, COORDENADAS ---
  dados_finalizados <- df_sel %>%
    mutate(
      ANO        = ano,
      CURSO_LIMPO = stri_trans_general(toupper(NO_CURSO), "Latin-ASCII"),
      
      # Grau acadêmico legível
      # TP_GRAU_ACADEMICO: 1=Bacharelado, 2=Licenciatura, 3=Tecnológico, 4=Não Aplicável
      GRAU = case_when(
        TP_GRAU_ACADEMICO == 1 ~ "Bacharelado",
        TP_GRAU_ACADEMICO == 2 ~ "Licenciatura",
        TP_GRAU_ACADEMICO == 3 ~ "Tecnológico",
        TRUE                   ~ "Não Informado"
      ),
      
      # ---- CAMPUS ----
      CAMPUS = case_when(
        SG_IES == "IFRJ" ~ "IFRJ Campus Niterói",
        
        SG_IES == "UNESA" & str_detect(CURSO_LIMPO, "ADMINISTRACAO|CONTABEIS|RECURSOS HUMANOS|PEDAGOGIA|ARQUITETURA|INTERIORES|TURISMO") ~ "Estácio Unidade II (Conceição)",
        SG_IES == "UNESA" ~ "Estácio Unidade I (Henrique Kopke)",
        
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "VETERINARIA")                                                        ~ "UFF Veterinária (Icaraí)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "DIREITO")                                                            ~ "UFF Direito (Ingá)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ENFERMAGEM")                                                         ~ "UFF Enfermagem (Centro)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ESTUDOS DE MIDIA|ARQUIVOLOGIA|PRODUCAO CULTURAL|ARTES|CINEMA|COMUNICACAO|PUBLICIDADE|JORNALISMO") ~ "UFF IACS (S. Domingos)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ENGENHARIA|ARQUITETURA|COMPUTACAO|FISICA|GEOCIENCIAS|MATEMATICA|ESTATISTICA|AMBIENTAL|QUIMICA|DESENHO INDUSTRIAL|GEOFISICA") ~ "UFF Praia Vermelha (S. Domingos)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ECONOMICA|ECONOMIA|SOCIOLOGIA|HISTORIA|FILOSOFIA|ANTROPOLOGIA|CIENCIAS SOCIAIS|PEDAGOGIA|SERVICO SOCIAL|TURISMO|EDUCACAO FISICA|HOTELARIA|LETRAS|PSICOLOGIA|SEGURANCA PUBLICA|GEOGRAFIA") ~ "UFF Gragoatá (S. Domingos)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "MEDICINA|BIOLOGICA|ATUARIAIS|ADMINISTRACAO|SISTEMAS DE INFORMACAO|CONTABEIS|PROCESSOS GERENCIAIS|RELACOES INTERNACIONAIS|NUTRICAO|ODONTOLOGIA|FARMACIA") ~ "UFF Valonguinho (Centro)",
        
        TRUE ~ paste0(SG_IES, " - Campus Único")
      ),
      
      # ---- ENDEREÇO ----
      ENDERECO = case_when(
        SG_IES == "IFRJ"         ~ "R. Cap. Juvenal Fonseca, 346 - São Lourenço",
        SG_IES == "ISAFAC"       ~ "R. Padre Leandro, 18 - Fonseca",
        SG_IES == "UNIAN-RJ"     ~ "Av. Visconde do Rio Branco, 123 - Centro",
        CAMPUS == "Estácio Unidade I (Henrique Kopke)"  ~ "Tv. Henrique Kopke, 44 - Centro",
        CAMPUS == "Estácio Unidade II (Conceição)"      ~ "Rua da Conceição, 131 - Centro",
        CAMPUS == "UFF Gragoatá (S. Domingos)"          ~ "R. Prof. Marcos Waldemar de Freitas Reis - São Domingos",
        CAMPUS == "UFF Praia Vermelha (S. Domingos)"    ~ "R. Passo da Pátria, 152 - São Domingos",
        CAMPUS == "UFF Valonguinho (Centro)"             ~ "R. Mario Santos Braga, 30 - Centro",
        CAMPUS == "UFF Direito (Ingá)"                   ~ "R. Pres. Pedreira, 62 - Ingá",
        CAMPUS == "UFF IACS (S. Domingos)"               ~ "R. Prof. Lara Vilela, 126 - São Domingos",
        CAMPUS == "UFF Veterinária (Icaraí)"             ~ "Av. Alm. Ary Parreiras, 507 - Icaraí",
        CAMPUS == "UFF Enfermagem (Centro)"              ~ "R. Dr. Celestino, 74 - Centro",
        SG_IES == "FAMATH"       ~ "Av. Visconde do Rio Branco, 869 - São Domingos",
        SG_IES == "UCAM"         ~ "Av. Visconde do Rio Branco, 429 - Centro",
        SG_IES == "UNILASALLE/RJ"~ "R. Gastão Gonçalves, 79 - Santa Rosa",
        SG_IES == "UNIVERSO"     ~ "R. Marechal Deodoro, 217 - Centro",
        TRUE ~ "Endereço a confirmar"
      ),
      
      # ---- COORDENADAS ----
      lat = case_when(
        SG_IES == "IFRJ"                               ~ -22.873500,
        CAMPUS == "UFF Veterinária (Icaraí)"           ~ -22.905667,
        CAMPUS == "UFF Valonguinho (Centro)"            ~ -22.896664,
        CAMPUS == "UFF Gragoatá (S. Domingos)"         ~ -22.898592,
        CAMPUS == "UFF Praia Vermelha (S. Domingos)"   ~ -22.904836,
        CAMPUS == "UFF Direito (Ingá)"                 ~ -22.903536,
        CAMPUS == "UFF IACS (S. Domingos)"             ~ -22.901219,
        CAMPUS == "UFF Enfermagem (Centro)"            ~ -22.895081,
        SG_IES == "FAMATH"                             ~ -22.898531,
        SG_IES == "ISAFAC"                             ~ -22.882114,
        SG_IES == "UCAM"                               ~ -22.893692,
        SG_IES == "UNIAN-RJ"                           ~ -22.886869,
        SG_IES == "UNILASALLE/RJ"                      ~ -22.897150,
        SG_IES == "UNIVERSO"                           ~ -22.889222,
        CAMPUS == "Estácio Unidade I (Henrique Kopke)" ~ -22.895411,
        CAMPUS == "Estácio Unidade II (Conceição)"     ~ -22.894094,
        TRUE ~ -22.8950
      ),
      lng = case_when(
        SG_IES == "IFRJ"                               ~ -43.090200,
        CAMPUS == "UFF Veterinária (Icaraí)"           ~ -43.098319,
        CAMPUS == "UFF Valonguinho (Centro)"            ~ -43.125569,
        CAMPUS == "UFF Gragoatá (S. Domingos)"         ~ -43.131744,
        CAMPUS == "UFF Praia Vermelha (S. Domingos)"   ~ -43.131725,
        CAMPUS == "UFF Direito (Ingá)"                 ~ -43.125894,
        CAMPUS == "UFF IACS (S. Domingos)"             ~ -43.127836,
        CAMPUS == "UFF Enfermagem (Centro)"            ~ -43.116886,
        SG_IES == "FAMATH"                             ~ -43.130328,
        SG_IES == "ISAFAC"                             ~ -43.108928,
        SG_IES == "UCAM"                               ~ -43.123475,
        SG_IES == "UNIAN-RJ"                           ~ -43.124642,
        SG_IES == "UNILASALLE/RJ"                      ~ -43.106800,
        SG_IES == "UNIVERSO"                           ~ -43.118778,
        CAMPUS == "Estácio Unidade I (Henrique Kopke)" ~ -43.120153,
        CAMPUS == "Estácio Unidade II (Conceição)"     ~ -43.120028,
        TRUE ~ -43.1200
      )
    ) %>%
    select(-CURSO_LIMPO, -TP_GRAU_ACADEMICO)
  
  return(dados_finalizados)
}


# =============================================================================
# 3. EXECUTAR PARA CADA ANO
# =============================================================================

# resultados <- list()
# 
# for (ano in anos) {
#   ano_str <- as.character(ano)
#   
#   df_ano <- processar_ano(
#     caminho_cursos = caminhos[[ano_str]]$cursos,
#     caminho_ies    = caminhos[[ano_str]]$ies,
#     ano            = ano
#   )
#   
#   resultados[[ano_str]] <- df_ano
#   
#   # Salva Excel individual (sem lat/lng)
#   nome_arquivo <- paste0("Censo_Niteroi_", ano, "_Limpo.xlsx")
#   write_xlsx(df_ano %>% select(-lat, -lng), nome_arquivo)
#   message(paste0("    ✔ Salvo: ", nome_arquivo))
# }


# =============================================================================
# 4. ANÁLISE DE INGRESSANTES E CONCLUINTES — NITERÓI GERAL
# Tabela resumo por IES e curso com ingressantes, concluintes e matrículas
# =============================================================================

message("\n\n========== RESUMO: INGRESSANTES E CONCLUINTES POR CURSO ==========")

dados_consolidados <- bind_rows(resultados)

# Verifica se as colunas existem no consolidado
tem_ing  <- "QT_ING"  %in% colnames(dados_consolidados)
tem_conc <- "QT_CONC" %in% colnames(dados_consolidados)

if (!tem_ing)  message("⚠ Coluna QT_ING ausente em um ou mais anos — ingressantes não disponíveis.")
if (!tem_conc) message("⚠ Coluna QT_CONC ausente em um ou mais anos — concluintes não disponíveis.")

resumo_ing_conc <- dados_consolidados %>%
  group_by(ANO, SG_IES, NO_CURSO, GRAU, CAMPUS) %>%
  summarise(
    MAT_TOTAL   = sum(QT_MAT,       na.rm = TRUE),
    MAT_FEM     = sum(QT_MAT_FEM,   na.rm = TRUE),
    MAT_MASC    = sum(QT_MAT_MASC,  na.rm = TRUE),
    ING_TOTAL   = if (tem_ing)  sum(QT_ING,       na.rm = TRUE) else NA_integer_,
    ING_FEM     = if (tem_ing)  sum(QT_ING_FEM,   na.rm = TRUE) else NA_integer_,
    ING_MASC    = if (tem_ing)  sum(QT_ING_MASC,  na.rm = TRUE) else NA_integer_,
    CONC_TOTAL  = if (tem_conc) sum(QT_CONC,      na.rm = TRUE) else NA_integer_,
    CONC_FEM    = if (tem_conc) sum(QT_CONC_FEM,  na.rm = TRUE) else NA_integer_,
    CONC_MASC   = if (tem_conc) sum(QT_CONC_MASC, na.rm = TRUE) else NA_integer_,
    .groups = "drop"
  ) %>%
  arrange(ANO, SG_IES, NO_CURSO)

# Proporção concluintes/ingressantes (taxa de conclusão estimada)
if (tem_ing && tem_conc) {
  resumo_ing_conc <- resumo_ing_conc %>%
    mutate(
      TAXA_CONCLUSAO_EST = round(CONC_TOTAL / ING_TOTAL, 3)
    )
}


# =============================================================================
# 6. ANÁLISE COMPARATIVA: CAMPUS QUE ABRIRAM OU FECHARAM
# =============================================================================

message("\n>>> Gerando análise comparativa de campus entre anos...")

campus_por_ano <- map(resultados, function(df) {
  df %>% distinct(SG_IES, CAMPUS) %>% arrange(SG_IES, CAMPUS)
})

campus_todos <- bind_rows(
  imap(campus_por_ano, function(df, ano) df %>% mutate(ANO = as.integer(ano)))
)

anos_cols <- as.character(sort(anos))

campus_presenca <- campus_todos %>%
  mutate(PRESENTE = TRUE) %>%
  pivot_wider(
    id_cols     = c(SG_IES, CAMPUS),
    names_from  = ANO,
    values_from = PRESENTE,
    values_fill = FALSE
  ) %>%
  arrange(SG_IES, CAMPUS) %>%
  mutate(
    N_ANOS_PRESENTE = rowSums(across(all_of(anos_cols))),
    STATUS = case_when(
      N_ANOS_PRESENTE == length(anos)                                                 ~ "Presente em todos os anos",
      .data[[anos_cols[1]]] == FALSE & .data[[anos_cols[length(anos_cols)]]] == TRUE    ~ "⚠ Abriu durante o período",
      .data[[anos_cols[1]]] == TRUE  & .data[[anos_cols[length(anos_cols)]]] == FALSE   ~ "⚠ Fechou durante o período",
      TRUE                                                                              ~ "⚠ Presença intermitente"
    )
  )

message("\n========= CAMPUS — VARIAÇÃO 2015–2024 =========")
print(campus_presenca)

mudancas <- campus_presenca %>% filter(STATUS != "Presente em todos os anos")
if (nrow(mudancas) == 0) {
  message("\n✔ Nenhuma alteração detectada: todos os campus/IES presentes em todos os anos.")
} else {
  message("\n⚠ Alterações detectadas:")
  print(mudancas %>% select(SG_IES, CAMPUS, STATUS, everything()))
}


# =============================================================================
# 7. EXPORTAR RELATÓRIO FINAL EM EXCEL (múltiplas abas)
# =============================================================================

dados_export <- dados_consolidados %>%
  select(ANO, SG_IES, NO_IES, NO_CURSO, GRAU, CAMPUS, ENDERECO, everything(), -lat, -lng)

write_xlsx(
  list(
    "Ingressantes e Concluintes" = resumo_ing_conc,
    "Presença por Ano"           = campus_presenca,
    "Dados Consolidados"         = dados_export,
    "IFRJ Niterói"               = if (nrow(ifrj_todos) > 0) ifrj_todos %>% select(-lat, -lng) else data.frame(Mensagem = "IFRJ não encontrado em Niterói presencial")
  ),
  "Censo_Niteroi_Comparativo_2015_2024.xlsx"
)

message("\n✔ Arquivo final salvo: Censo_Niteroi_Comparativo_2015_2024.xlsx")
message("\n=== PROCESSAMENTO CONCLUÍDO ===")


# =============================================================================
# --- 7. ANÁLISE POR RAÇA / COR ---
# =============================================================================

message("\n>>> Seção 7: Análise por Raça/Cor...")

# --- 7.1 Totais por ano e IES ---
raca_por_ies_ano <- dados_consolidados %>%
  group_by(ANO, SG_IES, CAMPUS) %>%
  summarise(
    Total_Matriculas  = sum(QT_MAT,          na.rm = TRUE),
    Branca            = sum(QT_MAT_BRANCA,   na.rm = TRUE),
    Preta             = sum(QT_MAT_PRETA,    na.rm = TRUE),
    Parda             = sum(QT_MAT_PARDA,    na.rm = TRUE),
    Amarela           = sum(QT_MAT_AMARELA,  na.rm = TRUE),
    Indigena          = sum(QT_MAT_INDIGENA, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Nao_Declarada = Total_Matriculas - (Branca + Preta + Parda + Amarela + Indigena),
    Pct_Branca    = round(Branca   / Total_Matriculas * 100, 1),
    Pct_Preta     = round(Preta    / Total_Matriculas * 100, 1),
    Pct_Parda     = round(Parda    / Total_Matriculas * 100, 1),
    Pct_Amarela   = round(Amarela  / Total_Matriculas * 100, 1),
    Pct_Indigena  = round(Indigena / Total_Matriculas * 100, 1),
    Pct_Nao_Decl  = round(Nao_Declarada / Total_Matriculas * 100, 1)
  ) %>%
  arrange(ANO, SG_IES, CAMPUS)

# --- 7.2 Totais gerais por ano (Niterói consolidado) ---
raca_geral_ano <- dados_consolidados %>%
  group_by(ANO) %>%
  summarise(
    SG_IES            = "TOTAL NITERÓI",
    CAMPUS            = "—",
    Total_Matriculas  = sum(QT_MAT,          na.rm = TRUE),
    Branca            = sum(QT_MAT_BRANCA,   na.rm = TRUE),
    Preta             = sum(QT_MAT_PRETA,    na.rm = TRUE),
    Parda             = sum(QT_MAT_PARDA,    na.rm = TRUE),
    Amarela           = sum(QT_MAT_AMARELA,  na.rm = TRUE),
    Indigena          = sum(QT_MAT_INDIGENA, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Nao_Declarada = Total_Matriculas - (Branca + Preta + Parda + Amarela + Indigena),
    Pct_Branca    = round(Branca   / Total_Matriculas * 100, 1),
    Pct_Preta     = round(Preta    / Total_Matriculas * 100, 1),
    Pct_Parda     = round(Parda    / Total_Matriculas * 100, 1),
    Pct_Amarela   = round(Amarela  / Total_Matriculas * 100, 1),
    Pct_Indigena  = round(Indigena / Total_Matriculas * 100, 1),
    Pct_Nao_Decl  = round(Nao_Declarada / Total_Matriculas * 100, 1)
  )

# --- 7.3 Variação entre anos (primeiro x último ano disponível) ---
anos_disponiveis <- sort(unique(dados_consolidados$ANO))
primeiro_ano <- min(anos_disponiveis)
ultimo_ano   <- max(anos_disponiveis)

raca_variacao <- raca_geral_ano %>%
  filter(ANO %in% c(primeiro_ano, ultimo_ano)) %>%
  select(ANO, Branca, Preta, Parda, Amarela, Indigena, Nao_Declarada, Total_Matriculas) %>%
  pivot_longer(cols = -ANO, names_to = "Raca_Cor", values_to = "Valor") %>%
  pivot_wider(names_from = ANO, values_from = Valor) %>%
  rename(Primeiro_Ano = as.character(primeiro_ano),
         Ultimo_Ano   = as.character(ultimo_ano)) %>%
  mutate(
    Variacao_Abs = Ultimo_Ano - Primeiro_Ano,
    Variacao_Pct = round((Ultimo_Ano - Primeiro_Ano) / Primeiro_Ano * 100, 1)
  )

# Renomeia dinamicamente as colunas de ano
colnames(raca_variacao)[2] <- as.character(primeiro_ano)
colnames(raca_variacao)[3] <- as.character(ultimo_ano)


# =============================================================================
# --- 8. ANÁLISE POR GÊNERO / SEXO ---
# =============================================================================

message(">>> Seção 8: Análise por Gênero/Sexo...")

# --- 8.1 Totais por ano e IES ---
genero_por_ies_ano <- dados_consolidados %>%
  group_by(ANO, SG_IES, CAMPUS) %>%
  summarise(
    Total_Matriculas = sum(QT_MAT,      na.rm = TRUE),
    Feminino         = sum(QT_MAT_FEM,  na.rm = TRUE),
    Masculino        = sum(QT_MAT_MASC, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Pct_Feminino  = round(Feminino  / Total_Matriculas * 100, 1),
    Pct_Masculino = round(Masculino / Total_Matriculas * 100, 1)
  ) %>%
  arrange(ANO, SG_IES, CAMPUS)

# --- 8.2 Totais gerais por ano ---
genero_geral_ano <- dados_consolidados %>%
  group_by(ANO) %>%
  summarise(
    SG_IES           = "TOTAL NITERÓI",
    CAMPUS           = "—",
    Total_Matriculas = sum(QT_MAT,      na.rm = TRUE),
    Feminino         = sum(QT_MAT_FEM,  na.rm = TRUE),
    Masculino        = sum(QT_MAT_MASC, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Pct_Feminino  = round(Feminino  / Total_Matriculas * 100, 1),
    Pct_Masculino = round(Masculino / Total_Matriculas * 100, 1)
  )

# --- 8.3 Curso com maior predominância feminina/masculina por ano ---
genero_por_curso_ano <- dados_consolidados %>%
  group_by(ANO, SG_IES, NO_CURSO) %>%
  summarise(
    Total    = sum(QT_MAT,      na.rm = TRUE),
    Feminino = sum(QT_MAT_FEM,  na.rm = TRUE),
    Masculino= sum(QT_MAT_MASC, na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  filter(Total > 0) %>%
  mutate(
    Pct_Fem  = round(Feminino  / Total * 100, 1),
    Pct_Masc = round(Masculino / Total * 100, 1),
    Perfil   = case_when(
      Pct_Fem  >= 70 ~ "Maioria Feminina (≥70%)",
      Pct_Masc >= 70 ~ "Maioria Masculina (≥70%)",
      TRUE           ~ "Equilibrado"
    )
  ) %>%
  arrange(ANO, desc(Pct_Fem))

# --- 8.4 Variação de gênero entre primeiro e último ano ---
genero_variacao <- genero_geral_ano %>%
  filter(ANO %in% c(primeiro_ano, ultimo_ano)) %>%
  select(ANO, Feminino, Masculino, Total_Matriculas) %>%
  pivot_longer(cols = -ANO, names_to = "Genero", values_to = "Valor") %>%
  pivot_wider(names_from = ANO, values_from = Valor) %>%
  mutate(
    Variacao_Abs = .data[[as.character(ultimo_ano)]] - .data[[as.character(primeiro_ano)]],
    Variacao_Pct = round(
      (.data[[as.character(ultimo_ano)]] - .data[[as.character(primeiro_ano)]]) /
        .data[[as.character(primeiro_ano)]] * 100, 1
    )
  )


# =============================================================================
# --- 9. ANÁLISE POR ÁREA DO CURSO (CORRIGIDA - CINE BRASIL) ---
# =============================================================================

message(">>> Seção 9: Análise por Área do Curso...")

# --- 9.1 Função de Classificação baseada no Manual CINE Brasil (Atualizada) ---
classificar_area <- function(curso_limpo) {
  case_when(
    # 09 - SAÚDE E BEM-ESTAR
    str_detect(curso_limpo, "MEDICINA|ENFERMAGEM|ODONTOLOGIA|FARMACIA|NUTRICAO|FISIOTERAPIA|BIOMEDICINA|FONOAUDIOLOGIA|TERAPIA OCUPACIONAL|SAUDE|SERVICO SOCIAL") & 
      !str_detect(curso_limpo, "VETERINARIA") ~ "Saúde e Bem-estar",
    
    # 04 - NEGÓCIOS, ADMINISTRAÇÃO E DIREITO (Correção: Incluindo Economia e Processos Gerenciais)
    str_detect(curso_limpo, "DIREITO") ~ "Direito",
    str_detect(curso_limpo, "ADMINISTRACAO|CONTABEIS|ECONOMICAS|ECONOMICAS|NEGOCIOS|MARKETING|LOGISTICA|FINANCEIRA|RECURSOS HUMANOS|COMERCIO|GESTAO PUBLICA|PROCESSOS GERENCIAIS") ~ "Administração e Negócios",
    
    # 03 - CIÊNCIAS SOCIAIS, COMUNICAÇÃO E INFORMAÇÃO (Correção: Incluindo Rel. Internacionais)
    str_detect(curso_limpo, "PSICOLOGIA") ~ "Psicologia",
    str_detect(curso_limpo, "COMUNICACAO|JORNALISMO|PUBLICIDADE|PROPAGANDA|MIDIA|PRODUCAO CULTURAL|SOCIOLOGIA|ANTROPOLOGIA|CIENCIAS SOCIAIS|POLITICA|RELACOES INTERNACIONAIS|BIBLIOTECONOMIA|ARQUIVOLOGIA") ~ "Ciências Sociais e Comunicação",
    
    # 07 - ENGENHARIA, PRODUÇÃO E CONSTRUÇÃO (Correção: Incluindo Desenho Industrial/Design)
    str_detect(curso_limpo, "ENGENHARIA|PRODUCAO|QUIMICA INDUSTRIAL|MANUTENCAO|PETROLEO E GAS|AUTOMACAO|DESENHO INDUSTRIAL") ~ "Engenharias e Produção",
    
    # 073 - ARQUITETURA E URBANISMO
    str_detect(curso_limpo, "ARQUITETURA|URBANISMO|PAISAGISMO") ~ "Arquitetura e Urbanismo",
    
    # 06 - COMPUTAÇÃO E TECNOLOGIAS DA INFORMAÇÃO (TIC)
    str_detect(curso_limpo, "COMPUTACAO|SISTEMAS DE INFORMACAO|INFORMATICA|REDES DE|ANALISE E DESENVOLVIMENTO|SOFTWARE") ~ "Computação e TIC",
    
    # 05 - CIÊNCIAS NATURAIS, MATEMÁTICA E ESTATÍSTICA (Correção: Incluindo Gestão Ambiental)
    str_detect(curso_limpo, "BIOLOGICA|BIOLOGIA|CIENCIA AMBIENTAL|GESTAO AMBIENTAL|GEOCIENCIAS|GEOFISICA|GEOGRAFIA \\(BACH|MATEMATICA|ESTATISTICA|FISICA|QUIMICA|ATUARIAIS") ~ "Ciências Naturais e Exatas",
    
    # 01 e 02 - EDUCAÇÃO E HUMANIDADES
    str_detect(curso_limpo, "PEDAGOGIA|LICENCIATURA|LETRAS|HISTORIA|FILOSOFIA|GEOGRAFIA|EDUCACAO FISICA") ~ "Educação e Humanidades",
    
    # 021 - ARTES E DESIGN
    str_detect(curso_limpo, "ARTES|MUSICA|DANCA|TEATRO|CINEMA|AUDIOVISUAL|DESIGN|MODA|INTERIORES|FOTOGRAFIA") ~ "Artes, Design e Cinema",
    
    # 08 - AGRICULTURA E VETERINÁRIA
    str_detect(curso_limpo, "VETERINARIA|AGRONOMIA|AGRICOLA") ~ "Veterinária e Agrárias",
    
    # 10 - SERVIÇOS
    str_detect(curso_limpo, "TURISMO|HOTELARIA|GASTRONOMIA|ESTETICA|COSMETICA|SEGURANCA|RADIOLOGIA") ~ "Turismo e Serviços",
    
    TRUE ~ "Outras Áreas"
  )
}

# --- 9.2 Aplicar classificação atualizada ---
dados_com_area <- dados_consolidados %>%
  mutate(
    # Normalização para garantir que a comparação funcione (remove acentos e maiúsculas)
    CURSO_LIMPO_AUX = stri_trans_general(toupper(NO_CURSO), "Latin-ASCII"),
    AREA            = classificar_area(CURSO_LIMPO_AUX)
  ) %>%
  select(-CURSO_LIMPO_AUX)

# --- 9.3 Total de matrículas por área e ano ---
area_por_ano <- dados_com_area %>%
  group_by(ANO, AREA) %>%
  summarise(
    Total_Matriculas  = sum(QT_MAT,          na.rm = TRUE),
    Feminino          = sum(QT_MAT_FEM,      na.rm = TRUE),
    Masculino         = sum(QT_MAT_MASC,     na.rm = TRUE),
    Branca            = sum(QT_MAT_BRANCA,   na.rm = TRUE),
    Preta             = sum(QT_MAT_PRETA,    na.rm = TRUE),
    Parda             = sum(QT_MAT_PARDA,    na.rm = TRUE),
    Amarela           = sum(QT_MAT_AMARELA,  na.rm = TRUE),
    Indigena          = sum(QT_MAT_INDIGENA, na.rm = TRUE),
    N_Cursos          = n_distinct(NO_CURSO),
    .groups = "drop"
  ) %>%
  mutate(
    Pct_Feminino  = round(Feminino  / Total_Matriculas * 100, 1),
    Pct_Masculino = round(Masculino / Total_Matriculas * 100, 1),
    Pct_Branca    = round(Branca    / Total_Matriculas * 100, 1),
    Pct_Preta     = round(Preta     / Total_Matriculas * 100, 1),
    Pct_Parda     = round(Parda     / Total_Matriculas * 100, 1)
  ) %>%
  arrange(ANO, desc(Total_Matriculas))

# --- 9.4 Cursos dentro de cada área por ano (detalhe) ---
area_cursos_detalhe <- dados_com_area %>%
  group_by(ANO, AREA, SG_IES, NO_CURSO) %>%
  summarise(
    Total_Matriculas = sum(QT_MAT,      na.rm = TRUE),
    Feminino         = sum(QT_MAT_FEM,  na.rm = TRUE),
    Masculino        = sum(QT_MAT_MASC, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Pct_Fem  = round(Feminino  / Total_Matriculas * 100, 1),
    Pct_Masc = round(Masculino / Total_Matriculas * 100, 1)
  ) %>%
  arrange(ANO, AREA, desc(Total_Matriculas))

# --- 9.5 Variação por área entre primeiro e último ano ---
# Reajusta os anos dinamicamente com base nos dados
anos_disponiveis <- sort(unique(dados_com_area$ANO))
primeiro_ano_ref <- min(anos_disponiveis)
ultimo_ano_ref   <- max(anos_disponiveis)

area_variacao <- area_por_ano %>%
  filter(ANO %in% c(primeiro_ano_ref, ultimo_ano_ref)) %>%
  select(ANO, AREA, Total_Matriculas) %>%
  pivot_wider(names_from = ANO, values_from = Total_Matriculas, values_fill = 0) %>%
  mutate(
    Variacao_Abs = .data[[as.character(ultimo_ano_ref)]] - .data[[as.character(primeiro_ano_ref)]],
    Variacao_Pct = round(Variacao_Abs / .data[[as.character(primeiro_ano_ref)]] * 100, 1)
  ) %>%
  arrange(desc(Variacao_Abs))

# =============================================================================
# --- 10. EXPORTAR EXCEL FINAL COM TODAS AS ABAS ---
# =============================================================================

message("\n>>> Exportando Excel final com todas as análises...")

write_xlsx(
  list(
    # ---- Seção existente ----
    "Presença por Ano"            = campus_presenca,
    "Dados Consolidados"          = dados_consolidados,
    
    # ---- Seção 7: Raça/Cor ----
    "Raça - Por IES e Ano"        = raca_por_ies_ano,
    "Raça - Totais Anuais"        = raca_geral_ano,
    "Raça - Variação Período"     = raca_variacao,
    
    # ---- Seção 8: Gênero ----
    "Gênero - Por IES e Ano"      = genero_por_ies_ano,
    "Gênero - Totais Anuais"      = genero_geral_ano,
    "Gênero - Por Curso"          = genero_por_curso_ano,
    "Gênero - Variação Período"   = genero_variacao,
    
    # ---- Seção 9: Área do Curso ----
    "Área - Totais por Ano"       = area_por_ano,
    "Área - Detalhe por Curso"    = area_cursos_detalhe,
    "Área - Variação Período"     = area_variacao
  ),
  "Censo_Niteroi_Analise_Completa_2018_2022.xlsx"
)

message("✔ Arquivo salvo: Censo_Niteroi_Analise_Completa_2018_2022.xlsx")

# --- Verificação rápida no console: cursos sem área mapeada ---
sem_area <- dados_com_area %>%
  filter(AREA == "Outras Áreas") %>%
  distinct(NO_CURSO) %>%
  arrange(NO_CURSO)

if (nrow(sem_area) > 0) {
  message("\n⚠ Cursos classificados como 'Outras Áreas' (verifique se precisam de mapeamento):")
  print(sem_area)
} else {
  message("\n✔ Todos os cursos foram classificados em uma área.")
}

message("\n=== ANÁLISE COMPLETA CONCLUÍDA ===")