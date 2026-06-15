# =============================================================================
# CENSO DA EDUCAÇÃO SUPERIOR - NITERÓI
# ANÁLISE MULTI-ANOS: 2018, 2019, 2020, 2022
# =============================================================================
# Replicação do script 2024 para os anos anteriores.
# Ao final, compara quais campus/IES apareceram ou desapareceram entre os anos.
# =============================================================================

# --- 1. BIBLIOTECAS ---
library(tidyverse)
library(writexl)
library(stringi)

# =============================================================================
# --- 2. CONFIGURAÇÃO DE CAMINHOS ---
# Ajuste a pasta base se necessário. Os subdiretórios seguem o padrão do MEC.
# =============================================================================

anos <- c(2018, 2019, 2020, 2022)

caminhos <- list(
  "2018" = list(
    cursos = "C:/Users/anton/Desktop/Censo Superior Pesquisas/2018/Microdados do Censo da Educação Superior 2018/dados/MICRODADOS_CADASTRO_CURSOS_2018.CSV",
    ies    = "C:/Users/anton/Desktop/Censo Superior Pesquisas/2018/Microdados do Censo da Educação Superior 2018/dados/MICRODADOS_CADASTRO_IES_2018.CSV"
  ),
  "2019" = list(
    cursos = "C:/Users/anton/Desktop/Censo Superior Pesquisas/2019/Microdados do Censo da Educação Superior 2019/dados/MICRODADOS_CADASTRO_CURSOS_2019.CSV",
    ies    = "C:/Users/anton/Desktop/Censo Superior Pesquisas/2019/Microdados do Censo da Educação Superior 2019/dados/MICRODADOS_CADASTRO_IES_2019.CSV"
  ),
  "2020" = list(
    cursos = "C:/Users/anton/Desktop/Censo Superior Pesquisas/2020/Microdados do Censo da Educação Superior 2020/dados/MICRODADOS_CADASTRO_CURSOS_2020.CSV",
    ies    = "C:/Users/anton/Desktop/Censo Superior Pesquisas/2020/Microdados do Censo da Educação Superior 2020/dados/MICRODADOS_CADASTRO_IES_2020.CSV"
  ),
  "2022" = list(
    cursos = "C:/Users/anton/Desktop/Censo Superior Pesquisas/2022/microdados_educação_superior_2022/dados/MICRODADOS_CADASTRO_CURSOS_2022.CSV",
    ies    = "C:/Users/anton/Desktop/Censo Superior Pesquisas/2022/microdados_educação_superior_2022/dados/MICRODADOS_ED_SUP_IES_2022.CSV"
  )
)

# =============================================================================
# --- 3. FUNÇÃO PRINCIPAL DE PROCESSAMENTO ---
# Mesma lógica do script 2024, parametrizada por ano.
# =============================================================================

processar_ano <- function(caminho_cursos, caminho_ies, ano) {
  
  message(paste0("\n>>> Processando ano: ", ano, " ..."))
  
  # --- 3.1 Carregar IES (apenas sigla) ---
  ies_nomes <- read_delim(
    caminho_ies,
    delim = ";",
    locale = locale(encoding = "latin1"),
    show_col_types = FALSE
  ) %>%
    select(CO_IES, SG_IES)
  
  # --- 3.2 Carregar cursos, filtrar Niterói + presencial ---
  # NOTA: Em alguns anos o campo pode ser NO_MUNICIPIO ou NO_MUNICIPIO_CURSO.
  # O trecho abaixo tenta ambos automaticamente.
  df_raw <- read_delim(
    caminho_cursos,
    delim = ";",
    locale = locale(encoding = "latin1"),
    show_col_types = FALSE
  )
  
  # Detecta nome da coluna de município
  col_municipio <- intersect(
    c("NO_MUNICIPIO", "NO_MUNICIPIO_CURSO"),
    colnames(df_raw)
  )[1]
  
  if (is.na(col_municipio)) {
    stop(paste("Coluna de município não encontrada no arquivo de", ano))
  }
  
  df_niteroi <- df_raw %>%
    filter(
      toupper(.data[[col_municipio]]) == "NITERÓI",
      TP_MODALIDADE_ENSINO == 1          # 1 = Presencial
    ) %>%
    left_join(ies_nomes, by = "CO_IES") %>%
    select(
      SG_IES, NO_CURSO, QT_MAT,
      QT_MAT_FEM, QT_MAT_MASC,
      QT_MAT_BRANCA, QT_MAT_PRETA, QT_MAT_PARDA, QT_MAT_AMARELA, QT_MAT_INDIGENA,
      QT_MAT_0_17, QT_MAT_18_24, QT_MAT_25_29, QT_MAT_30_34,
      QT_MAT_35_39, QT_MAT_40_49, QT_MAT_50_59, QT_MAT_60_MAIS
    )
  
  # --- 3.3 Classificação de Campus, Endereço e Coordenadas ---
  dados_finalizados <- df_niteroi %>%
    mutate(
      ANO = ano,
      CURSO_LIMPO = stri_trans_general(toupper(NO_CURSO), "Latin-ASCII"),
      
      # ---- CAMPUS ----
      CAMPUS = case_when(
        SG_IES == "UNESA" & str_detect(CURSO_LIMPO, "ADMINISTRACAO|CONTABEIS|RECURSOS HUMANOS|PEDAGOGIA|ARQUITETURA|INTERIORES|TURISMO") ~ "Estácio Unidade II (Conceição)",
        SG_IES == "UNESA" ~ "Estácio Unidade I (Henrique Kopke)",
        
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "VETERINARIA") ~ "UFF Veterinária (Icaraí)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "DIREITO") ~ "UFF Direito (Ingá)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ENFERMAGEM") ~ "UFF Enfermagem (Centro)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ESTUDOS DE MIDIA|ARQUIVOLOGIA|PRODUCAO CULTURAL|ARTES|CINEMA|COMUNICACAO|PUBLICIDADE|JORNALISMO") ~ "UFF IACS (S. Domingos)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ENGENHARIA|ARQUITETURA|COMPUTACAO|FISICA|GEOCIENCIAS|MATEMATICA|ESTATISTICA|AMBIENTAL|QUIMICA|DESENHO INDUSTRIAL|GEOFISICA") ~ "UFF Praia Vermelha (S. Domingos)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ECONOMICA|ECONOMIA|SOCIOLOGIA|HISTORIA|FILOSOFIA|ANTROPOLOGIA|CIENCIAS SOCIAIS|PEDAGOGIA|SERVICO SOCIAL|TURISMO|EDUCACAO FISICA|HOTELARIA|LETRAS|PSICOLOGIA|SEGURANCA PUBLICA|GEOGRAFIA") ~ "UFF Gragoatá (S. Domingos)",
        SG_IES == "UFF" & str_detect(CURSO_LIMPO, "MEDICINA|BIOLOGICA|ATUARIAIS|ADMINISTRACAO|SISTEMAS DE INFORMACAO|CONTABEIS|PROCESSOS GERENCIAIS|RELACOES INTERNACIONAIS|NUTRICAO|ODONTOLOGIA|FARMACIA") ~ "UFF Valonguinho (Centro)",
        
        TRUE ~ paste0(SG_IES, " - Campus Único")
      ),
      
      # ---- ENDEREÇO ----
      ENDERECO = case_when(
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
        CAMPUS == "UFF Veterinária (Icaraí)"          ~ -22.905667,
        CAMPUS == "UFF Valonguinho (Centro)"           ~ -22.896664,
        CAMPUS == "UFF Gragoatá (S. Domingos)"        ~ -22.898592,
        CAMPUS == "UFF Praia Vermelha (S. Domingos)"  ~ -22.904836,
        CAMPUS == "UFF Direito (Ingá)"                ~ -22.903536,
        CAMPUS == "UFF IACS (S. Domingos)"            ~ -22.901219,
        CAMPUS == "UFF Enfermagem (Centro)"           ~ -22.895081,
        SG_IES == "FAMATH"        ~ -22.898531,
        SG_IES == "ISAFAC"        ~ -22.882114,
        SG_IES == "UCAM"          ~ -22.893692,
        SG_IES == "UNIAN-RJ"      ~ -22.886869,
        SG_IES == "UNILASALLE/RJ" ~ -22.897150,
        SG_IES == "UNIVERSO"      ~ -22.889222,
        CAMPUS == "Estácio Unidade I (Henrique Kopke)" ~ -22.895411,
        CAMPUS == "Estácio Unidade II (Conceição)"     ~ -22.894094,
        TRUE ~ -22.8950
      ),
      lng = case_when(
        CAMPUS == "UFF Veterinária (Icaraí)"          ~ -43.098319,
        CAMPUS == "UFF Valonguinho (Centro)"           ~ -43.125569,
        CAMPUS == "UFF Gragoatá (S. Domingos)"        ~ -43.131744,
        CAMPUS == "UFF Praia Vermelha (S. Domingos)"  ~ -43.131725,
        CAMPUS == "UFF Direito (Ingá)"                ~ -43.125894,
        CAMPUS == "UFF IACS (S. Domingos)"            ~ -43.127836,
        CAMPUS == "UFF Enfermagem (Centro)"           ~ -43.116886,
        SG_IES == "FAMATH"        ~ -43.130328,
        SG_IES == "ISAFAC"        ~ -43.108928,
        SG_IES == "UCAM"          ~ -43.123475,
        SG_IES == "UNIAN-RJ"      ~ -43.124642,
        SG_IES == "UNILASALLE/RJ" ~ -43.106800,
        SG_IES == "UNIVERSO"      ~ -43.118778,
        CAMPUS == "Estácio Unidade I (Henrique Kopke)" ~ -43.120153,
        CAMPUS == "Estácio Unidade II (Conceição)"     ~ -43.120028,
        TRUE ~ -43.1200
      )
    ) %>%
    select(-CURSO_LIMPO)  # Remove coluna auxiliar antes de exportar
  
  return(dados_finalizados)
}


# =============================================================================
# --- 4. EXECUTAR PARA CADA ANO E SALVAR EXCEL INDIVIDUAL ---
# =============================================================================

resultados <- list()

for (ano in anos) {
  ano_str <- as.character(ano)
  
  df_ano <- processar_ano(
    caminho_cursos = caminhos[[ano_str]]$cursos,
    caminho_ies    = caminhos[[ano_str]]$ies,
    ano            = ano
  )
  
  resultados[[ano_str]] <- df_ano
  
  # Salva Excel individual (sem lat/lng, igual ao padrão 2024)
  nome_arquivo <- paste0("Censo_Niteroi_", ano, "_Limpo.xlsx")
  write_xlsx(df_ano %>% select(-lat, -lng), nome_arquivo)
  message(paste0("    ✔ Arquivo salvo: ", nome_arquivo))
}


# =============================================================================
# --- 5. ANÁLISE COMPARATIVA: CAMPUS QUE ABRIRAM OU FECHARAM ---
# Compara as IES/campus presentes em cada par de anos consecutivos.
# =============================================================================

message("\n>>> Gerando análise comparativa de campus entre anos...")

# Extrai a lista de campus únicos por ano
campus_por_ano <- map(resultados, function(df) {
  df %>%
    distinct(SG_IES, CAMPUS) %>%
    arrange(SG_IES, CAMPUS)
})

# Combina todos em uma tabela longa
campus_todos <- bind_rows(
  imap(campus_por_ano, function(df, ano) df %>% mutate(ANO = as.integer(ano)))
)

# Tabela pivot: uma linha por campus, colunas = anos (TRUE/FALSE)
campus_presenca <- campus_todos %>%
  mutate(PRESENTE = TRUE) %>%
  pivot_wider(
    id_cols     = c(SG_IES, CAMPUS),
    names_from  = ANO,
    values_from = PRESENTE,
    values_fill = FALSE
  ) %>%
  arrange(SG_IES, CAMPUS)

# Adiciona colunas de status de mudança
anos_cols <- as.character(sort(anos))

campus_presenca <- campus_presenca %>%
  mutate(
    N_ANOS_PRESENTE = rowSums(across(all_of(anos_cols))),
    STATUS = case_when(
      N_ANOS_PRESENTE == length(anos) ~ "Presente em todos os anos",
      .data[[anos_cols[1]]] == FALSE & .data[[anos_cols[length(anos_cols)]]] == TRUE ~ "⚠ Abriu durante o período",
      .data[[anos_cols[1]]] == TRUE  & .data[[anos_cols[length(anos_cols)]]] == FALSE ~ "⚠ Fechou durante o período",
      TRUE ~ "⚠ Presença intermitente"
    )
  )

# Exibe no console
message("\n========= RELATÓRIO DE CAMPUS - VARIAÇÃO ENTRE ANOS =========")
print(campus_presenca)

# Resumo das mudanças
mudancas <- campus_presenca %>% filter(STATUS != "Presente em todos os anos")

if (nrow(mudancas) == 0) {
  message("\n✔ Nenhuma alteração detectada: todos os campus/IES estão presentes em todos os anos analisados.")
} else {
  message("\n⚠ Alterações detectadas:")
  print(mudancas %>% select(SG_IES, CAMPUS, STATUS, everything()))
}


# =============================================================================
# --- 6. EXPORTAR RELATÓRIO COMPARATIVO EM EXCEL ---
# Um único arquivo com duas abas:
#   Aba 1: Presença de campus por ano
#   Aba 2: Dados consolidados de todos os anos
# =============================================================================

dados_consolidados <- bind_rows(resultados) %>%
  select(ANO, everything(), -lat, -lng)

write_xlsx(
  list(
    "Presença por Ano"    = campus_presenca,
    "Dados Consolidados"  = dados_consolidados
  ),
  "Censo_Niteroi_Comparativo_2018_2022.xlsx"
)

message("\n✔ Arquivo comparativo salvo: Censo_Niteroi_Comparativo_2018_2022.xlsx")
message("\n=== PROCESSAMENTO CONCLUÍDO ===")