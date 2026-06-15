# =============================================================================
# WORKBOOK: PERFIL DAS MULHERES NO ENSINO SUPERIOR (NITERÓI) — 2018–2024
# Gera Excel formatado com tabelas no formato wide/pivotado
# Pacotes necessários: openxlsx, tidyverse, readxl, stringi
# =============================================================================

library(openxlsx)
library(readxl)
library(tidyverse)
library(stringi)

# =============================================================================
# 1. CARGA E PRÉ-PROCESSAMENTO
# =============================================================================

caminho_arquivo <- "~/Scripts-R/Concluidos/Abril/Censo Superior - Ensino NKT/SUPER CENSO 15-24/Scripts & Excel/Censo_Niteroi_Analise_Completa_2015-2024.xlsx"

dados_brutos <- read_excel(caminho_arquivo, sheet = "Dados Consolidados")

classificar_area <- function(curso_bruto) {
  curso_limpo <- stri_trans_general(toupper(curso_bruto), "Latin-ASCII")
  case_when(
    str_detect(curso_limpo, "MEDICINA|ENFERMAGEM|ODONTOLOGIA|FARMACIA|NUTRICAO|FISIOTERAPIA|BIOMEDICINA|FONOAUDIOLOGIA|TERAPIA OCUPACIONAL|SAUDE|SERVICO SOCIAL") & !str_detect(curso_limpo, "VETERINARIA") ~ "Saúde e Bem-estar",
    str_detect(curso_limpo, "DIREITO") ~ "Direito",
    str_detect(curso_limpo, "ADMINISTRACAO|CONTABEIS|ECONOMICAS|NEGOCIOS|MARKETING|LOGISTICA|FINANCEIRA|RECURSOS HUMANOS|COMERCIO|GESTAO PUBLICA|PROCESSOS GERENCIAIS") ~ "Administração e Negócios",
    str_detect(curso_limpo, "PSICOLOGIA") ~ "Psicologia",
    str_detect(curso_limpo, "COMUNICACAO|JORNALISMO|PUBLICIDADE|PROPAGANDA|MIDIA|PRODUCAO CULTURAL|SOCIOLOGIA|ANTROPOLOGIA|CIENCIAS SOCIAIS|POLITICA|RELACOES INTERNACIONAIS|BIBLIOTECONOMIA|ARQUIVOLOGIA|DOCUMENTACAO") ~ "Ciências Sociais e Comunicação",
    str_detect(curso_limpo, "ENGENHARIA|PRODUCAO|QUIMICA INDUSTRIAL|MANUTENCAO|PETROLEO E GAS|AUTOMACAO|DESENHO INDUSTRIAL") ~ "Engenharias e Produção",
    str_detect(curso_limpo, "ARQUITETURA|URBANISMO|PAISAGISMO") ~ "Arquitetura e Urbanismo",
    str_detect(curso_limpo, "COMPUTACAO|SISTEMAS DE INFORMACAO|INFORMATICA|REDES DE|ANALISE E DESENVOLVIMENTO|SOFTWARE") ~ "Computação e TIC",
    str_detect(curso_limpo, "BIOLOGICA|BIOLOGIA|CIENCIA AMBIENTAL|GESTAO AMBIENTAL|GEOCIENCIAS|GEOFISICA|GEOGRAFIA \\(BACH|MATEMATICA|ESTATISTICA|FISICA|QUIMICA|ATUARIAIS") ~ "Ciências Naturais e Exatas",
    str_detect(curso_limpo, "PEDAGOGIA|LICENCIATURA|LETRAS|HISTORIA|FILOSOFIA|GEOGRAFIA|EDUCACAO FISICA") ~ "Educação e Humanidades",
    str_detect(curso_limpo, "ARTES|MUSICA|DANCA|TEATRO|CINEMA|AUDIOVISUAL|DESIGN|MODA|INTERIORES|FOTOGRAFIA") ~ "Artes, Design e Cinema",
    str_detect(curso_limpo, "VETERINARIA|AGRONOMIA|AGRICOLA") ~ "Veterinária e Agrárias",
    str_detect(curso_limpo, "TURISMO|HOTELARIA|GASTRONOMIA|ESTETICA|COSMETICA|SEGURANCA|RADIOLOGIA") ~ "Turismo e Serviços",
    TRUE ~ "Outras Áreas"
  )
}

df_analise <- dados_brutos %>%
  filter(ANO %in% c(2018, 2020, 2022, 2024)) %>%
  mutate(
    SETOR            = if_else(SG_IES %in% c("UFF", "IFRJ"), "Pública", "Privada"),
    AREA_CONHECIMENTO = classificar_area(NO_CURSO),
    FEM_40_MAIS      = QT_MAT_40_49 + QT_MAT_50_59 + QT_MAT_60_MAIS
  )

ANOS <- c(2018, 2020, 2022, 2024)

# =============================================================================
# 2. GERAÇÃO DAS TABELAS (formato wide/pivotado)
# =============================================================================

# ── TABELA 1: Masc vs Fem por Setor ──────────────────────────────────────────
t1_long <- df_analise %>%
  group_by(ANO, SETOR) %>%
  summarise(
    Masc  = sum(QT_MAT_MASC, na.rm = TRUE),
    Fem   = sum(QT_MAT_FEM,  na.rm = TRUE),
    Total = Masc + Fem,
    .groups = "drop"
  ) %>%
  mutate(
    Pct_Masc = round(Masc / Total * 100, 1),
    Pct_Fem  = round(Fem  / Total * 100, 1)
  )

gerar_wide_t1 <- function(df) {
  setores <- unique(df$SETOR)
  header1 <- c("Setor", unlist(lapply(ANOS, function(a) rep(as.character(a), 5))))
  header2 <- c("",      rep(c("Masculino Total", "Masculino %", "Feminino Total", "Feminino %", "Total"), length(ANOS)))
  corpo <- lapply(setores, function(s) {
    row_vals <- c(s)
    for (a in ANOS) {
      sub <- df %>% filter(ANO == a, SETOR == s)
      row_vals <- c(row_vals,
                    ifelse(nrow(sub) > 0, sub$Masc,     NA),
                    ifelse(nrow(sub) > 0, sub$Pct_Masc, NA),
                    ifelse(nrow(sub) > 0, sub$Fem,      NA),
                    ifelse(nrow(sub) > 0, sub$Pct_Fem,  NA),
                    ifelse(nrow(sub) > 0, sub$Total,    NA))
    }
    row_vals
  })
  df_out <- as.data.frame(do.call(rbind, corpo), stringsAsFactors = FALSE)
  names(df_out) <- header2
  list(header1 = header1, header2 = header2, corpo = df_out)
}
t1_wide <- gerar_wide_t1(t1_long)

# ── TABELA 2: Perfil Racial Feminino por Setor ───────────────────────────────
t2_long <- df_analise %>%
  group_by(ANO, SETOR) %>%
  summarise(
    Total_G   = sum(QT_MAT, na.rm = TRUE),
    Total_Neg = sum(QT_MAT_PRETA + QT_MAT_PARDA, na.rm = TRUE),
    Total_F   = sum(QT_MAT_FEM, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Mulheres_Negras_Est = round(Total_F * (Total_Neg / Total_G), 0),
    Pct_Negras          = round(Mulheres_Negras_Est / Total_F * 100, 1)
  )

gerar_wide_t2 <- function(df) {
  setores <- unique(df$SETOR)
  header1 <- c("Setor", unlist(lapply(ANOS, function(a) rep(as.character(a), 3))))
  header2 <- c("",      rep(c("Mulheres Negras (Est.)", "Total Mulheres", "% Negras"), length(ANOS)))
  corpo <- lapply(setores, function(s) {
    row_vals <- c(s)
    for (a in ANOS) {
      sub <- df %>% filter(ANO == a, SETOR == s)
      row_vals <- c(row_vals,
                    ifelse(nrow(sub) > 0, sub$Mulheres_Negras_Est, NA),
                    ifelse(nrow(sub) > 0, sub$Total_F,             NA),
                    ifelse(nrow(sub) > 0, sub$Pct_Negras,          NA))
    }
    row_vals
  })
  df_out <- as.data.frame(do.call(rbind, corpo), stringsAsFactors = FALSE)
  names(df_out) <- header2
  list(header1 = header1, header2 = header2, corpo = df_out)
}
t2_wide <- gerar_wide_t2(t2_long)

# ── TABELA 3: Perfil Etário das Mulheres por Setor ───────────────────────────
t3_long <- df_analise %>%
  group_by(ANO, SETOR) %>%
  summarise(
    Fem_18_24   = sum(QT_MAT_18_24, na.rm = TRUE),
    Fem_25_29   = sum(QT_MAT_25_29, na.rm = TRUE),
    Fem_30_mais = sum(QT_MAT_30_34 + QT_MAT_35_39 + QT_MAT_40_49 +
                        QT_MAT_50_59 + QT_MAT_60_MAIS, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # O total aqui é a soma exata das colunas exibidas
    Total_Exibido = Fem_18_24 + Fem_25_29 + Fem_30_mais,
    # Cálculo seguro da porcentagem (evita divisão por zero)
    Pct_18_24 = if_else(Total_Exibido > 0, round((Fem_18_24 / Total_Exibido) * 100, 1), 0)
  )

gerar_wide_t3 <- function(df) {
  setores <- unique(df$SETOR)
  header1 <- c("Setor", unlist(lapply(ANOS, function(a) rep(as.character(a), 5))))
  header2 <- c("",      rep(c("18-24", "25-29", "30+", "Total Mulheres", "% 18-24"), length(ANOS)))
  
  corpo <- lapply(setores, function(s) {
    row_vals <- c(s)
    for (a in ANOS) {
      sub <- df %>% filter(ANO == a, SETOR == s)
      if (nrow(sub) > 0) {
        row_vals <- c(row_vals, sub$Fem_18_24, sub$Fem_25_29, sub$Fem_30_mais, sub$Total_Exibido, sub$Pct_18_24)
      } else {
        row_vals <- c(row_vals, NA, NA, NA, NA, NA)
      }
    }
    row_vals
  })
  df_out <- as.data.frame(do.call(rbind, corpo), stringsAsFactors = FALSE)
  names(df_out) <- header2
  list(header1 = header1, header2 = header2, corpo = df_out)
}

t3_wide <- gerar_wide_t3(t3_long)

# ── TABELA 4: Taxa de Diplomação de Mulheres Negras ──────────────────────────
t4_long <- df_analise %>%
  group_by(ANO, SETOR) %>%
  summarise(
    Total_G   = sum(QT_MAT, na.rm = TRUE),
    Total_Neg = sum(QT_MAT_PRETA + QT_MAT_PARDA, na.rm = TRUE),
    Ing_F     = sum(QT_ING_FEM, na.rm = TRUE),
    Conc_F    = sum(QT_CONC_FEM, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Prop_Negros      = Total_Neg / Total_G,
    Ing_F_Negra_Est  = round(Ing_F  * Prop_Negros, 0),
    Conc_F_Negra_Est = round(Conc_F * Prop_Negros, 0),
    Taxa_Sucesso     = round(Conc_F_Negra_Est / Ing_F_Negra_Est * 100, 1)
  )

gerar_wide_t4 <- function(df) {
  setores <- unique(df$SETOR)
  header1 <- c("Setor", unlist(lapply(ANOS, function(a) rep(as.character(a), 3))))
  header2 <- c("",      rep(c("Ingressantes (Est.)", "Concluintes (Est.)", "Taxa Sucesso %"), length(ANOS)))
  corpo <- lapply(setores, function(s) {
    row_vals <- c(s)
    for (a in ANOS) {
      sub <- df %>% filter(ANO == a, SETOR == s)
      row_vals <- c(row_vals,
                    ifelse(nrow(sub) > 0, sub$Ing_F_Negra_Est,  NA),
                    ifelse(nrow(sub) > 0, sub$Conc_F_Negra_Est, NA),
                    ifelse(nrow(sub) > 0, sub$Taxa_Sucesso,      NA))
    }
    row_vals
  })
  df_out <- as.data.frame(do.call(rbind, corpo), stringsAsFactors = FALSE)
  names(df_out) <- header2
  list(header1 = header1, header2 = header2, corpo = df_out)
}
t4_wide <- gerar_wide_t4(t4_long)

# ── TABELA 5: Raça por Área (2018 vs 2024) ───────────────────────────────────
t5_long <- df_analise %>%
  filter(ANO %in% c(2018, 2024)) %>%
  group_by(ANO, AREA_CONHECIMENTO) %>%
  summarise(
    Total_G   = sum(QT_MAT, na.rm = TRUE),
    Total_Neg = sum(QT_MAT_PRETA + QT_MAT_PARDA, na.rm = TRUE),
    Total_F   = sum(QT_MAT_FEM, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Mulheres_Negras_Est    = round(Total_F * (Total_Neg / Total_G), 0),
    Participacao_Negra_Pct = round(Mulheres_Negras_Est / Total_F * 100, 1)
  ) %>%
  filter(Total_F > 0)

gerar_wide_t5 <- function(df) {
  areas <- sort(unique(df$AREA_CONHECIMENTO))
  header1 <- c("Area do Conhecimento",
               "2018", "2018", "2018",
               "2024", "2024", "2024",
               "Variacao")
  header2 <- c("",
               "Total Mulheres", "Negras (Est.)", "% Negras",
               "Total Mulheres", "Negras (Est.)", "% Negras",
               "Delta pp (2018-2024)")
  corpo <- lapply(areas, function(ar) {
    sub18 <- df %>% filter(ANO == 2018, AREA_CONHECIMENTO == ar)
    sub24 <- df %>% filter(ANO == 2024, AREA_CONHECIMENTO == ar)
    pct18 <- ifelse(nrow(sub18) > 0, sub18$Participacao_Negra_Pct, NA)
    pct24 <- ifelse(nrow(sub24) > 0, sub24$Participacao_Negra_Pct, NA)
    delta <- if (!is.na(pct18) && !is.na(pct24)) round(pct24 - pct18, 1) else NA
    c(ar,
      ifelse(nrow(sub18) > 0, sub18$Total_F,             NA),
      ifelse(nrow(sub18) > 0, sub18$Mulheres_Negras_Est, NA),
      pct18,
      ifelse(nrow(sub24) > 0, sub24$Total_F,             NA),
      ifelse(nrow(sub24) > 0, sub24$Mulheres_Negras_Est, NA),
      pct24,
      delta)
  })
  df_out <- as.data.frame(do.call(rbind, corpo), stringsAsFactors = FALSE)
  names(df_out) <- header2
  list(header1 = header1, header2 = header2, corpo = df_out)
}
t5_wide <- gerar_wide_t5(t5_long)

# ── TABELA 6: Comparativo de Concluintes ─────────────────────────────────────
t6_corpo <- df_analise %>%
  group_by(ANO) %>%
  summarise(
    `Mulheres Formadas`      = sum(QT_CONC_FEM,  na.rm = TRUE),
    `Homens Formados`        = sum(QT_CONC_MASC, na.rm = TRUE),
    `Total Geral`            = `Mulheres Formadas` + `Homens Formados`,
    .groups = "drop"
  ) %>%
  mutate(
    `% Mulheres`             = round(`Mulheres Formadas` / `Total Geral` * 100, 1),
    `% Homens`               = round(`Homens Formados`   / `Total Geral` * 100, 1),
    `Vantagem Feminina (pp)` = round(`% Mulheres` - `% Homens`, 1)
  ) %>%
  rename(Ano = ANO)

# =============================================================================
# 3. ESTILOS openxlsx (VERSÃO CLEAN / INSTITUCIONAL)
# =============================================================================

FONTE <- "Arial"

# Paleta de Cores
COR_BRANCO  <- "#FFFFFF"
COR_PRETO   <- "#000000"
COR_CINZA_C <- "#F2F2F2" # Linhas pares (zebrado)
COR_CINZA_E <- "#D9D9D9" # Cabeçalhos
COR_BORDA   <- "#A6A6A6" # Borda cinza média

# Estilo de Título
est_titulo <- createStyle(fontName=FONTE, fontSize=13, fontColour=COR_PRETO, 
                          textDecoration="bold", halign="LEFT", valign="center")

# Estilo Cabeçalho Nível 1 (Anos)
est_h1 <- createStyle(fontName=FONTE, fontSize=10, fontColour=COR_PRETO, 
                      textDecoration="bold", fgFill=COR_CINZA_E, 
                      halign="CENTER", valign="center",
                      border="TopBottomLeftRight", borderColour=COR_BORDA)

# Função para Cabeçalhos Nível 2
mk_h2 <- function()
  createStyle(fontName=FONTE, fontSize=9, fontColour=COR_PRETO, 
              textDecoration="bold", fgFill=COR_CINZA_E, 
              halign="CENTER", valign="center", wrapText=TRUE,
              border="TopBottomLeftRight", borderColour=COR_BORDA)

est_h2_masc = est_h2_fem = est_h2_neg = est_h2_geral = est_h2_green = mk_h2()

# Estilo Setor
est_setor <- createStyle(fontName=FONTE, fontSize=10, fontColour=COR_PRETO, 
                         textDecoration="bold", fgFill=COR_BRANCO, 
                         halign="LEFT", valign="center",
                         border="TopBottomLeftRight", borderColour=COR_BORDA)

# Função para Células de Dados
mk_num <- function(bg, cor=COR_PRETO, fmt="#,##0", bold=FALSE)
  createStyle(fontName=FONTE, fontSize=10, fontColour=cor, 
              textDecoration = if(bold) "bold" else NULL,
              fgFill=bg, halign="CENTER", valign="center", numFmt=fmt,
              border="TopBottomLeftRight", borderColour=COR_BORDA)

sty <- list(
  num_p   = mk_num(COR_CINZA_C), 
  num_i   = mk_num(COR_BRANCO),
  pct_p   = mk_num(COR_CINZA_C, bold=TRUE, fmt="0.0"),
  pct_i   = mk_num(COR_BRANCO,  bold=TRUE, fmt="0.0"),
  neg_p   = mk_num(COR_CINZA_C, fmt="0.0"),
  neg_i   = mk_num(COR_BRANCO,  fmt="0.0"),
  tot_p   = mk_num(COR_CINZA_C, bold=TRUE),
  tot_i   = mk_num(COR_BRANCO,  bold=TRUE),
  dlt_p   = mk_num(COR_CINZA_C, bold=TRUE, fmt="0.0"),
  dlt_i   = mk_num(COR_BRANCO,  bold=TRUE, fmt="0.0")
)

get_sty <- function(tipo, par) {
  switch(tipo,
         setor = est_setor,
         num   = if (par) sty$num_p else sty$num_i,
         pct   = if (par) sty$pct_p else sty$pct_i,
         neg   = if (par) sty$neg_p else sty$neg_i,
         total = if (par) sty$tot_p else sty$tot_i,
         delta = if (par) sty$dlt_p else sty$dlt_i,
         if (par) sty$num_p else sty$num_i
  )
}
# =============================================================================
# FUNÇÕES DE APOIO AO WORKBOOK (COLE AQUI)
# =============================================================================

get_sty <- function(tipo, par) {
  switch(tipo,
         setor = est_setor,
         num   = if (par) sty$num_p else sty$num_i,
         pct   = if (par) sty$pct_p else sty$pct_i,
         neg   = if (par) sty$neg_p else sty$neg_i,
         total = if (par) sty$tot_p else sty$tot_i,
         delta = if (par) sty$dlt_p else sty$dlt_i,
         if (par) sty$num_p else sty$num_i
  )
}
# =============================================================================
# 4. FUNÇÃO CENTRAL (VERSÃO CLEAN)
# =============================================================================

escrever_aba <- function(wb, nome_aba, cor_aba, titulo, subtitulo,
                         header1, header2, corpo_df, tipos_col,
                         larguras = NULL, lin_inicio_h1 = 3) {
  
  addWorksheet(wb, nome_aba, tabColour = cor_aba, gridLines = FALSE)
  
  n_cols <- length(header2)
  
  # Título
  writeData(wb, nome_aba, titulo, startRow = 1, startCol = 1)
  addStyle(wb, nome_aba, est_titulo, rows = 1, cols = 1)
  
  # Subtítulo
  writeData(wb, nome_aba, subtitulo, startRow = 2, startCol = 1)
  addStyle(wb, nome_aba, createStyle(fontSize=9, fontColour="#595959"), rows = 2, cols = 1)
  
  # Cabeçalho 1 (Anos)
  grupos <- rle(header1)
  col_cur <- 1
  for (g in seq_along(grupos$values)) {
    val <- grupos$values[g]
    tam <- grupos$lengths[g]
    writeData(wb, nome_aba, val, startRow = 3, startCol = col_cur)
    if (tam > 1) mergeCells(wb, nome_aba, cols = col_cur:(col_cur+tam-1), rows = 3)
    addStyle(wb, nome_aba, est_h1, rows = 3, cols = col_cur:(col_cur+tam-1), gridExpand = TRUE)
    col_cur <- col_cur + tam
  }
  
  # Cabeçalho 2 (Colunas)
  for (j in seq_along(header2)) {
    writeData(wb, nome_aba, header2[j], startRow = 4, startCol = j)
    addStyle(wb, nome_aba, mk_h2(), rows = 4, cols = j)
  }
  
  # Dados
  for (i in seq_len(nrow(corpo_df))) {
    lin <- 4 + i
    par <- (i %% 2 == 0)
    for (j in seq_along(tipos_col)) {
      val <- corpo_df[i, j]
      writeData(wb, nome_aba, val, startRow = lin, startCol = j)
      addStyle(wb, nome_aba, get_sty(tipos_col[j], par), rows = lin, cols = j)
    }
  }
  
  # Larguras
  if (!is.null(larguras)) {
    for (j in seq_along(larguras)) setColWidths(wb, nome_aba, cols = j, widths = larguras[j])
  }
}

# =============================================================================
# 5. CONSTRUÇÃO DO WORKBOOK
# =============================================================================

wb <- createWorkbook()
modifyBaseFont(wb, fontSize = 10, fontName = FONTE)

# ── Tabela 1 ──────────────────────────────────────────────────────────────────
escrever_aba(
  wb, "1_Geral_Setor", "#4F8EF7",
  "Tabela 1 — Matriculas por Genero e Setor | Niteroi 2018-2024",
  "Distribuicao masculino/feminino nas IES publicas e privadas",
  t1_wide$header1, t1_wide$header2, t1_wide$corpo,
  tipos_col = c("setor", rep(c("num","pct","num","pct","total"), 4)),
  larguras  = c(14, rep(c(13,9,13,9,12), 4))
)

# ── Tabela 2 ──────────────────────────────────────────────────────────────────
escrever_aba(
  wb, "2_Raca_Setor", "#F59E0B",
  "Tabela 2 — Perfil Racial das Mulheres por Setor | Niteroi 2018-2024",
  "Estimativa de mulheres negras (pretas + pardas) matriculadas",
  t2_wide$header1, t2_wide$header2, t2_wide$corpo,
  tipos_col = c("setor", rep(c("neg","num","neg"), 4)),
  larguras  = c(14, rep(c(18,14,10), 4))
)

# ── Tabela 3 ──────────────────────────────────────────────────────────────────
escrever_aba(
  wb, "3_Idade_Setor", "#A78BFA",
  "Tabela 3 — Perfil Etario das Mulheres por Setor | Niteroi 2018-2024",
  "Faixas etarias: 18-24 | 25-29 | 30+ (absoluto e percentual)",
  t3_wide$header1, t3_wide$header2, t3_wide$corpo,
  tipos_col = c("setor", rep(c("num","num","num","total","pct"), 4)),
  larguras  = c(14, rep(c(10,10,10,13,9), 4))
)

# ── Tabela 4 ──────────────────────────────────────────────────────────────────
escrever_aba(
  wb, "4_Diploma_Setor", "#22C55E",
  "Tabela 4 — Taxa de Diplomacao: Mulheres Negras | Niteroi 2018-2024",
  "Estimativa de ingressantes e concluintes negras — taxa de sucesso por setor",
  t4_wide$header1, t4_wide$header2, t4_wide$corpo,
  tipos_col = c("setor", rep(c("num","num","neg"), 4)),
  larguras  = c(14, rep(c(16,16,13), 4))
)

# ── Tabela 5 ──────────────────────────────────────────────────────────────────
escrever_aba(
  wb, "5_Raca_por_Area", "#F59E0B",
  "Tabela 5 — Participacao de Mulheres Negras por Area | 2018 x 2024",
  "Comparativo 2018 x 2024 — % estimado de mulheres negras por area do conhecimento",
  t5_wide$header1, t5_wide$header2, t5_wide$corpo,
  tipos_col = c("setor", "num","neg","neg", "num","neg","neg", "delta"),
  larguras  = c(28, 13,13,10, 13,13,10, 16)
)

# ── Tabela 6 ──────────────────────────────────────────────────────────────────
# T6 usa formato long (anos em linhas) — cabeçalho de 1 nível apenas
addWorksheet(wb, "6_Comparativo_Concluintes", tabColour = "#E75480", gridLines = FALSE)
addStyle(wb, "6_Comparativo_Concluintes",
         createStyle(fgFill = COR_BG),
         rows = 1:200, cols = 1:10, gridExpand = TRUE, stack = FALSE)

writeData(wb, "6_Comparativo_Concluintes",
          "Tabela 6 — Comparativo de Concluintes por Genero | Niteroi 2018-2024",
          startRow = 1, startCol = 1, colNames = FALSE)
addStyle(wb, "6_Comparativo_Concluintes", est_titulo, rows = 1, cols = 1)
mergeCells(wb, "6_Comparativo_Concluintes", cols = 1:7, rows = 1)
setRowHeights(wb, "6_Comparativo_Concluintes", rows = 1, heights = 28)

writeData(wb, "6_Comparativo_Concluintes",
          "Quem se forma mais? Vantagem percentual feminina ao longo dos anos",
          startRow = 2, startCol = 1, colNames = FALSE)
addStyle(wb, "6_Comparativo_Concluintes",
         createStyle(fontName=FONTE, fontSize=9, fontColour=TX_MUTED,
                     fgFill=COR_BG, halign="LEFT"),
         rows = 2, cols = 1)
mergeCells(wb, "6_Comparativo_Concluintes", cols = 1:7, rows = 2)
setRowHeights(wb, "6_Comparativo_Concluintes", rows = 2, heights = 18)

h_t6      <- names(t6_corpo)
sty_h_t6  <- list(est_h2_geral, est_h2_fem, est_h2_masc, est_h2_geral,
                  est_h2_fem, est_h2_masc, est_h2_green)
tipos_t6  <- c("num","num","num","total","pct","pct","delta")
larg_t6   <- c(8,16,16,12,11,11,20)

for (j in seq_along(h_t6)) {
  writeData(wb, "6_Comparativo_Concluintes", h_t6[j], startRow = 3, startCol = j, colNames = FALSE)
  addStyle(wb, "6_Comparativo_Concluintes", sty_h_t6[[j]], rows = 3, cols = j)
}
setRowHeights(wb, "6_Comparativo_Concluintes", rows = 3, heights = 32)

for (i in seq_len(nrow(t6_corpo))) {
  par <- (i %% 2 == 0)
  lin <- 3 + i
  for (j in seq_along(tipos_t6)) {
    val <- suppressWarnings(as.numeric(t6_corpo[i, j]))
    writeData(wb, "6_Comparativo_Concluintes", val, startRow = lin, startCol = j, colNames = FALSE)
    addStyle(wb, "6_Comparativo_Concluintes", get_sty(tipos_t6[j], par), rows = lin, cols = j)
  }
  setRowHeights(wb, "6_Comparativo_Concluintes", rows = lin, heights = 20)
}
for (j in seq_along(larg_t6))
  setColWidths(wb, "6_Comparativo_Concluintes", cols = j, widths = larg_t6[j])
freezePane(wb, "6_Comparativo_Concluintes", firstActiveRow = 4, firstActiveCol = 2)

# =============================================================================
# 6. EXPORTAÇÃO
# =============================================================================

caminho_saida <- "Relatorio_Perfil_Mulheres_Niteroi_WORKBOOK.xlsx"
saveWorkbook(wb, caminho_saida, overwrite = TRUE)

cat("\n✅ Workbook gerado:", caminho_saida, "\n")
cat("   Abas: 1_Geral_Setor | 2_Raca_Setor | 3_Idade_Setor\n")
cat("         4_Diploma_Setor | 5_Raca_por_Area | 6_Comparativo_Concluintes\n")