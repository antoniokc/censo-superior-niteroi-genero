# 1. CARREGAR BIBLIOTECAS
library(tidyverse)
library(writexl)
library(leaflet)
library(stringi)

# --- 2. CONFIGURAÇÃO DE CAMINHOS ---
caminho_cursos <- "C:/Users/antonioc/Downloads/microdados_censo_da_educacao_superior_2024/microdados_censo_da_educacao_superior_2024/dados/MICRODADOS_CADASTRO_CURSOS_2024.CSV"
caminho_ies    <- "C:/Users/antonioc/Downloads/microdados_censo_da_educacao_superior_2024/microdados_censo_da_educacao_superior_2024/dados/MICRODADOS_ED_SUP_IES_2024.CSV"

# --- 3. CARREGAMENTO E LIMPEZA DE COLUNAS ---
ies_nomes <- read_delim(caminho_ies, delim = ";", locale = locale(encoding = "latin1"), show_col_types = FALSE) %>%
  select(CO_IES, SG_IES)

df_niteroi <- read_delim(caminho_cursos, delim = ";", locale = locale(encoding = "latin1"), show_col_types = FALSE) %>%
  filter(toupper(NO_MUNICIPIO) == "NITERÓI", TP_MODALIDADE_ENSINO == 1) %>%
  left_join(ies_nomes, by = "CO_IES") %>%
  # Seleciona apenas as colunas necessárias (fim da sujeira no Excel)
  select(
    SG_IES, NO_CURSO, QT_MAT, 
    QT_MAT_FEM, QT_MAT_MASC,
    QT_MAT_BRANCA, QT_MAT_PRETA, QT_MAT_PARDA, QT_MAT_AMARELA, QT_MAT_INDIGENA,
    QT_MAT_0_17, QT_MAT_18_24, QT_MAT_25_29, QT_MAT_30_34, QT_MAT_35_39, QT_MAT_40_49, QT_MAT_50_59, QT_MAT_60_MAIS
  )

# --- 4. MAPEAMENTO DE ENDEREÇOS E COORDENADAS (CORRIGIDO) ---
dados_finalizados <- df_niteroi %>%
  mutate(
    CURSO_LIMPO = stri_trans_general(toupper(NO_CURSO), "Latin-ASCII"),
    
    # Definição de Campus
    CAMPUS = case_when(
      SG_IES == "UNESA" & str_detect(CURSO_LIMPO, "ADMINISTRACAO|CONTABEIS|RECURSOS HUMANOS|PEDAGOGIA|ARQUITETURA|INTERIORES|TURISMO") ~ "Estácio Unidade II (Conceição)",
      SG_IES == "UNESA" ~ "Estácio Unidade I (Henrique Kopke)",
      
      # Regras UFF - A Veterinária deve vir ANTES da Medicina/Valonguinho
      SG_IES == "UFF" & str_detect(CURSO_LIMPO, "VETERINARIA") ~ "UFF Veterinária (Icaraí)",
      SG_IES == "UFF" & str_detect(CURSO_LIMPO, "DIREITO") ~ "UFF Direito (Ingá)",
      SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ENFERMAGEM") ~ "UFF Enfermagem (Centro)",
      SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ESTUDOS DE MIDIA|ARQUIVOLOGIA|PRODUCAO CULTURAL|ARTES|CINEMA|COMUNICACAO|PUBLICIDADE|JORNALISMO") ~ "UFF IACS (S. Domingos)",
      SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ENGENHARIA|ARQUITETURA|COMPUTACAO|FISICA|GEOCIENCIAS|MATEMATICA|ESTATISTICA|AMBIENTAL|QUIMICA|DESENHO INDUSTRIAL|GEOFISICA") ~ "UFF Praia Vermelha (S. Domingos)",
      SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ECONOMICA|ECONOMIA|SOCIOLOGIA|HISTORIA|FILOSOFIA|ANTROPOLOGIA|CIENCIAS SOCIAIS|PEDAGOGIA|SERVICO SOCIAL|TURISMO|EDUCACAO FISICA|HOTELARIA|LETRAS|PSICOLOGIA|SEGURANCA PUBLICA|GEOGRAFIA") ~ "UFF Gragoatá (S. Domingos)",
      
      # Agora a regra da Medicina/Valonguinho não "rouba" a Veterinária
      SG_IES == "UFF" & str_detect(CURSO_LIMPO, "MEDICINA|BIOLOGICA|ATUARIAIS|ADMINISTRACAO|SISTEMAS DE INFORMACAO|CONTABEIS|PROCESSOS GERENCIAIS|RELACOES INTERNACIONAIS|NUTRICAO|ODONTOLOGIA|FARMACIA") ~ "UFF Valonguinho (Centro)",
      
      TRUE ~ paste0(SG_IES, " - Campus Único")
    ),
    
    # Atribuição de Endereços
    ENDERECO = case_when(
      SG_IES == "ISAFAC" ~ "R. Padre Leandro, 18 - Fonseca",
      SG_IES == "UNIAN-RJ" ~ "Av. Visconde do Rio Branco, 123 - Centro",
      CAMPUS == "Estácio Unidade I (Henrique Kopke)" ~ "Tv. Henrique Kopke, 44 - Centro",
      CAMPUS == "Estácio Unidade II (Conceição)" ~ "Rua da Conceição, 131 - Centro",
      CAMPUS == "UFF Gragoatá (S. Domingos)" ~ "R. Prof. Marcos Waldemar de Freitas Reis - São Domingos",
      CAMPUS == "UFF Praia Vermelha (S. Domingos)" ~ "R. Passo da Pátria, 152 - São Domingos",
      CAMPUS == "UFF Valonguinho (Centro)" ~ "R. Mario Santos Braga, 30 - Centro",
      CAMPUS == "UFF Direito (Ingá)" ~ "R. Pres. Pedreira, 62 - Ingá",
      CAMPUS == "UFF IACS (S. Domingos)" ~ "R. Prof. Lara Vilela, 126 - São Domingos",
      CAMPUS == "UFF Veterinária (Icaraí)" ~ "Av. Alm. Ary Parreiras, 507 - Icaraí",
      CAMPUS == "UFF Enfermagem (Centro)" ~ "R. Dr. Celestino, 74 - Centro",
      SG_IES == "FAMATH" ~ "Av. Visconde do Rio Branco, 869 - São Domingos",
      SG_IES == "UCAM"   ~ "Av. Visconde do Rio Branco, 429 - Centro",
      SG_IES == "UNILASALLE/RJ" ~ "R. Gastão Gonçalves, 79 - Santa Rosa",
      SG_IES == "UNIVERSO" ~ "R. Marechal Deodoro, 217 - Centro",
      TRUE ~ "Endereço a confirmar"
    ),
    
    # Latitude e Longitude (Atualizadas com os graus decimais precisos)
    lat = case_when(
      CAMPUS == "UFF Veterinária (Icaraí)" ~ -22.905667,
      CAMPUS == "UFF Valonguinho (Centro)" ~ -22.896664,
      CAMPUS == "UFF Gragoatá (S. Domingos)" ~ -22.898592,
      CAMPUS == "UFF Praia Vermelha (S. Domingos)" ~ -22.904836,
      CAMPUS == "UFF Direito (Ingá)" ~ -22.903536,
      CAMPUS == "UFF IACS (S. Domingos)" ~ -22.901219,
      CAMPUS == "UFF Enfermagem (Centro)" ~ -22.895081,
      SG_IES == "FAMATH" ~ -22.898531,
      SG_IES == "ISAFAC" ~ -22.882114,
      SG_IES == "UCAM"   ~ -22.893692,
      SG_IES == "UNIAN-RJ" ~ -22.886869,
      SG_IES == "UNILASALLE/RJ" ~ -22.897150,
      SG_IES == "UNIVERSO" ~ -22.889222,
      CAMPUS == "Estácio Unidade I (Henrique Kopke)" ~ -22.895411,
      CAMPUS == "Estácio Unidade II (Conceição)" ~ -22.894094,
      TRUE ~ -22.8950
    ),
    lng = case_when(
      CAMPUS == "UFF Veterinária (Icaraí)" ~ -43.098319,
      CAMPUS == "UFF Valonguinho (Centro)" ~ -43.125569,
      CAMPUS == "UFF Gragoatá (S. Domingos)" ~ -43.131744,
      CAMPUS == "UFF Praia Vermelha (S. Domingos)" ~ -43.131725,
      CAMPUS == "UFF Direito (Ingá)" ~ -43.125894,
      CAMPUS == "UFF IACS (S. Domingos)" ~ -43.127836,
      CAMPUS == "UFF Enfermagem (Centro)" ~ -43.116886,
      SG_IES == "FAMATH" ~ -43.130328,
      SG_IES == "ISAFAC" ~ -43.108928,
      SG_IES == "UCAM"   ~ -43.123475,
      SG_IES == "UNIAN-RJ" ~ -43.124642,
      SG_IES == "UNILASALLE/RJ" ~ -43.106800,
      SG_IES == "UNIVERSO" ~ -43.118778,
      CAMPUS == "Estácio Unidade I (Henrique Kopke)" ~ -43.120153,
      CAMPUS == "Estácio Unidade II (Conceição)" ~ -43.120028,
      TRUE ~ -43.1200
    )
  )

# --- 5. EXPORTAR EXCEL ---
# write_xlsx(dados_finalizados %>% select(-lat, -lng), "Censo_Niteroi_2024_Limpo.xlsx")

# --------------------------------------------------------
# --------------------------------------------------------
# --------------------------------------------------------
# --------------------------------------------------------

 # Script Mapa
# 1. INSTALAÇÃO E CARREGAMENTO DE BIBLIOTECAS
 library(tidyverse)
 library(sf)
 library(ggspatial)
 library(stringi)
 library(readxl)
 library(viridis)
 library(ggthemes)

 # --- 2. CARREGAR E TRATAR COORDENADAS ---
 # (Certifique-se que o arquivo coordenadas.xlsx está na mesma pasta do script)
 coords_ref <- read_excel("coordenadas.xlsx") %>%
   mutate(
     lat_exata = `Latitude (Decimal)` / 1000000,
     lng_exata = `Longitude (Decimal)` / 1000000,
     # Correção da Longitude da Estácio que veio duplicada no Excel
     lng_exata = ifelse(Instituição == "ESTÁCIO UNI 1", -43.120153, lng_exata),
     CHAVE_JOIN = stri_trans_general(toupper(Instituição), "Latin-ASCII")
   )

 # --- 3. PROCESSAR DADOS DO CENSO E CLASSIFICAR CAMPUS ---
 mapa_data <- df_niteroi %>%
   mutate(CURSO_LIMPO = stri_trans_general(toupper(NO_CURSO), "Latin-ASCII")) %>%
   mutate(CAMPUS = case_when(
     # UFF (A ordem importa: Veterinária antes de Medicina)
     SG_IES == "UFF" & str_detect(CURSO_LIMPO, "VETERINARIA") ~ "UFF VETERINÁRIA",
     SG_IES == "UFF" & str_detect(CURSO_LIMPO, "DIREITO") ~ "UFF DIREITO",
     SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ENFERMAGEM") ~ "UFF ENFERMAGEM",
     SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ESTUDOS DE MIDIA|ARQUIVOLOGIA|PRODUCAO CULTURAL|ARTES|CINEMA|COMUNICACAO|PUBLICIDADE|JORNALISMO") ~ "UFF IACS",
     SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ENGENHARIA|ARQUITETURA|COMPUTACAO|FISICA|GEOCIENCIAS|MATEMATICA|QUIMICA") ~ "UFF PRAIA VERMELHA",
     SG_IES == "UFF" & str_detect(CURSO_LIMPO, "ECONOMIA|SOCIOLOGIA|HISTORIA|FILOSOFIA|ANTROPOLOGIA|PEDAGOGIA|SERVICO SOCIAL|TURISMO|EDUCACAO FISICA|HOTELARIA|LETRAS|PSICOLOGIA") ~ "UFF GRAGOATÁ",
     SG_IES == "UFF" & str_detect(CURSO_LIMPO, "MEDICINA|BIOLOGICA|ATUARIAIS|ADMINISTRACAO|SISTEMAS DE INFORMACAO|CONTABEIS|NUTRICAO|ODONTOLOGIA") ~ "UFF VALONGUINHO",

     # ESTÁCIO
     SG_IES == "UNESA" & str_detect(CURSO_LIMPO, "ADMINISTRACAO|CONTABEIS|RECURSOS HUMANOS|PEDAGOGIA|ARQUITETURA|TURISMO|INTERIORES") ~ "ESTÁCIO UNI 2",
     SG_IES == "UNESA" ~ "ESTÁCIO UNI 1",

     TRUE ~ SG_IES
   )) %>%
   mutate(CHAVE_JOIN = stri_trans_general(toupper(CAMPUS), "Latin-ASCII")) %>%
   left_join(coords_ref %>% select(CHAVE_JOIN, lat_exata, lng_exata), by = "CHAVE_JOIN") %>%
   group_by(CAMPUS, lat_exata, lng_exata) %>%
   summarise(Total_Matriculas = sum(QT_MAT, na.rm = TRUE), .groups = "drop") %>%
   filter(!is.na(lat_exata)) %>%
   st_as_sf(coords = c("lng_exata", "lat_exata"), crs = 4326)

 # --- GERAR O MAPA SEM COORDENADAS NOS EIXOS ---
 mapa_limpo <- ggplot(data = mapa_data) +
   annotation_map_tile(type = "cartolight", zoom = 14) +
   geom_sf(aes(size = Total_Matriculas, color = CAMPUS),
           alpha = 0.6, stroke = 0.5) +

   # AQUI ESTÁ A MUDANÇA:
   scale_size_continuous(
     range = c(4, 18),
     name = "Matrículas:",
     breaks = c(1000, 2000, 3000, 4000, 5000, 6000),
     labels = c("Até 1000", "2000", "3000", "4000", "5000", "6000")
   ) +

   scale_color_viridis_d(option = "plasma", name = "Campus:") +
   coord_sf(expand = TRUE) +

   labs(
     title = "Concentração de Matrículas do Ensino Superior",
     subtitle = "Distribuição Espacial por Campus em Niterói",
     caption = "Fonte: IGBE - Censo Superior (2024)",
     x = NULL, y = NULL
   ) +

   annotation_scale(location = "bl", width_hint = 0.3) +
   annotation_north_arrow(location = "tr", which_north = "true",
                          height = unit(0.8, "cm"), width = unit(0.8, "cm"),
                          style = north_arrow_minimal()) +

   theme_minimal(base_size = 14) +
   theme(
     plot.title = element_text(face = "bold", size = 18),
     plot.subtitle = element_text(size = 12, color = "gray30"),
     legend.position = "bottom",
     legend.box = "vertical",

     panel.grid = element_blank(),
     axis.text = element_blank(),
     axis.ticks = element_blank(),
     axis.title = element_blank(),

     plot.margin = margin(1, 1, 1, 1, "cm")
   )

# # SALVAR
 ggsave("mapa_niteroi_clean.png", plot = mapa_limpo, dpi = 300, width = 12, height = 12)


# --------------------------------------------------------
# --------------------------------------------------------
# --------------------------------------------------------
# --------------------------------------------------------

 ## ================================
 # EXPORTAÇÃO KML (VERSÃO CORRIGIDA)
 ## ================================
 
 library(tidyverse)
 library(sf)
 library(readxl)
 
 # 1. Ler o arquivo que você já limpou (ele já tem lat e lng)
 dados_para_kml <- read_xlsx("Censo_Niteroi_2024_Limpo.xlsx")
 
 # 2. Agrupar os cursos para o balão do Google Earth
 kml_final <- dados_para_kml %>%
   group_by(CAMPUS, lat, lng) %>%
   summarise(
     Total_Matriculas = sum(QT_MAT, na.rm = TRUE),
     Cursos = paste0(NO_CURSO, " (", QT_MAT, " alunos)", collapse = "<br>"),
     .groups = "drop"
   ) %>%
   mutate(
     Name = CAMPUS,
     Description = paste0(
       "<b>Campus:</b> ", CAMPUS, "<br>",
       "<b>Total Matrículas:</b> ", Total_Matriculas, "<br><br>",
       "<b>Cursos:</b><br>", Cursos
     )
   )
 
 # 3. Converter para espacial e salvar
 # Usando lat e lng que já estão no seu Excel limpo
 kml_sf <- kml_final %>%
   st_as_sf(coords = c("lng", "lat"), crs = 4326) %>%
   select(Name, Description)
 
 st_write(kml_sf, "mapa_niteroi_finalizado.kml", driver = "KML", delete_dsn = TRUE)