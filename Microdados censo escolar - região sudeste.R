===========================================================
  # CÓDIGO FINAL E COMPLETO: AGREGAÇÃO DE MATRÍCULAS SUDESTE
  # Retorna para o formato de saída XLSX (com data.table::fread para velocidade)
  #===========================================================

#-----------------------------------------------------------
# Etapa 1: Instala e carrega os pacotes necessários
#-----------------------------------------------------------
# Obs: writexl (para XLSX) e data.table (para fread) são necessários.
pacotes_necessarios <- c("readr", "dplyr", "writexl", "tidyr", "data.table") 

for (pacote in pacotes_necessarios) {
  if (!requireNamespace(pacote, quietly = TRUE)) {
    install.packages(pacote)
  }
}
library(readr)
library(dplyr)
library(writexl)
library(tidyr) 
library(data.table) # Para leitura ultra-rápida

#-----------------------------------------------------------
# Etapa 2: Define os caminhos dos arquivos e carrega os dados
#-----------------------------------------------------------

# Caminho base (Pasta de Downloads)
CAMINHO_BASE <- "C:/Users/valdecyrn/Downloads"

# Caminho de entrada
caminho_entrada <- file.path(CAMINHO_BASE, "MATRICULA_SUDESTE.CSV")

# Caminho de saída: Salva como XLSX
caminho_saida <- file.path(CAMINHO_BASE, "Matriculas_agregadas_SUDESTE_2019.xlsx")


# Colunas necessárias para o processamento
colunas_para_selecionar <- c(
  "CO_REGIAO", "CO_UF", "CO_MUNICIPIO", "TP_DEPENDENCIA", "IN_REGULAR", 
  "IN_EJA", "TP_MEDIACAO_DIDATICO_PEDAGO", "TP_ETAPA_ENSINO", "NU_DURACAO_TURMA"
)

cat("Iniciando LEITURA ULTRARRÁPIDA (data.table::fread)...\n")

# Lê o arquivo usando fread
dados_censo_sudeste_2019_dt <- fread(
  caminho_entrada, 
  sep = "|", 
  select = colunas_para_selecionar,
  encoding = "Latin-1" 
)

# Converte o data.table para um tibble/data frame para o processamento com dplyr
dados_censo_sudeste_2019 <- as_tibble(dados_censo_sudeste_2019_dt)
rm(dados_censo_sudeste_2019_dt) # Libera a memória
cat(paste0("Leitura concluída com sucesso! Linhas lidas: ", nrow(dados_censo_sudeste_2019), "\n"))


#-----------------------------------------------------------
# Etapa 3: Filtra e agrega os dados da Região SUDESTE (Ano 2019)
#-----------------------------------------------------------

# Definição dos critérios de FILTRO
FILTRO_CRITICO <- expression(
  TP_DEPENDENCIA == 2 & 
    IN_REGULAR == 1 & 
    IN_EJA == 0 & 
    TP_MEDIACAO_DIDATICO_PEDAGO == 1
)

# Aplica a AGREGAÇÃO
dados_agregados <- dados_censo_sudeste_2019 %>%
  group_by(CO_REGIAO, CO_UF, CO_MUNICIPIO) %>%
  summarise(
    # Denominador
    total_3_4_ano_EM = sum(
      eval(FILTRO_CRITICO) & 
        TP_ETAPA_ENSINO %in% c(27, 28, 32, 33, 37, 38), 
      na.rm = TRUE
    ),
    
    # Estudantes Ensino Regular (Parcial)
    estudantes_ensino_regular = sum(
      eval(FILTRO_CRITICO) & 
        TP_ETAPA_ENSINO %in% c(27, 28) & 
        NU_DURACAO_TURMA < 420, 
      na.rm = TRUE
    ),
    
    # Estudantes Ensino Integral (Regular)
    estudantes_ensino_integral_regular = sum(
      eval(FILTRO_CRITICO) & 
        TP_ETAPA_ENSINO %in% c(27, 28) & 
        NU_DURACAO_TURMA >= 420, 
      na.rm = TRUE
    ),
    
    # Estudantes EPT Regular (Parcial)
    estudantes_EPT_regular = sum(
      eval(FILTRO_CRITICO) & 
        TP_ETAPA_ENSINO %in% c(32, 33, 37, 38) & 
        NU_DURACAO_TURMA < 420, 
      na.rm = TRUE
    ),
    
    # Estudantes EPT Integral
    estudantes_EPT_integral = sum(
      eval(FILTRO_CRITICO) & 
        TP_ETAPA_ENSINO %in% c(32, 33, 37, 38) & 
        NU_DURACAO_TURMA >= 420, 
      na.rm = TRUE
    ),
    .groups = 'drop'
  ) %>%
  
  # Cria as colunas proporcionais e as totais
  mutate(
    proporcao_ensino_regular = if_else(total_3_4_ano_EM > 0, estudantes_ensino_regular / total_3_4_ano_EM, 0),
    proporcao_ensino_integral_regular = if_else(total_3_4_ano_EM > 0, estudantes_ensino_integral_regular / total_3_4_ano_EM, 0),
    proporcao_EPT_regular = if_else(total_3_4_ano_EM > 0, estudantes_EPT_regular / total_3_4_ano_EM, 0),
    proporcao_EPT_integral = if_else(total_3_4_ano_EM > 0, estudantes_EPT_integral / total_3_4_ano_EM, 0),
    
    # Proporções totais
    proporcao_ensino_integral_total = proporcao_ensino_integral_regular + proporcao_EPT_integral,
    proporcao_EPT_total = proporcao_EPT_regular + proporcao_EPT_integral
  )

#-----------------------------------------------------------
# Etapa 4: Salva o resultado em XLSX
#-----------------------------------------------------------
cat("\nFinalizando e salvando o arquivo (usando XLSX)...\n")
# *** ESCRITA EM XLSX ***
write_xlsx(dados_agregados, caminho_saida)
# Exibe as primeiras 6 linhas da tabela agregada
print(head(dados_agregados))
# Confirma a conclusão do processo
cat("\nA tabela agregada para a Região SUDESTE (2019) foi salva com sucesso em XLSX:", caminho_saida, "\n")
