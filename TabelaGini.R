library(tidyverse) # Manipulação de dados
library(PNADcIBGE) # Puxar dados do IBGE
library(this.path) # Organização de diretórios
library(logger) # Logger
setwd(this.dir())
source('./utils/IneqFunctions.R')
dirCorrected <- './newPNAD/'
# Tabela para converter códigos para nomes das UFs ------------------------
state_lookup <- tribble(
  ~UF, ~state_name,
  11,          "Rondônia",
  12,          "Acre",
  13,          "Amazonas",
  14,          "Roraima",
  15,          "Pará",
  16,          "Amapá",
  17,          "Tocantins",
  21,          "Maranhão",
  22,          "Piauí",
  23,          "Ceará",
  24,          "Rio Grande do Norte",
  25,          "Paraíba",
  26,          "Pernambuco",
  27,          "Alagoas",
  28,          "Sergipe",
  29,          "Bahia",
  31,          "Minas Gerais",
  32,          "Espírito Santo",
  33,          "Rio de Janeiro",
  35,          "São Paulo",
  41,          "Paraná",
  42,          "Santa Catarina",
  43,          "Rio Grande do Sul",
  50,          "Mato Grosso do Sul",
  51,          "Mato Grosso",
  52,          "Goiás",
  53,          "Distrito Federal"
)
state_lookup <- state_lookup %>% mutate(UF = as.character(UF))

# Criando a tabela descritiva ---------------------------------------------
stackedPnad <- data.frame()
for (year in 2012:2022) {
  pnad <- readRDS(paste0(dirCorrected, "pnadReceita", year, ".rds"))
  log_info("Obtendo informações para a PNAD de {year}")
  stackedPnad <- bind_rows(stackedPnad, pnad)
}

stackedPnad <- stackedPnad %>% left_join(state_lookup, by = "UF")
descriptiveStats <- stackedPnad %>% 
  group_by(Ano, state_name) %>%
  summarise(gini_receita = StatsGini(rendimento_todasfontes_calibrado, peso_comcalib), 
            top10_receita = Top_Aprop(rendimento_todasfontes_calibrado, peso_comcalib, 91)) %>%
  rename(UF = state_name,
         ano = Ano)
# Salvando os resultados --------------------------------------------------
write.csv(descriptiveStats, "./data/stats_receita.csv", row.names = F)
# Juntando com a base de dados que temos agora
load("./data/dados.RData")
descriptiveStats <- descriptiveStats %>% mutate(ano = as.numeric(ano))
dados <- dados %>% left_join(descriptiveStats, by = c("UF", "ano"))
dados <- dados %>% rename(
  apropriacao_top10 = apropriacao_top100,
  apropriacao_top100 = apropriacao_top10
)
dados <- dados %>% mutate(
  gini_receita = gini_receita*100,
  top10_receita = top10_receita*100
)
saveRDS(dados, "./data/dados_receita.RDS")
save(dados, file = "./data/dados_receita.RData")