library(googlesheets4)
library(tidyverse)
library(randomForest)
library(caret)
library(stringr)


# 1. Autenticação no Google Sheets
gs4_auth()
# 2. Definir URL ou ID do Google Sheets
gsheet_url <- "https://docs.google.com/spreadsheets/d/1g7Csdh6OG1SPz_nWkJtKJdtqITdMffOpZkF-i4cbN-s/edit?pli=1&gid=0#gid=0"
# 3. Carregar todas as abas (assumindo que cada aba representa um mês)
sheets <- sheet_names(gsheet_url) %>% setdiff("mes atual")
dados_list <- lapply(sheets, function(sheet) {
  df <- read_sheet(gsheet_url, sheet = sheet)
  df <- df %>% mutate(nome = as.character(nome), valor = as.numeric(valor))
  return(df)
})
dados <- bind_rows(dados_list) %>%
  filter(grupo != 'Novo' & grupo != 'fixo mozinha') %>%
  mutate(grupo = grupo %>%
           str_to_lower()) %>%
  mutate(grupo = if_else(grupo == 'lusho', 'lushu', grupo))
# 4. Pré-processamento
dados <- dados %>%
  mutate(grupo = as.factor(grupo)) %>%
  drop_na(grupo)  # Remove linhas sem classificação
# 5. Criar um modelo de classificação
treino_index <- createDataPartition(dados$grupo, p = 0.8, list = FALSE)
dados_treino <- dados[treino_index, ]
dados_teste  <- dados[-treino_index, ]
modelo <- randomForest(grupo ~ nome + valor, data = dados_treino, ntree = 100)
# 6. Avaliação do modelo
predicoes <- predict(modelo, dados_teste)
confusionMatrix(predicoes, dados_teste$grupo)
# 7. Aplicar o modelo aos novos dados (mês seguinte)
novo_mes <- read_sheet(gsheet_url, sheet = "mes atual") %>%
  mutate(valor = as.double(valor)) %>%
  filter(!(str_detect(tolower(nome), 'transferência recebida')
           |
             str_detect(tolower(nome), 'receita federal')
           |
             str_detect(tolower(nome), 'transferência de saldo nuinvest')
           |
             (valor < 0
              &
                !str_detect(tolower(nome), 'transferência enviada')
              &
                !str_detect(tolower(nome), 'débito')
              &
                !str_detect(tolower(nome), 'aplicação rdb')
              &
                !str_detect(tolower(nome), 'pm sao paulo')
              &
                !str_detect(tolower(nome), 'pref mun sao paulo')
              &
                !str_detect(tolower(nome), 'boleto')
             )
        )) %>%
        mutate(valor = abs(valor))

novo_mes$grupo <- predict(modelo, novo_mes)
sheet_name <- paste0('0', as.numeric(format(Sys.Date(), "%m")) - 1, "/", as.numeric(format(Sys.Date(), "%y")), " nao validado")


sheet_write(novo_mes, gsheet_url, sheet = sheet_name)




