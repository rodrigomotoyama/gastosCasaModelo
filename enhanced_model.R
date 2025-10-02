# ==============================
# CLASSIFICADOR SIMPLES (SEM TIDYMODELS)
# texto (TF-IDF com text2vec) + valor -> glmnet multinomial
# ==============================

# 0) Pacotes (instala se faltar)
pkgs <- c("googlesheets4", "dplyr", "stringr", "stringi", "text2vec", "glmnet", "Matrix")
to_install <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(to_install)) install.packages(to_install, dependencies = TRUE)
lapply(pkgs, library, character.only = TRUE)

set.seed(42)

# 1) Autenticação e leitura dos dados históricos
gs4_auth()
gsheet_url <- "https://docs.google.com/spreadsheets/d/1g7Csdh6OG1SPz_nWkJtKJdtqITdMffOpZkF-i4cbN-s/edit?pli=1&gid=0#gid=0"

sheets <- setdiff(sheet_names(gsheet_url), "mes atual")
dados_list <- lapply(sheets, function(sh) read_sheet(gsheet_url, sheet = sh))

dados <- dplyr::bind_rows(dados_list) %>%
  mutate(
    nome  = as.character(nome),
    valor = suppressWarnings(as.numeric(valor)),
    grupo = stringr::str_to_lower(as.character(grupo)),
    grupo = if_else(grupo == "lusho", "lushu", grupo)
  ) %>%
  filter(!grupo %in% c("novo", "fixo mozinha")) %>%
  filter(!is.na(grupo), !is.na(nome))

# valor positivo e NA->mediana
dados <- dados %>%
  mutate(valor = abs(replace_na(as.double(valor), median(as.double(valor), na.rm = TRUE))))

# 2) Split treino/teste (estratégia simples)
set.seed(42)
idx <- sample(seq_len(nrow(dados)), size = floor(0.85 * nrow(dados)))
treino <- dados[idx, ]
teste  <- dados[-idx, ]

y_train <- as.factor(treino$grupo)
y_test  <- as.factor(teste$grupo)

# 3) Pré-processamento de texto (simples e robusto)
prep <- function(x) {
  x %>%
    stringr::str_to_lower() %>%
    stringi::stri_trans_general("Latin-ASCII") %>%   # remove acentos
    stringr::str_replace_all("[^a-z\\s]", " ") %>%  # remove pontuação/números
    stringr::str_squish()
}

treino$nome2 <- prep(treino$nome)
teste$nome2  <- prep(teste$nome)

# 4) Vetorização TF-IDF (uni + bigramas) com text2vec
it_train <- itoken(treino$nome2, tokenizer = word_tokenizer, progressbar = FALSE)
vocab <- create_vocabulary(it_train, ngram = c(1L, 2L)) %>%
  prune_vocabulary(term_count_min = 2, doc_proportion_max = 0.5)  # tira raridades e termos muito frequentes

vectorizer   <- vocab_vectorizer(vocab)
dtm_train    <- create_dtm(it_train, vectorizer)

tfidf        <- TfIdf$new()
X_train_text <- tfidf$fit_transform(dtm_train)

# adiciona "valor" normalizado como feature extra
v_mean <- mean(treino$valor, na.rm = TRUE)
v_sd   <- sd(treino$valor, na.rm = TRUE); if (v_sd == 0) v_sd <- 1
x_valor_train <- Matrix::Matrix((treino$valor - v_mean) / v_sd, sparse = TRUE)
colnames(x_valor_train) <- "valor_scaled"

X_train <- cbind(X_train_text, x_valor_train)

# 5) Modelo: glmnet multinomial com CV
cvfit <- cv.glmnet(
  x = X_train,
  y = y_train,
  family = "multinomial",
  type.multinomial = "ungrouped",  # robusto p/ muitas classes
  nfolds = 5
)

# 6) Avaliação no teste
it_test    <- itoken(teste$nome2, tokenizer = word_tokenizer, progressbar = FALSE)
dtm_test   <- create_dtm(it_test, vectorizer)
X_test_txt <- tfidf$transform(dtm_test)

x_valor_test <- Matrix::Matrix((teste$valor - v_mean) / v_sd, sparse = TRUE)
colnames(x_valor_test) <- "valor_scaled"
X_test <- cbind(X_test_txt, x_valor_test)

pred_class <- as.vector(predict(cvfit, X_test, s = "lambda.min", type = "class"))
acc <- mean(pred_class == y_test)
message(sprintf("Acurácia no holdout: %.1f%%", 100 * acc))
print(table(real = y_test, pred = pred_class))

# 7) Scoring do "mês atual" e escrita na planilha
novo_mes <- read_sheet(gsheet_url, sheet = "mes atual") %>%
  mutate(
    valor = as.double(valor)
  ) %>%
  # mesmo filtro que você já usava
  filter(!(str_detect(tolower(nome), "transferência recebida") |
             str_detect(tolower(nome), "receita federal") |
             str_detect(tolower(nome), "transferência de saldo nuinvest") |
             (valor < 0 &
                !str_detect(tolower(nome), "transferência enviada") &
                !str_detect(tolower(nome), "débito") &
                !str_detect(tolower(nome), "aplicação rdb") &
                !str_detect(tolower(nome), "pm sao paulo") &
                !str_detect(tolower(nome), "pref mun sao paulo") &
                !str_detect(tolower(nome), "boleto")))) %>%
  mutate(valor = abs(valor))

# aplica o mesmo pré-processamento e vetoriza com o MESMO vocabulário/tfidf
novo_mes$nome2 <- prep(novo_mes$nome)
it_new    <- itoken(novo_mes$nome2, tokenizer = word_tokenizer, progressbar = FALSE)
dtm_new   <- create_dtm(it_new, vectorizer)
X_new_txt <- tfidf$transform(dtm_new)

x_valor_new <- Matrix::Matrix((novo_mes$valor - v_mean) / v_sd, sparse = TRUE)
colnames(x_valor_new) <- "valor_scaled"
X_new <- cbind(X_new_txt, x_valor_new)

novo_mes$grupo <- as.vector(predict(cvfit, X_new, s = "lambda.min", type = "class"))

# nome da aba "M-1/AA nao validado" com cuidado pra janeiro
hoje <- Sys.Date()
m <- as.integer(format(hoje, "%m")) - 1
aa <- as.integer(format(hoje, "%y"))
if (m == 0) { m <- 12; aa <- aa - 1 }
sheet_name <- sprintf("%02d/%02d nao validado", m, aa)

sheet_write(novo_mes, gsheet_url, sheet = sheet_name)

# ==============================
# FIM
# ==============================
