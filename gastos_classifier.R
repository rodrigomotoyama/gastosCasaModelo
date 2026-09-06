# ==============================================================================
# CLASSIFICADOR DE GASTOS - Rodrigo & Marina
# Modelo: TF-IDF (uni+bi+trigramas) + features numéricas -> glmnet multinomial
# Versão: 2.0
# ==============================================================================

# ==============================================================================
# 0) CONFIGURAÇÕES CENTRALIZADAS
#    Altere apenas este bloco para adaptar o script ao seu contexto
# ==============================================================================

CFG <- list(

  # --- Google Sheets ---
  gsheet_url = "https://docs.google.com/spreadsheets/d/1g7Csdh6OG1SPz_nWkJtKJdtqITdMffOpZkF-i4cbN-s/edit",
  aba_mes_atual = "mes atual",

  # --- Caminhos dos arquivos CSV do mês ---
  # Substitua os caminhos pelos arquivos do mês corrente
  arquivos = list(
    conta_rodrigo  = "dados/202608ExtratoContaRodrigo.csv",
    cartao_rodrigo = "dados/202608ExtratoCartaoRodrigo.csv",
    conta_marina   = "dados/202608ExtratoContaMarina.csv",
    cartao_marina  = "dados/202608ExtratoCartaoMarina.csv"
  ),

  # --- Modelo ---
  modelo_path      = "modelo/classificador_gastos.rds", # onde salvar/carregar o modelo
  seed             = 42,
  prop_treino      = 0.85,   # proporção do split treino/teste
  nfolds_cv        = 10,     # folds para cross-validation (era 80 - desnecessário)
  confianca_min    = 0.50,   # previsões abaixo disso ficam marcadas como "revisar"
  ngram_max        = 2L,     # 1=unigrama, 2=bigrama, 3=trigrama
  term_count_min   = 2,      # mínimo de ocorrências para entrar no vocabulário
  doc_prop_max     = 0.90,   # remove termos que aparecem em mais de X% dos docs

  # --- Correções de grupo (typos no histórico) ---
  correcoes_grupo = c(
    "lusho" = "lushu"
    # adicione mais conforme necessário: "nome_errado" = "nome_correto"
  ),

  # --- Grupos a ignorar no treinamento ---
  grupos_ignorar = c("novo"),

  # --- Termos que sempre excluem a linha da análise ---
  excluir_sempre = c(
    "transferência recebida",
    "receita federal",
    "transferência de saldo nuinvest"
  ),

  # --- Ajuste de parcelas: divide o valor pelo número de parcelas informado
  #     Formato: list(regex = "...", divisor = N)
  ajuste_parcelas = list(
    list(regex = "Arezzo Shopping Pampl.*Parcela",   divisor = 6),
    list(regex = "Yp Tennis Station Shop.*Parcela",  divisor = 6)
    # Adicione mais lojas conforme necessário
  ),

  # --- Coluna de padding extra no Google Sheets após upload (ajuste se necessário) ---
  padding_linha_inicio = "E301",
  padding_linhas       = 1000,
  padding_colunas      = 10
)

# ==============================================================================
# 1) PACOTES
# ==============================================================================

pkgs <- c("googlesheets4", "dplyr", "tidyr", "stringr", "stringi",
          "readr", "janitor", "lubridate", "text2vec", "glmnet", "Matrix")

to_install <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(to_install)) {
  message("Instalando pacotes: ", paste(to_install, collapse = ", "))
  install.packages(to_install, dependencies = TRUE)
}
suppressPackageStartupMessages(lapply(pkgs, library, character.only = TRUE))

set.seed(CFG$seed)

# ==============================================================================
# 2) FUNÇÕES UTILITÁRIAS
# ==============================================================================

# --- Leitura de extrato de CONTA CORRENTE (Nubank, etc.)
ler_conta <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    clean_names() %>%
    filter(!str_detect(descricao, regex("Pagamento de fatura", ignore_case = TRUE))) %>%
    mutate(
      data  = dmy(data),
      grupo = "",
      valor = valor * -1
    ) %>%
    filter(valor > 0) %>%
    select(data, nome = descricao, grupo, valor)
}

# --- Leitura de extrato de CARTÃO DE CRÉDITO
ler_cartao <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    clean_names() %>%
    mutate(
      grupo  = "",
      amount = as.numeric(str_replace(amount, ",", "."))
    ) %>%
    filter(amount > 0) %>%
    select(data = date, nome = title, grupo, valor = amount)
}

# --- Pré-processamento de texto
#     Diferente da versão anterior: substitui dígitos por NUM em vez de removê-los,
#     preservando sinal útil (ex: "parcela 1" vs "parcela 6")
prep_texto <- function(x) {
  x %>%
    str_to_lower() %>%
    stri_trans_general("Latin-ASCII") %>%          # remove acentos
    str_replace_all("\\b\\d+\\b", "NUM") %>%        # dígitos -> token NUM
    str_replace_all("[^a-z\\s]", " ") %>%           # remove pontuação
    str_squish()
}

# --- Extração de features numéricas de parcela
#     Detecta padrões como "Parcela 2/6" e retorna parcela_num e parcela_total
extrair_parcela <- function(nome) {
  parcela_num   <- as.numeric(str_match(nome, regex("parcela\\s+(\\d+)/\\d+", ignore_case = TRUE))[, 2])
  parcela_total <- as.numeric(str_match(nome, regex("parcela\\s+\\d+/(\\d+)", ignore_case = TRUE))[, 2])
  list(
    parcela_num   = replace_na(parcela_num,   0),
    parcela_total = replace_na(parcela_total, 0)
  )
}

# --- Aplica ajuste de valor para parcelas configuradas
ajustar_parcelas <- function(df, ajustes) {
  for (aj in ajustes) {
    df <- df %>%
      mutate(valor = if_else(
        str_detect(nome, regex(aj$regex, ignore_case = TRUE)),
        valor / aj$divisor,
        valor
      ))
  }
  df
}

# --- Filtro de exclusões para o mês atual
filtrar_exclusoes <- function(df, excluir_sempre) {
  pattern_excluir <- paste(excluir_sempre, collapse = "|")
  df %>%
    filter(
      !str_detect(tolower(nome), regex(pattern_excluir, ignore_case = TRUE))
    ) %>%
    filter(!(
      valor < 0 &
        !str_detect(tolower(nome), "transferência enviada") &
        !str_detect(tolower(nome), "débito|debito") &
        !str_detect(tolower(nome), "aplicação rdb|aplicacao rdb") &
        !str_detect(tolower(nome), "pm sao paulo") &
        !str_detect(tolower(nome), "pref mun sao paulo") &
        !str_detect(tolower(nome), "boleto")
    )) %>%
    mutate(valor = abs(valor))
}

# --- Monta a matriz de features (texto TF-IDF + numéricas)
#     Se `vectorizer` e `tfidf` forem NULL, cria do zero (treino).
#     Se forem fornecidos, reutiliza (teste / scoring).
construir_features <- function(df, vectorizer = NULL, tfidf_model = NULL,
                               v_mean = NULL, v_sd = NULL,
                               ngram_max    = 2L,
                               term_min     = 2,
                               doc_prop_max = 0.9) {
  df$nome2 <- prep_texto(df$nome)

  # --- Parcela features
  parc <- extrair_parcela(df$nome)
  df$parcela_num   <- parc$parcela_num
  df$parcela_total <- parc$parcela_total

  is_treino <- is.null(vectorizer)

  it <- itoken(df$nome2, tokenizer = word_tokenizer, progressbar = FALSE)

  if (is_treino) {
    vocab <- create_vocabulary(it, ngram = c(1L, ngram_max)) %>%
      prune_vocabulary(term_count_min = term_min, doc_proportion_max = doc_prop_max)
    vectorizer  <- vocab_vectorizer(vocab)
    dtm         <- create_dtm(it, vectorizer)
    tfidf_model <- TfIdf$new()
    X_text      <- tfidf_model$fit_transform(dtm)
  } else {
    dtm    <- create_dtm(it, vectorizer)
    X_text <- tfidf_model$transform(dtm)
  }

  # --- Normalização do valor
  if (is_treino) {
    v_mean <- mean(df$valor, na.rm = TRUE)
    v_sd   <- sd(df$valor, na.rm = TRUE)
    if (is.na(v_sd) || v_sd == 0) v_sd <- 1
  }

  # Features numéricas: valor, log(valor+1), parcela_num, parcela_total
  num_feats <- cbind(
    valor_scaled  = (df$valor - v_mean) / v_sd,
    valor_log     = log1p(df$valor),
    parcela_num   = df$parcela_num,
    parcela_total = df$parcela_total
  )
  X_num <- Matrix::Matrix(num_feats, sparse = TRUE)

  X <- cbind(X_text, X_num)

  list(X = X, vectorizer = vectorizer, tfidf_model = tfidf_model,
       v_mean = v_mean, v_sd = v_sd)
}

# ==============================================================================
# 3) ETAPA A — UPLOAD DO MÊS ATUAL PARA O GOOGLE SHEETS
# ==============================================================================

upload_mes_atual <- function(cfg) {
  message("\n=== [A] Upload do mês atual para o Google Sheets ===")

  gastos <- bind_rows(
    ler_cartao(cfg$arquivos$cartao_rodrigo),
    ler_conta(cfg$arquivos$conta_rodrigo),
    ler_cartao(cfg$arquivos$cartao_marina),
    ler_conta(cfg$arquivos$conta_marina)
  ) %>% arrange(data)

  message(sprintf("  Linhas carregadas: %d", nrow(gastos)))

  gs4_auth()
  sheet_write(gastos, cfg$gsheet_url, sheet = cfg$aba_mes_atual)
  message("  Dados escritos na aba '", cfg$aba_mes_atual, "'")

  # Padding extra para fórmulas na planilha (evita sobrescrever fórmulas)
  range_write(
    cfg$gsheet_url,
    data = as_tibble(matrix(
      NA, nrow = cfg$padding_linhas, ncol = cfg$padding_colunas,
      dimnames = list(NULL, paste0("col", seq_len(cfg$padding_colunas)))
    )),
    sheet = cfg$aba_mes_atual,
    range = cfg$padding_linha_inicio
  )

  invisible(gastos)
}

# ==============================================================================
# 4) ETAPA B — TREINAMENTO DO MODELO
# ==============================================================================

treinar_modelo <- function(cfg) {
  message("\n=== [B] Treinamento do modelo ===")

  # --- Leitura do histórico (todas as abas exceto "mes atual")
  sheets     <- setdiff(sheet_names(cfg$gsheet_url), cfg$aba_mes_atual)
  dados_list <- lapply(sheets, function(sh) {
    message("  Lendo aba: ", sh)
    read_sheet(cfg$gsheet_url, sheet = sh)
  })

  dados <- bind_rows(dados_list) %>%
    mutate(
      nome  = as.character(nome),
      valor = suppressWarnings(as.numeric(valor)),
      grupo = str_to_lower(as.character(grupo))
    ) %>%
    # Corrige typos de grupo
    mutate(grupo = {
      g <- grupo
      for (errado in names(cfg$correcoes_grupo)) {
        g <- if_else(g == errado, cfg$correcoes_grupo[[errado]], g)
      }
      g
    }) %>%
    filter(!grupo %in% cfg$grupos_ignorar) %>%
    filter(!is.na(grupo), grupo != "", !is.na(nome)) %>%
    mutate(valor = abs(replace_na(as.double(valor),
                                  median(as.double(valor), na.rm = TRUE))))

  message(sprintf("  Registros históricos: %d | Classes: %d",
                  nrow(dados), n_distinct(dados$grupo)))

  # Mostra distribuição de classes
  dist_classes <- dados %>% count(grupo, sort = TRUE)
  print(dist_classes)

  # --- Split estratificado (garante todas as classes em treino e teste)
  set.seed(cfg$seed)
  idx_lista <- lapply(unique(dados$grupo), function(g) {
    linhas <- which(dados$grupo == g)
    n_treino <- max(1, floor(cfg$prop_treino * length(linhas)))
    sample(linhas, n_treino)
  })
  idx_treino <- sort(unlist(idx_lista))
  treino <- dados[ idx_treino, ]
  teste  <- dados[-idx_treino, ]

  message(sprintf("  Treino: %d | Teste: %d", nrow(treino), nrow(teste)))

  y_train <- as.factor(treino$grupo)
  y_test  <- as.factor(teste$grupo)

  # --- Features de treino
  feat_treino <- construir_features(
    treino,
    ngram_max    = cfg$ngram_max,
    term_min     = cfg$term_count_min,
    doc_prop_max = cfg$doc_prop_max
  )
  X_train     <- feat_treino$X
  vectorizer  <- feat_treino$vectorizer
  tfidf_model <- feat_treino$tfidf_model
  v_mean      <- feat_treino$v_mean
  v_sd        <- feat_treino$v_sd

  # --- Treinamento glmnet com CV
  message(sprintf("  Treinando glmnet (%d-fold CV)...", cfg$nfolds_cv))
  cvfit <- cv.glmnet(
    x = X_train,
    y = y_train,
    family           = "multinomial",
    type.multinomial = "ungrouped",
    nfolds           = cfg$nfolds_cv,
    parallel         = FALSE
  )

  # --- Avaliação no teste
  feat_teste <- construir_features(
    teste,
    vectorizer  = vectorizer,
    tfidf_model = tfidf_model,
    v_mean      = v_mean,
    v_sd        = v_sd
  )
  X_test <- feat_teste$X

  pred_class <- as.vector(predict(cvfit, X_test, s = "lambda.min", type = "class"))
  probs      <- predict(cvfit, X_test, s = "lambda.min", type = "response")[,,1]
  confianca  <- apply(probs, 1, max)

  acc <- mean(pred_class == as.character(y_test))
  message(sprintf("\n  Acurácia geral no holdout: %.1f%%", 100 * acc))

  # Acurácia por classe
  acc_por_classe <- data.frame(
    grupo     = as.character(y_test),
    pred      = pred_class,
    confianca = confianca
  ) %>%
    group_by(grupo) %>%
    summarise(
      n       = n(),
      acerto  = mean(pred == grupo),
      conf_media = mean(confianca),
      .groups = "drop"
    ) %>%
    arrange(acerto)

  message("\n  Acurácia por classe (pior -> melhor):")
  print(acc_por_classe)

  message("\n  Matriz de confusão:")
  print(table(real = y_test, pred = pred_class))

  # --- Empacota tudo para salvar/reutilizar
  modelo <- list(
    cvfit       = cvfit,
    vectorizer  = vectorizer,
    tfidf_model = tfidf_model,
    v_mean      = v_mean,
    v_sd        = v_sd,
    classes     = levels(y_train),
    acc         = acc,
    treinado_em = Sys.time(),
    ngram_max   = cfg$ngram_max
  )

  # Salva em disco
  dir.create(dirname(cfg$modelo_path), showWarnings = FALSE, recursive = TRUE)
  saveRDS(modelo, cfg$modelo_path)
  message(sprintf("\n  Modelo salvo em: %s", cfg$modelo_path))

  invisible(modelo)
}

# ==============================================================================
# 5) ETAPA C — CLASSIFICAÇÃO DO MÊS ATUAL
# ==============================================================================

classificar_mes_atual <- function(cfg, modelo = NULL) {
  message("\n=== [C] Classificação do mês atual ===")

  # Carrega modelo do disco se não fornecido
  if (is.null(modelo)) {
    if (!file.exists(cfg$modelo_path)) {
      stop("Modelo não encontrado em '", cfg$modelo_path,
           "'. Execute treinar_modelo() primeiro.")
    }
    modelo <- readRDS(cfg$modelo_path)
    message(sprintf("  Modelo carregado (treinado em %s, acurácia: %.1f%%)",
                    format(modelo$treinado_em, "%d/%m/%Y %H:%M"),
                    100 * modelo$acc))
  }

  # --- Lê e filtra o mês atual
  novo_mes <- read_sheet(cfg$gsheet_url, sheet = cfg$aba_mes_atual) %>%
    mutate(valor = as.double(valor)) %>%
    ajustar_parcelas(cfg$ajuste_parcelas) %>%
    filtrar_exclusoes(cfg$excluir_sempre)

  message(sprintf("  Linhas para classificar: %d", nrow(novo_mes)))

  # --- Constrói features usando o vocabulário/tfidf do treino
  feat_new <- construir_features(
    novo_mes,
    vectorizer  = modelo$vectorizer,
    tfidf_model = modelo$tfidf_model,
    v_mean      = modelo$v_mean,
    v_sd        = modelo$v_sd
  )
  X_new <- feat_new$X

  # --- Predição com confiança
  pred_class <- as.vector(
    predict(modelo$cvfit, X_new, s = "lambda.min", type = "class")
  )
  probs     <- predict(modelo$cvfit, X_new, s = "lambda.min", type = "response")[,,1]
  confianca <- apply(probs, 1, max)

  novo_mes <- novo_mes %>%
    mutate(
      grupo     = pred_class,
      confianca = round(confianca, 3),
      # Flag visual: previsões incertas ficam marcadas para revisão manual
      revisar   = if_else(confianca < cfg$confianca_min, "⚠ revisar", "ok")
    ) %>%
    select(-any_of("nome2"))  # remove coluna auxiliar se existir

  n_revisar <- sum(novo_mes$revisar == "⚠ revisar")
  message(sprintf("  Previsões para revisar (confiança < %.0f%%): %d / %d",
                  100 * cfg$confianca_min, n_revisar, nrow(novo_mes)))

  # --- Nome da aba: "MM/AA nao validado"
  hoje <- Sys.Date()
  m    <- as.integer(format(hoje, "%m")) - 1
  aa   <- as.integer(format(hoje, "%y"))
  if (m == 0) { m <- 12; aa <- aa - 1 }
  sheet_name <- sprintf("%02d/%02d nao validado", m, aa)

  sheet_write(novo_mes, cfg$gsheet_url, sheet = sheet_name)
  message(sprintf("  Resultados escritos na aba '%s'", sheet_name))

  invisible(novo_mes)
}

# ==============================================================================
# 6) EXECUÇÃO PRINCIPAL
#    Descomente apenas as etapas que deseja rodar em cada sessão
# ==============================================================================

gs4_auth()  # <- autentique uma vez por sessão antes de rodar as etapas abaixo

# ---- A) Sobe os CSVs do mês para o Google Sheets ----
upload_mes_atual(CFG)

# ---- B) Retreina o modelo com todo o histórico ----
        # (rode apenas quando tiver novos dados históricos validados)
modelo <- treinar_modelo(CFG)

# ---- C) Classifica o mês atual e escreve na aba "MM/AA nao validado" ----
        # (pode rodar sem retreinar — usa o modelo salvo em disco)
classificar_mes_atual(CFG)

# ---- Pipeline completo (A + B + C de uma vez) ----
# gs4_auth()
upload_mes_atual(CFG)
modelo <- treinar_modelo(CFG)
classificar_mes_atual(CFG, modelo)

# ==============================================================================
# FIM
# ==============================================================================

