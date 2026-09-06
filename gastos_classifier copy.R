# ==============================================================================
# CLASSIFICADOR DE GASTOS - Rodrigo & Marina
# Modelo: Lookup table (merchants recorrentes) + TF-IDF/char-ngrams -> glmnet
# Versão: 3.0  |  Alvo: >= 90% de acurácia
# ==============================================================================

# ==============================================================================
# 0) CONFIGURAÇÕES CENTRALIZADAS
# ==============================================================================

CFG <- list(

  # --- Google Sheets ---
  gsheet_url    = "https://docs.google.com/spreadsheets/d/1g7Csdh6OG1SPz_nWkJtKJdtqITdMffOpZkF-i4cbN-s/edit",
  aba_mes_atual = "mes atual",

  # --- Caminhos dos CSVs do mês corrente ---
  arquivos = list(
    conta_rodrigo  = "dados/202607ExtratoContaRodrigo.csv",
    cartao_rodrigo = "dados/202607ExtratoCartaoRodrigo.csv",
    conta_marina   = "dados/202607ExtratoContaMarina.csv",
    cartao_marina  = "dados/202607ExtratoCartaoMarina.csv"
  ),

  # --- Persistência do modelo ---
  modelo_path = "modelo/classificador_gastos.rds",

  # --- Treinamento ---
  seed          = 42,
  prop_treino   = 0.85,
  nfolds_cv     = 10,
  alpha         = 0.9,   # Elastic Net (mais estável que Lasso puro)
  thresh        = 1e-5,  # critério de convergência relaxado

  # --- Features de texto ---
  ngram_max      = 2L,   # word n-grams: 1=unigrama, 2=bigrama
  term_count_min = 2,
  doc_prop_max   = 0.90,

  # --- Character n-grams (NOVO - ajuda com nomes truncados/abreviados) ---
  usar_char_ngrams  = TRUE,
  char_ngram_min    = 3L,   # tamanho mínimo do char-ngram (ex: "mcd")
  char_ngram_max    = 4L,   # tamanho máximo (ex: "mcdo")
  char_term_min     = 3,    # mínimo de ocorrências no vocabulário de chars

  # --- Lookup table (NOVO - memoriza merchants recorrentes) ---
  #     Se um merchant apareceu >= lookup_min_oc vezes no histórico
  #     e >= lookup_min_conf das vezes estava no mesmo grupo,
  #     usa o lookup diretamente (sem ML).
  lookup_min_oc    = 3,     # mínimo de ocorrências para entrar na tabela
  lookup_min_conf  = 0.85,  # mínimo de consistência (85% das vezes no mesmo grupo)

  # --- Predição ---
  confianca_min = 0.50,  # abaixo disso -> marcado como "⚠ revisar"

  # --- Correções de grupo (typos no histórico) ---
  correcoes_grupo = c("lusho" = "lushu"),

  # --- Grupos a ignorar ---
  grupos_ignorar = c("novo"),

  # --- Filtros de exclusão ---
  excluir_sempre = c(
    "transferência recebida",
    "receita federal",
    "transferência de saldo nuinvest"
  ),

  # --- Ajuste de parcelas ---
  ajuste_parcelas = list(
    list(regex = "Arezzo Shopping Pampl.*Parcela",  divisor = 6),
    list(regex = "Yp Tennis Station Shop.*Parcela", divisor = 6)
  ),

  # --- Padding extra no Sheets ---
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
  message("Instalando: ", paste(to_install, collapse = ", "))
  install.packages(to_install, dependencies = TRUE)
}
suppressPackageStartupMessages(lapply(pkgs, library, character.only = TRUE))
set.seed(CFG$seed)

# ==============================================================================
# 2) FUNÇÕES UTILITÁRIAS
# ==============================================================================

# --- Leitura de extrato de CONTA CORRENTE
ler_conta <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    clean_names() %>%
    filter(!str_detect(descricao, regex("Pagamento de fatura", ignore_case = TRUE))) %>%
    mutate(data  = dmy(data), grupo = "", valor = valor * -1) %>%
    filter(valor > 0) %>%
    select(data, nome = descricao, grupo, valor)
}

# --- Leitura de extrato de CARTÃO DE CRÉDITO
ler_cartao <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    clean_names() %>%
    mutate(grupo = "", amount = as.numeric(str_replace(amount, ",", "."))) %>%
    filter(amount > 0) %>%
    select(data = date, nome = title, grupo, valor = amount)
}

# --- Normalização de merchant para lookup
#     Mais agressiva que prep_texto: remove localização, prefixos de pagamento
#     e reduz variantes do mesmo establishment a uma forma canônica.
normalizar_merchant <- function(x) {
  x %>%
    str_to_lower() %>%
    stri_trans_general("Latin-ASCII") %>%
    # Remove prefixos comuns de transações brasileiras
    str_remove_all(regex(
      "^(pix\\s*[\\*\\-]?\\s*|compra\\s+|debito\\s+|pagamento\\s+|estab\\s+|ifood\\s*\\*\\s*)",
      ignore_case = TRUE)) %>%
    # Remove sufixos de localização: " sp", " rj", " sao paulo", códigos de 5+ dígitos
    str_remove_all(regex(
      "(\\s+(sp|rj|mg|rs|pr|sc|ba|go|df|pe|ce|am|pa|mt|ms|es|al|pi|rn|pb|se|ro|ac|ap|rr|to)\\b|\\s+sao paulo|\\s+rio de janeiro|\\s+belo horizonte|\\s+curitiba|\\s+porto alegre|\\s+brasilia|\\s+\\d{5,})",
      ignore_case = TRUE)) %>%
    # Normaliza espaços em nomes de redes conhecidas
    str_replace_all("mc\\s*donalds?", "mcdonalds") %>%
    str_replace_all("i\\s*food",      "ifood") %>%
    str_replace_all("rappi\\s*",      "rappi") %>%
    str_replace_all("uber\\s*eats",   "ubereats") %>%
    # Remove números soltos e pontuação residual
    str_replace_all("[^a-z\\s]", " ") %>%
    str_squish()
}

# --- Pré-processamento para TF-IDF (preserva NUM como token)
prep_texto <- function(x) {
  x %>%
    str_to_lower() %>%
    stri_trans_general("Latin-ASCII") %>%
    str_replace_all("\\b\\d+\\b", "NUM") %>%
    str_replace_all("[^a-z\\s]", " ") %>%
    str_squish()
}

# --- Tokenizador de character n-grams
char_ngram_tokenizer <- function(ngram_min, ngram_max) {
  function(x) {
    lapply(x, function(s) {
      chars <- strsplit(str_replace_all(s, "\\s+", "_"), "")[[1]]
      if (length(chars) < ngram_min) return(character(0))
      n_range <- ngram_min:min(ngram_max, length(chars))
      unlist(lapply(n_range, function(n) {
        sapply(seq_len(length(chars) - n + 1), function(i) {
          paste(chars[i:(i + n - 1)], collapse = "")
        })
      }))
    })
  }
}

# --- Extração de parcela (num e total)
extrair_parcela <- function(nome) {
  parcela_num   <- as.numeric(str_match(nome, regex("parcela\\s+(\\d+)/\\d+",  ignore_case = TRUE))[, 2])
  parcela_total <- as.numeric(str_match(nome, regex("parcela\\s+\\d+/(\\d+)", ignore_case = TRUE))[, 2])
  list(
    parcela_num   = replace_na(parcela_num,   0),
    parcela_total = replace_na(parcela_total, 0)
  )
}

# --- Ajuste de parcelas configuradas
ajustar_parcelas <- function(df, ajustes) {
  for (aj in ajustes) {
    df <- df %>%
      mutate(valor = if_else(
        str_detect(nome, regex(aj$regex, ignore_case = TRUE)),
        valor / aj$divisor, valor))
  }
  df
}

# --- Filtro de exclusões
filtrar_exclusoes <- function(df, excluir_sempre) {
  pattern <- paste(excluir_sempre, collapse = "|")
  df %>%
    filter(!str_detect(tolower(nome), regex(pattern, ignore_case = TRUE))) %>%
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

# ==============================================================================
# 3) LOOKUP TABLE  (NOVO — principal ganho de acurácia)
# ==============================================================================

# Constrói a tabela: merchant normalizado -> grupo mais frequente
construir_lookup <- function(df, min_oc = 3, min_conf = 0.85) {
  df %>%
    mutate(nome_norm = normalizar_merchant(nome)) %>%
    group_by(nome_norm, grupo) %>%
    summarise(n = n(), .groups = "drop") %>%
    group_by(nome_norm) %>%
    mutate(
      total     = sum(n),
      confianca = n / total
    ) %>%
    filter(total >= min_oc, confianca >= min_conf) %>%
    slice_max(confianca, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(nome_norm, grupo_lookup = grupo, conf_lookup = confianca, n_lookup = total)
}

# Aplica lookup: retorna df com coluna `grupo_lookup` (NA = não encontrado)
aplicar_lookup <- function(df, lookup_tbl) {
  df %>%
    mutate(nome_norm = normalizar_merchant(nome)) %>%
    left_join(lookup_tbl, by = "nome_norm") %>%
    select(-nome_norm)
}

# ==============================================================================
# 4) FEATURES TF-IDF + CHARACTER N-GRAMS + NUMÉRICAS
# ==============================================================================

construir_features <- function(df,
                               vectorizer      = NULL,
                               tfidf_model     = NULL,
                               char_vectorizer = NULL,
                               char_tfidf      = NULL,
                               v_mean = NULL, v_sd = NULL,
                               cfg = CFG) {

  df$nome2      <- prep_texto(df$nome)
  df$nome_chars <- normalizar_merchant(df$nome)  # base para char-ngrams

  parc              <- extrair_parcela(df$nome)
  df$parcela_num    <- parc$parcela_num
  df$parcela_total  <- parc$parcela_total

  is_treino <- is.null(vectorizer)

  # --- Word TF-IDF ---
  it_word <- itoken(df$nome2, tokenizer = word_tokenizer, progressbar = FALSE)

  if (is_treino) {
    vocab       <- create_vocabulary(it_word, ngram = c(1L, cfg$ngram_max)) %>%
      prune_vocabulary(term_count_min = cfg$term_count_min,
                       doc_proportion_max = cfg$doc_prop_max)
    vectorizer  <- vocab_vectorizer(vocab)
    dtm_word    <- create_dtm(it_word, vectorizer)
    tfidf_model <- TfIdf$new()
    X_word      <- tfidf_model$fit_transform(dtm_word)
  } else {
    dtm_word <- create_dtm(it_word, vectorizer)
    X_word   <- tfidf_model$transform(dtm_word)
  }

  # --- Character n-grams TF-IDF (NOVO) ---
  X_char <- NULL
  if (cfg$usar_char_ngrams) {
    char_tok <- char_ngram_tokenizer(cfg$char_ngram_min, cfg$char_ngram_max)
    it_char  <- itoken(df$nome_chars, tokenizer = char_tok, progressbar = FALSE)

    if (is_treino) {
      vocab_char      <- create_vocabulary(it_char) %>%
        prune_vocabulary(term_count_min = cfg$char_term_min, doc_proportion_max = 0.95)
      char_vectorizer <- vocab_vectorizer(vocab_char)
      dtm_char        <- create_dtm(it_char, char_vectorizer)
      char_tfidf      <- TfIdf$new()
      X_char          <- char_tfidf$fit_transform(dtm_char)
    } else {
      dtm_char <- create_dtm(it_char, char_vectorizer)
      X_char   <- char_tfidf$transform(dtm_char)
    }
  }

  # --- Features numéricas ---
  if (is_treino) {
    v_mean <- mean(df$valor, na.rm = TRUE)
    v_sd   <- sd(df$valor,  na.rm = TRUE)
    if (is.na(v_sd) || v_sd == 0) v_sd <- 1
  }

  num_mat <- cbind(
    valor_scaled  = (df$valor - v_mean) / v_sd,
    valor_log     = log1p(df$valor),
    parcela_num   = df$parcela_num,
    parcela_total = df$parcela_total
  )
  X_num <- Matrix::Matrix(num_mat, sparse = TRUE)

  # --- Concatena tudo ---
  X <- if (!is.null(X_char)) cbind(X_word, X_char, X_num) else cbind(X_word, X_num)

  list(X = X,
       vectorizer      = vectorizer,
       tfidf_model     = tfidf_model,
       char_vectorizer = char_vectorizer,
       char_tfidf      = char_tfidf,
       v_mean          = v_mean,
       v_sd            = v_sd)
}

# ==============================================================================
# 5) DIAGNÓSTICO DE CLASSES  (NOVO)
# ==============================================================================

diagnosticar_classes <- function(dados) {
  dist <- dados %>%
    count(grupo, sort = TRUE) %>%
    mutate(
      pct       = round(100 * n / sum(n), 1),
      alerta    = case_when(
        n < 10  ~ "🔴 poucos exemplos — acurácia pode ser 0%",
        n < 20  ~ "🟡 exemplos limitados — considere agregar ou coletar mais",
        TRUE    ~ "🟢 ok"
      )
    )
  message("\n=== Distribuição de classes no histórico ===")
  print(dist, n = Inf)
  invisible(dist)
}

# ==============================================================================
# 6) ETAPA A — UPLOAD DO MÊS ATUAL
# ==============================================================================

upload_mes_atual <- function(cfg) {
  message("\n=== [A] Upload do mês atual ===")
  gastos <- bind_rows(
    ler_cartao(cfg$arquivos$cartao_rodrigo),
    ler_conta(cfg$arquivos$conta_rodrigo),
    ler_cartao(cfg$arquivos$cartao_marina),
    ler_conta(cfg$arquivos$conta_marina)
  ) %>% arrange(data)

  message(sprintf("  Linhas: %d", nrow(gastos)))
  gs4_auth()
  sheet_write(gastos, cfg$gsheet_url, sheet = cfg$aba_mes_atual)

  range_write(
    cfg$gsheet_url,
    data = as_tibble(matrix(
      NA, nrow = cfg$padding_linhas, ncol = cfg$padding_colunas,
      dimnames = list(NULL, paste0("col", seq_len(cfg$padding_colunas)))
    )),
    sheet = cfg$aba_mes_atual,
    range = cfg$padding_linha_inicio
  )
  message("  Upload concluído.")
  invisible(gastos)
}

# ==============================================================================
# 7) ETAPA B — TREINAMENTO
# ==============================================================================

treinar_modelo <- function(cfg) {
  message("\n=== [B] Treinamento do modelo ===")

  # Lê histórico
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
    mutate(grupo = {
      g <- grupo
      for (errado in names(cfg$correcoes_grupo))
        g <- if_else(g == errado, cfg$correcoes_grupo[[errado]], g)
      g
    }) %>%
    filter(!grupo %in% cfg$grupos_ignorar) %>%
    filter(!is.na(grupo), grupo != "", !is.na(nome)) %>%
    mutate(valor = abs(replace_na(as.double(valor),
                                  median(as.double(valor), na.rm = TRUE))))

  message(sprintf("\n  Registros: %d | Classes: %d", nrow(dados), n_distinct(dados$grupo)))
  diagnosticar_classes(dados)

  # Split estratificado
  set.seed(cfg$seed)
  idx_treino <- sort(unlist(lapply(unique(dados$grupo), function(g) {
    linhas <- which(dados$grupo == g)
    sample(linhas, max(1, floor(cfg$prop_treino * length(linhas))))
  })))
  treino <- dados[ idx_treino, ]
  teste  <- dados[-idx_treino, ]
  message(sprintf("\n  Treino: %d | Teste: %d", nrow(treino), nrow(teste)))

  # Lookup table (treinado com TODOS os dados históricos, não só o split de treino)
  message("\n  Construindo lookup table de merchants...")
  lookup_tbl <- construir_lookup(dados, cfg$lookup_min_oc, cfg$lookup_min_conf)
  message(sprintf("  Merchants na lookup table: %d", nrow(lookup_tbl)))

  # Features
  y_train     <- as.factor(treino$grupo)
  y_test      <- as.factor(teste$grupo)
  feat_treino <- construir_features(treino, cfg = cfg)
  X_train     <- feat_treino$X

  # Modelo
  message(sprintf("\n  Treinando glmnet (%d-fold CV, alpha=%.1f)...", cfg$nfolds_cv, cfg$alpha))
  cvfit <- cv.glmnet(
    x = X_train, y = y_train,
    family           = "multinomial",
    type.multinomial = "ungrouped",
    nfolds           = cfg$nfolds_cv,
    alpha            = cfg$alpha,
    thresh           = cfg$thresh,
    parallel         = FALSE
  )

  # Avaliação no teste
  feat_teste <- construir_features(
    teste,
    vectorizer      = feat_treino$vectorizer,
    tfidf_model     = feat_treino$tfidf_model,
    char_vectorizer = feat_treino$char_vectorizer,
    char_tfidf      = feat_treino$char_tfidf,
    v_mean          = feat_treino$v_mean,
    v_sd            = feat_treino$v_sd,
    cfg             = cfg
  )
  X_test <- feat_teste$X

  pred_class <- as.vector(predict(cvfit, X_test, s = "lambda.min", type = "class"))
  probs      <- predict(cvfit, X_test, s = "lambda.min", type = "response")[,,1]
  confianca  <- apply(probs, 1, max)

  # Aplica lookup no conjunto de teste para medir ganho combinado
  teste_eval <- teste %>%
    aplicar_lookup(lookup_tbl) %>%
    mutate(
      pred_ml   = pred_class,
      conf_ml   = confianca,
      pred_final = if_else(!is.na(grupo_lookup), grupo_lookup, pred_ml),
      acerto     = pred_final == grupo
    )

  acc_ml       <- mean(pred_class == as.character(y_test))
  acc_combinado <- mean(teste_eval$acerto)
  pct_lookup   <- mean(!is.na(teste_eval$grupo_lookup))

  message(sprintf("\n  Acurácia só ML:              %.1f%%", 100 * acc_ml))
  message(sprintf("  Acurácia ML + lookup table:  %.1f%%  (%.1f%% dos casos via lookup)",
                  100 * acc_combinado, 100 * pct_lookup))

  # Acurácia por classe
  acc_classe <- teste_eval %>%
    group_by(grupo) %>%
    summarise(n = n(), acerto = mean(acerto), conf = mean(conf_ml), .groups = "drop") %>%
    arrange(acerto)
  message("\n  Acurácia por classe (pior -> melhor):")
  print(acc_classe, n = Inf)

  # Salva modelo
  modelo <- list(
    cvfit           = cvfit,
    lookup_tbl      = lookup_tbl,
    vectorizer      = feat_treino$vectorizer,
    tfidf_model     = feat_treino$tfidf_model,
    char_vectorizer = feat_treino$char_vectorizer,
    char_tfidf      = feat_treino$char_tfidf,
    v_mean          = feat_treino$v_mean,
    v_sd            = feat_treino$v_sd,
    classes         = levels(y_train),
    acc_ml          = acc_ml,
    acc_combinado   = acc_combinado,
    treinado_em     = Sys.time(),
    cfg_snapshot    = cfg[c("ngram_max","usar_char_ngrams","char_ngram_min","char_ngram_max")]
  )

  dir.create(dirname(cfg$modelo_path), showWarnings = FALSE, recursive = TRUE)
  saveRDS(modelo, cfg$modelo_path)
  message(sprintf("\n  Modelo salvo em: %s", cfg$modelo_path))

  invisible(modelo)
}

# ==============================================================================
# 8) ETAPA C — CLASSIFICAÇÃO DO MÊS ATUAL
# ==============================================================================

classificar_mes_atual <- function(cfg, modelo = NULL) {
  message("\n=== [C] Classificação do mês atual ===")

  if (is.null(modelo)) {
    if (!file.exists(cfg$modelo_path))
      stop("Modelo não encontrado. Execute treinar_modelo() primeiro.")
    modelo <- readRDS(cfg$modelo_path)
    message(sprintf("  Modelo carregado (treinado em %s | acurácia combinada: %.1f%%)",
                    format(modelo$treinado_em, "%d/%m/%Y %H:%M"),
                    100 * modelo$acc_combinado))
  }

  # Lê e filtra
  novo_mes <- read_sheet(cfg$gsheet_url, sheet = cfg$aba_mes_atual) %>%
    mutate(valor = as.double(valor)) %>%
    ajustar_parcelas(cfg$ajuste_parcelas) %>%
    filtrar_exclusoes(cfg$excluir_sempre)

  message(sprintf("  Linhas para classificar: %d", nrow(novo_mes)))

  # --- Lookup first ---
  novo_mes <- aplicar_lookup(novo_mes, modelo$lookup_tbl)
  n_lookup <- sum(!is.na(novo_mes$grupo_lookup))
  message(sprintf("  Resolvidos via lookup table: %d / %d (%.0f%%)",
                  n_lookup, nrow(novo_mes), 100 * n_lookup / nrow(novo_mes)))

  # --- ML para os que não estão no lookup ---
  linhas_ml <- which(is.na(novo_mes$grupo_lookup))
  if (length(linhas_ml) > 0) {
    df_ml <- novo_mes[linhas_ml, ]
    feat  <- construir_features(
      df_ml,
      vectorizer      = modelo$vectorizer,
      tfidf_model     = modelo$tfidf_model,
      char_vectorizer = modelo$char_vectorizer,
      char_tfidf      = modelo$char_tfidf,
      v_mean          = modelo$v_mean,
      v_sd            = modelo$v_sd,
      cfg             = cfg
    )
    pred  <- as.vector(predict(modelo$cvfit, feat$X, s = "lambda.min", type = "class"))
    probs <- predict(modelo$cvfit, feat$X, s = "lambda.min", type = "response")[,,1]
    conf  <- apply(probs, 1, max)

    novo_mes$grupo_ml  <- NA_character_
    novo_mes$conf_ml   <- NA_real_
    novo_mes$grupo_ml[linhas_ml] <- pred
    novo_mes$conf_ml[linhas_ml]  <- conf
  }

  # --- Resultado final ---
  novo_mes <- novo_mes %>%
    mutate(
      grupo     = if_else(!is.na(grupo_lookup), grupo_lookup, grupo_ml),
      confianca = if_else(!is.na(grupo_lookup), conf_lookup,  conf_ml),
      fonte     = if_else(!is.na(grupo_lookup), "lookup", "ml"),
      revisar   = if_else(
        fonte == "ml" & (is.na(confianca) | confianca < cfg$confianca_min),
        "⚠ revisar", "ok"
      )
    ) %>%
    select(-grupo_lookup, -conf_lookup, -n_lookup,
           -any_of(c("grupo_ml", "conf_ml", "nome_norm")))

  n_revisar <- sum(novo_mes$revisar == "⚠ revisar", na.rm = TRUE)
  message(sprintf("  Para revisar manualmente: %d / %d", n_revisar, nrow(novo_mes)))

  # Escreve na planilha
  hoje <- Sys.Date()
  m    <- as.integer(format(hoje, "%m")) - 1
  aa   <- as.integer(format(hoje, "%y"))
  if (m == 0) { m <- 12; aa <- aa - 1 }
  sheet_name <- sprintf("%02d/%02d nao validado", m, aa)

  sheet_write(novo_mes, cfg$gsheet_url, sheet = sheet_name)
  message(sprintf("  Escritos na aba '%s'", sheet_name))

  invisible(novo_mes)
}

# ==============================================================================
# 9) EXECUÇÃO
#    Descomente as etapas desejadas
# ==============================================================================

# gs4_auth()  # <- autentique uma vez por sessão

# ---- A) Sobe os CSVs do mês ----
# upload_mes_atual(CFG)

# ---- B) Retreina (quando tiver histórico novo validado) ----
# modelo <- treinar_modelo(CFG)

# ---- C) Classifica o mês atual ----
# classificar_mes_atual(CFG)

# ---- Pipeline completo ----
# gs4_auth()
# upload_mes_atual(CFG)
# modelo <- treinar_modelo(CFG)
# classificar_mes_atual(CFG, modelo)

# ==============================================================================
# FIM
# ==============================================================================
