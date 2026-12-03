# ==============================================================================
# LIMPEZA E PRÉ-PROCESSAMENTO DOS DADOS DO UFC STATS
# Entrada : arquivos gerados por ufcstats_scraper.py
#             fights_meta.csv, fighters_ufcstats.csv, fights_stats_long.csv
#           (se houver versões com data/hora no nome, usa a mais recente)
# Saída   : dados_limpos  = 1 linha por luta (KO/TKO), métricas *_Winner / *_Loser
#           log_exclusoes = quantos confrontos saíram em cada passo
# Fluxo   : montar dados_brutos -> Fase 1 -> Fase 2 -> Fase 3 -> Fase 4 -> Fase 5 -> Fase 6
#           (segue os passos 1-14 do arquivo pipeline_de_limpeza_de_dados_ufc.md)
# Extra   : coluna Title_Fight (TRUE = luta por cinturão), criada no passo 8;
#           métricas por round (r1-r5) e, na Fase 5, acurácia na cabeça e vigor
#           (total e por round) do vencedor e do perdedor; proporção do tempo em controle
#           (ctrl_prop*); Fase 6: diferenças Winner - Loser (colunas *_Diff).
#
# Nada é sobrescrito: cada fase gera um objeto novo e os arquivos de saída
# ganham data/hora no nome se já existirem.
# ==============================================================================

library(tidyverse)

# ------------------------------------------------------------------------------
# CONFIGURAÇÕES
# ------------------------------------------------------------------------------
PASTA_DADOS    <- "."     # pasta onde estão os CSVs do scraper
PASTA_SAIDA    <- "."     # pasta onde salvar os resultados
SALVAR_SAIDAS  <- TRUE    # FALSE = só deixa os objetos no R

LBS_PARA_KG    <- 0.453592
POL_PARA_CM    <- 2.54
ID_LUTADOR_NC  <- "f717b6002486f73f"   # passo 9: NCs de lutas revistas (quadruplicatas)

# Se algum destes objetos já existe, para: evita sobrescrever resultados anteriores.
nomes_saida <- c("dados_brutos", "dados_f1", "dados_f2", "dados_f3", "dados_f4", "dados_f5",
                 "dados_limpos", "log_exclusoes", "lutas_excluidas")

ja_existem <- intersect(nomes_saida, ls(envir = globalenv()))
if (length(ja_existem) > 0) {
  stop("Estes objetos já existem e não serão sobrescritos: ",
       paste(ja_existem, collapse = ", "),
       ". Renomeie-os, remova-os com rm() ou reinicie a sessão do R.")
}

weight_levels <- c(
  "Peso-Palha", "Peso-Mosca", "Peso-Galo", "Peso-Pena",
  "Peso-Leve", "Peso Meio-Médio", "Peso-Médio",
  "Peso Meio-Pesado", "Peso-Pesado", "Acima do Limite"
)

classify_weight <- function(weight_kg) {
  dplyr::case_when(
    weight_kg <= round((115 * 0.453592), 1) ~ "Peso-Palha",
    weight_kg <= round((125 * 0.453592), 1) ~ "Peso-Mosca",
    weight_kg <= round((135 * 0.453592), 1) ~ "Peso-Galo",
    weight_kg <= round((145 * 0.453592), 1) ~ "Peso-Pena",
    weight_kg <= round((155 * 0.453592), 1) ~ "Peso-Leve",
    weight_kg <= round((170 * 0.453592), 1) ~ "Peso Meio-Médio",
    weight_kg <= round((185 * 0.453592), 1) ~ "Peso-Médio",
    weight_kg <= round((205 * 0.453592), 1) ~ "Peso Meio-Pesado",
    weight_kg <= round((265 * 0.453592 + 0.1), 1) ~ "Peso-Pesado",
    weight_kg >  round((265 * 0.453592 + 0.1), 1) ~ "Acima do Limite",
    TRUE ~ NA_character_
  )
}

# Métricas por luta (tabela fights_stats_long, escopo "total")
COL_STATS <- c("kd", "sig_str_landed", "sig_str_att", "total_str_landed", "total_str_att",
               "td_landed", "td_att", "sub_att", "rev", "ctrl_seg",
               "head_landed", "head_att", "body_landed", "body_att", "leg_landed", "leg_att",
               "distance_landed", "distance_att", "clinch_landed", "clinch_att",
               "ground_landed", "ground_att")

# Atributos do lutador (tabela fighters_ufcstats)
COL_ATRIBUTOS   <- c("Weight_lbs", "SLpm", "Str_Acc", "SApM", "Str_Def",
                     "TD_avg", "TD_acc", "TD_def", "Sub_Avg")

COL_STATS_ROUND <- as.vector(outer(COL_STATS, 1:5, function(m, r) paste0(m, "_r", r)))

COL_NUMERICAS   <- c(COL_STATS, COL_STATS_ROUND, COL_ATRIBUTOS)

# Gênero pelo nome do bout (passo 7): divisões que existem para homens e que, no UFCStats, só
# aparecem sem o prefixo "Women's" nos confrontos masculinos. Ficam de fora de propósito:
# Strawweight (não há divisão masculina) e Catch Weight (há lutas femininas em peso casado).
DIVISOES_MASC <- paste0("flyweight|bantamweight|featherweight|lightweight|welterweight|",
                        "middleweight|heavyweight|open weight")
COL_PORCENTAGEM <- c("Str_Acc", "Str_Def", "TD_acc", "TD_def")

# ------------------------------------------------------------------------------
# FUNÇÕES AUXILIARES
# ------------------------------------------------------------------------------
norm_url <- function(x) {
  x <- str_trim(as.character(x))
  x <- str_replace(x, "://ufcstats.com", "://www.ufcstats.com")
  str_remove(x, "/$")
}

# Lê o CSV mais recente cujo nome começa com `prefixo` (ex.: fights_meta.csv ou
# fights_meta_20261112_093000.csv). Tudo entra como texto; a conversão é o passo 1.
ler_ultimo <- function(prefixo, pasta = PASTA_DADOS) {
  padrao <- paste0("^", prefixo, "(_[0-9]{8}_[0-9]{6}(_[0-9]+)?)?\\.csv$")
  arqs <- list.files(pasta, pattern = padrao, full.names = TRUE)
  if (length(arqs) == 0) stop("Não encontrei '", prefixo, "*.csv' em ", normalizePath(pasta))
  arq <- arqs[which.max(file.mtime(arqs))]
  message("Lendo: ", arq)
  read_csv(arq, col_types = cols(.default = col_character()),
           na = c("", "NA"), show_col_types = FALSE, progress = FALSE)
}

salvar_sem_sobrescrever <- function(df, nome, pasta = PASTA_SAIDA) {
  alvo <- file.path(pasta, nome)
  if (file.exists(alvo)) {
    alvo <- file.path(pasta, paste0(tools::file_path_sans_ext(nome), "_",
                                    format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"))
  }
  write_csv(df, alvo, na = "")
  message("Salvo: ", alvo)
  invisible(alvo)
}

# Propaga o gênero pelas lutas (oponentes têm o mesmo gênero) até estabilizar.
# g0: vetor nomeado (nome = link do lutador); pares: Link_A / Link_B distintos.
propagar_genero <- function(g0, pares) {
  g <- g0
  repeat {
    ga <- unname(g[pares$Link_A]); gb <- unname(g[pares$Link_B])
    novo_b <- is.na(gb) & !is.na(ga)
    novo_a <- is.na(ga) & !is.na(gb)
    if (!any(novo_a) && !any(novo_b)) break
    g[pares$Link_B[novo_b]] <- ga[novo_b]
    g[pares$Link_A[novo_a]] <- gb[novo_a]
  }
  g
}

# Passo 1: tira ":" e "%" e espaços; vazio e "--" viram NA; converte para numérico
limpar_num <- function(x) {
  x <- as.character(x) %>% str_remove_all("%") %>% str_remove_all(":") %>% str_squish()
  x[x %in% c("", "--", "---")] <- NA
  suppressWarnings(as.numeric(x))
}

# "5' 11\"" -> 71 polegadas ; "72\"" -> 72 polegadas
altura_pol  <- function(x) {
  m <- str_match(x, "(\\d+)\\s*'\\s*(\\d+)")
  as.numeric(m[, 2]) * 12 + as.numeric(m[, 3])
}
alcance_pol <- function(x) as.numeric(str_extract(x, "[0-9]+(\\.[0-9]+)?"))

fmt <- function(n) formatC(n, format = "d", big.mark = ".", decimal.mark = ",")

# Registro dos confrontos excluídos em cada passo (guardado num ambiente, para
# não criar/sobrescrever objetos globais)
.LOG <- new.env()
.LOG$passos    <- list()
.LOG$excluidas <- list()

registrar_passo <- function(antes, depois, passo, descricao) {
  id_antes  <- unique(antes$Fight_ID)
  id_depois <- unique(depois$Fight_ID)
  excl      <- setdiff(id_antes, id_depois)

  .LOG$passos[[length(.LOG$passos) + 1]] <- tibble(
    passo = passo, descricao = descricao,
    confrontos_antes = length(id_antes),
    confrontos_excluidos = length(excl),
    confrontos_depois = length(id_depois),
    linhas_antes = nrow(antes), linhas_depois = nrow(depois)
  )
  if (length(excl) > 0) {
    .LOG$excluidas[[length(.LOG$excluidas) + 1]] <-
      tibble(Fight_ID = excl, passo = passo, descricao = descricao)
  }
  cat(sprintf("Passo %-3s %s\n          confrontos: %s -> %s | EXCLUÍDOS: %s  (linhas: %s -> %s)\n",
              passo, descricao, fmt(length(id_antes)), fmt(length(id_depois)),
              fmt(length(excl)), fmt(nrow(antes)), fmt(nrow(depois))))
  depois
}

# ------------------------------------------------------------------------------
# MONTAGEM DE dados_brutos A PARTIR DOS CSVs DO SCRAPER
# Formato esperado pelo .md: colunas *_A / *_B, e cada luta aparece 2 vezes
# (uma com cada lutador como A), com WL do ponto de vista de Fighter_A.
# ------------------------------------------------------------------------------
montar_dados_brutos <- function(pasta = PASTA_DADOS) {
  meta <- ler_ultimo("fights_meta", pasta)
  lut  <- ler_ultimo("fighters_ufcstats", pasta)
  est  <- ler_ultimo("fights_stats_long", pasta)

  wl_de <- function(s) {
    s <- str_to_upper(str_trim(s))
    case_when(s == "W" ~ "win", s == "L" ~ "loss", s == "D" ~ "draw",
              s == "NC" ~ "nc", TRUE ~ NA_character_)
  }

  m <- meta %>%
    transmute(
      Fight_URL = norm_url(fight_url),
      Event = event_name,
      Date = parse_date(date, format = "%B %d, %Y", locale = locale("en")),
      Bout = bout,
      Icon_Belt = suppressWarnings(as.integer(icon_belt)),
      Method = method,
      Round = end_round,
      Time = end_time,
      Time_Format = time_format,
      Referee = referee,
      fa = fighter_a, fb = fighter_b,
      la = norm_url(fighter_a_link), lb = norm_url(fighter_b_link),
      sa = fighter_a_status, sb = fighter_b_status
    ) %>%
    filter(!is.na(Fight_URL)) %>%
    distinct(Fight_URL, .keep_all = TRUE)

  ab <- m %>% mutate(Fighter_A = fa, Fighter_B = fb, Link_A = la, Link_B = lb, WL = wl_de(sa))
  ba <- m %>% mutate(Fighter_A = fb, Fighter_B = fa, Link_A = lb, Link_B = la, WL = wl_de(sb))
  lutas <- bind_rows(ab, ba) %>% select(-fa, -fb, -la, -lb, -sa, -sb)

  atributos <- lut %>%
    transmute(Link = norm_url(Link), Stance, DOB = as.Date(DOB),
              Height_raw, Reach_raw, Weight_lbs, SLpm, Str_Acc, SApM, Str_Def,
              TD_avg, TD_acc, TD_def, Sub_Avg) %>%
    distinct(Link, .keep_all = TRUE)

  tot <- est %>%
    filter(escopo == "total") %>%
    transmute(Fight_URL = norm_url(fight_url), Link = norm_url(fighter_link),
              across(any_of(COL_STATS))) %>%
    distinct(Fight_URL, Link, .keep_all = TRUE)

  # Métricas por round: uma coluna por métrica x round (ex.: sig_str_landed_r1). Rounds sem dado
  # (luta mais curta, luta antiga sem estatística por round) ficam NA.
  rd <- est %>%
    filter(escopo == "round") %>%
    mutate(round = suppressWarnings(as.integer(round))) %>%
    filter(round %in% 1:5) %>%
    transmute(Fight_URL = norm_url(fight_url), Link = norm_url(fighter_link), round,
              across(any_of(COL_STATS))) %>%
    distinct(Fight_URL, Link, round, .keep_all = TRUE) %>%
    pivot_wider(names_from = round, values_from = any_of(COL_STATS),
                names_glue = "{.value}_r{round}")
  for (n in setdiff(COL_STATS_ROUND, names(rd))) rd[[n]] <- NA_character_
  tot <- full_join(tot, rd, by = c("Fight_URL", "Link"))

  lado <- function(df, s, chaves) {
    df %>% rename_with(~ paste0(.x, "_", s), .cols = -all_of(chaves))
  }

  lutas %>%
    left_join(atributos %>% lado("A", "Link") %>% rename(Link_A = Link), by = "Link_A") %>%
    left_join(atributos %>% lado("B", "Link") %>% rename(Link_B = Link), by = "Link_B") %>%
    left_join(tot %>% lado("A", c("Fight_URL", "Link")) %>% rename(Link_A = Link),
              by = c("Fight_URL", "Link_A")) %>%
    left_join(tot %>% lado("B", c("Fight_URL", "Link")) %>% rename(Link_B = Link),
              by = c("Fight_URL", "Link_B"))
}

# ==============================================================================
# FASE 1: SANITIZAÇÃO E CONVERSÃO DE UNIDADES (passos 1-3)
# O scraper já grava porcentagens em proporção e peso/altura/alcance em kg/cm.
# Para não converter duas vezes, o peso, a altura e o alcance são recalculados a
# partir das unidades originais (lbs, pés/polegadas) e as porcentagens só são
# divididas por 100 se ainda estiverem em escala 0-100.
# Nenhuma luta é excluída nesta fase.
# ==============================================================================
fase1_sanitizacao <- function(df) {
  cat("\n=== FASE 1: Sanitização e conversão de unidades ===\n")

  nomes    <- names(df)
  cols_num <- nomes[str_detect(nomes, "_[AB]$") & str_remove(nomes, "_[AB]$") %in% COL_NUMERICAS]

  # Passo 1
  df <- df %>% mutate(across(all_of(cols_num), limpar_num), Round = limpar_num(Round))
  cat(sprintf("Passo 1   %d colunas convertidas para numérico (':', '%%' e espaços removidos)\n",
              length(cols_num) + 1))

  # Passo 2
  for (b in COL_PORCENTAGEM) {
    ca <- paste0(b, "_A"); cb <- paste0(b, "_B")
    mx <- suppressWarnings(max(c(df[[ca]], df[[cb]]), na.rm = TRUE))
    if (is.finite(mx) && mx > 1) {
      df[[ca]] <- df[[ca]] / 100
      df[[cb]] <- df[[cb]] / 100
      acao <- "convertida para proporção (÷100)"
    } else {
      acao <- "já estava em proporção (0-1); mantida"
    }
    cat(sprintf("Passo 2   %-8s %s\n", b, acao))
  }

  # Passo 3
  df <- df %>%
    mutate(
      Weight_kg_A = Weight_lbs_A * LBS_PARA_KG,
      Weight_kg_B = Weight_lbs_B * LBS_PARA_KG,
      Height_cm_A = altura_pol(Height_raw_A) * POL_PARA_CM,
      Height_cm_B = altura_pol(Height_raw_B) * POL_PARA_CM,
      Reach_cm_A  = alcance_pol(Reach_raw_A) * POL_PARA_CM,
      Reach_cm_B  = alcance_pol(Reach_raw_B) * POL_PARA_CM
    ) %>%
    select(-Height_raw_A, -Height_raw_B, -Reach_raw_A, -Reach_raw_B)
  cat("Passo 3   peso (lbs x 0,453592 -> kg), altura e alcance (pol x 2,54 -> cm)\n")

  df
}

# ==============================================================================
# FASE 2: IMPUTAÇÃO E CLASSIFICAÇÃO DOS LUTADORES (passos 4-7)
# Executada antes de qualquer filtro, para usar o histórico completo.
# Nenhuma luta é excluída nesta fase.
# ==============================================================================
fase2_imputacao_classificacao <- function(df) {
  cat("\n=== FASE 2: Imputação e classificação de lutadores ===\n")

  pesos_por_lutador <- function(d) {
    bind_rows(tibble(Link = d$Link_A, w = d$Weight_kg_A),
              tibble(Link = d$Link_B, w = d$Weight_kg_B)) %>%
      filter(!is.na(Link))
  }
  n_sem_peso <- function(d) {
    pesos_por_lutador(d) %>% group_by(Link) %>% summarise(sem = all(is.na(w)), .groups = "drop") %>%
      pull(sem) %>% sum()
  }

  # Passo 4: propaga o peso válido para todos os registros do mesmo lutador
  sem_antes <- n_sem_peso(df)
  peso_ref <- pesos_por_lutador(df) %>% filter(!is.na(w)) %>% distinct(Link, .keep_all = TRUE)
  peso_ref <- setNames(peso_ref$w, peso_ref$Link)

  preencher_A <- is.na(df$Weight_kg_A) & !is.na(unname(peso_ref[df$Link_A]))
  preencher_B <- is.na(df$Weight_kg_B) & !is.na(unname(peso_ref[df$Link_B]))
  df <- df %>%
    mutate(Weight_kg_A = coalesce(Weight_kg_A, unname(peso_ref[Link_A])),
           Weight_kg_B = coalesce(Weight_kg_B, unname(peso_ref[Link_B])))
  cat(sprintf("Passo 4   registros de peso preenchidos: %s | lutadores sem peso: %s -> %s\n",
              fmt(sum(preencher_A) + sum(preencher_B)), fmt(sem_antes), fmt(n_sem_peso(df))))

  # Passo 5: categoria de peso. O peso é arredondado a 1 casa antes de classificar, porque os
  # limites de classify_weight() já são arredondados (sem isso, 155 lbs = 70,3068 kg > 70,3 kg
  # cairia em Meio-Médio em vez de Peso-Leve).
  df <- df %>%
    mutate(weight_class_A = factor(classify_weight(round(Weight_kg_A, 1)), levels = weight_levels),
           weight_class_B = factor(classify_weight(round(Weight_kg_B, 1)), levels = weight_levels))
  cat("Passo 5   weight_class_A e weight_class_B criadas\n")

  # Passo 6: tipo de confronto por peso (NA se algum dos pesos for desconhecido)
  df <- df %>%
    mutate(Weight_Matchup = case_when(
      is.na(weight_class_A) | is.na(weight_class_B) ~ NA_character_,
      weight_class_A == weight_class_B ~ "Paired_Weight",
      TRUE ~ "Open_Weight"
    ))
  cat(sprintf("Passo 6   Weight_Matchup: %s\n",
              paste(names(table(df$Weight_Matchup, useNA = "ifany")),
                    fmt(as.integer(table(df$Weight_Matchup, useNA = "ifany"))),
                    sep = " = ", collapse = " | ")))

  # Passo 7: gênero
  #   Female: lutou em confronto "Women's ..."
  #   Male  : (a) peso acima de 145 lbs  ou  (b) lutou em divisão masculina sem "Women's" no nome
  #           do bout (DIVISOES_MASC). Female (rótulo "Women's") sempre prevalece.
  #   Depois, propaga pelas lutas (mesmo gênero entre oponentes) até estabilizar.
  #   Quem continuar sem evidência fica NA (não é classificado como Male).
  limite_145 <- round(145 * LBS_PARA_KG, 1)
  limite_115 <- round(115 * LBS_PARA_KG, 1)
  eh_fem     <- str_detect(df$Bout, regex("women", ignore_case = TRUE)) %in% TRUE
  links_fem  <- unique(c(df$Link_A[eh_fem], df$Link_B[eh_fem]))
  links_masc_peso <- names(peso_ref)[round(peso_ref, 1) > limite_145]
  conflito   <- intersect(links_fem, links_masc_peso)

  eh_masc_bout <- !eh_fem & (str_detect(df$Bout, regex(DIVISOES_MASC, ignore_case = TRUE)) %in% TRUE)
  links_masc_bout <- unique(c(df$Link_A[eh_masc_bout], df$Link_B[eh_masc_bout]))

  # Checagens de consistência da regra do nome do bout:
  #  (1) lutador com bout "Women's" em algum lugar e bout "masculino" em outro;
  #  (2) lutador "masculino" pelo bout com peso de até 115 lbs (limite do peso-palha feminino).
  contrad_1 <- intersect(links_masc_bout, links_fem)
  contrad_2 <- links_masc_bout[round(unname(peso_ref[links_masc_bout]), 1) <= limite_115 &
                                 !is.na(unname(peso_ref[links_masc_bout]))]
  links_masc_bout <- setdiff(links_masc_bout, c(links_fem, contrad_2))
  links_masc      <- setdiff(union(links_masc_peso, links_masc_bout), links_fem)

  todos <- unique(na.omit(c(df$Link_A, df$Link_B)))
  pares <- df %>% filter(!is.na(Link_A), !is.na(Link_B)) %>% distinct(Link_A, Link_B)
  g_base <- setNames(rep(NA_character_, length(todos)), todos)
  g_base[links_fem]  <- "Female"
  g_base[setdiff(links_masc_peso, links_fem)] <- "Male"
  g <- g_base
  g[links_masc] <- "Male"

  na_sem_bout <- sum(is.na(propagar_genero(g_base, pares)))
  g <- propagar_genero(g, pares)

  df <- df %>%
    mutate(Gender_A = unname(g[Link_A]),
           Gender_B = unname(g[Link_B]),
           Gender   = coalesce(Gender_A, Gender_B))
  n_div <- df %>% filter(!is.na(Gender_A), !is.na(Gender_B), Gender_A != Gender_B) %>%
    distinct(Fight_URL) %>% nrow()
  cat(sprintf("Passo 7   gênero: Female = %s, Male = %s, sem gênero (NA) = %s lutadores\n",
              fmt(sum(g == "Female", na.rm = TRUE)), fmt(sum(g == "Male", na.rm = TRUE)),
              fmt(sum(is.na(g)))))
  cat(sprintf("          lutadores sem gênero: %s (só peso + 'Women's') -> %s (com o nome do bout)\n",
              fmt(na_sem_bout), fmt(sum(is.na(g)))))
  cat(sprintf(paste0("          checagem do nome do bout: %d lutador(es) com 'Women's' e bout masculino ",
                     "(ficaram Female); %d 'masculino(s)' com peso <= 115 lbs (ficaram sem evidência)\n"),
              length(contrad_1), length(contrad_2)))
  if (length(conflito) > 0) {
    cat(sprintf("          ATENÇÃO: %d lutador(es) com 'Women's' e peso > 145 lbs (ficaram Female)\n",
                length(conflito)))
  }
  if (n_div > 0) cat(sprintf("          ATENÇÃO: %d luta(s) com gêneros diferentes entre A e B\n", n_div))

  df
}

# ==============================================================================
# FASE 3: REGRAS DE NEGÓCIO E FILTRAGEM DE CONFRONTOS (passos 8-11)
# Todo passo informa quantos CONFRONTOS (Fight_ID distintos) foram excluídos.
# ==============================================================================
fase3_filtragem <- function(df) {
  cat("\n=== FASE 3: Regras de negócio e filtragem de confrontos ===\n")

  # Passo 8: Fight_ID (link da luta; se faltar, data + IDs ordenados dos lutadores)
  id_de <- function(url) str_extract(url, "[0-9a-f]{16}$")
  df <- df %>%
    mutate(Fight_ID = coalesce(
      Fight_URL,
      paste(Date, pmin(id_de(Link_A), id_de(Link_B)), pmax(id_de(Link_A), id_de(Link_B)), sep = "_")
    ))
  n_ne2 <- df %>% count(Fight_ID) %>% filter(n != 2) %>% nrow()
  if (n_ne2 > 0) cat(sprintf("ATENÇÃO: %d Fight_ID não aparecem exatamente 2 vezes.\n", n_ne2))

  # Extra: luta por cinturão (ícone de cinturão do UFCStats ou "Title" no nome do bout)
  df <- df %>%
    mutate(Title_Fight = coalesce(Icon_Belt == 1L, FALSE) |
             coalesce(str_detect(Bout, regex("title", ignore_case = TRUE)), FALSE)) %>%
    select(-Icon_Belt)

  df <- registrar_passo(df, df, "8", "Fight_ID criado; Title_Fight criada (ponto de partida)")
  cat(sprintf("          lutas por cinturão: %s de %s\n",
              fmt(n_distinct(df$Fight_ID[df$Title_Fight])), fmt(n_distinct(df$Fight_ID))))

  # Passo 9a: NCs de lutas revistas (quadruplicatas)
  df <- df %>%
    filter(!(WL %in% "nc" & (str_detect(Link_A, ID_LUTADOR_NC) | str_detect(Link_B, ID_LUTADOR_NC)))) %>%
    registrar_passo(df, ., "9a", paste0("NC de lutas revistas do lutador ", ID_LUTADOR_NC))

  # Passo 9b: mantém só vitória/derrota definida (exclui draw, nc e WL ausente)
  df <- df %>%
    filter(WL %in% c("win", "loss")) %>%
    registrar_passo(df, ., "9b", "resultado indefinido (draw, nc ou WL ausente)")

  # Passo 10: duração
  df <- df %>%
    mutate(
      time_last_round_sec = as.numeric(str_extract(Time, "^[0-9]+")) * 60 +
                            as.numeric(str_extract(Time, "(?<=:)[0-9]+")),
      fight_duration_sec  = (Round - 1) * 300 + time_last_round_sec
    )
  df <- df %>%
    filter(!is.na(fight_duration_sec)) %>%
    registrar_passo(df, ., "10a", "sem Round/Time válidos (duração não calculável)")
  df <- df %>%
    filter(Round <= 5, time_last_round_sec <= 300, fight_duration_sec <= 1500) %>%
    registrar_passo(df, ., "10b", "fora das regras modernas (>5 rounds, round >300 s ou luta >1500 s)")

  # Passo 11: só KO/TKO (exato; "TKO - Doctor's Stoppage" é outro método no UFCStats e sai aqui)
  metodos_fora <- df %>%
    distinct(Fight_ID, Method) %>%
    mutate(Method = coalesce(str_squish(Method), "(ausente)")) %>%
    filter(Method != "KO/TKO") %>%
    count(Method, sort = TRUE)
  df <- df %>%
    filter(str_squish(Method) == "KO/TKO") %>%
    registrar_passo(df, ., "11", "método diferente de KO/TKO")
  cat("          métodos excluídos: ",
      paste0(metodos_fora$Method, " = ", fmt(metodos_fora$n), collapse = " | "), "\n", sep = "")

  # Passo 11b: exclui confrontos em que o peso de algum lutador é desconhecido (Weight_Matchup = NA).
  # Em geral, o UFCStats não informa o peso desses lutadores ("--") ou a página não foi raspada.
  df %>%
    filter(!is.na(Weight_Matchup)) %>%
    registrar_passo(df, ., "11b", "peso de algum lutador desconhecido (Weight_Matchup = NA)")
}

# ==============================================================================
# FASE 4: REESTRUTURAÇÃO VENCEDOR vs. PERDEDOR (passos 12-14)
# ==============================================================================
fase4_reestruturacao <- function(df) {
  cat("\n=== FASE 4: Reestruturação (Winner vs. Loser) e taxas por segundo ===\n")

  # Passo 12: TD_avg e Sub_Avg são por 15 min (900 s) -> taxa por segundo e volume esperado na luta
  df <- df %>%
    mutate(
      TD_avg_sec_A  = TD_avg_A  / 900,  TD_avg_sec_B  = TD_avg_B  / 900,
      Sub_Avg_sec_A = Sub_Avg_A / 900,  Sub_Avg_sec_B = Sub_Avg_B / 900,
      TD_exp_A  = TD_avg_sec_A  * fight_duration_sec, TD_exp_B  = TD_avg_sec_B  * fight_duration_sec,
      Sub_exp_A = Sub_Avg_sec_A * fight_duration_sec, Sub_exp_B = Sub_Avg_sec_B * fight_duration_sec
    )
  cat("Passo 12  TD_avg_sec_*, Sub_Avg_sec_* (÷900) e TD_exp_*, Sub_exp_* (x duração) criadas\n")

  # Passo 13: *_A / *_B -> *_Winner / *_Loser
  venceu_A <- df$WL == "win"
  bases <- names(df) %>% str_subset("_A$") %>% str_remove("_A$")
  bases <- setdiff(bases[paste0(bases, "_B") %in% names(df)], "Fighter")

  col_w <- map(bases, ~ if_else(venceu_A, df[[paste0(.x, "_A")]], df[[paste0(.x, "_B")]]))
  col_l <- map(bases, ~ if_else(venceu_A, df[[paste0(.x, "_B")]], df[[paste0(.x, "_A")]]))
  names(col_w) <- paste0(bases, "_Winner")
  names(col_l) <- paste0(bases, "_Loser")

  df <- df %>%
    mutate(Winner = if_else(venceu_A, Fighter_A, Fighter_B),
           Loser  = if_else(venceu_A, Fighter_B, Fighter_A)) %>%
    select(-ends_with("_A"), -ends_with("_B"), -WL) %>%
    bind_cols(as_tibble(col_w), as_tibble(col_l)) %>%
    relocate(any_of(c("Fight_ID", "Fight_URL", "Date", "Event", "Bout", "Title_Fight",
                      "Winner", "Loser", "Gender", "Weight_Matchup", "Method", "Round",
                      "Time", "time_last_round_sec", "fight_duration_sec")))
  cat(sprintf("Passo 13  Winner/Loser criados; %d métricas reestruturadas para *_Winner / *_Loser\n",
              length(bases)))

  # Passo 14: 1 linha por luta
  df %>%
    distinct(Fight_ID, .keep_all = TRUE) %>%
    registrar_passo(df, ., "14", "duplicatas A/B removidas (1 linha por luta)")
}

# ==============================================================================
# FASE 5: ACURÁCIA NA CABEÇA E VIGOR (extras; não excluem lutas)
# Para vencedor e perdedor, na luta toda e em cada round (r1-r5):
#   head_acc*          = head_landed / head_att                (proporção 0-1; NA se não houve tentativa)
#   vigor_sig_landed*  = golpes significativos acertados / segundo
#   vigor_sig_att*     = tentativas de golpes significativos / segundo
#   ctrl_prop*         = tempo em controle / duração (luta toda ou round); proporção 0-1
# (as tentativas já incluem os golpes acertados, por isso não são somadas)
# Duração: fight_duration_sec na luta toda; round_dur_rK por round (300 s nos rounds completos
# e time_last_round_sec no round final; NA depois do fim da luta).
# ==============================================================================
fase5_acuracia_e_vigor <- function(df) {
  cat("\n=== FASE 5: Acurácia na cabeça e vigor (vencedor e perdedor) ===\n")
  razao   <- function(num, den) if_else(den > 0, num / den, NA_real_)
  escopos <- c("", paste0("_r", 1:5))

  for (k in 1:5) {
    df[[paste0("round_dur_r", k)]] <- case_when(
      k <  df$Round ~ 300,
      k == df$Round ~ df$time_last_round_sec,
      TRUE ~ NA_real_
    )
  }

  for (p in c("Winner", "Loser")) {
    for (s in escopos) {
      dur <- if (s == "") df$fight_duration_sec else df[[paste0("round_dur", s)]]
      df[[paste0("head_acc", s, "_", p)]] <-
        razao(df[[paste0("head_landed", s, "_", p)]], df[[paste0("head_att", s, "_", p)]])
      df[[paste0("vigor_sig_landed", s, "_", p)]] <- razao(df[[paste0("sig_str_landed", s, "_", p)]], dur)
      df[[paste0("vigor_sig_att", s, "_", p)]]    <- razao(df[[paste0("sig_str_att", s, "_", p)]], dur)
      df[[paste0("ctrl_prop", s, "_", p)]]        <- razao(df[[paste0("ctrl_seg", s, "_", p)]], dur)
    }
  }

  sem_round <- sum(is.na(df$sig_str_landed_r1_Winner) & is.na(df$sig_str_landed_r1_Loser))
  df <- registrar_passo(df, df, "15", "head_acc, vigor_sig_landed, vigor_sig_att e ctrl_prop (total e r1-r5; Winner/Loser)")
  cat(sprintf("          lutas sem métricas por round (r1 ausente): %s de %s\n",
              fmt(sem_round), fmt(nrow(df))))
  df
}

# ==============================================================================
# FASE 6: DIFERENÇAS ENTRE VENCEDOR E PERDEDOR (extras; não excluem lutas)
# Para toda métrica numérica que existe como <metrica>_Winner e <metrica>_Loser
# (luta toda e por round r1-r5, atributos físicos, taxas por segundo, head_acc,
# vigor_*, ctrl_prop etc.) cria <metrica>_Diff = <metrica>_Winner - <metrica>_Loser.
# Sempre vencedor - perdedor; NA se qualquer um dos dois for NA.
# Ex.: ctrl_prop_r2_Diff, ctrl_seg_r3_Diff, head_acc_Diff, vigor_sig_att_r1_Diff.
# ==============================================================================
fase6_diferencas <- function(df) {
  cat("\n=== FASE 6: Diferenças Winner - Loser (colunas *_Diff) ===\n")
  bases <- names(df) %>% str_subset("_Winner$") %>% str_remove("_Winner$")
  bases <- bases[paste0(bases, "_Loser") %in% names(df)]
  eh_num <- map_lgl(bases, ~ is.numeric(df[[paste0(.x, "_Winner")]]) &&
                             is.numeric(df[[paste0(.x, "_Loser")]]))
  bases <- bases[eh_num]

  dif <- map(bases, ~ df[[paste0(.x, "_Winner")]] - df[[paste0(.x, "_Loser")]])
  names(dif) <- paste0(bases, "_Diff")
  df <- bind_cols(df, as_tibble(dif))

  cat(sprintf("Passo 16  %d colunas *_Diff criadas (Winner - Loser)\n", length(bases)))
  registrar_passo(df, df, "16", "diferenças Winner - Loser (colunas *_Diff)")
}

# ==============================================================================
# EXECUÇÃO
# ==============================================================================
dados_brutos <- montar_dados_brutos()
dados_f1     <- fase1_sanitizacao(dados_brutos)
dados_f2     <- fase2_imputacao_classificacao(dados_f1)
dados_f3     <- fase3_filtragem(dados_f2)
dados_f4     <- fase4_reestruturacao(dados_f3)
dados_f5     <- fase5_acuracia_e_vigor(dados_f4)
dados_limpos <- fase6_diferencas(dados_f5)

log_exclusoes   <- bind_rows(.LOG$passos)
lutas_excluidas <- bind_rows(.LOG$excluidas)

cat("\n=== RESUMO DAS EXCLUSÕES (em confrontos) ===\n")
print(log_exclusoes %>% select(passo, descricao, confrontos_antes, confrontos_excluidos, confrontos_depois),
      n = Inf, width = Inf)
cat(sprintf("\nTotal excluído: %s confrontos | Restaram: %s confrontos (%s linhas)\n",
            fmt(sum(log_exclusoes$confrontos_excluidos)), fmt(n_distinct(dados_limpos$Fight_ID)),
            fmt(nrow(dados_limpos))))
cat(sprintf("Lutas por cinturão no resultado final: %s\n", fmt(sum(dados_limpos$Title_Fight))))
cat(sprintf("Lutas com gênero não identificado (NA) no resultado final: %s\n",
            fmt(sum(is.na(dados_limpos$Gender)))))

# as duas lutas NA são entre mulheres:
dados_limpos <- dados_limpos %>%
  mutate(Gender = replace_na(Gender, "Female"))

if (SALVAR_SAIDAS) {
  salvar_sem_sobrescrever(dados_limpos,    "ufc_dados_limpos.csv")
  salvar_sem_sobrescrever(log_exclusoes,   "ufc_log_exclusoes.csv")
  salvar_sem_sobrescrever(lutas_excluidas, "ufc_lutas_excluidas.csv")
}
