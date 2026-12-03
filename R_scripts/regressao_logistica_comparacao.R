# =====================================================================
#  REGRESSÃO LOGÍSTICA: MÉTRICAS DO ROUND 1 x VITÓRIA (lutas KO/TKO)
#  Comparação entre duas formas de modelar o mesmo problema
# =====================================================================
#
#  O QUE ESTE SCRIPT FAZ
#  ---------------------
#  Ajusta e compara dois modelos bayesianos (brms):
#
#   MODELO A ("individual")
#     1 lutador sorteado por luta. A chance de ele vencer depende só das
#     métricas DELE no R1, mais um efeito aleatório de lutador.
#       Win ~ métricas_do_lutador + (1 | lutador)
#
#   MODELO B ("pareado" / logística condicional / Bradley-Terry)
#     1 linha por luta. A chance de o lutador "focal" vencer depende da
#     DIFERENÇA entre as métricas dele e as do rival, mais a diferença
#     de habilidade entre os dois (habilidade do focal - habilidade do rival).
#       Win_focal ~ 0 + (focal - rival) + (hab_focal - hab_rival)
#
#  Os dois modelos são ajustados em DOIS conjuntos de lutas:
#    1) "todas":  todas as lutas que terminaram em KO/TKO
#    2) "pos_r1": só as lutas que terminaram DEPOIS do R1 (Round >= 2).
#                 As preditoras continuam sendo as métricas do R1.
#
#  POR QUE O CONJUNTO "pos_r1" É INTERESSANTE
#    Quando a luta acaba no R1, as métricas do R1 incluem a própria
#    sequência do nocaute (o perdedor, machucado, para de atacar e o
#    vencedor acerta mais). Nas lutas que passaram do R1, o R1 foi
#    completo (5 min) e terminou sem nocaute, então as métricas medem o
#    desempenho no round, não o desfecho da luta. Se os efeitos se mantêm
#    nesse conjunto, o resultado fica muito mais convincente.
#
#  IDEIA-CHAVE PARA A COMPARAÇÃO A x B SER VÁLIDA
#    O MESMO lutador sorteado ("focal") é usado nos dois modelos. Assim,
#    os dois tentam prever exatamente o mesmo vetor de 0 e 1, e o LOO
#    pode compará-los. (Se cada modelo sorteasse seu próprio lutador, os
#    desfechos seriam diferentes e o LOO não teria significado.)
#
#  ROTEIRO
#    PARTE 0. Configuração
#    PARTE 1. Preparar os dados (1 linha por luta, com focal e rival)
#    PARTE 2. Olhada exploratória: por que A e B podem discordar
#    PARTE 3. Fórmulas e priors (+ checagem das priors)
#    PARTE 4. Ajustar os 4 modelos
#    PARTE 5. Checar convergência e ajuste
#    PARTE 6. Resultados em odds ratio
#    PARTE 7. Qual métrica pesa mais?
#    PARTE 8. Comparar A x B com LOO
#    PARTE 9. Gráficos
#    PARTE 10. Resultados obtidos e como ler
#
#  TEMPO E ESPAÇO: os 4 modelos levam ~30 min no total e os arquivos
#  .rds somam ~860 MB. Depois da primeira vez, o R só carrega os .rds.
# =====================================================================


# =====================================================================
# PARTE 0. CONFIGURAÇÃO
# =====================================================================

setwd("C:/Users/Luddy/Desktop/Doutorado/Palaoro/Analises")

library(tidyverse)
library(brms)
library(posterior)
library(bayesplot)

# Métricas do R1 usadas como preditoras
#   head_acc_r1       = acurácia dos golpes na cabeça no R1 (acertos / tentativas)
#   sig_str_landed_r1 = golpes significativos acertados no R1
#   vigor_sig_att_r1  = golpes significativos tentados por segundo no R1
VARS <- c("head_acc_r1", "sig_str_landed_r1", "vigor_sig_att_r1")

SEMENTE <- 2026   # deixa o sorteio e os modelos reproduzíveis

# Configuração do MCMC (a mesma usada até agora)
CADEIAS <- 4
ITER    <- 4000
WARMUP  <- 2000


# =====================================================================
# PARTE 1. PREPARAR OS DADOS
# =====================================================================
# Os dados originais já têm 1 linha por luta, com as colunas de cada
# lado terminando em _Winner e _Loser. Como os dois modelos usam 1
# lutador sorteado por luta, dá para trabalhar direto nesse formato
# (não precisa passar pelo formato longo).

dados_brutos <- read.csv("ufc_dados_limpos.csv")

# ---- 1.1 ID de cada lutador -----------------------------------------
# O ID é o código no final do link do perfil no ufcstats
# (ex.: ".../fighter-details/93fe7332d16c6ad9" -> "93fe7332d16c6ad9")
pega_id <- function(link) str_extract(link, "[[:alnum:]]+(?=/?$)")

lutas <- dados_brutos |>
  transmute(
    Fight_ID,
    Round,                                   # round em que a luta acabou
    ID_Winner = pega_id(Link_Winner),
    ID_Loser  = pega_id(Link_Loser),
    across(all_of(c(paste0(VARS, "_Winner"), paste0(VARS, "_Loser"))))
  )

# ---- 1.2 Tirar lutas com NA -----------------------------------------
# head_acc_r1 vira NA quando o lutador não tentou nenhum golpe na cabeça
# no R1 (divisão por zero). Se UM dos lutadores tem NA, a luta INTEIRA
# sai, porque o modelo precisa das métricas dos dois lados.
n_antes <- nrow(lutas)

lutas <- lutas |>
  filter(if_all(c(paste0(VARS, "_Winner"), paste0(VARS, "_Loser")), ~ !is.na(.x)))

n_antes - nrow(lutas)   # lutas removidas por NA
nrow(lutas)             # lutas que ficaram

# ---- 1.3 Sorteio do lutador focal -----------------------------------
# Para cada luta, uma "moeda" decide quem é o focal:
#   Win_focal = 1 -> o focal é o vencedor
#   Win_focal = 0 -> o focal é o perdedor
# O sorteio é feito UMA vez, no conjunto completo. O subconjunto pos_r1
# herda o mesmo focal, e os modelos A e B também usam o mesmo focal.
set.seed(SEMENTE)
lutas$Win_focal <- rbinom(nrow(lutas), size = 1, prob = 0.5)

focal_venceu <- lutas$Win_focal == 1

lutas$focal_ID <- ifelse(focal_venceu, lutas$ID_Winner, lutas$ID_Loser)
lutas$rival_ID <- ifelse(focal_venceu, lutas$ID_Loser,  lutas$ID_Winner)

for (v in VARS) {
  vencedor <- lutas[[paste0(v, "_Winner")]]
  perdedor <- lutas[[paste0(v, "_Loser")]]
  lutas[[paste0(v, "_focal")]] <- ifelse(focal_venceu, vencedor, perdedor)
  lutas[[paste0(v, "_rival")]] <- ifelse(focal_venceu, perdedor, vencedor)
}

# ---- 1.4 Padronizar --------------------------------------------------
# Média e desvio padrão (DP) calculados com os valores INDIVIDUAIS dos
# dois lutadores de cada luta, no conjunto COMPLETO. Os mesmos valores
# são usados no subconjunto pos_r1, para que "1 unidade" signifique a
# mesma coisa nos 4 modelos e os coeficientes possam ser comparados.
media <- sapply(VARS, function(v) mean(c(lutas[[paste0(v, "_Winner")]], lutas[[paste0(v, "_Loser")]])))
dp    <- sapply(VARS, function(v)   sd(c(lutas[[paste0(v, "_Winner")]], lutas[[paste0(v, "_Loser")]])))

for (v in VARS) {
  focal <- lutas[[paste0(v, "_focal")]]
  rival <- lutas[[paste0(v, "_rival")]]

  # Modelo A: valor do focal em unidades de DP (centrado na média)
  lutas[[paste0(v, "_z")]]       <- (focal - media[[v]]) / dp[[v]]
  # Só para a PARTE 2: o mesmo para o rival
  lutas[[paste0(v, "_z_rival")]] <- (rival - media[[v]]) / dp[[v]]
  # Modelo B: diferença focal - rival em unidades de DP
  # (não precisa subtrair a média: ela se cancela na diferença)
  lutas[[paste0(v, "_dif")]]     <- (focal - rival) / dp[[v]]
}

# Pesos do efeito de lutador no modelo B:
#   + habilidade do focal, - habilidade do rival
lutas$w_focal <-  1
lutas$w_rival <- -1

# ---- 1.5 Os dois conjuntos de lutas ---------------------------------
conjuntos <- list(
  todas  = lutas,
  pos_r1 = lutas |> filter(Round >= 2)
)

# ---- 1.6 Checagens ---------------------------------------------------
# Se alguma falhar, o R para aqui com uma mensagem de erro.
stopifnot(!anyDuplicated(lutas$Fight_ID))           # 1 linha por luta
stopifnot(all(lutas$focal_ID != lutas$rival_ID))    # ninguém luta contra si mesmo

map_dfr(conjuntos, .id = "conjunto", function(d) tibble(
  n_lutas      = nrow(d),
  prop_focal_venceu = round(mean(d$Win_focal), 3),           # deve ficar perto de 0.5
  n_lutadores  = n_distinct(c(d$focal_ID, d$rival_ID)),
  n_lutadores_focais = n_distinct(d$focal_ID)               # níveis do efeito aleatório no modelo A
))


# =====================================================================
# PARTE 2. OLHADA EXPLORATÓRIA: POR QUE A E B PODEM DISCORDAR
# =====================================================================
# O modelo A só "enxerga" as métricas do focal. Se a métrica de um
# lutador estiver correlacionada com a do rival NA MESMA LUTA, o modelo A
# mistura duas coisas: o desempenho do lutador e o "tipo de luta".
# Exemplo: lutas de ritmo alto têm os DOIS lutadores tentando muitos
# golpes. Um vigor alto, sozinho, diz pouco sobre quem vence; o que
# importa é quem tentou mais. Isso enfraquece o coeficiente no modelo A.

# ---- 2.1 Correlação focal x rival na mesma luta ----------------------
# Perto de 0: o modelo A não sofre muito com a omissão do rival.
# Longe de 0: o coeficiente do modelo A tende a ficar viesado.
map_dfr(conjuntos, .id = "conjunto", function(d)
  map_dfr(VARS, function(v) tibble(
    metrica = v,
    cor_focal_rival = round(cor(d[[paste0(v, "_focal")]], d[[paste0(v, "_rival")]]), 2)
  ))
) |> pivot_wider(names_from = conjunto, values_from = cor_focal_rival)

# ---- 2.2 Correlação entre as preditoras ------------------------------
# Acima de ~0.8 indicaria redundância entre as métricas.
cor(conjuntos$todas[paste0(VARS, "_z")])   |> round(2)   # modelo A
cor(conjuntos$todas[paste0(VARS, "_dif")]) |> round(2)   # modelo B

# ---- 2.3 Mesma ideia com glm simples (sem efeito de lutador) ---------
# Três versões, só para entender o mecanismo (rodam em segundos):
#   so_proprio : como o modelo A (só as métricas do focal)
#   ambos      : métricas do focal E do rival, cada uma com seu coeficiente
#   diferenca  : como o modelo B (focal - rival)
# Se, no modelo "ambos", o efeito do rival for parecido com o do focal
# com o sinal trocado, os dados apoiam a estrutura do modelo B.
# O AIC menor indica o melhor ajuste.
compara_glm <- function(d) {
  f_proprio <- reformulate(paste0(VARS, "_z"), response = "Win_focal")
  f_ambos   <- reformulate(c(paste0(VARS, "_z"), paste0(VARS, "_z_rival")), response = "Win_focal")
  f_dif     <- reformulate(c("0", paste0(VARS, "_dif")), response = "Win_focal")

  m_proprio <- glm(f_proprio, family = binomial, data = d)
  m_ambos   <- glm(f_ambos,   family = binomial, data = d)
  m_dif     <- glm(f_dif,     family = binomial, data = d)

  coefs <- tibble(
    metrica         = VARS,
    so_proprio      = coef(m_proprio)[paste0(VARS, "_z")],
    ambos_focal     = coef(m_ambos)[paste0(VARS, "_z")],
    ambos_rival     = coef(m_ambos)[paste0(VARS, "_z_rival")],
    diferenca       = coef(m_dif)[paste0(VARS, "_dif")]
  ) |> mutate(across(where(is.numeric), \(x) round(x, 2)))

  aic <- c(so_proprio = AIC(m_proprio), ambos = AIC(m_ambos), diferenca = AIC(m_dif))

  list(coeficientes_logit = coefs, AIC = round(aic, 1))
}

map(conjuntos, compara_glm)


# =====================================================================
# PARTE 3. FÓRMULAS E PRIORS
# =====================================================================

# ---- 3.1 Fórmulas ----------------------------------------------------
# A resposta é a MESMA nos dois modelos (Win_focal), o que permite usar
# o LOO para compará-los na PARTE 8.

# Modelo A: métricas do focal + efeito aleatório do focal
form_A <- bf(
  Win_focal ~ head_acc_r1_z + sig_str_landed_r1_z + vigor_sig_att_r1_z +
    (1 | focal_ID)
)

# Modelo B: diferenças focal - rival, sem intercepto, e efeito de
# lutador do tipo "multi-membership": habilidade do focal (peso +1)
# menos habilidade do rival (peso -1). Um mesmo lutador tem UMA
# habilidade, quer apareça como focal ou como rival.
# "0 +" remove o intercepto: nenhum lado tem vantagem por ser o focal.
form_B <- bf(
  Win_focal ~ 0 + head_acc_r1_dif + sig_str_landed_r1_dif + vigor_sig_att_r1_dif +
    (1 | mm(focal_ID, rival_ID, weights = cbind(w_focal, w_rival), scale = FALSE))
)

# ---- 3.2 Priors ------------------------------------------------------
priors_A <- c(
  prior(normal(0, 1),   class = "b"),          # efeitos das 3 métricas, estou informando que a minha incerteza sobre a inclinação deste sistema varia em torno de uma distribuição normal com média 0 e desvio 1.
  prior(normal(0, 1),   class = "Intercept"),
  prior(exponential(1), class = "sd")          # variação entre lutadores
)

priors_B <- c(
  prior(normal(0, 1),   class = "b"),          # mesmas priors, sem intercepto
  prior(exponential(1), class = "sd")
)

# ---- 3.3 Checagem das priors (prior predictive check) ----------------
# Ajusta os modelos SÓ com as priors, sem olhar os dados, e mostra que
# taxa de vitória elas geram. Se a distribuição das taxas for ampla e
# não concentrar nos extremos (0% ou 100%), as priors estão adequadas.
prior_A <- brm(form_A, family = bernoulli(link = "logit"), data = conjuntos$todas,
               prior = priors_A, sample_prior = "only",
               chains = 2, iter = 1000, seed = SEMENTE, refresh = 0)
prior_B <- brm(form_B, family = bernoulli(link = "logit"), data = conjuntos$todas,
               prior = priors_B, sample_prior = "only",
               chains = 2, iter = 1000, seed = SEMENTE, refresh = 0)

pp_check(prior_A, type = "stat", stat = "mean") + ggtitle("Prior: modelo A")
pp_check(prior_B, type = "stat", stat = "mean") + ggtitle("Prior: modelo B")


# =====================================================================
# PARTE 4. AJUSTAR OS 4 MODELOS
# =====================================================================
# Uma função para não repetir o mesmo brm() quatro vezes.
# file = salva o modelo em .rds; na próxima vez, o R só carrega o arquivo.
# file_refit = "on_change" faz o modelo ser reajustado automaticamente
# se os dados, a fórmula ou as priors mudarem.

ajusta <- function(formula, dados, priors, arquivo) {
  brm(
    formula,
    family = bernoulli(link = "logit"),
    data   = dados,
    prior  = priors,
    chains = CADEIAS, iter = ITER, warmup = WARMUP, cores = CADEIAS,
    seed   = SEMENTE,
    file   = arquivo, file_refit = "on_change"
  )
}

modelos <- list(
  A_todas  = ajusta(form_A, conjuntos$todas,  priors_A, "rl_A_todas"),
  B_todas  = ajusta(form_B, conjuntos$todas,  priors_B, "rl_B_todas"),
  A_pos_r1 = ajusta(form_A, conjuntos$pos_r1, priors_A, "rl_A_pos_r1"),
  B_pos_r1 = ajusta(form_B, conjuntos$pos_r1, priors_B, "rl_B_pos_r1")
)

# Para ver o resumo completo de um modelo:
summary(modelos$A_todas)
summary(modelos$B_todas)
summary(modelos$A_pos_r1)
summary(modelos$B_pos_r1)

# ===================================================================
# PARTE 5. CHECAR CONVERGÊNCIA E AJUSTE (FAZER SEMPRE)
# =====================================================================
# Critérios:
#   Rhat máximo   < 1.01  (as 4 cadeias concordam)
#   ESS mínimo    > 400   (amostras efetivas suficientes)
#   divergências  = 0
# A tabela abaixo olha TODOS os parâmetros, inclusive os efeitos de
# cada lutador, e mostra o pior valor de cada critério.
# Com milhares de parâmetros, um Rhat máximo de 1.01 em algum efeito
# de lutador é aceitável se o ESS estiver acima de 400. Se quiser mais
# folga, aumente ITER (ex.: 6000) e WARMUP (ex.: 3000) na PARTE 0.

diagnostico <- function(m) {
  resumo <- summarise_draws(as_draws_array(m), "rhat", "ess_bulk", "ess_tail")
  np     <- nuts_params(m)
  tibble(
    rhat_max      = round(max(resumo$rhat, na.rm = TRUE), 3),
    ess_bulk_min  = round(min(resumo$ess_bulk, na.rm = TRUE)),
    ess_tail_min  = round(min(resumo$ess_tail, na.rm = TRUE)),
    divergencias  = sum(np$Value[np$Parameter == "divergent__"])
  )
}

map_dfr(modelos, diagnostico, .id = "modelo")

# Trace plots
plot(modelos$A_todas,  ask = FALSE)
plot(modelos$B_todas,  ask = FALSE)
plot(modelos$A_pos_r1, ask = FALSE)
plot(modelos$B_pos_r1, ask = FALSE)

# O modelo reproduz os dados? A linha escura deve cair no meio das claras.
imap(modelos, function(m, nome)
  pp_check(m, type = "stat", stat = "mean") + ggtitle(nome))


# =====================================================================
# PARTE 6. RESULTADOS EM ODDS RATIO
# =====================================================================
# Odds ratio (OR) = quanto a chance (odds) de vencer é multiplicada:
#   Modelo A: quando a métrica DO LUTADOR sobe 1 DP.
#   Modelo B: quando a DIFERENÇA focal - rival sobe 1 DP
#             (ou seja, o focal melhora 1 DP e o rival fica igual).
# OR > 1 = ajuda a vencer. P_efeito_positivo = probabilidade posterior
# de o OR ser maior que 1.

# Pega os coeficientes de um modelo, com nomes padronizados (sem _z/_dif)
coeficientes <- function(m) {
  as_draws_df(m) |>
    as_tibble() |>
    select(starts_with("b_"), -any_of("b_Intercept")) |>
    rename_with(\(x) x |> str_remove("^b_") |> str_remove("_(z|dif)$"))
}

tabela_or <- map_dfr(modelos, .id = "modelo_id", function(m) {
  b <- coeficientes(m)
  map_dfr(names(b), function(v) tibble(
    metrica           = v,
    OR_mediana        = exp(median(b[[v]])),
    ICr95_lo          = exp(quantile(b[[v]], 0.025, names = FALSE)),
    ICr95_hi          = exp(quantile(b[[v]], 0.975, names = FALSE)),
    P_efeito_positivo = mean(b[[v]] > 0)
  ))
}) |>
  separate_wider_delim(modelo_id, delim = "_", names = c("modelo", "conjunto"),
                       too_many = "merge") |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

tabela_or

# Tabela "lado a lado" (só as medianas), fácil de ler:
tabela_or |>
  select(conjunto, metrica, modelo, OR_mediana) |>
  pivot_wider(names_from = modelo, values_from = OR_mediana, names_prefix = "OR_")

# ---- 6.1 Tamanho da variação entre lutadores -------------------------
# DP do efeito de lutador na escala logit. Quanto maior, mais a
# "habilidade" do lutador (o que as 3 métricas não captam) pesa.
map_dfr(modelos, .id = "modelo", function(m) {
  sd_nome <- grep("^sd_", variables(m), value = TRUE)
  posterior_summary(m, variable = sd_nome) |> as_tibble() |> round(2)
})


# =====================================================================
# PARTE 7. QUAL MÉTRICA PESA MAIS?
# =====================================================================
# Probabilidade posterior de o efeito de uma métrica ser maior que o de
# outra (1 = certeza; 0.5 = empate; 0 = o contrário).

ranking <- map_dfr(modelos, .id = "modelo", function(m) {
  b <- coeficientes(m)
  tibble(
    head_maior_que_vigor = mean(b$head_acc_r1      > b$vigor_sig_att_r1),
    head_maior_que_sig   = mean(b$head_acc_r1      > b$sig_str_landed_r1),
    vigor_maior_que_sig  = mean(b$vigor_sig_att_r1 > b$sig_str_landed_r1)
  )
}) |> mutate(across(where(is.numeric), \(x) round(x, 3)))

ranking

# ATENÇÃO: o ranking depende da escala. Aqui "1 DP" é o DP dos valores
# INDIVIDUAIS de cada métrica (o mesmo para os 4 modelos). Comparar
# "1 DP de acurácia" com "1 DP de vigor" é uma convenção, não uma
# medida natural; diga no texto que essa foi a escala usada.


# =====================================================================
# PARTE 8. COMPARAR A x B COM LOO
# =====================================================================
# O LOO estima quão bem cada modelo prevê lutas que ele não viu.
# Só faz sentido comparar modelos que preveem o MESMO desfecho nas
# MESMAS lutas. Por isso:
#   - A_todas x B_todas      -> pode comparar
#   - A_pos_r1 x B_pos_r1    -> pode comparar
#   - todas x pos_r1         -> NÃO pode (são lutas diferentes)
#
# Como ler loo_compare:
#   O melhor modelo aparece na primeira linha (elpd_diff = 0).
#   Se |elpd_diff| > 2 * se_diff, a diferença é clara.
#   Se |elpd_diff| < 2 * se_diff, os modelos empatam.

modelos <- map(modelos, add_criterion, criterion = "loo")

loo_compare(modelos$A_todas,  modelos$B_todas,
            model_names = c("A_todas", "B_todas"))
loo_compare(modelos$A_pos_r1, modelos$B_pos_r1,
            model_names = c("A_pos_r1", "B_pos_r1"))

# Confiabilidade do LOO: valores de Pareto k > 0.7 indicam lutas em que
# a aproximação do LOO não é confiável. Alguns casos isolados não mudam
# a conclusão quando a diferença entre os modelos é grande; se forem
# muitos, a alternativa é a validação cruzada k-fold (função kfold).
map(modelos, \(m) loo::pareto_k_table(m$criteria$loo))


# =====================================================================
# PARTE 9. GRÁFICOS
# =====================================================================

# ---- 9.1 Odds ratios dos 4 modelos -----------------------------------
# Cada ponto é a mediana; a barra é o intervalo de credibilidade de 95%.
# Linha tracejada em OR = 1 (sem efeito).
nomes_metricas <- c(
  head_acc_r1       = "Acurácia na cabeça",
  sig_str_landed_r1 = "Golpes sig. acertados",
  vigor_sig_att_r1  = "vigor"
)
nomes_conjuntos <- c(todas = "Todas as lutas", pos_r1 = "Lutas que passaram do R1")
nomes_modelos   <- c(A = "A: individual", B = "B: pareado (diferença)")

grafico_or <- tabela_or |>
  mutate(
    metrica  = nomes_metricas[metrica],
    conjunto = factor(nomes_conjuntos[conjunto], levels = nomes_conjuntos),
    modelo   = nomes_modelos[modelo]
  ) |>
  ggplot(aes(x = OR_mediana, y = metrica, color = modelo)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey60") +
  geom_pointrange(aes(xmin = ICr95_lo, xmax = ICr95_hi),
                  position = position_dodge(width = 0.5)) +
  scale_x_log10() +
  facet_wrap(~ conjunto) +
  labs(x = "Odds ratio por 1 DP (escala log)", y = NULL, color = "Modelo") +
  theme_bw() +
  theme(legend.position = "bottom")

grafico_or
# ggsave("OR_modelos_A_B - 11x6.pdf", grafico_or, width = 11, height = 6)

# ---- 9.2 Distribuições posteriores dos coeficientes (escala logit) ---
imap(modelos, function(m, nome)
  mcmc_plot(m, variable = "^b_", regex = TRUE, type = "areas", prob = 0.95) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
    ggtitle(nome))

# ---- 9.3 Probabilidade prevista de vitória ---------------------------
# Efeito de cada métrica com as outras na média, para um lutador típico
# (re_formula = NA ignora o efeito de lutador).
# No modelo B, o eixo x é a diferença focal - rival (0 = lutadores iguais).
plot(conditional_effects(modelos$A_todas,  re_formula = NA), ask = FALSE)
plot(conditional_effects(modelos$B_todas,  re_formula = NA), ask = FALSE)
plot(conditional_effects(modelos$A_pos_r1, re_formula = NA), ask = FALSE)
plot(conditional_effects(modelos$B_pos_r1, re_formula = NA), ask = FALSE)

# =====================================================================
# PARTE 10. RESULTADOS OBTIDOS (semente 2026) E COMO LER
# =====================================================================
#
# Dados: 3490 lutas sem NA; 1545 delas passaram do R1.
# Convergência: Rhat <= 1.01, ESS >= 750 e 0 divergências nos 4 modelos.
#
# ODDS RATIO por 1 DP (mediana [ICr 95%]):
#
#                         TODAS AS LUTAS              PASSARAM DO R1
#                       A (indiv.)  B (pareado)    A (indiv.)  B (pareado)
#   Acurácia na cabeça  2.48        2.68 [2.36-3.07]  1.34       1.43 [1.21-1.71]
#   Golpes acertados    1.50        1.31 [1.09-1.60]  1.72       1.98 [1.50-2.68]
#   Vigor (tent./s)     1.72        4.26 [3.29-5.67]  0.67       0.89 [0.55-1.43]
#
# LOO (B é o melhor nos dois conjuntos, com folga):
#   todas : A pior que B em elpd = -490 (EP 27)
#   pos_r1: A pior que B em elpd =  -87 (EP 12)
#   Todos os Pareto k < 0.7 (LOO confiável).
#
# COMO LER
# 1) O modelo B é o que deve ser reportado. Ele usa as métricas dos dois
#    lutadores, garante que exatamente um vence e prevê muito melhor.
# 2) A e B concordam na acurácia (que não tem correlação entre os
#    rivais) e discordam no vigor (o ritmo é compartilhado pelos dois
#    lutadores, então o modelo A subestima esse efeito).
# 3) Nas lutas que passaram do R1, o quadro muda: o vigor deixa de
#    ter efeito, a acurácia perde força e os golpes acertados passam a
#    ser a métrica mais importante. Isso sugere que o efeito forte de
#    vigor e acurácia no conjunto completo vem em boa parte das lutas
#    decididas no próprio R1, em que as métricas incluem a sequência
#    do nocaute.
