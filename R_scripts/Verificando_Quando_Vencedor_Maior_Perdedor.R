# Analisando quantas vezes o vencedor é maior em um determinado atributo
setwd("C:/Users/Luddy/Desktop/Doutorado/Palaoro/Analises")

library(tidyverse)

data = read.csv("ufc_dados_limpos.csv")

# vou criar um subset contendo somente as lutas que terminaram depois do primeiro round
beyond_r1 = data %>% 
  filter(Round > 1,
         fight_duration_sec != 600,
         fight_duration_sec != 900,
         fight_duration_sec != 1200,
         fight_duration_sec != 1500) %>% #removendo as lutas que terminaram exatamente no final do round, para tirar o viés do juíz
  as_tibble()

# Agora, vou encontrar entre algumas métricas, qual é diferença entre vencedor e perdedor.
# Serão elas: total_str_landed_r1, ctrl_seg_r1, head_acc_r1, vigor_sig_att_r1 - conetendo somente as métricas de performance do primeiro round; e reach_cm.
vars = c("sig_str_landed_r1_Diff", "total_str_landed_r1_Diff", "ctrl_seg_r1_Diff", "head_landed_r1_Diff", "head_acc_r1_Diff", "vigor_sig_att_r1_Diff", "Reach_cm_Diff")

diff_summary = beyond_r1 |>
  select(all_of(vars)) |>
  pivot_longer(everything(), names_to = "metric", values_to = "diff") |>
  filter(is.finite(diff)) |>            
  group_by(metric) |>
  summarise(
    n       = n(),
    mean    = mean(diff),
    sd      = sd(diff),
    se      = sd / sqrt(n),
    ci_low  = mean - qt(0.975, n - 1) * se,
    ci_high = mean + qt(0.975, n - 1) * se,
    p_value = t.test(diff, mu = 0)$p.value,
    d       = mean / sd,
    d_low   = ci_low / sd,
    d_high  = ci_high / sd,
    .groups = "drop"
  ) |>
  mutate(metric = factor(metric, levels = vars),
         p_holm = p.adjust(p_value, "holm")) |>
  arrange(d)

print(diff_summary, width = Inf)

# Forest plot on the standardised scale, so the metrics can be compared
ggplot(diff_summary, aes(x = d, y = forcats::fct_rev(metric))) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbarh(aes(xmin = d_low, xmax = d_high), height = 0.2) +
  geom_point(size = 2.5) +
  labs(x = "Standardised mean difference (Winner − Loser) ± 95% CI",
       y = NULL) +
  theme_bw()

#sig_str > total_str >> head_landed >= head_acc >= vigor_sig_att;
# vou tirar ctrl e reach, porque foram os menores, bem parecidos. Mesmo que eu tenha pego somente os dados de lutas que terminam após o primeiro round, exatamente a mesma coisa acontece em lutas que terminam no primeiro round.

# Verificando por porcentagem
metricas = c("sig_str_landed_r1", "total_str_landed_r1", "ctrl_seg_r1",
             "head_landed_r1", "head_acc_r1", "vigor_sig_att_r1", "Reach_cm")

contagem_wl = map_dfr(metricas, function(m) {
  w = beyond_r1[[paste0(m, "_Winner")]]
  l = beyond_r1[[paste0(m, "_Loser")]]
  
  validas = !is.na(w) & !is.na(l)   # só as lutas com o valor dos dois lutadores
  w = w[validas]
  l = l[validas]
  
  tibble(
    metrica          = m,
    n_lutas          = length(w),
    n_winner_maior   = sum(w > l),
    n_empate         = sum(w == l),
    n_loser_maior    = sum(w < l),
    pct_winner_maior = 100 * n_winner_maior / n_lutas,
    pct_empate       = 100 * n_empate / n_lutas,
    pct_loser_maior  = 100 * n_loser_maior / n_lutas
  )
})
print(contagem_wl, width = Inf)

#head_landed = sig_str_landed = total_str_landed = head_acc > vigor_sig_att >> ctrl_seg = reach_cm
# vou tirar ctrl e reach, porque foram os menores, bem parecidos. Mesmo que eu tenha pego somente os dados de lutas que terminam após o primeiro round, exatamente a mesma coisa acontece em lutas que terminam no primeiro round.

# O próximo script vai ser a regressão logística.