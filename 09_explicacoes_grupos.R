#importa os gráficos de outro script para análise
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readr); library(stringr); library(ggplot2)
  library(scales); library(sandwich); library(lmtest)})
set.seed(307)
DIR_FIG <- "figuras/pos_pandemia"; DIR_OUT <- "dados/processados"
L <- readRDS(file.path(DIR_OUT, "agrupamento_pos_pandemia.rds"))
res <- L$res; ca <- L$ca; ant_c <- L$ant_c; X <- L$X
PRE <- 2017:2019; POS <- 2022:2025; PAND <- 2020:2021
grupos <- levels(res$grupo)
cores <- c(azul = "#1F3A5F", laranja = "#C8651B", verde = "#2E6F4E", vinho = "#8C2F39", cinza = "#8A94A3", areia = "#C9B79C", roxo = "#5B4B8A")
pal <- setNames(c(cores[["verde"]], cores[["laranja"]], cores[["azul"]])[seq_along(grupos)], grupos)
theme_set(theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14), plot.subtitle = element_text(colour = "grey30", size = 10.5),
        plot.caption = element_text(colour = "grey45", size = 8, hjust = 0), panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold", size = 10.5), plot.title.position = "plot", plot.caption.position = "plot",
        legend.position = "top"))
salvar <- function(g, arq, l = 11, a = 5.6) ggsave(file.path(DIR_FIG, arq), g, width = l, height = a, dpi = 200, bg = "white")
faixa <- function() annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey90")
janela <- function() annotate("rect", xmin = 2021.6, xmax = 2025.4, ymin = -Inf, ymax = Inf, fill = cores[["areia"]], alpha = 0.22)
fonte <- "Fonte: dados_procura_graduacao_1.xlsx (concluintes, matrículas, evadidos, inscritos, vagas) e grad_curso_ano (ingressantes, trancamentos, semestres)."
lab_g <- setNames(paste0(grupos, " (", as.integer(table(res$grupo)[grupos]), ")"), grupos)
N <- list()

# painel curso x ano com tudo
pn <- ca |> filter(curso_id %in% res$curso_id) |> select(curso_id, ano, conc, mat, evad, insc, vagas) |>
  full_join(ant_c |> select(curso_id, ano, ing, tranc, conc_1s, conc_2s), by = c("curso_id", "ano")) |>   # full: Letras e Ciencias Exatas
                                                                                                         # tem ingressantes antes de 2020 so na base antiga
  left_join(res |> select(curso_id, grupo), by = "curso_id") |> arrange(curso_id, ano)

# ---------------------------------------------------------------- A. series por grupo
vars_A <- c(conc = "Concluintes", mat = "Matrículas", ing = "Ingressantes", insc = "Inscritos no vestibular",
            evad = "Evadidos", tranc = "Trancamentos")
# somas por grupo so com cursos que tem a variavel em todos os anos (14 na base nova, 11 na antiga),
# para que a entrada de um curso na base (Letras, Ciencias Exatas, cursos novos) nao vire crescimento
comp_nova <- pn |> filter(!is.na(conc), ano %in% 2012:2025) |> count(curso_id) |> filter(n == 14) |> pull(curso_id)
comp_ant  <- pn |> filter(!is.na(ing), ano %in% 2015:2025) |> count(curso_id) |> filter(n == 11) |> pull(curso_id)
N$n_comp <- list(nova = length(comp_nova), antiga = length(comp_ant))
sg <- full_join(
  pn |> filter(curso_id %in% comp_nova, ano %in% 2012:2025) |> group_by(grupo, ano) |>
    summarise(across(c(conc, mat, insc, evad, vagas), sum), .groups = "drop"),
  pn |> filter(curso_id %in% comp_ant, ano %in% 2015:2025) |> group_by(grupo, ano) |>
    summarise(across(c(ing, tranc), sum), mat_a = sum(mat, na.rm = TRUE), .groups = "drop"),
  by = c("grupo", "ano"))
sgi <- sg |> pivot_longer(all_of(names(vars_A))) |> filter(!is.na(value)) |>
  group_by(grupo, name) |> mutate(idx = value / mean(value[ano %in% PRE]) * 100) |> ungroup() |>
  filter(!(name == "mat" & ano == 2020)) |>
  mutate(name = factor(vars_A[name], levels = vars_A))
gA <- ggplot(sgi, aes(ano, idx, colour = grupo)) + faixa() + janela() +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.1) + geom_point(size = 1.2) +
  facet_wrap(~ name, ncol = 3, scales = "free_y") + scale_colour_manual(values = pal, labels = lab_g) +
  scale_x_continuous(breaks = c(2012, 2016, 2019, 2022, 2025)) +
  labs(title = "Cada variável, somada por grupo", subtitle = "Índice: média 2017-2019 do grupo = 100. Só cursos com a variável em todos os anos. Matrícula de 2020 omitida. Ingressantes e trancamentos: 2015-2025",
       x = NULL, y = "Índice (2017-2019 = 100)", colour = NULL, caption = fonte) + guides(colour = guide_legend(nrow = 1))
salvar(gA, "e1_variaveis_por_grupo.png", l = 12, a = 7)
N$idx <- sgi |> filter(ano %in% c(2021, 2022, 2023, 2025)) |> mutate(idx = round(idx)) |> select(grupo, name, ano, idx) |>
  pivot_wider(names_from = ano, values_from = idx) |> split(~ grupo) |>
  lapply(function(d) setNames(lapply(seq_len(nrow(d)), function(i) as.list(d[i, -(1:2)])), as.character(d$name)))

taxas <- sg |> transmute(grupo, ano,
  `Concluintes por 100 matrículas` = conc / mat * 100, `Evadidos por 100 matrículas` = evad / mat * 100,
  `Trancamentos por 100 matrículas` = tranc / mat_a * 100, `Inscritos por vaga (C/V)` = insc / vagas) |>
  pivot_longer(-c(grupo, ano)) |> filter(is.finite(value), ano != 2020 | name == "Inscritos por vaga (C/V)")
gA2 <- ggplot(taxas, aes(ano, value, colour = grupo)) + faixa() + janela() +
  geom_line(linewidth = 1.1) + geom_point(size = 1.2) + facet_wrap(~ name, ncol = 2, scales = "free_y") +
  scale_colour_manual(values = pal, labels = lab_g) + scale_x_continuous(breaks = c(2012, 2016, 2019, 2022, 2025)) + expand_limits(y = 0) +
  labs(title = "Taxas por grupo", subtitle = "Somando os cursos de cada grupo. 2020 omitido nas taxas por matrícula",
       x = NULL, y = NULL, colour = NULL, caption = fonte) + guides(colour = guide_legend(nrow = 1))
salvar(gA2, "e2_taxas_por_grupo.png", l = 11, a = 6.4)
N$taxas <- taxas |> filter(ano %in% c(PRE, POS)) |> mutate(per = ifelse(ano %in% PRE, "pre", "pos")) |>
  group_by(grupo, name, per) |> summarise(v = round(mean(value), 2), .groups = "drop") |>
  pivot_wider(names_from = per, values_from = v) |> split(~ grupo) |> lapply(function(d) setNames(lapply(seq_len(nrow(d)), function(i) list(pre = d$pre[i], pos = d$pos[i])), d$name))

# ---------------------------------------------------------------- B. saldo acumulado
saldo <- sg |> select(grupo, ano, conc, ing, evad) |> pivot_longer(c(conc, ing, evad)) |>
  group_by(grupo, name) |> mutate(base = mean(value[ano %in% PRE]), dif = value - base) |>
  filter(ano >= 2020) |> arrange(ano) |> mutate(acum = cumsum(dif), acum_pct = acum / base * 100) |> ungroup() |>
  mutate(name = recode(name, conc = "Concluintes", ing = "Ingressantes", evad = "Evadidos"),
         name = factor(name, levels = c("Concluintes", "Ingressantes", "Evadidos")))
gB <- ggplot(saldo, aes(ano, acum_pct, colour = grupo)) + geom_hline(yintercept = 0, colour = "grey50") +
  geom_line(linewidth = 1.2) + geom_point(size = 2) +
  ggrepel::geom_text_repel(data = saldo |> filter(ano == 2025), aes(label = paste0(ifelse(acum_pct > 0, "+", ""), round(acum_pct))),
            nudge_x = 0.35, direction = "y", size = 3.3, fontface = "bold", show.legend = FALSE, segment.colour = NA) +
  facet_wrap(~ name, nrow = 1) + scale_colour_manual(values = pal, labels = lab_g) +
  scale_x_continuous(breaks = 2020:2025, expand = expansion(mult = c(0.03, 0.12))) +
  labs(title = "Saldo acumulado desde 2020, contra o patamar de 2017-2019",
       subtitle = "Soma, ano a ano, do que cada grupo formou (ou recebeu, ou perdeu) a mais ou a menos que a média 2017-2019, em % de um ano dessa média",
       x = NULL, y = "% de um ano do patamar 2017-2019", colour = NULL, caption = fonte) + guides(colour = guide_legend(nrow = 1))
salvar(gB, "e3_saldo_acumulado.png", l = 12, a = 5)
N$saldo <- saldo |> filter(ano %in% c(2021, 2023, 2025)) |> mutate(acum_pct = round(acum_pct)) |>
  select(grupo, name, ano, acum_pct) |> pivot_wider(names_from = ano, values_from = acum_pct) |>
  split(~ grupo) |> lapply(function(d) setNames(lapply(seq_len(nrow(d)), function(i) as.list(d[i, c("2021", "2023", "2025")])), as.character(d$name)))

# ---------------------------------------------------------------- C. semestres
sem <- pn |> filter(!is.na(conc_1s)) |> group_by(grupo, ano) |> summarise(`1º semestre` = sum(conc_1s), `2º semestre` = sum(conc_2s), .groups = "drop") |>
  pivot_longer(c(`1º semestre`, `2º semestre`)) |> group_by(grupo, name) |> mutate(idx = value / mean(value[ano %in% PRE]) * 100) |> ungroup()
gC <- ggplot(sem, aes(ano, value, colour = name)) + faixa() + janela() + geom_line(linewidth = 1.1) + geom_point(size = 1.5) +
  facet_wrap(~ grupo, nrow = 1, scales = "free_y", labeller = labeller(grupo = function(x) str_wrap(lab_g[x], 26))) +
  scale_colour_manual(values = c(`1º semestre` = cores[["laranja"]], `2º semestre` = cores[["azul"]])) +
  scale_x_continuous(breaks = c(2015, 2019, 2022, 2025)) + expand_limits(y = 0) +
  labs(title = "Concluintes por semestre em cada grupo", subtitle = "Base antiga (2015-2025). Em ano normal, a maioria se forma no 2º semestre",
       x = NULL, y = "Concluintes", colour = NULL, caption = "Fonte: grad_curso_ano (base antiga).")
salvar(gC, "e4_semestres_por_grupo.png", l = 12, a = 4.6)
N$sem <- sem |> filter(ano %in% c(2019, 2020, 2021, 2022, 2023)) |> select(grupo, name, ano, value) |>
  pivot_wider(names_from = ano, values_from = value) |> split(~ grupo) |>
  lapply(function(d) setNames(lapply(seq_len(nrow(d)), function(i) as.list(d[i, -(1:2)])), d$name))

# ---------------------------------------------------------------- D. defasagens (dentro do curso)
# z dentro do curso nos anos usados; concluintes de 2020-2021 fora (registro atipico)
ccf_grupo <- function(var, k, dados = pn) {
  d <- dados |> group_by(curso_id) |> arrange(ano) |> mutate(x = dplyr::lag(.data[[var]], k, order_by = ano)) |> ungroup() |>
    filter(!ano %in% PAND, !is.na(x), !is.na(conc), ano >= 2015 + k) |>
    group_by(curso_id) |> filter(n() >= 4, sd(conc) > 0, sd(x) > 0) |>
    mutate(zc = (conc - mean(conc)) / sd(conc), zx = (x - mean(x)) / sd(x)) |> ungroup()
  d |> group_by(grupo) |> summarise(r = cor(zc, zx), n = n(), cursos = n_distinct(curso_id), .groups = "drop") |>
    bind_rows(d |> summarise(grupo = "Todos", r = cor(zc, zx), n = n(), cursos = n_distinct(curso_id))) |>
    mutate(var = var, k = k)
}
ccf <- bind_rows(lapply(0:7, function(k) ccf_grupo("ing", k)), lapply(0:7, function(k) ccf_grupo("insc", k))) |>
  mutate(var = recode(var, ing = "Ingressantes de k anos antes", insc = "Inscritos no vestibular de k anos antes"),
         lim = 1.96 / sqrt(n), grupo = factor(grupo, levels = c(grupos, "Todos")))
gD <- ggplot(ccf, aes(k, r, colour = grupo)) + geom_hline(yintercept = 0, colour = "grey50") +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  geom_line(aes(y = lim), linetype = "dotted", colour = "grey50", data = ccf |> filter(grupo == "Todos")) +
  facet_wrap(~ var, nrow = 1) + scale_colour_manual(values = c(pal, Todos = "black")) + scale_x_continuous(breaks = 0:7) +
  labs(title = "Os formados acompanham as turmas que entraram anos antes?",
       subtitle = "Correlação, dentro de cada curso, entre os formados do ano e a variável k anos antes (séries padronizadas no curso; formados de 2020-21 fora).\nPontilhado: limite aproximado de significância a 5% para \"Todos\"",
       x = "Defasagem k (anos)", y = "Correlação", colour = NULL, caption = fonte) + guides(colour = guide_legend(nrow = 1))
salvar(gD, "e5_defasagens.png", l = 12, a = 5)
N$ccf <- ccf |> mutate(r = round(r, 2)) |> select(var, grupo, k, r, n) |> split(~ var) |>
  lapply(function(d) lapply(split(d, d$grupo, drop = TRUE), function(e) setNames(as.list(e$r), e$k)))

# ---------------------------------------------------------------- E. correlacao no tempo, curso a curso
drivers <- list("Ingressantes 4 anos antes" = c("ing", 4), "Ingressantes 3 anos antes" = c("ing", 3),
                "Matrículas do ano anterior" = c("mat", 1), "Inscritos 4 anos antes" = c("insc", 4),
                "Evadidos no ano" = c("evad", 0), "Trancamentos no ano" = c("tranc", 0))
cor_curso <- bind_rows(lapply(names(drivers), function(nm) {
  v <- drivers[[nm]][1]; k <- as.integer(drivers[[nm]][2])
  pn |> group_by(curso_id, grupo) |> arrange(ano) |> mutate(x = dplyr::lag(.data[[v]], k)) |>
    filter(!ano %in% PAND, ano >= 2015, !is.na(x), !is.na(conc), !(v == "mat" & ano == 2021)) |>
    summarise(r = if (n() >= 5 && sd(x) > 0 && sd(conc) > 0) cor(conc, x, method = "spearman") else NA_real_, n = n(), .groups = "drop") |>
    mutate(driver = nm)
})) |> filter(!is.na(r)) |> mutate(driver = factor(driver, levels = names(drivers)))
med_E <- cor_curso |> group_by(driver, grupo) |> summarise(med = median(r), pos = mean(r > 0) * 100, n = n(), .groups = "drop")
gE <- ggplot(cor_curso, aes(grupo, r, fill = grupo)) + geom_hline(yintercept = 0, colour = "grey50") +
  geom_boxplot(alpha = 0.55, outlier.shape = NA, width = 0.6) + geom_jitter(aes(colour = grupo), width = 0.12, size = 0.9, alpha = 0.6) +
  geom_text(data = med_E, aes(grupo, 1.12, label = paste0("med ", sprintf("%.2f", med))), size = 2.9, inherit.aes = FALSE) +
  facet_wrap(~ driver, nrow = 2) + scale_fill_manual(values = pal, guide = "none") + scale_colour_manual(values = pal, guide = "none") +
  scale_x_discrete(labels = function(x) str_wrap(x, 12)) + coord_cartesian(ylim = c(-1, 1.18)) +
  labs(title = "Correlação no tempo, curso a curso", subtitle = "Spearman entre os formados de cada ano (2015-2025, sem 2020-21) e cada variável, em cada curso. Caixa: distribuição dos cursos do grupo",
       x = NULL, y = "Correlação", caption = fonte) + theme(axis.text.x = element_text(size = 8))
salvar(gE, "e6_correlacao_no_tempo.png", l = 12, a = 7.2)
N$cor_curso <- med_E |> mutate(med = round(med, 2), pos = round(pos)) |> split(~ driver) |>
  lapply(function(d) setNames(lapply(seq_len(nrow(d)), function(i) list(med = d$med[i], pos = d$pos[i], n = d$n[i])), as.character(d$grupo)))

# ---------------------------------------------------------------- F. dentro do grupo: o que se associa a tendencia
m <- function(x, a, w) { v <- x[a %in% w]; if (length(v) == 0 || all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE) }
sen <- function(y, a) { ok <- !is.na(y); y <- y[ok]; a <- a[ok]; if (length(y) < 4 || mean(y) == 0) return(NA_real_)
  p <- combn(seq_along(y), 2); median((y[p[2, ]] - y[p[1, ]]) / (a[p[2, ]] - a[p[1, ]])) / mean(y) * 100 }
feat <- pn |> group_by(curso_id, grupo) |> summarise(
  `Tendência 2022-25 (Sen, %/ano)` = sen(conc[ano %in% POS], ano[ano %in% POS]),
  `Formados 2022 / 2017-19` = m(conc, ano, 2022) / m(conc, ano, PRE),
  `Formados 2020-21 / 2017-19` = m(conc, ano, PAND) / m(conc, ano, PRE),
  `Tendência antes da pandemia (Sen 2012-19)` = sen(conc[ano %in% 2012:2019], ano[ano %in% 2012:2019]),
  `Ingressantes 2020-21 / 2018-19` = m(ing, ano, 2020:2021) / m(ing, ano, 2018:2019) - 1,
  `Ingressantes 2018-19 / 2015-16` = m(ing, ano, 2018:2019) / m(ing, ano, 2015:2016) - 1,
  `Inscritos 2022-25 / 2017-19` = m(insc, ano, POS) / m(insc, ano, PRE) - 1,
  `Matrículas 2022-25 / 2017-19` = m(mat, ano, POS) / m(mat, ano, PRE) - 1,
  `Evasão 2021-22 menos 2017-19 (p.p.)` = (sum(evad[ano %in% 2021:2022]) / sum(mat[ano %in% 2021:2022]) - sum(evad[ano %in% PRE]) / sum(mat[ano %in% PRE])) * 100,
  `Trancamentos 2022 por 100 matrículas` = sum(tranc[ano == 2022], na.rm = TRUE) / sum(mat[ano == 2022]) * 100,
  `Tamanho (formados/ano, log)` = log(m(conc, ano, POS)),
  .groups = "drop") |>
  mutate(across(where(is.numeric), ~ ifelse(is.finite(.x), .x, NA_real_))) |>
  left_join(res |> transmute(curso_id, `Fora de Curitiba` = as.numeric(regiao == "Fora de Curitiba"),
                             `Curso recente (formou a partir de 2015)` = as.numeric(recente)), by = "curso_id")
alvo <- "Tendência 2022-25 (Sen, %/ano)"
fv <- setdiff(names(feat), c("curso_id", "grupo", alvo))
corF <- bind_rows(lapply(c(grupos, "Todos"), function(g) {
  d <- if (g == "Todos") feat else filter(feat, grupo == g)
  bind_rows(lapply(fv, function(v) { ok <- !is.na(d[[v]]) & !is.na(d[[alvo]])
    if (sum(ok) < 8 || sd(d[[v]][ok]) == 0) return(NULL)
    ct <- suppressWarnings(cor.test(d[[alvo]][ok], d[[v]][ok], method = "spearman"))
    tibble(grupo = g, var = v, rho = unname(ct$estimate), p = ct$p.value, n = sum(ok)) }))
})) |> group_by(grupo) |> mutate(p_fdr = p.adjust(p, "BH")) |> ungroup() |>
  mutate(grupo = factor(grupo, levels = c(grupos, "Todos")), var = factor(var, levels = rev(fv)),
         marca = case_when(p_fdr < 0.05 ~ "**", p < 0.05 ~ "*", TRUE ~ ""))
gF <- ggplot(corF, aes(grupo, var, fill = rho)) + geom_tile(colour = "white") +
  geom_text(aes(label = paste0(sprintf("%.2f", rho), marca)), size = 3.3) +
  scale_fill_gradient2(low = cores[["vinho"]], mid = "white", high = cores[["verde"]], limits = c(-1, 1)) +
  scale_x_discrete(labels = function(x) str_wrap(x, 14), position = "top") +
  labs(title = "Dentro de cada grupo: o que anda junto com a tendência 2022-2025 do curso",
       subtitle = "Correlação de Spearman entre a tendência do curso e cada característica. * p < 0,05; ** também depois da correção de Benjamini-Hochberg",
       x = NULL, y = NULL, fill = "ρ", caption = fonte) + theme(panel.grid = element_blank(), legend.position = "right")
salvar(gF, "e7_correlacao_dentro_grupo.png", l = 11, a = 6.6)
N$corF <- corF |> mutate(rho = round(rho, 2), p = signif(p, 2), p_fdr = signif(p_fdr, 2)) |> split(~ grupo) |>
  lapply(function(d) setNames(lapply(seq_len(nrow(d)), function(i) list(rho = d$rho[i], p = d$p[i], p_fdr = d$p_fdr[i], n = d$n[i])), as.character(d$var)))

# dispersoes das associacoes mais fortes
top_vars <- corF |> filter(grupo == "Todos") |> arrange(p) |> slice_head(n = 4) |> pull(var) |> as.character()
dsc <- feat |> select(curso_id, grupo, all_of(c(alvo, top_vars))) |> pivot_longer(all_of(top_vars)) |>
  rename(y = all_of(alvo)) |> filter(!is.na(value), !is.na(y)) |> mutate(name = factor(name, levels = top_vars))
rotulos <- dsc |> group_by(name) |> slice_max(abs(y - median(y)) + abs(value - median(value)) / sd(value), n = 4) |> ungroup() |>
  mutate(rot = str_remove(curso_id, " \\|.*"))
gF2 <- ggplot(dsc, aes(value, y, colour = grupo)) + geom_hline(yintercept = 0, colour = "grey70") +
  geom_point(size = 2, alpha = 0.8) + geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, formula = y ~ x) +
  ggrepel::geom_text_repel(data = rotulos, aes(label = rot), size = 2.6, show.legend = FALSE, max.overlaps = 20) +
  facet_wrap(~ name, scales = "free_x", nrow = 2, labeller = label_wrap_gen(40)) +
  scale_colour_manual(values = pal, labels = lab_g) + coord_cartesian(ylim = c(-50, 70)) +
  labs(title = "As quatro associações mais fortes, curso a curso",
       subtitle = "Cada ponto é um curso; as retas são ajustadas dentro de cada grupo. Eixo vertical cortado em -50% e +70% ao ano",
       x = NULL, y = "Tendência 2022-2025 (%/ano)", colour = NULL, caption = fonte) + guides(colour = guide_legend(nrow = 1))
salvar(gF2, "e8_dispersoes.png", l = 12, a = 8)
N$top_vars <- top_vars

# ---------------------------------------------------------------- G. painel com efeitos fixos
# log(1 + concluintes) ~ log(1 + ingressantes t-4) + log(1 + ingressantes t-5) + evasao t-1 + trancamento t-1
#                        + efeito fixo de curso + efeito fixo de ano; erro-padrao agrupado por curso
pg <- pn |> group_by(curso_id) |> arrange(ano) |>
  mutate(l_ing4 = log1p(dplyr::lag(ing, 4)), l_ing5 = log1p(dplyr::lag(ing, 5)),
         ev1 = dplyr::lag(evad / mat, 1) * 100, tr1 = dplyr::lag(tranc / mat, 1) * 100, y = log1p(conc)) |> ungroup() |>
  filter(ano >= 2020, !is.na(l_ing4), !is.na(l_ing5), is.finite(ev1), !is.na(tr1))
modelo <- function(d) {
  f <- lm(y ~ l_ing4 + l_ing5 + ev1 + tr1 + factor(curso_id) + factor(ano), data = d)
  ct <- coeftest(f, vcov = vcovCL(f, cluster = ~ curso_id))[c("l_ing4", "l_ing5", "ev1", "tr1"), , drop = FALSE]
  tibble(termo = rownames(ct), est = ct[, 1], ep = ct[, 2], p = ct[, 4], n = nobs(f), cursos = n_distinct(d$curso_id))
}
coefs <- bind_rows(lapply(grupos, function(g) modelo(filter(pg, grupo == g)) |> mutate(grupo = g)),
                   modelo(pg) |> mutate(grupo = "Todos")) |>
  mutate(grupo = factor(grupo, levels = c(grupos, "Todos")),
         termo = recode(termo, l_ing4 = "Ingressantes 4 anos antes (elasticidade)", l_ing5 = "Ingressantes 5 anos antes (elasticidade)",
                        ev1 = "Evasão no ano anterior (por p.p.)", tr1 = "Trancamento no ano anterior (por p.p.)"),
         termo = factor(termo, levels = c("Ingressantes 4 anos antes (elasticidade)", "Ingressantes 5 anos antes (elasticidade)",
                                          "Evasão no ano anterior (por p.p.)", "Trancamento no ano anterior (por p.p.)")))
gG <- ggplot(coefs, aes(est, grupo, colour = grupo)) + geom_vline(xintercept = 0, colour = "grey50") +
  geom_errorbar(aes(xmin = est - 1.96 * ep, xmax = est + 1.96 * ep), width = 0.25, linewidth = 0.8, orientation = "y") + geom_point(size = 2.6) +
  facet_wrap(~ termo, scales = "free_x", nrow = 2) + scale_colour_manual(values = c(pal, Todos = "black"), guide = "none") +
  scale_y_discrete(limits = rev, labels = function(x) str_wrap(x, 18)) +
  labs(title = "Modelo de painel: o que explica os formados do ano, descontando o curso e o ano",
       subtitle = "log(1 + formados) com efeito fixo de curso e de ano, 2020-2025. Ponto: estimativa; barra: intervalo de 95% (erro-padrão agrupado por curso)",
       x = NULL, y = NULL, caption = fonte)
salvar(gG, "e9_painel.png", l = 11, a = 6)
N$painel <- coefs |> mutate(across(c(est, ep), ~ round(.x, 3)), p = signif(p, 2)) |> split(~ grupo) |>
  lapply(function(d) setNames(lapply(seq_len(nrow(d)), function(i) list(est = d$est[i], ep = d$ep[i], p = d$p[i], n = d$n[i])), as.character(d$termo)))

# ---------------------------------------------------------------- H. quem puxa cada grupo
contrib <- pn |> filter(ano %in% c(2022, 2023, 2025)) |> select(curso_id, grupo, ano, conc) |>
  pivot_wider(names_from = ano, values_from = conc, names_prefix = "c") |>
  mutate(d = ifelse(grupo == "Pico em 2023, depois queda", c2025 - c2023, c2025 - c2022),
         janela = ifelse(grupo == "Pico em 2023, depois queda", "2023→2025", "2022→2025")) |>
  group_by(grupo) |> mutate(tot = sum(d)) |> slice_max(abs(d), n = 8, with_ties = FALSE) |> ungroup() |>
  mutate(rot = paste(grupo, str_wrap(str_remove(curso_id, " \\| Campus"), 34), sep = "___"))
contrib$rot <- factor(contrib$rot, levels = contrib$rot[order(contrib$grupo, contrib$d)])
gH <- ggplot(contrib, aes(d, rot, fill = d > 0)) + geom_col(width = 0.7) + geom_vline(xintercept = 0, colour = "grey40") +
  geom_text(aes(label = ifelse(d > 0, paste0("+", d), d), hjust = ifelse(d > 0, -0.15, 1.15)), size = 3) +
  facet_wrap(~ paste0(grupo, "\n(", janela, "; total do grupo: ", ifelse(tot > 0, "+", ""), tot, ")"), scales = "free", ncol = 3) +
  scale_y_discrete(labels = function(x) str_remove(x, ".*___")) + scale_x_continuous(expand = expansion(mult = 0.25)) +
  scale_fill_manual(values = c(`TRUE` = cores[["verde"]], `FALSE` = cores[["vinho"]]), guide = "none") +
  labs(title = "Quais cursos puxam a variação de cada grupo", subtitle = "Os 8 cursos com maior variação absoluta de formados. No grupo com pico em 2023, a variação é contada a partir do pico",
       x = "Formados a mais (verde) ou a menos (vinho)", y = NULL, caption = fonte) + theme(axis.text.y = element_text(size = 8))
salvar(gH, "e10_contribuicoes.png", l = 13, a = 6.4)

# ---------------------------------------------------------------- I. coerencia interna
Zp <- L$Z; cm <- cor(t(Zp))
ord <- res |> arrange(grupo, desc(sil)) |> pull(curso_id)
cml <- as.data.frame(as.table(cm[ord, ord])) |> setNames(c("a", "b", "r")) |>
  mutate(a = factor(a, levels = ord), b = factor(b, levels = rev(ord)))
limites <- cumsum(table(res$grupo)[grupos]) + 0.5
gI <- ggplot(cml, aes(a, b, fill = r)) + geom_raster() +
  geom_vline(xintercept = limites[-length(limites)], colour = "black", linewidth = 0.4) +
  geom_hline(yintercept = length(ord) - limites[-length(limites)] + 1, colour = "black", linewidth = 0.4) +
  scale_fill_gradient2(low = cores[["vinho"]], mid = "white", high = cores[["verde"]], limits = c(-1, 1)) +
  labs(title = "Quanto as séries dos cursos se parecem (2022-2025)", subtitle = "Correlação entre cada par de cursos, ordenados por grupo (linhas pretas separam os grupos)",
       x = NULL, y = NULL, fill = "r", caption = "Fonte: dados_procura_graduacao_1.xlsx.") +
  theme(axis.text = element_blank(), panel.grid = element_blank(), legend.position = "right")
salvar(gI, "e11_coerencia.png", l = 8, a = 7.2)
gr <- res$grupo[match(rownames(cm), res$curso_id)]
coer <- expand.grid(i = seq_len(nrow(cm)), j = seq_len(nrow(cm))) |> filter(i < j) |>
  mutate(r = cm[cbind(i, j)], gi = gr[i], gj = gr[j]) |>
  mutate(par = ifelse(gi == gj, as.character(gi), "Entre grupos diferentes")) |> group_by(par) |>
  summarise(r_medio = round(mean(r), 2), pares = n(), .groups = "drop")
print(coer); N$coerencia <- setNames(as.list(coer$r_medio), coer$par)

# serie toda (2012-2019 + 2022-2025) dentro do grupo, para comparar
Zt <- ca |> filter(curso_id %in% res$curso_id, ano %in% c(2012:2019, 2022:2025)) |> select(curso_id, ano, conc) |>
  pivot_wider(names_from = ano, values_from = conc)
Mt <- as.matrix(Zt[, -1]); rownames(Mt) <- Zt$curso_id; Mt <- Mt[complete.cases(Mt) & apply(Mt, 1, sd) > 0, ]
Mt <- t(apply(Mt, 1, function(v) (v - mean(v)) / sd(v))); cmt <- cor(t(Mt)); grt <- res$grupo[match(rownames(cmt), res$curso_id)]
coer_t <- expand.grid(i = seq_len(nrow(cmt)), j = seq_len(nrow(cmt))) |> filter(i < j) |>
  mutate(r = cmt[cbind(i, j)], par = ifelse(grt[i] == grt[j], as.character(grt[i]), "Entre grupos diferentes")) |>
  group_by(par) |> summarise(r_medio = round(mean(r), 2), .groups = "drop")
print(coer_t); N$coerencia_serie_toda <- setNames(as.list(coer_t$r_medio), coer_t$par)

jsonlite::write_json(N, file.path(DIR_OUT, "numeros_explicacoes.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
write_csv(feat, file.path(DIR_OUT, "caracteristicas_cursos_pos_pandemia.csv"))
print(corF |> filter(p < 0.1) |> arrange(grupo, p) |> mutate(across(where(is.numeric), ~ signif(.x, 2))), n = 60)
print(coefs |> mutate(across(where(is.numeric), ~ signif(.x, 3))), n = 30)
print(med_E, n = 40)
cat("\nFIM 09\n")
