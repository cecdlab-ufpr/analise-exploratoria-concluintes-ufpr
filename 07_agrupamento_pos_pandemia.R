#cria o diretório das visualizações
suppressPackageStartupMessages({
  library(readxl); library(readr); library(dplyr); library(tidyr); library(stringr)
  library(ggplot2); library(scales); library(dtwclust); library(cluster)
})
set.seed(307)

ARQ_NOVA   <- "dados/brutos/dados_procura_graduacao_1.xlsx"   # rode com a pasta do projeto como diretorio de trabalho
ARQ_ANTIGA <- "dados/brutos/grad_curso_ano_202608281514.csv"
DIR_FIG <- "figuras/pos_pandemia"; DIR_OUT <- "dados/processados"
dir.create(DIR_FIG, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_OUT, showWarnings = FALSE, recursive = TRUE)

ANOS_AG   <- 2022:2025          # janela do agrupamento
PRE       <- 2017:2019          # patamar antes da pandemia (para contexto)
MIN_MEDIA <- 5                  # formados/ano minimos em 2022-2025
ARTEFATOS <- c("Física | Campus Centro Politécnico")
K_FIXO    <- 3                  # NA = escolher so pelos indices (dariam 2). Ver secao 4.
LIMIAR    <- 5                  # %/ano para chamar a tendencia de crescente/decrescente

cores <- c(azul = "#1F3A5F", laranja = "#C8651B", verde = "#2E6F4E",
           vinho = "#8C2F39", cinza = "#8A94A3", areia = "#C9B79C", roxo = "#5B4B8A")
theme_set(theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(colour = "grey30", size = 10.5),
        plot.caption = element_text(colour = "grey45", size = 8, hjust = 0),
        panel.grid.minor = element_blank(), strip.text = element_text(face = "bold", size = 11),
        plot.title.position = "plot", plot.caption.position = "plot", legend.position = "top"))
fonte   <- "Fonte: dados_procura_graduacao_1.xlsx (aba Dados)."
fonte2  <- "Fonte: grad_curso_ano (base antiga, 2015-2025)."
salvar  <- function(g, arq, l = 10, a = 5.6) ggsave(file.path(DIR_FIG, arq), g, width = l, height = a, dpi = 200, bg = "white")
faixa_pandemia <- function() annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey90")
N <- list()

# ------------------------------------------------------------------ 1. Base nova
unidade <- function(c) case_when(str_detect(c, "^Letras - ") & c != "Letras - Libras" ~ "Letras (habilitações)",
                                 str_detect(c, "^Ciências Exatas") ~ "Ciências Exatas", TRUE ~ c)
bruta <- read_excel(ARQ_NOVA, sheet = "Dados") |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, setor = Setor, grau = Grau, turno = Turno,
         chave = Chave, vagas = Vagas, insc = Inscritos, mat = `Matrículas`, evad = Evadidos, conc = Concluintes) |>
  mutate(across(c(vagas, insc, mat, evad, conc), ~ suppressWarnings(as.numeric(.x))))
stopifnot(nrow(bruta) == 2073)
base <- distinct(bruta) |> filter(ano >= 2012, ano <= 2025) |>
  group_by(ano, chave) |>
  summarise(curso = first(curso), campus = first(campus), setor = first(setor), grau = first(grau), turno = first(turno),
            across(c(vagas, insc, mat, evad, conc), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
nome_recente <- base |> group_by(chave) |> filter(ano == max(ano)) |> slice(1) |> ungroup() |> select(chave, curso_h = curso)
base <- base |> left_join(nome_recente, by = "chave") |>
  mutate(curso_h = unidade(curso_h), curso_id = paste(curso_h, campus, sep = " | "))

ca <- base |> filter(turno != "EaD") |>
  group_by(curso_id, ano) |>
  summarise(curso = first(curso_h), campus = first(campus), setor = first(setor),
            across(c(vagas, insc, mat, evad, conc), sum), .groups = "drop")

# ------------------------------------------------------------------ 2. Quem entra
uni <- ca |> filter(ano %in% ANOS_AG) |> group_by(curso_id) |>
  summarise(n_anos = n(), media = mean(conc), .groups = "drop")
ids <- uni |> filter(n_anos == length(ANOS_AG), media >= MIN_MEDIA, !curso_id %in% ARTEFATOS) |> pull(curso_id)
pequenos <- uni |> filter(n_anos == length(ANOS_AG), media < MIN_MEDIA) |> arrange(media)
N$n_cursos <- length(ids); N$n_pequenos <- nrow(pequenos)
N$n_incompletos <- sum(uni$n_anos < length(ANOS_AG))
N$cobertura <- round(sum(ca$conc[ca$curso_id %in% ids & ca$ano %in% ANOS_AG]) /
                     sum(base$conc[base$ano %in% ANOS_AG]) * 100, 1)
cat("cursos no agrupamento:", N$n_cursos, "| pequenos fora:", N$n_pequenos, "| cobertura dos formados 2022-25:", N$cobertura, "%\n")

info <- ca |> filter(curso_id %in% ids) |> group_by(curso_id, curso, campus, setor) |>
  summarise(primeiro = suppressWarnings(min(ano[conc > 0])), anos_base = n(),
            pre = mean(conc[ano %in% PRE]), media = mean(conc[ano %in% ANOS_AG]), .groups = "drop")
estrut <- base |> filter(curso_id %in% ids) |> group_by(curso_id) |>
  summarise(g = list(unique(grau)), ead = any(turno == "EaD"),
            mudou = paste(sort(unique(chave[ano == 2019])), collapse = "|") != paste(sort(unique(chave[ano == 2025])), collapse = "|"),
            .groups = "drop") |>
  mutate(tipo = sapply(g, function(x) {
    if (all(x %in% c("Licenciatura", "Segunda Licenciatura"))) "Só licenciatura"
    else if ("Múltiplo" %in% x || ("Licenciatura" %in% x && "Bacharelado" %in% x)) "Bacharelado e licenciatura"
    else if (all(x == "Tecnológico")) "Tecnológico" else "Bacharelado" }),
    ex_multiplo = sapply(g, function(x) "Múltiplo" %in% x)) |> select(-g)
info <- info |> left_join(estrut, by = "curso_id") |>
  mutate(regiao = ifelse(str_detect(campus, "Litoral|Pontal|Palotina|Jandaia|Toledo"), "Fora de Curitiba", "Curitiba"),
         setor_curto = str_remove(setor, "^Setor (de |)"),
         recente = primeiro >= 2015)   # comecou a formar gente de 2015 em diante

# ------------------------------------------------------------------ 3. Matriz padronizada
M <- ca |> filter(curso_id %in% ids, ano %in% ANOS_AG) |> select(curso_id, ano, conc) |>
  pivot_wider(names_from = ano, values_from = conc) |> arrange(curso_id)
X <- as.matrix(M[, -1]); rownames(X) <- M$curso_id
Z <- t(apply(X, 1, function(v) (v - mean(v)) / sd(v)))
stopifnot(!anyNA(Z))
serie_list <- lapply(seq_len(nrow(Z)), function(i) Z[i, ]); names(serie_list) <- rownames(Z)

# ------------------------------------------------------------------ 4. Agrupamento e escolha de k
ks <- 2:7
modelos <- tsclust(serie_list, type = "hierarchical", k = ks, distance = "Euclidean",
                   control = hierarchical_control(method = "ward.D2"), seed = 307)
ind <- sapply(modelos, cvi, type = c("Sil", "D", "COP", "DB", "DBstar", "CH", "SF"))
colnames(ind) <- paste0("k=", ks); print(round(t(ind), 3))
menor <- sapply(modelos, function(m) min(table(m@cluster)))
melhor <- c(apply(ind[c("Sil", "D", "CH", "SF"), ], 1, which.max), apply(ind[c("COP", "DB", "DBstar"), ], 1, which.min))
votos <- table(factor(ks[melhor], levels = ks)); print(votos)
k_indices <- ks[menor >= 4][which.max(votos[as.character(ks[menor >= 4])])]
# Os indices preferem k = 2, mas por pouco (silhueta 0,28 em k = 2 e 0,27 em k = 3).
# Como o agrupamento e hierarquico, k = 3 so divide em dois o maior grupo de k = 2,
# e essa divisao separa formatos com leitura diferente (alta continua x pico em 2023).
# Por isso o relatorio usa k = 3 e mostra os dois niveis. Para seguir so os indices, K_FIXO <- NA.
k_escolhido <- if (!is.na(K_FIXO)) K_FIXO else k_indices
cat("k pelos indices:", k_indices, "| k usado:", k_escolhido, "\n")
N$cvi <- lapply(seq_along(ks), function(i) c(k = ks[i], round(ind[, i], 3), menor = menor[i]))
N$votos <- as.list(votos); N$k_indices <- k_indices; N$k <- k_escolhido

hc  <- hclust(dist(Z), method = "ward.D2")
grupo_bruto <- cutree(hc, k_escolhido); grupo_k2 <- cutree(hc, 2)
stopifnot(all(grupo_bruto == modelos[[which(ks == k_escolhido)]]@cluster))
sil <- silhouette(grupo_bruto, dist(Z))
N$sil_media <- round(mean(sil[, "sil_width"]), 3)

# robustez: o mesmo k por outros metodos (ARI = 1 concordancia total; 0 = acaso)
ari <- function(a, b) round(cvi(a, b, type = "ARI"), 2)
alt <- list(
  "Hierárquico, ligação média"  = cutree(hclust(dist(Z), "average"), k_escolhido),
  "k-médias"                    = kmeans(Z, k_escolhido, nstart = 50)$cluster,
  "PAM (k-medoides)"            = pam(dist(Z), k_escolhido)$clustering,
  "Ward com DTW (janela 1 ano)" = tsclust(serie_list, type = "hierarchical", k = k_escolhido, distance = "dtw_basic",
                                          control = hierarchical_control(method = "ward.D2"),
                                          args = tsclust_args(dist = list(window.size = 1)))@cluster)
N$robustez <- lapply(alt, function(g) ari(grupo_bruto, g))
N$robustez_k2 <- ari(grupo_k2, cutree(hclust(dist(Z), "average"), 2))
print(unlist(N$robustez))

# ------------------------------------------------------------------ 5. Tendencia por curso
sen_rel <- function(y, anos) {
  p <- combn(seq_along(y), 2); s <- (y[p[2, ]] - y[p[1, ]]) / (anos[p[2, ]] - anos[p[1, ]])
  median(s) / mean(y) * 100
}
tend <- ca |> filter(curso_id %in% ids, ano %in% ANOS_AG) |> arrange(curso_id, ano) |>
  group_by(curso_id) |> summarise(sen_pct = sen_rel(conc, ano), .groups = "drop") |>
  mutate(tend = case_when(sen_pct > LIMIAR ~ "Crescente", sen_pct < -LIMIAR ~ "Decrescente", TRUE ~ "Estável"))

# nome de cada grupo pelo ano em que o formato medio tem o maior valor
cent <- as.data.frame(Z) |> mutate(curso_id = rownames(Z)) |>
  pivot_longer(-curso_id, names_to = "ano", values_to = "z") |> mutate(ano = as.integer(ano)) |>
  left_join(tibble(curso_id = names(grupo_bruto), g = grupo_bruto), by = "curso_id")
perfil_g <- cent |> group_by(g, ano) |> summarise(z = mean(z), .groups = "drop")
nome_g <- perfil_g |> group_by(g) |> slice_max(z, n = 1) |> ungroup() |>
  mutate(nome = case_when(ano == min(ANOS_AG) ~ "Queda depois de 2022",
                          ano == min(ANOS_AG) + 1 ~ "Pico em 2023, depois queda",
                          TRUE ~ "Em alta até 2025")) |> select(g, nome)
if (anyDuplicated(nome_g$nome)) nome_g$nome <- make.unique(nome_g$nome, sep = " ")
ordem_nomes <- c("Em alta até 2025", "Pico em 2023, depois queda", "Queda depois de 2022")
ordem_nomes <- c(intersect(ordem_nomes, nome_g$nome), setdiff(nome_g$nome, ordem_nomes))
pal <- setNames(c(cores[["verde"]], cores[["laranja"]], cores[["azul"]], cores[["roxo"]], cores[["vinho"]],
                  cores[["cinza"]], cores[["areia"]])[seq_along(ordem_nomes)], ordem_nomes)

res <- info |>
  left_join(tibble(curso_id = names(grupo_bruto), g = grupo_bruto, g2 = grupo_k2, sil = sil[, "sil_width"]), by = "curso_id") |>
  left_join(nome_g, by = "g") |> left_join(tend, by = "curso_id") |>
  mutate(grupo = factor(nome, levels = ordem_nomes))
# grupos de k = 2 nomeados pelos grupos de k = 3 que eles contem
lab_k2 <- res |> distinct(g2, nome) |> group_by(g2) |> summarise(nome2 = paste(nome, collapse = " + "), .groups = "drop")
res <- res |> left_join(lab_k2, by = "g2")

# ------------------------------------------------------------------ 6. Series por grupo (todos os anos)
serie_g <- ca |> filter(curso_id %in% ids) |> left_join(res |> select(curso_id, grupo), by = "curso_id") |>
  group_by(grupo, ano) |>
  summarise(conc = sum(conc), mat = sum(mat), evad = sum(evad), insc = sum(insc), vagas = sum(vagas),
            n_cursos = sum(conc > 0 | mat > 0), .groups = "drop")
# cursos presentes nos 14 anos (para que a soma de 2012-2019 nao cresca so porque cursos entram na base)
completos14 <- ca |> filter(curso_id %in% ids) |> count(curso_id) |> filter(n == 14) |> pull(curso_id)
serie_g14 <- ca |> filter(curso_id %in% completos14) |> left_join(res |> select(curso_id, grupo), by = "curso_id") |>
  group_by(grupo, ano) |> summarise(conc = sum(conc), .groups = "drop") |>
  group_by(grupo) |> mutate(idx = conc / mean(conc[ano %in% PRE]) * 100) |> ungroup()
N$n_completos14 <- as.list(table(res$grupo[res$curso_id %in% completos14]))

resumo <- res |> group_by(grupo) |>
  summarise(cursos = n(), sil = mean(sil),
            crescente = sum(tend == "Crescente"), estavel = sum(tend == "Estável"), decrescente = sum(tend == "Decrescente"),
            sen_mediana = median(sen_pct), .groups = "drop") |>
  left_join(serie_g |> group_by(grupo) |>
              summarise(c2022 = conc[ano == 2022], c2023 = conc[ano == 2023], c2024 = conc[ano == 2024],
                        c2025 = conc[ano == 2025], pre = mean(conc[ano %in% PRE]), c2019 = conc[ano == 2019],
                        c2020 = conc[ano == 2020], c2021 = conc[ano == 2021], .groups = "drop"), by = "grupo") |>
  mutate(var_22_25 = (c2025 / c2022 - 1) * 100, rec22 = c2022 / pre * 100, rec25 = c2025 / pre * 100,
         pico = c("2022", "2023", "2024", "2025")[apply(cbind(c2022, c2023, c2024, c2025), 1, which.max)])
print(resumo |> mutate(across(where(is.numeric), ~ round(.x, 1))), width = Inf)

# ------------------------------------------------------------------ 7. Explicacoes: base antiga (ingressantes, trancamento)
antiga <- read_csv(ARQ_ANTIGA, show_col_types = FALSE) |> filter(turno != "EaD")
nomes <- bind_rows(base |> distinct(c = curso, campus, curso_id), base |> distinct(c = curso_h, campus, curso_id)) |>
  mutate(k = unidade(str_trim(c))) |> distinct(k, campus, curso_id)
stopifnot(!anyDuplicated(nomes[, c("k", "campus")]))
antiga <- antiga |> mutate(k = unidade(str_trim(curso))) |> left_join(nomes, by = c("k", "campus"))
N$antiga_ligada_pct <- round(sum(antiga$conc[!is.na(antiga$curso_id)]) / sum(antiga$conc) * 100, 1)
ant_c <- antiga |> filter(curso_id %in% ids) |> group_by(curso_id, ano) |>
  summarise(ing = sum(ing), tranc = sum(tranc), conc_1s = sum(conc_1s), conc_2s = sum(conc_2s),
            mat_1s = sum(mat_1s), mat_2s = sum(mat_2s), .groups = "drop")
N$cursos_com_ingressantes <- n_distinct(ant_c$curso_id)

m <- function(x, a, w) { v <- x[a %in% w]; if (length(v) == 0) NA_real_ else mean(v) }
explica <- ca |> filter(curso_id %in% ids) |> left_join(ant_c, by = c("curso_id", "ano")) |>
  group_by(curso_id) |>
  summarise(rec22 = m(conc, ano, 2022) / m(conc, ano, PRE),                  # quanto 2022 ja tinha voltado ao patamar 2017-19
            rec25 = m(conc, ano, 2024:2025) / m(conc, ano, PRE),             # e o fim da serie
            d_ing = m(ing, ano, 2020:2021) / m(ing, ano, 2018:2019) - 1,     # turmas que entraram na pandemia x antes
            d_insc = m(insc, ano, 2022:2025) / m(insc, ano, PRE) - 1,       # procura no vestibular hoje x antes
            ev_pre = sum(evad[ano %in% PRE]) / sum(mat[ano %in% PRE]),
            ev_pand = sum(evad[ano %in% 2021:2022]) / sum(mat[ano %in% 2021:2022]),
            tr_pre = sum(tranc[ano %in% PRE]) / sum(mat[ano %in% PRE]),
            tr_22 = sum(tranc[ano %in% 2022]) / sum(mat[ano %in% 2022]),
            .groups = "drop") |>
  mutate(across(where(is.numeric), ~ ifelse(is.finite(.x), .x, NA_real_))) |>
  left_join(res |> select(curso_id, grupo, sen_pct), by = "curso_id")
vars_exp <- c(rec22 = "Formados em 2022 / média 2017-19", rec25 = "Formados em 2024-25 / média 2017-19",
              d_ing = "Ingressantes 2020-21 / 2018-19 (variação)", d_insc = "Inscritos 2022-25 / 2017-19 (variação)",
              ev_pand = "Evasão / matrícula em 2021-22", ev_pre = "Evasão / matrícula em 2017-19",
              tr_22 = "Trancamentos / matrícula em 2022", tr_pre = "Trancamentos / matrícula em 2017-19")
testes <- lapply(names(vars_exp), function(v) {
  d <- explica[!is.na(explica[[v]]), ]
  tibble(var = v, rotulo = vars_exp[[v]], n = nrow(d),
         p_kw = kruskal.test(d[[v]], d$grupo)$p.value,
         rho_sen = cor(d[[v]], d$sen_pct, method = "spearman"))
}) |> bind_rows()
med_exp <- explica |> group_by(grupo) |>
  summarise(across(all_of(names(vars_exp)), ~ median(.x, na.rm = TRUE)), .groups = "drop")
print(med_exp |> mutate(across(where(is.numeric), ~ round(.x, 3))), width = Inf)
print(testes |> mutate(across(where(is.numeric), ~ signif(.x, 3))))
N$explica_mediana <- lapply(split(med_exp, med_exp$grupo), function(r) as.list(r |> select(-grupo) |> mutate(across(everything(), ~ round(.x, 3)))))
N$explica_testes <- lapply(split(testes, testes$var), function(r) list(n = r$n, p_kw = signif(r$p_kw, 3), rho_sen = round(r$rho_sen, 2)))

# series por grupo da base antiga (ingressantes e trancamento) e da nova (procura, evasao)
ant_g <- ant_c |> left_join(res |> select(curso_id, grupo), by = "curso_id") |>
  group_by(grupo, ano) |> summarise(ing = sum(ing), tranc = sum(tranc), .groups = "drop")
proc_g <- serie_g |> select(grupo, ano, insc, vagas, mat, evad) |> left_join(ant_g, by = c("grupo", "ano")) |>
  mutate(tx_evasao = evad / mat * 100)
N$ing_grupo <- lapply(split(ant_g, ant_g$grupo), function(d) setNames(as.list(d$ing), d$ano))
N$mat_grupo <- lapply(split(serie_g, serie_g$grupo), function(d) setNames(as.list(d$mat), d$ano))
N$insc_grupo <- lapply(split(serie_g, serie_g$grupo), function(d) setNames(as.list(d$insc), d$ano))

# composicao
tab <- function(v) res |> count(grupo, .data[[v]]) |> group_by(grupo) |> mutate(pct = round(n / sum(n) * 100)) |> ungroup()
comp_setor <- tab("setor_curto"); comp_tipo <- tab("tipo"); comp_reg <- tab("regiao"); comp_tend <- tab("tend")
comp_rec <- res |> mutate(recente = ifelse(recente, "Começou a formar em 2015 ou depois", "Já formava antes de 2015")) |>
  count(grupo, recente) |> group_by(grupo) |> mutate(pct = round(n / sum(n) * 100)) |> ungroup()
print(as.data.frame(comp_tipo)); print(as.data.frame(comp_reg)); print(as.data.frame(comp_tend)); print(as.data.frame(comp_rec))
N$setor_por_grupo <- comp_setor |> select(-pct) |> pivot_wider(names_from = grupo, values_from = n, values_fill = 0) |> as.list()
N$fisher_regiao <- signif(fisher.test(table(res$grupo, res$regiao))$p.value, 3)
N$fisher_tipo   <- signif(fisher.test(table(res$grupo, res$tipo), simulate.p.value = TRUE, B = 1e5)$p.value, 3)
N$fisher_recente <- signif(fisher.test(table(res$grupo, res$recente))$p.value, 3)

# comparacao com o agrupamento da serie toda (04_agrupamento.R), nos cursos em comum
if (file.exists(file.path(DIR_OUT, "grupos_cursos.csv"))) {
  antigo <- read_csv(file.path(DIR_OUT, "grupos_cursos.csv"), show_col_types = FALSE) |> select(curso_id, grupo_serie_toda = grupo)
  cruz <- res |> select(curso_id, grupo) |> inner_join(antigo, by = "curso_id") |> count(grupo_serie_toda, grupo)
  print(cruz |> pivot_wider(names_from = grupo, values_from = n, values_fill = 0))
  N$cruzamento <- cruz |> pivot_wider(names_from = grupo, values_from = n, values_fill = 0) |> as.list()
}

# ------------------------------------------------------------------ 8. O que aconteceu na UFPR (todos os anos)
ufpr <- base |> group_by(ano) |> summarise(conc = sum(conc), mat = sum(mat), evad = sum(evad), insc = sum(insc), .groups = "drop")
ufpr_ant <- read_csv(ARQ_ANTIGA, show_col_types = FALSE) |> group_by(ano) |>
  summarise(ing = sum(ing), tranc = sum(tranc), conc_1s = sum(conc_1s), conc_2s = sum(conc_2s),
            mat_1s = sum(mat_1s), mat_2s = sum(mat_2s), evad_a = sum(evad), .groups = "drop")
N$ufpr <- list(conc = setNames(as.list(ufpr$conc), ufpr$ano), insc = setNames(as.list(ufpr$insc), ufpr$ano),
               ing = setNames(as.list(ufpr_ant$ing), ufpr_ant$ano), tranc = setNames(as.list(ufpr_ant$tranc), ufpr_ant$ano),
               evad = setNames(as.list(ufpr$evad), ufpr$ano), mat = setNames(as.list(ufpr$mat), ufpr$ano),
               conc_1s = setNames(as.list(ufpr_ant$conc_1s), ufpr_ant$ano), conc_2s = setNames(as.list(ufpr_ant$conc_2s), ufpr_ant$ano))

# ------------------------------------------------------------------ 9. Figuras
lab_g <- setNames(paste0(resumo$grupo, " (", resumo$cursos, " cursos)"), resumo$grupo)

# p1: o que a pandemia fez nos registros da UFPR
p1d <- bind_rows(
  ufpr |> transmute(ano, painel = "Concluintes", serie = "Total no ano", v = conc),
  ufpr_ant |> transmute(ano, painel = "Concluintes", serie = "1º semestre", v = conc_1s),
  ufpr_ant |> transmute(ano, painel = "Concluintes", serie = "2º semestre", v = conc_2s),
  ufpr_ant |> transmute(ano, painel = "Ingressantes (todas as vias)", serie = "Total no ano", v = ing),
  ufpr |> transmute(ano, painel = "Evadidos", serie = "Total no ano", v = evad),
  ufpr_ant |> transmute(ano, painel = "Trancamentos", serie = "Total no ano", v = tranc)) |>
  filter(ano >= 2012) |>
  mutate(painel = factor(painel, levels = c("Concluintes", "Ingressantes (todas as vias)", "Evadidos", "Trancamentos")))
g1 <- ggplot(p1d, aes(ano, v, colour = serie)) +
  faixa_pandemia() +
  annotate("rect", xmin = 2021.6, xmax = 2025.4, ymin = -Inf, ymax = Inf, fill = cores[["areia"]], alpha = 0.25) +
  geom_line(linewidth = 1) + geom_point(size = 1.4) +
  facet_wrap(~ painel, scales = "free_y", ncol = 2) +
  scale_colour_manual(values = c("Total no ano" = cores[["azul"]], "1º semestre" = cores[["laranja"]], "2º semestre" = cores[["verde"]])) +
  scale_x_continuous(breaks = c(2012, 2015, 2019, 2022, 2025)) + scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  expand_limits(y = 0) +
  labs(title = "O que a pandemia fez com os registros da UFPR",
       subtitle = "Faixa cinza: 2020-2021 (calendário suspenso e ensino remoto). Faixa bege: 2022-2025, a janela do agrupamento",
       x = NULL, y = NULL, colour = NULL,
       caption = paste("Concluintes (total) e evadidos:", str_remove(fonte, "Fonte: "), "Semestres, ingressantes e trancamentos:", str_remove(fonte2, "Fonte: ")))
salvar(g1, "p1_pandemia_ufpr.png", l = 11, a = 6.6)

# p2: series dos grupos com todos os anos (cursos presentes nos 14 anos), indice 2017-19 = 100
g2 <- ggplot(serie_g14, aes(ano, idx, colour = grupo, group = grupo)) +
  faixa_pandemia() +
  annotate("rect", xmin = 2021.6, xmax = 2025.4, ymin = -Inf, ymax = Inf, fill = cores[["areia"]], alpha = 0.25) +
  annotate("text", x = 2020.5, y = 40, label = "pandemia", size = 3, colour = "grey40") +
  annotate("text", x = 2023.5, y = 40, label = "janela do\nagrupamento", size = 3, colour = "grey40", lineheight = 0.9) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.3) + geom_point(size = 1.8) +
  scale_colour_manual(values = pal, labels = lab_g) +
  scale_x_continuous(breaks = c(2012, 2015, 2019, 2022, 2025)) +
  coord_cartesian(ylim = c(35, NA)) +
  labs(title = "Os três grupos com todos os anos",
       subtitle = "Soma dos formados dos cursos de cada grupo presentes nos 14 anos. Índice: média 2017-2019 do grupo = 100",
       x = NULL, y = "Índice (2017-2019 = 100)", colour = NULL, caption = fonte) +
  guides(colour = guide_legend(nrow = 2)) + theme(legend.text = element_text(size = 9.5))
salvar(g2, "p2_grupos_todos_anos.png", l = 10, a = 5.6)

# p3: os formatos 2022-2025 (z-score)
cent2 <- cent |> left_join(res |> select(curso_id, grupo), by = "curso_id")
media_g <- cent2 |> group_by(grupo, ano) |> summarise(z = mean(z), .groups = "drop")
g3 <- ggplot(cent2, aes(ano, z, group = curso_id)) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "dashed") +
  geom_line(aes(colour = grupo), alpha = 0.25, linewidth = 0.5) +
  geom_line(data = media_g, aes(ano, z, colour = grupo, group = grupo), linewidth = 1.8, inherit.aes = FALSE) +
  geom_point(data = media_g, aes(ano, z, colour = grupo), size = 2.2, inherit.aes = FALSE) +
  facet_wrap(~ grupo, nrow = 1, labeller = labeller(grupo = function(x) str_wrap(lab_g[x], 28))) +
  scale_colour_manual(values = pal, guide = "none") +
  labs(title = "Os formatos que o agrupamento encontrou em 2022-2025",
       subtitle = "Cada linha fina é um curso (formados padronizados: média 0, desvio 1). A linha grossa é a média do grupo",
       x = NULL, y = "Formados padronizados", caption = fonte)
salvar(g3, "p3_grupos_formato.png", l = 11, a = 4.8)

# p4: indices de validade
ind_long <- as.data.frame(t(ind)) |> mutate(k = ks) |> pivot_longer(-k) |>
  mutate(name = recode(name, Sil = "Silhueta (maior)", D = "Dunn (maior)", CH = "Calinski-Harabasz (maior)",
                       SF = "Score Function (maior)", COP = "COP (menor)", DB = "Davies-Bouldin (menor)",
                       DBstar = "Davies-Bouldin* (menor)"))
g4 <- ggplot(ind_long, aes(k, value)) + geom_line(colour = cores[["azul"]]) + geom_point(colour = cores[["azul"]]) +
  geom_vline(xintercept = k_indices, colour = cores[["cinza"]], linetype = "dotted") +
  geom_vline(xintercept = k_escolhido, colour = cores[["laranja"]], linetype = "dashed") +
  facet_wrap(~ name, scales = "free_y", ncol = 4) +
  labs(title = "Índices de validade por número de grupos (2022-2025)",
       subtitle = paste0("Pontilhado cinza: k preferido pelos índices (", k_indices, "). Tracejado laranja: k usado (", k_escolhido, ")"),
       x = "Número de grupos (k)", y = NULL, caption = fonte)
salvar(g4, "p4_indices_k.png", l = 11, a = 5)

# p5: dendrograma com os cortes em 2 e 3 grupos
ord <- hc$order; altura_k <- sort(hc$height, decreasing = TRUE)
dd <- tibble(curso_id = hc$labels[ord], pos = seq_along(ord)) |> left_join(res |> select(curso_id, grupo), by = "curso_id")
seg <- function(h) {   # desenha o dendrograma em segmentos
  n <- length(h$order); x <- numeric(n); x[h$order] <- seq_len(n)
  pos <- matrix(0, n - 1, 2); out <- list()
  for (i in seq_len(n - 1)) {
    xy <- sapply(1:2, function(j) { a <- h$merge[i, j]; if (a < 0) c(x[-a], 0) else c(pos[a, 1], h$height[a]) })
    pos[i, ] <- c(mean(xy[1, ]), h$height[i])
    out[[i]] <- tibble(x = c(xy[1, 1], xy[1, 1], xy[1, 2]), y = c(xy[2, 1], h$height[i], h$height[i]),
                       xend = c(xy[1, 1], xy[1, 2], xy[1, 2]), yend = c(h$height[i], h$height[i], xy[2, 2]))
  }
  bind_rows(out)
}
g5 <- ggplot(seg(hc)) + geom_segment(aes(x, y, xend = xend, yend = yend), colour = "grey35", linewidth = 0.35) +
  geom_tile(data = dd, aes(x = pos, y = -0.6, fill = grupo), height = 1, inherit.aes = FALSE) +
  geom_hline(yintercept = mean(altura_k[1:2]), colour = cores[["cinza"]], linetype = "dotted") +
  geom_hline(yintercept = mean(altura_k[2:3]), colour = cores[["laranja"]], linetype = "dashed") +
  annotate("text", x = 2, y = mean(altura_k[1:2]), label = "corte em 2 grupos", hjust = 0, vjust = -0.4, size = 3, colour = "grey40") +
  annotate("text", x = 2, y = mean(altura_k[2:3]), label = "corte em 3 grupos", hjust = 0, vjust = -0.4, size = 3, colour = cores[["laranja"]]) +
  scale_fill_manual(values = pal) +
  labs(title = "Árvore do agrupamento (Ward, distância euclidiana)",
       subtitle = "Cada folha é um curso; a faixa colorida embaixo mostra o grupo. Quanto mais alta a junção, mais diferentes os ramos",
       x = NULL, y = "Altura da junção", fill = NULL, caption = fonte) +
  theme(axis.text.x = element_blank(), panel.grid = element_blank())
salvar(g5, "p5_dendrograma.png", l = 11, a = 5)

# p6: explicacoes por grupo (medianas por curso)
exp_long <- explica |> select(grupo, rec22, rec25, d_ing, d_insc, ev_pre, ev_pand) |>
  pivot_longer(-grupo) |> filter(!is.na(value)) |>
  mutate(value = ifelse(name %in% c("rec22", "rec25"), value * 100, ifelse(name %in% c("d_ing", "d_insc"), value * 100, value * 100)),
         rotulo = recode(name,
                         rec22 = "Formados em 2022\n(% da média 2017-19)", rec25 = "Formados em 2024-25\n(% da média 2017-19)",
                         d_ing = "Ingressantes 2020-21\n(variação % contra 2018-19)", d_insc = "Inscritos 2022-25\n(variação % contra 2017-19)",
                         ev_pre = "Evadidos por 100\nmatrículas, 2017-19", ev_pand = "Evadidos por 100\nmatrículas, 2021-22"),
         rotulo = factor(rotulo, levels = unique(rotulo[order(match(name, c("rec22", "rec25", "d_ing", "d_insc", "ev_pre", "ev_pand")))])))
med6 <- exp_long |> group_by(grupo, rotulo) |> summarise(v = median(value), .groups = "drop")
g6 <- ggplot(exp_long, aes(grupo, value, colour = grupo)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_jitter(width = 0.15, alpha = 0.35, size = 1.3) +
  geom_point(data = med6, aes(grupo, v), size = 4, shape = 18) +
  geom_text(data = med6, aes(grupo, v, label = round(v)), colour = "black", size = 3.2, nudge_x = 0.33, fontface = "bold") +
  facet_wrap(~ rotulo, scales = "free_y", ncol = 3) +
  scale_colour_manual(values = pal, guide = "none") +
  scale_x_discrete(labels = function(x) str_wrap(x, 12)) +
  labs(title = "O que diferencia os grupos",
       subtitle = "Cada ponto claro é um curso; o losango é a mediana do grupo (valor escrito ao lado)",
       x = NULL, y = NULL, caption = paste(fonte, "Ingressantes:", str_remove(fonte2, "Fonte: "))) +
  theme(axis.text.x = element_text(size = 8.5))
salvar(g6, "p6_explicacoes.png", l = 11, a = 7)

# p7: procura e ingressantes por grupo ao longo dos anos (indice 2017-19 = 100)
p7d <- proc_g |> select(grupo, ano, `Inscritos no vestibular` = insc, `Ingressantes` = ing, `Matrículas` = mat) |>
  pivot_longer(-c(grupo, ano)) |> filter(!is.na(value), !(name == "Matrículas" & ano == 2020)) |>
  group_by(grupo, name) |> mutate(idx = value / mean(value[ano %in% PRE]) * 100) |> ungroup()
g7 <- ggplot(p7d, aes(ano, idx, colour = grupo)) +
  faixa_pandemia() + geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.1) + geom_point(size = 1.3) +
  facet_wrap(~ name, nrow = 1) +
  scale_colour_manual(values = pal, labels = lab_g) +
  scale_x_continuous(breaks = c(2012, 2016, 2019, 2022, 2025)) +
  labs(title = "Procura, entrada e estoque de alunos por grupo",
       subtitle = "Índice: média 2017-2019 do grupo = 100. Matrícula de 2020 omitida (1º semestre sem registro)",
       x = NULL, y = "Índice (2017-2019 = 100)", colour = NULL,
       caption = paste("Inscritos e matrículas:", str_remove(fonte, "Fonte: "), "Ingressantes:", str_remove(fonte2, "Fonte: "))) +
  guides(colour = guide_legend(nrow = 2))
salvar(g7, "p7_procura_ingresso.png", l = 11, a = 4.8)

# p8: quem esta em cada grupo (um painel por dimensao, cada um com sua legenda)
cores_cat <- list(
  "Tipo de curso" = c("Bacharelado" = cores[["azul"]], "Bacharelado e licenciatura" = cores[["verde"]],
                      "Só licenciatura" = cores[["laranja"]], "Tecnológico" = cores[["roxo"]]),
  "Localização" = c("Curitiba" = cores[["azul"]], "Fora de Curitiba" = cores[["laranja"]]),
  "Tendência 2022-2025 do curso" = c("Crescente" = cores[["verde"]], "Estável" = cores[["cinza"]], "Decrescente" = cores[["vinho"]]),
  "Idade do curso" = c("Já formava antes de 2015" = cores[["azul"]], "Começou a formar em 2015 ou depois" = cores[["areia"]]))
dados_cat <- list("Tipo de curso" = comp_tipo |> rename(cat = tipo), "Localização" = comp_reg |> rename(cat = regiao),
                  "Tendência 2022-2025 do curso" = comp_tend |> rename(cat = tend), "Idade do curso" = comp_rec |> rename(cat = recente))
painel_cat <- function(dim) {
  d <- dados_cat[[dim]] |> mutate(cat = factor(cat, levels = names(cores_cat[[dim]])))
  ggplot(d, aes(pct, grupo, fill = cat)) +
    geom_col(width = 0.7, colour = "white", position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(pct >= 9, paste0(pct, "%"), "")), position = position_stack(vjust = 0.5, reverse = TRUE),
              size = 3, colour = "white", fontface = "bold") +
    scale_y_discrete(limits = rev, labels = function(x) str_wrap(x, 18)) +
    scale_fill_manual(values = cores_cat[[dim]]) +
    labs(subtitle = dim, x = NULL, y = NULL, fill = NULL) + guides(fill = guide_legend(ncol = 1)) +
    theme(legend.position = "right", panel.grid = element_blank(), axis.text.x = element_blank(),
          plot.subtitle = element_text(face = "bold", colour = "black", size = 11))
}
g8 <- patchwork::wrap_plots(lapply(names(cores_cat), painel_cat), ncol = 1) +
  patchwork::plot_annotation(title = "Quem está em cada grupo", subtitle = "% dos cursos de cada grupo", caption = fonte)
salvar(g8, "p8_composicao.png", l = 10, a = 8.6)

# p9: exemplos tipicos (os 3 cursos com maior silhueta de cada grupo, entre os com 20+ formados/ano)
ex <- res |> filter(media >= 20) |> group_by(grupo) |> slice_max(sil, n = 3, with_ties = FALSE) |> ungroup()
g9 <- ca |> filter(curso_id %in% ex$curso_id) |> left_join(ex |> select(curso_id, grupo), by = "curso_id") |>
  mutate(rot = paste0(curso, " (", str_remove(str_remove(campus, "^Campus "), " \\(.*"), ")"),
         rot = factor(rot, levels = unique(rot[order(grupo)]))) |>
  ggplot(aes(ano, conc, colour = grupo)) +
  faixa_pandemia() +
  annotate("rect", xmin = 2021.6, xmax = 2025.4, ymin = -Inf, ymax = Inf, fill = cores[["areia"]], alpha = 0.25) +
  geom_line(linewidth = 1) + geom_point(size = 1.2) +
  facet_wrap(~ rot, scales = "free_y", ncol = 3, labeller = label_wrap_gen(32)) +
  scale_colour_manual(values = pal) + scale_x_continuous(breaks = c(2012, 2016, 2019, 2022, 2025)) + expand_limits(y = 0) +
  labs(title = "Exemplos típicos de cada grupo, com todos os anos",
       subtitle = "Os três cursos mais próximos do formato do grupo (maior silhueta), entre os que formam 20 ou mais por ano. Faixa bege: 2022-2025",
       x = NULL, y = "Concluintes", colour = NULL, caption = fonte) + theme(strip.text = element_text(size = 9))
salvar(g9, "p9_exemplos.png", l = 11, a = 7.5)

# ------------------------------------------------------------------ 10. Exportacao
membros <- res |> left_join(explica |> select(curso_id, rec22, rec25, d_ing, d_insc), by = "curso_id") |>
  left_join(as.data.frame(X) |> mutate(curso_id = rownames(X)), by = "curso_id") |>
  arrange(grupo, desc(media)) |>
  transmute(grupo, grupo_k2 = nome2, curso_id, setor_curto, tipo, regiao, recente,
            `2022`, `2023`, `2024`, `2025`, media = round(media, 1), pre = round(pre, 1),
            sen_pct = round(sen_pct, 1), tend, sil = round(sil, 2),
            rec22 = round(rec22 * 100), rec25 = round(rec25 * 100), d_ing = round(d_ing * 100), d_insc = round(d_insc * 100))
write_csv(membros, file.path(DIR_OUT, "grupos_pos_pandemia.csv"))
write_csv(pequenos, file.path(DIR_OUT, "cursos_pequenos_pos_pandemia.csv"))
write_csv(resumo, file.path(DIR_OUT, "resumo_grupos_pos_pandemia.csv"))
N$resumo <- lapply(split(resumo, resumo$grupo), function(r) as.list(r |> select(-grupo) |> mutate(across(where(is.numeric), ~ round(.x, 2)))))
N$tend_cursos <- as.list(table(res$tend))
jsonlite::write_json(N, file.path(DIR_OUT, "numeros_pos_pandemia.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
saveRDS(list(ca = ca, ant_c = ant_c, info = info, res = res, resumo = resumo, membros = membros, explica = explica, testes = testes, proc_g = proc_g,
             serie_g = serie_g, serie_g14 = serie_g14, ind = ind, Z = Z, X = X, hc = hc, ufpr = ufpr, ufpr_ant = ufpr_ant,
             comp = list(setor = comp_setor, tipo = comp_tipo, regiao = comp_reg, tend = comp_tend, recente = comp_rec)),
        file.path(DIR_OUT, "agrupamento_pos_pandemia.rds"))
cat("\nFIM. k usado =", k_escolhido, "| k pelos indices =", k_indices, "| silhueta media =", N$sil_media, "\n")
