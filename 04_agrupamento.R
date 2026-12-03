#
suppressPackageStartupMessages({
  library(readxl); library(readr); library(dplyr); library(tidyr); library(stringr)
  library(ggplot2); library(scales); library(dtwclust); library(trend); library(cluster)
})
set.seed(307)

ARQ_NOVA <- "dados/brutos/dados_procura_graduacao_1.xlsx"   # rode com a pasta do projeto como diretorio de trabalho
DIR_FIG  <- "figuras/agrupamento"; DIR_OUT <- "dados/processados"
dir.create(DIR_FIG, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_OUT, showWarnings = FALSE, recursive = TRUE)

ANOS     <- c(2012:2019, 2022:2025)          # sem 2020-2021
INICIO   <- 2012:2014; PRE <- 2017:2019; POS <- 2023:2025
ARTEFATOS <- c("Física | Campus Centro Politécnico")
K_FIXO   <- NA        # deixe NA para escolher pelos indices; ou fixe (ex.: 4)
JANELA   <- 2         # janela de Sakoe-Chiba do DTW, em anos

cores <- c(azul = "#1F3A5F", laranja = "#C8651B", verde = "#2E6F4E",
           vinho = "#8C2F39", cinza = "#8A94A3", areia = "#C9B79C", roxo = "#5B4B8A")
theme_set(theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(colour = "grey30", size = 10.5),
        plot.caption = element_text(colour = "grey45", size = 8, hjust = 0),
        panel.grid.minor = element_blank(), strip.text = element_text(face = "bold", size = 11),
        plot.title.position = "plot", plot.caption.position = "plot", legend.position = "top"))
fonte <- "Fonte: dados_procura_graduacao_1.xlsx (aba Dados). 2020-2021 fora da análise."
salvar <- function(g, arq, l = 10, a = 5.6) ggsave(file.path(DIR_FIG, arq), g, width = l, height = a, dpi = 200, bg = "white")
N <- list()

# ---------------------------------------------------- 1. Base (igual ao 03)
bruta <- read_excel(ARQ_NOVA, sheet = "Dados") |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, setor = Setor, grau = Grau,
         turno = Turno, chave = Chave, mat = `Matrículas`, evad = Evadidos, conc = Concluintes) |>
  mutate(across(c(mat, evad, conc), ~ suppressWarnings(as.numeric(.x))))
stopifnot(nrow(bruta) == 2073)
base <- distinct(bruta) |> filter(ano >= 2012, ano <= 2025) |>
  group_by(ano, chave) |>
  summarise(curso = first(curso), campus = first(campus), setor = first(setor),
            grau = first(grau), turno = first(turno),
            mat = sum(mat, na.rm = TRUE), conc = sum(conc, na.rm = TRUE), .groups = "drop")
nome_recente <- base |> group_by(chave) |> filter(ano == max(ano)) |> slice(1) |> ungroup() |>
  select(chave, curso_h = curso)
base <- base |> left_join(nome_recente, by = "chave") |>
  mutate(curso_id = paste(curso_h, campus, sep = " | "))

cursos_ano_todos <- base |> group_by(curso_id, ano) |> summarise(conc = sum(conc), .groups = "drop")
completos <- cursos_ano_todos |> count(curso_id) |> filter(n == 14) |> pull(curso_id)
painel_ids <- setdiff(completos, ARTEFATOS)
stopifnot(length(painel_ids) == 86)

# serie sem as Chaves EaD (formam em ondas, nao em fluxo anual)
ca <- base |> filter(curso_id %in% painel_ids, turno != "EaD") |>
  group_by(curso_id, ano) |>
  summarise(curso = first(curso_h), campus = first(campus), setor = first(setor),
            conc = sum(conc), mat = sum(mat), .groups = "drop") |>
  complete(curso_id, ano = 2012:2025, fill = list(conc = 0, mat = 0)) |>
  group_by(curso_id) |> fill(curso, campus, setor, .direction = "downup") |> ungroup()

# ---------------------------------------------------- 2. Quem entra no agrupamento
info <- ca |> group_by(curso_id, curso, campus, setor) |>
  summarise(inicio = mean(conc[ano %in% INICIO]), pre = mean(conc[ano %in% PRE]),
            pos = mean(conc[ano %in% POS]), media = mean(conc[ano %in% ANOS]),
            primeiro = suppressWarnings(min(ano[conc > 0])), .groups = "drop") |>
  mutate(implantacao = inicio == 0)

# tipo de curso pelos graus (igual ao 03) e mudanca de estrutura (Chaves de 2012 != de 2025)
estrut <- base |> filter(curso_id %in% painel_ids) |> group_by(curso_id) |>
  summarise(g = list(unique(grau)),
            ch12 = paste(sort(unique(chave[ano == 2012])), collapse = "|"),
            ch25 = paste(sort(unique(chave[ano == 2025])), collapse = "|"),
            ead = any(turno == "EaD"), .groups = "drop") |>
  mutate(tipo = sapply(g, function(x) {
    if (all(x %in% c("Licenciatura", "Segunda Licenciatura"))) "Só licenciatura"
    else if ("Múltiplo" %in% x || ("Licenciatura" %in% x && "Bacharelado" %in% x)) "Bacharelado e licenciatura"
    else if (all(x == "Tecnológico")) "Tecnológico" else "Bacharelado" }),
    ex_multiplo = sapply(g, function(x) "Múltiplo" %in% x),
    mudou = ch12 != ch25,
    mudanca = case_when(ex_multiplo ~ "Múltiplo desmembrado em 2020",
                        mudou ~ "Mudou de turno/grau", TRUE ~ "Sem mudança")) |>
  select(curso_id, tipo, ex_multiplo, mudanca, ead)
info <- info |> left_join(estrut, by = "curso_id") |>
  mutate(regiao = ifelse(str_detect(campus, "Litoral|Pontal|Palotina|Jandaia|Toledo"), "Fora de Curitiba", "Curitiba"),
         setor_curto = str_remove(setor, "^Setor (de |)"))

ids_ag <- info |> filter(!implantacao) |> pull(curso_id)
N$n_painel <- 86; N$n_implantacao <- sum(info$implantacao); N$n_agrupados <- length(ids_ag)
cat("agrupados:", N$n_agrupados, "| implantacao:", N$n_implantacao, "\n")

# ---------------------------------------------------- 3. Matriz padronizada
M <- ca |> filter(curso_id %in% ids_ag, ano %in% ANOS) |> select(curso_id, ano, conc) |>
  pivot_wider(names_from = ano, values_from = conc) |> arrange(curso_id)
X <- as.matrix(M[, -1]); rownames(X) <- M$curso_id
Z <- t(apply(X, 1, function(v) (v - mean(v)) / sd(v)))
stopifnot(!anyNA(Z))
serie_list <- lapply(seq_len(nrow(Z)), function(i) Z[i, ]); names(serie_list) <- rownames(Z)

# ---------------------------------------------------- 4. Agrupamento e escolha de k
ks <- 2:7
modelos <- tsclust(serie_list, type = "hierarchical", k = ks, distance = "dtw_basic",
                   control = hierarchical_control(method = "average"),
                   args = tsclust_args(dist = list(window.size = JANELA)), seed = 307)
ind <- sapply(modelos, cvi, type = c("Sil", "D", "COP", "DB", "DBstar", "CH", "SF"))
colnames(ind) <- paste0("k=", ks)
print(round(t(ind), 3))
# tamanho do menor grupo: evita k com grupos de 1-2 cursos
menor <- sapply(modelos, function(m) min(table(m@cluster)))
cat("menor grupo por k:", setNames(menor, ks), "\n")
# voto: Sil, D, CH, SF maiores = melhor; COP, DB, DBstar menores = melhor
melhor <- c(apply(ind[c("Sil", "D", "CH", "SF"), ], 1, which.max),
            apply(ind[c("COP", "DB", "DBstar"), ], 1, which.min))
votos <- table(factor(ks[melhor], levels = ks)); print(votos)
validos <- ks[menor >= 4]
k_escolhido <- if (!is.na(K_FIXO)) K_FIXO else validos[which.max(votos[as.character(validos)])]
cat("k escolhido:", k_escolhido, "\n")
N$cvi <- lapply(seq_along(ks), function(i) c(k = ks[i], round(ind[, i], 3), menor = menor[i]))
N$k <- k_escolhido
mod <- modelos[[which(ks == k_escolhido)]]
grupo_bruto <- mod@cluster

# robustez: hierarquico de Ward com distancia euclidiana nas mesmas series
hc_eu <- hclust(dist(Z), method = "ward.D2"); g_eu <- cutree(hc_eu, k_escolhido)
N$ari_euclid <- round(cvi(grupo_bruto, g_eu, type = "ARI"), 2)
sil <- silhouette(grupo_bruto, as.dist(as.matrix(mod@distmat)))

# ---------------------------------------------------- 5. Tendencia por curso
sen_rel <- function(y, anos) {   # inclinacao de Sen com os anos reais (pula 2020-21)
  p <- combn(seq_along(y), 2); s <- (y[p[2, ]] - y[p[1, ]]) / (anos[p[2, ]] - anos[p[1, ]])
  median(s) / mean(y) * 100
}
tend <- ca |> filter(curso_id %in% ids_ag, ano %in% ANOS) |> arrange(curso_id, ano) |>
  group_by(curso_id) |>
  summarise(sen_pct = sen_rel(conc, ano), p_mk = mk.test(conc)$p.value,
            tau = unname(mk.test(conc)$estimates["tau"]), .groups = "drop") |>
  mutate(tend = case_when(p_mk < 0.05 & sen_pct > 0 ~ "Crescente",
                          p_mk < 0.05 & sen_pct < 0 ~ "Decrescente", TRUE ~ "Sem tendência significativa"))

res <- info |> filter(curso_id %in% ids_ag) |>
  left_join(tibble(curso_id = names(grupo_bruto), g = grupo_bruto,
                   sil = sil[, "sil_width"]), by = "curso_id") |>
  left_join(tend, by = "curso_id") |>
  mutate(var_pre = ifelse(pre > 0, (pos / pre - 1) * 100, NA),
         var_longo = ifelse(inicio > 0, (pos / inicio - 1) * 100, NA))

# rotulo de cada grupo pelo formato medio (centroide = media dos z por ano)
cent <- as.data.frame(Z) |> mutate(curso_id = rownames(Z)) |>
  pivot_longer(-curso_id, names_to = "ano", values_to = "z") |> mutate(ano = as.integer(ano)) |>
  left_join(res |> select(curso_id, g), by = "curso_id")
perfil_g <- cent |> group_by(g) |>
  summarise(z_ini = mean(z[ano %in% INICIO]), z_pre = mean(z[ano %in% PRE]),
            z_pos = mean(z[ano %in% POS]), .groups = "drop")
resumo_g <- res |> group_by(g) |>
  summarise(cursos = n(), sen_mediana = median(sen_pct),
            pct_cresc = mean(tend == "Crescente") * 100, pct_decr = mean(tend == "Decrescente") * 100,
            conc_ini = sum(inicio), conc_pre = sum(pre), conc_pos = sum(pos), sil = mean(sil),
            .groups = "drop") |>
  left_join(perfil_g, by = "g") |>
  mutate(var_longo = (conc_pos / conc_ini - 1) * 100, var_pre = (conc_pos / conc_pre - 1) * 100)

# nome do grupo: decidido pelo formato (pico em 2017-19 x fim da serie)
# (regra pensada para k = 2 ou 3; confira os nomes se mudar k)
nomear <- function(r) {
  if (r$z_pos < r$z_pre - 0.5) "Em queda depois do pico de 2017-2019"
  else if (r$z_pos > r$z_ini + 0.5) "Estáveis ou em alta"
  else "Sem padrão claro"
}
resumo_g$nome <- sapply(seq_len(nrow(resumo_g)), function(i) nomear(resumo_g[i, ]))
if (anyDuplicated(resumo_g$nome)) resumo_g$nome <- make.unique(resumo_g$nome, sep = " ")
ordem_nomes <- resumo_g |> arrange(desc(z_pos)) |> pull(nome)
res <- res |> left_join(resumo_g |> select(g, nome), by = "g") |>
  mutate(grupo = factor(nome, levels = ordem_nomes))
resumo_g <- resumo_g |> mutate(grupo = factor(nome, levels = ordem_nomes)) |> arrange(grupo)
print(resumo_g |> mutate(across(where(is.numeric), ~ round(.x, 2))), width = Inf)

# ---------------------------------------------------- 6. Perfil qualitativo
tab <- function(v) res |> count(grupo, .data[[v]]) |> group_by(grupo) |>
  mutate(pct = round(n / sum(n) * 100)) |> ungroup()
comp_setor <- tab("setor_curto"); comp_tipo <- tab("tipo"); comp_mud <- tab("mudanca"); comp_reg <- tab("regiao")
comp_tend <- tab("tend")
print(as.data.frame(comp_tipo)); print(as.data.frame(comp_mud)); print(as.data.frame(comp_reg))
print(as.data.frame(comp_tend))
print(as.data.frame(comp_setor |> select(-pct) |> pivot_wider(names_from = grupo, values_from = n, values_fill = 0)))
N$setor_por_grupo <- comp_setor |> select(-pct) |> pivot_wider(names_from = grupo, values_from = n, values_fill = 0) |> as.list()
cat("cursos do painel com chave EaD:", paste(estrut$curso_id[estrut$ead], collapse = "; "), "\n")

# matriculas x concluintes por grupo (o grupo cresce porque tem mais aluno?)
mg <- ca |> filter(curso_id %in% ids_ag, ano %in% ANOS) |> left_join(res |> select(curso_id, grupo), by = "curso_id") |>
  group_by(grupo, ano) |> summarise(conc = sum(conc), mat = sum(mat), .groups = "drop") |>
  group_by(grupo) |> mutate(i_conc = conc / mean(conc[ano %in% PRE]) * 100,
                            i_mat = mat / mean(mat[ano %in% PRE]) * 100, taxa = conc / mat * 100) |> ungroup()
mat_res <- mg |> group_by(grupo) |>
  summarise(mat_ini = mean(mat[ano %in% INICIO]), mat_pre = mean(mat[ano %in% PRE]), mat_pos = mean(mat[ano %in% POS]),
            taxa_ini = mean(taxa[ano %in% INICIO]), taxa_pre = mean(taxa[ano %in% PRE]), taxa_pos = mean(taxa[ano %in% POS]),
            .groups = "drop") |>
  mutate(var_mat_longo = (mat_pos / mat_ini - 1) * 100, var_mat_pre = (mat_pos / mat_pre - 1) * 100)
print(mat_res |> mutate(across(where(is.numeric), ~ round(.x, 1))), width = Inf)

# membros (ordenados por tamanho) para a interpretacao
membros <- res |> arrange(grupo, desc(media)) |>
  transmute(grupo, curso_id, setor_curto, tipo, mudanca, media = round(media, 1),
            inicio = round(inicio, 1), pre = round(pre, 1), pos = round(pos, 1),
            sen_pct = round(sen_pct, 1), p_mk = round(p_mk, 3), tend, sil = round(sil, 2))
write_csv(membros, file.path(DIR_OUT, "grupos_cursos.csv"))
for (gr in levels(res$grupo)) { cat("\n=====", gr, "\n"); print(as.data.frame(membros |> filter(grupo == gr) |> select(-grupo)), right = FALSE) }

# cursos em implantacao (fora do agrupamento)
impl <- info |> filter(implantacao) |> arrange(primeiro) |>
  transmute(curso_id, setor_curto, primeiro, pre = round(pre, 1), pos = round(pos, 1))
write_csv(impl, file.path(DIR_OUT, "cursos_implantacao.csv"))
N$impl_pos <- round(sum(impl$pos)); N$impl_pre <- round(sum(impl$pre))

# ---------------------------------------------------- 7. Figuras
pal <- setNames(unname(cores[c("verde", "azul", "laranja", "vinho", "roxo", "cinza", "areia")])[seq_along(ordem_nomes)], ordem_nomes)
rot_g <- resumo_g |> mutate(rot = paste0(nome, "\n", cursos, " cursos"))
lab_g <- setNames(rot_g$rot, rot_g$nome)
cent2 <- cent |> left_join(res |> select(curso_id, grupo), by = "curso_id")
media_g <- cent2 |> group_by(grupo, ano) |> summarise(z = mean(z), .groups = "drop")
gap <- function() annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf, fill = "white", alpha = 1)

gA <- ggplot(cent2, aes(ano, z, group = curso_id)) +
  geom_line(aes(colour = grupo), alpha = 0.22, linewidth = 0.5,
            data = ~ mutate(.x, seg = ano >= 2022) |> group_by(curso_id, seg)) +
  geom_line(data = media_g |> mutate(seg = ano >= 2022), aes(ano, z, group = interaction(grupo, seg), colour = grupo),
            linewidth = 1.8, inherit.aes = FALSE) +
  geom_point(data = media_g, aes(ano, z, colour = grupo), size = 1.8, inherit.aes = FALSE) +
  annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey92") +
  annotate("text", x = 2020.5, y = 2.6, label = "2020-21\nfora", size = 2.8, colour = "grey45", lineheight = 0.9) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "dashed") +
  facet_wrap(~ grupo, nrow = 1, labeller = labeller(grupo = lab_g)) +
  scale_colour_manual(values = pal, guide = "none") +
  scale_x_continuous(breaks = c(2012, 2016, 2019, 2022, 2025)) +
  coord_cartesian(ylim = c(-2.6, 2.9)) +
  labs(title = "Os formatos de série que o agrupamento encontrou",
       subtitle = "Cada linha fina é um curso (concluintes padronizados: média 0, desvio 1). A linha grossa é a média do grupo",
       x = NULL, y = "Concluintes padronizados", caption = fonte)
salvar(gA, "a1_grupos_formato.png", l = 12, a = 5)

gB <- mg |> ggplot(aes(ano, i_conc, colour = grupo, group = interaction(grupo, ano >= 2022))) +
  annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey92") +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.3) + geom_point(size = 1.8) +
  scale_colour_manual(values = pal, labels = lab_g) +
  scale_x_continuous(breaks = c(2012, 2014, 2016, 2019, 2022, 2025)) +
  labs(title = "Formados por grupo, comparados com 2017-2019",
       subtitle = "Índice: média 2017-2019 do grupo = 100. Soma dos formados dos cursos de cada grupo",
       x = NULL, y = "Índice (2017-2019 = 100)", colour = NULL, caption = fonte) +
  theme(legend.text = element_text(size = 9))
salvar(gB, "a2_grupos_indice.png", l = 10, a = 5.2)

comp_plot <- bind_rows(
  comp_tipo |> rename(cat = tipo) |> mutate(dim = "Tipo de curso"),
  comp_reg |> rename(cat = regiao) |> mutate(dim = "Localização"),
  comp_mud |> rename(cat = mudanca) |> mutate(dim = "Mudança de estrutura"))
gC <- ggplot(comp_plot, aes(pct, grupo, fill = cat)) +
  geom_col(width = 0.7, colour = "white") +
  geom_text(aes(label = ifelse(pct >= 9, paste0(pct, "%"), "")), position = position_stack(vjust = 0.5),
            size = 3, colour = "white", fontface = "bold") +
  facet_wrap(~ dim, ncol = 1) +
  scale_y_discrete(limits = rev, labels = function(x) str_wrap(x, 18)) +
  scale_fill_manual(values = c("Bacharelado" = cores[["azul"]], "Bacharelado e licenciatura" = cores[["verde"]],
                               "Só licenciatura" = cores[["laranja"]], "Tecnológico" = cores[["roxo"]],
                               "Curitiba" = cores[["azul"]], "Fora de Curitiba" = cores[["laranja"]],
                               "Sem mudança" = cores[["cinza"]], "Múltiplo desmembrado em 2020" = cores[["verde"]],
                               "Mudou de turno/grau" = cores[["vinho"]])) +
  labs(title = "Quem está em cada grupo", subtitle = "% dos cursos de cada grupo", x = NULL, y = NULL, fill = NULL,
       caption = fonte) + guides(fill = guide_legend(nrow = 3)) +
  theme(legend.position = "right", panel.grid = element_blank(), axis.text.x = element_blank())
salvar(gC, "a3_grupos_composicao.png", l = 10, a = 6.8)

# indices de validade
ind_long <- as.data.frame(t(ind)) |> mutate(k = ks) |> pivot_longer(-k) |>
  mutate(name = recode(name, Sil = "Silhueta (maior)", D = "Dunn (maior)", CH = "Calinski-Harabasz (maior)",
                       SF = "Score Function (maior)", COP = "COP (menor)", DB = "Davies-Bouldin (menor)",
                       DBstar = "Davies-Bouldin* (menor)"))
gD <- ggplot(ind_long, aes(k, value)) + geom_line(colour = cores[["azul"]]) + geom_point(colour = cores[["azul"]]) +
  geom_vline(xintercept = k_escolhido, colour = cores[["laranja"]], linetype = "dashed") +
  facet_wrap(~ name, scales = "free_y", ncol = 4) +
  labs(title = "Índices de validade por número de grupos", subtitle = paste("Linha laranja: k escolhido =", k_escolhido),
       x = "Número de grupos (k)", y = NULL, caption = fonte)
salvar(gD, "a4_indices_k.png", l = 11, a = 5)

# exemplos: 2 cursos grandes por grupo, em valores reais
ex <- res |> group_by(grupo) |> slice_max(media, n = 3) |> ungroup()
gE <- ca |> filter(curso_id %in% ex$curso_id, ano %in% ANOS) |> left_join(ex |> select(curso_id, grupo, curso), by = "curso_id") |>
  mutate(rot = paste0(curso.y, " (", str_remove(str_remove(campus, "^Campus "), " \\(.*"), ")")) |>
  ggplot(aes(ano, conc, colour = grupo, group = interaction(rot, ano >= 2022))) +
  annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey92") +
  geom_line(linewidth = 1) + geom_point(size = 1.2) +
  facet_wrap(~ rot, scales = "free_y", ncol = 3, labeller = label_wrap_gen(30)) +
  scale_colour_manual(values = pal) + scale_x_continuous(breaks = c(2012, 2016, 2019, 2025)) + expand_limits(y = 0) +
  labs(title = "Exemplos: os três cursos com mais formados de cada grupo", x = NULL, y = "Concluintes", colour = NULL,
       caption = fonte) + theme(strip.text = element_text(size = 9))
salvar(gE, "a5_exemplos.png", l = 11, a = 2.2 + 2.1 * ceiling(nrow(ex) / 3))

# ---------------------------------------------------- 8. Exportacao
N$grupos <- lapply(split(resumo_g, resumo_g$nome), function(r) as.list(r |> select(-grupo) |> mutate(across(where(is.numeric), ~ round(.x, 2)))))
N$matriculas <- lapply(split(mat_res, mat_res$grupo), function(r) as.list(r |> select(-grupo) |> mutate(across(where(is.numeric), ~ round(.x, 1)))))
N$tend_cursos <- as.list(table(res$tend))
jsonlite::write_json(N, file.path(DIR_OUT, "numeros_agrupamento.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
saveRDS(list(res = res, resumo_g = resumo_g, mg = mg, mat_res = mat_res, modelos = modelos, ind = ind, Z = Z),
        file.path(DIR_OUT, "agrupamento.rds"))
cat("\nFIM. k =", k_escolhido, "| ARI vs Ward-euclidiana:", N$ari_euclid, "\n")
