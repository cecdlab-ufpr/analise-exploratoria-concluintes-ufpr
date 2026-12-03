#importa os gráficos de outro script para análise
suppressPackageStartupMessages({library(readxl); library(readr); library(dplyr); library(tidyr); library(stringr)
  library(ggplot2); library(scales)})
DIR_FIG <- "figuras/relatorio"; DIR_OUT <- "dados/processados"
POS <- 2022:2025
cores <- c(azul = "#1F3A5F", laranja = "#C8651B", verde = "#2E6F4E", vinho = "#8C2F39", cinza = "#8A94A3", areia = "#C9B79C", roxo = "#5B4B8A")
theme_set(theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14), plot.subtitle = element_text(colour = "grey30", size = 10.5),
        plot.caption = element_text(colour = "grey45", size = 8, hjust = 0), panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold", size = 10), plot.title.position = "plot", plot.caption.position = "plot",
        legend.position = "top"))
salvar <- function(g, arq, l = 10, a = 5.4) ggsave(file.path(DIR_FIG, arq), g, width = l, height = a, dpi = 200, bg = "white")
fonte <- "Fonte: dados_procura_graduacao_1.xlsx (aba Dados), 2022-2025."
num_br <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
sen_rel <- function(y, a) { p <- combn(seq_along(y), 2); median((y[p[2, ]] - y[p[1, ]]) / (a[p[2, ]] - a[p[1, ]])) / mean(y) * 100 }
N <- list()

# ------------------------------------------------------------------ base (igual ao script 07)
unidade <- function(c) case_when(str_detect(c, "^Letras - ") & c != "Letras - Libras" ~ "Letras (habilitações)",
                                 str_detect(c, "^Ciências Exatas") ~ "Ciências Exatas", TRUE ~ c)
base <- read_excel("dados/brutos/dados_procura_graduacao_1.xlsx", sheet = "Dados") |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, setor = Setor, grau = Grau, turno = Turno,
         chave = Chave, mat = `Matrículas`, conc = Concluintes) |>
  mutate(across(c(mat, conc), ~ suppressWarnings(as.numeric(.x)))) |> distinct() |> filter(ano >= 2012, ano <= 2025) |>
  group_by(ano, chave) |> summarise(curso = first(curso), campus = first(campus), setor = first(setor), grau = first(grau),
                                    turno = first(turno), mat = sum(mat, na.rm = TRUE), conc = sum(conc, na.rm = TRUE), .groups = "drop")
nome_recente <- base |> group_by(chave) |> filter(ano == max(ano)) |> slice(1) |> ungroup() |> select(chave, curso_h = curso)
base <- base |> left_join(nome_recente, by = "chave") |> mutate(curso_h = unidade(curso_h), curso_id = paste(curso_h, campus, sep = " | "))

ca <- base |> filter(turno != "EaD") |> group_by(curso_id, ano) |>
  summarise(setor = first(setor), conc = sum(conc), mat = sum(mat), .groups = "drop")
ids_pos <- ca |> filter(ano %in% POS) |> count(curso_id) |> filter(n == 4, curso_id != "Física | Campus Centro Politécnico") |> pull(curso_id)
pp <- ca |> filter(curso_id %in% ids_pos, ano %in% POS)
setor_curso <- ca |> filter(curso_id %in% ids_pos, ano == 2025) |> select(curso_id, setor)
pp <- pp |> select(-setor) |> left_join(setor_curso, by = "curso_id")
N$n_painel_pos <- length(ids_pos)
N$cobertura_painel_pos <- round(sum(pp$conc) / sum(base$conc[base$ano %in% POS]) * 100, 1)

# ------------------------------------------------------------------ universidade
tot <- base |> filter(ano %in% POS) |> group_by(ano) |> summarise(conc = sum(conc), .groups = "drop")
upp <- pp |> group_by(ano) |> summarise(conc = sum(conc), mat = sum(mat), .groups = "drop") |> mutate(tx = conc / mat * 100)
N$ufpr_pos <- list(total = setNames(as.list(tot$conc), tot$ano), painel = setNames(as.list(upp$conc), upp$ano),
                   taxa = setNames(as.list(round(upp$tx, 1)), upp$ano),
                   sen_painel = round(sen_rel(upp$conc, upp$ano), 1), var_painel = round((upp$conc[4] / upp$conc[1] - 1) * 100, 1))
u1 <- bind_rows(upp |> transmute(ano, v = conc, painel = "Concluintes (painel pós-pandemia)"),
                upp |> transmute(ano, v = tx, painel = "Concluintes por 100 matrículas"))
gx1 <- ggplot(u1, aes(ano, v)) + geom_line(colour = cores[["azul"]], linewidth = 1.3) + geom_point(colour = cores[["azul"]], size = 2.6) +
  geom_label(aes(label = ifelse(painel == "Concluintes por 100 matrículas", num_br(v, 1), num_br(v))), nudge_y = 0, vjust = ifelse(u1$ano %in% c(2023, 2025), -0.7, 1.7),
             size = 3.3, linewidth = 0, fill = "white") +
  facet_wrap(~ painel, scales = "free_y") + scale_x_continuous(breaks = POS) +
  scale_y_continuous(labels = function(x) num_br(x), expand = expansion(mult = c(0.16, 0.14))) +
  labs(title = "A UFPR depois da pandemia: formados e taxa de conclusão em alta",
       subtitle = paste0("Painel pós-pandemia: os ", N$n_painel_pos, " cursos com registro nos quatro anos (sem EaD e sem a Física do Politécnico), ",
                         num_br(N$cobertura_painel_pos, 1), "% dos formados de 2022-2025"),
       x = NULL, y = NULL, caption = fonte)
salvar(gx1, "x1_ufpr_pos.png", l = 10, a = 4.4)

# ------------------------------------------------------------------ setores
sp <- pp |> group_by(setor, ano) |> summarise(conc = sum(conc), cursos = n_distinct(curso_id), .groups = "drop")
sres <- sp |> group_by(setor) |> summarise(cursos = first(cursos), media = mean(conc), sen = sen_rel(conc, ano),
                                          c2022 = conc[ano == 2022], c2025 = conc[ano == 2025], .groups = "drop") |>
  mutate(var = (c2025 / c2022 - 1) * 100) |> arrange(desc(sen))
N$setores_pos <- lapply(split(sres, sres$setor), function(r) list(cursos = r$cursos, media = round(r$media, 1), sen = round(r$sen, 1),
                                                                  c2022 = r$c2022, c2025 = r$c2025, var = round(r$var, 1)))
N$setores_ordem <- sres$setor
rot_setor <- function(s) paste0(str_remove(s, "^Setor (de |)"), "  (", ifelse(sres$sen[match(s, sres$setor)] > 0, "+", ""),
                                num_br(sres$sen[match(s, sres$setor)], 1), "%/ano)")
hm <- sp |> group_by(setor) |> mutate(idx = conc / mean(conc) * 100) |> ungroup() |>
  mutate(setor_r = factor(rot_setor(setor), levels = rev(rot_setor(sres$setor))))
gx2 <- ggplot(hm, aes(factor(ano), setor_r, fill = idx)) + geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = conc), size = 3.1, colour = "grey15") +
  scale_fill_gradient2(low = cores[["vinho"]], mid = "grey96", high = cores[["verde"]], midpoint = 100, limits = c(60, 140),
                       oob = squish, breaks = c(60, 80, 100, 120, 140), labels = function(x) paste0(x, "%")) +
  labs(title = "Cada setor em 2022-2025, comparado com a própria média do período",
       subtitle = "Número na célula: formados no ano. Cor: % da média 2022-2025 do setor (verde acima, vinho abaixo).\nAo lado do nome, a tendência do setor (inclinação de Sen, % da média por ano). Ordem: da maior alta para a maior queda",
       x = NULL, y = NULL, fill = NULL, caption = fonte) +
  theme(panel.grid = element_blank(), legend.key.width = unit(1.6, "cm"), axis.text.y = element_text(size = 10))
salvar(gx2, "x2_setor_pos.png", l = 10, a = 6.4)

gx2b <- ggplot(ca |> filter(curso_id %in% ids_pos) |> select(-setor) |> left_join(setor_curso, by = "curso_id") |>
                 group_by(setor, ano) |> summarise(conc = sum(conc), .groups = "drop") |>
                 mutate(setor = factor(setor, levels = sres$setor)), aes(ano, conc)) +
  annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey90") +
  annotate("rect", xmin = 2021.6, xmax = 2025.4, ymin = -Inf, ymax = Inf, fill = cores[["areia"]], alpha = 0.3) +
  geom_line(colour = cores[["azul"]], linewidth = 0.8) + geom_point(colour = cores[["azul"]], size = 0.8) +
  facet_wrap(~ setor, scales = "free_y", ncol = 4, labeller = labeller(setor = function(x) str_wrap(str_remove(x, "^Setor (de |)"), 24))) +
  scale_x_continuous(breaks = c(2012, 2019, 2025)) + expand_limits(y = 0) +
  labs(title = "Concluintes por setor, com todos os anos",
       subtitle = "Mesmos cursos do painel pós-pandemia. Faixa cinza: 2020-2021. Faixa bege: 2022-2025. Escala vertical livre.\nCursos que entram na base aparecem como saltos (Letras em Ciências Humanas e Ciências Exatas a partir de 2020; Toledo e Jandaia).\nOrdem: da maior alta para a maior queda em 2022-2025",
       x = NULL, y = "Concluintes", caption = "Fonte: dados_procura_graduacao_1.xlsx (aba Dados), 2012-2025.") +
  theme(strip.text = element_text(size = 9))
salvar(gx2b, "x2b_setor_series.png", l = 10, a = 7.9)

# ------------------------------------------------------------------ tipo de curso
graus <- base |> filter(curso_id %in% ids_pos) |> group_by(curso_id) |> summarise(g = list(unique(grau)), .groups = "drop") |>
  mutate(tipo = sapply(g, function(x) {
    if (all(x %in% c("Licenciatura", "Segunda Licenciatura"))) "Só licenciatura"
    else if ("Múltiplo" %in% x || ("Licenciatura" %in% x && "Bacharelado" %in% x)) "Bacharelado e licenciatura"
    else if (all(x == "Tecnológico")) "Tecnológico" else "Só bacharelado" })) |> select(-g)
tp <- pp |> left_join(graus, by = "curso_id") |> group_by(tipo, ano) |> summarise(conc = sum(conc), cursos = n_distinct(curso_id), .groups = "drop")
tres <- tp |> group_by(tipo) |> summarise(cursos = first(cursos), sen = sen_rel(conc, ano), c2022 = conc[ano == 2022], c2025 = conc[ano == 2025], .groups = "drop") |>
  mutate(var = (c2025 / c2022 - 1) * 100)
N$tipos_pos <- lapply(split(tres, tres$tipo), function(r) list(cursos = r$cursos, sen = round(r$sen, 1), c2022 = r$c2022, c2025 = r$c2025, var = round(r$var, 1)))
lab_tipo <- setNames(paste0(tres$tipo, " (", tres$cursos, " cursos; ", ifelse(tres$sen > 0, "+", ""), num_br(tres$sen, 1), "%/ano)"), tres$tipo)
gx3 <- tp |> group_by(tipo) |> mutate(idx = conc / mean(conc) * 100) |> ungroup() |>
  ggplot(aes(ano, idx, colour = tipo)) + geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.3) + geom_point(size = 2.4) +
  scale_colour_manual(values = c("Bacharelado e licenciatura" = cores[["verde"]], "Só bacharelado" = cores[["azul"]],
                                 "Tecnológico" = cores[["roxo"]], "Só licenciatura" = cores[["laranja"]]), labels = lab_tipo) +
  scale_x_continuous(breaks = POS) + guides(colour = guide_legend(ncol = 2)) +
  labs(title = "Formados por tipo de curso, 2022-2025",
       subtitle = "Índice: média 2022-2025 de cada tipo = 100. Cada curso é classificado pelos graus que já ofereceu,\no que neutraliza o desmembramento do grau Múltiplo. Na legenda: número de cursos e tendência (Sen, % da média por ano)",
       x = NULL, y = "Índice (média 2022-2025 = 100)", colour = NULL, caption = fonte)
salvar(gx3, "x3_tipos_pos.png", l = 10, a = 5)

# ------------------------------------------------------------------ cursos (os 89 do agrupamento)
mb <- read_csv(file.path(DIR_OUT, "grupos_pos_pandemia.csv"), show_col_types = FALSE)
N$cursos_tend <- as.list(table(mb$tend)); N$cursos_sen_mediana <- round(median(mb$sen_pct), 1)
N$cursos_n <- nrow(mb)
d4 <- mb |> mutate(rot = str_replace(str_replace(curso_id, " \\| Campus ", " · "), " \\| ", " · "),
                   sen_c = pmax(pmin(sen_pct, 60), -60), cortado = abs(sen_pct) > 60) |> arrange(sen_pct) |>
  mutate(rot = factor(rot, levels = rot))
gx4 <- ggplot(d4, aes(sen_c, rot, colour = tend)) + geom_vline(xintercept = c(-5, 5), linetype = "dotted", colour = "grey60") +
  geom_vline(xintercept = 0, colour = "grey50") + geom_segment(aes(x = 0, xend = sen_c, yend = rot), linewidth = 0.5) +
  geom_point(aes(shape = cortado), size = 1.9) + scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17), guide = "none") +
  scale_colour_manual(values = c(Crescente = cores[["verde"]], `Estável` = cores[["cinza"]], Decrescente = cores[["vinho"]])) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), breaks = seq(-60, 60, 20)) +
  labs(title = "Tendência de cada curso em 2022-2025",
       subtitle = paste0("Inclinação de Sen dos formados, em % da média do curso por ano. Pontilhado: ±5%/ano, limites de \"estável\".\n",
                         N$cursos_n, " cursos com média de 5 ou mais formados por ano. Triângulo: valor cortado em ±60%"),
       x = "Tendência (% da média por ano)", y = NULL, colour = NULL, caption = fonte) +
  theme(axis.text.y = element_text(size = 6.6), panel.grid.major.y = element_blank())
salvar(gx4, "x4_cursos_tendencia.png", l = 9, a = 12)

jsonlite::write_json(N, file.path(DIR_OUT, "numeros_exploratoria_pos.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
print(sres |> mutate(across(where(is.numeric), ~ round(.x, 1))), n = 30); print(tres); print(upp); print(tot)
cat("FIM 10\n")
