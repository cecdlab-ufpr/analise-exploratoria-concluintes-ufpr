#importa as visualizações de outro script para análise
suppressPackageStartupMessages({library(readxl); library(readr); library(dplyr); library(tidyr); library(stringr); library(ggplot2); library(scales)})

DIR_FIG <- "figuras/relatorio"
cores <- c(azul = "#1F3A5F", laranja = "#C8651B", verde = "#2E6F4E", vinho = "#8C2F39", cinza = "#8A94A3", areia = "#C9B79C", roxo = "#5B4B8A")
theme_set(theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14), plot.subtitle = element_text(colour = "grey30", size = 10.5),
        plot.caption = element_text(colour = "grey45", size = 8, hjust = 0), panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold", size = 11), plot.title.position = "plot", plot.caption.position = "plot",
        legend.position = "top"))
salvar <- function(g, arq, l = 10, a = 5.4) ggsave(file.path(DIR_FIG, arq), g, width = l, height = a, dpi = 200, bg = "white")
fonte <- "Fonte: dados_procura_graduacao_1.xlsx (aba Dados)."
faixa <- function() annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey92")

# sem distinct(): mesma conta do 02 (a duplicata de Letras 2020, 3 formados, entra), para fechar nos 1.352 citados
nova <- read_excel("dados/brutos/dados_procura_graduacao_1.xlsx", sheet = "Dados") |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, grau = Grau, turno = Turno, chave = Chave, conc = Concluintes) |>
  mutate(conc = suppressWarnings(as.numeric(conc)))
antiga <- read_csv("dados/brutos/grad_curso_ano_202608281514.csv", show_col_types = FALSE)

# ------------------------------------------------- Quebra 3: troca de nome
q3 <- nova |> filter(ano <= 2025, str_detect(chave, "^Estatística|^Ciências Ambientais")) |>
  mutate(caso = ifelse(str_detect(chave, "^Estatística"), "Estatística → Estatística e Ciência de Dados (Politécnico)",
                       "Gestão Ambiental → Ciências Ambientais (Litoral)")) |>
  group_by(caso, ano, curso) |> summarise(conc = sum(conc, na.rm = TRUE), .groups = "drop")
q3s <- q3 |> group_by(caso, ano) |> summarise(conc = sum(conc), .groups = "drop") |> mutate(curso = "Soma pela Chave (o que usamos)")
nomes_q3 <- c("Estatística" = cores[["laranja"]], "Estatística e Ciência de Dados" = cores[["verde"]],
              "Gestão Ambiental" = cores[["laranja"]], "Ciências Ambientais" = cores[["verde"]],
              "Soma pela Chave (o que usamos)" = "black")
g3 <- ggplot(q3, aes(ano, conc, colour = curso)) + faixa() +
  geom_line(linewidth = 2.4, alpha = 0.85) + geom_point(size = 2.6) +
  geom_line(data = q3s, linewidth = 0.7, linetype = "22") + geom_point(data = q3s, size = 1, shape = 15) +
  scale_colour_manual(values = nomes_q3) + facet_wrap(~ caso, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = c(2012, 2015, 2019, 2022, 2025)) + expand_limits(y = 0) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(title = "Quebra 3: o curso troca de nome",
       subtitle = "Linhas coloridas: formados pelo nome do curso em cada ano. Tracejado preto: soma pela Chave, que já junta os dois nomes",
       x = NULL, y = "Concluintes", colour = NULL, caption = fonte)
salvar(g3, "q5_troca_nome.png", l = 10, a = 6.4)

# ------------------------------------------------- Quebra 6: 2026 incompleto
tot <- nova |> group_by(ano) |> summarise(conc = sum(conc, na.rm = TRUE), .groups = "drop")
g6 <- ggplot(tot, aes(ano, conc, fill = ano == 2026)) + geom_col(width = 0.75) +
  geom_text(aes(label = number(conc, big.mark = ".", decimal.mark = ",")), vjust = -0.4, size = 3.2) +
  scale_fill_manual(values = c(`FALSE` = cores[["azul"]], `TRUE` = cores[["vinho"]]), guide = "none") +
  annotate("text", x = 2026, y = tot$conc[tot$ano == 2026] + 600,
           label = paste0(round(tot$conc[tot$ano == 2026] / tot$conc[tot$ano == 2025] * 100), "% de 2025\n(ano não fechou)"),
           size = 3.2, colour = cores[["vinho"]], lineheight = 0.9) +
  scale_x_continuous(breaks = 2012:2026) + scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","), expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Quebra 6: 2026 ainda não fechou", subtitle = "Total de concluintes por ano na base nova. 2026 fica fora da análise",
       x = NULL, y = "Concluintes", caption = fonte) + theme(panel.grid.major.x = element_blank())
salvar(g6, "q6_2026.png", l = 10, a = 4.8)

# ------------------------------------------------- Quebra 7: cursos ausentes na base nova
por_ano <- bind_rows(nova |> filter(ano %in% 2015:2025) |> group_by(ano) |> summarise(conc = sum(conc, na.rm = TRUE)) |> mutate(base = "Base nova"),
                     antiga |> group_by(ano) |> summarise(conc = sum(conc)) |> mutate(base = "Base antiga"))
dif <- por_ano |> pivot_wider(names_from = base, values_from = conc) |> mutate(d = `Base antiga` - `Base nova`)
sa <- function(m) sum(antiga$conc[m], na.rm = TRUE)
sn <- function(m) sum(nova$conc[m & nova$ano %in% 2015:2025], na.rm = TRUE)
motivos <- c(   # mesma conta do bloco 5c do 02_comparacao_bases.R
  `Fora do escopo: ParFor e extintos sem vestibular` =
    sa(str_detect(antiga$curso, regex("parfor", ignore_case = TRUE))) +
    sa(antiga$curso %in% c("Informática e Cidadania", "Aquicultura", "Biocombustíveis", "Gestão Desportiva e do Lazer", "Orientação Comunitária")),
  `Letras antes de 2020` = sa(str_starts(antiga$curso, "Letras") & antiga$ano %in% 2015:2019) - sn(str_starts(nova$curso, "Letras") & nova$ano %in% 2015:2019),
  `Cursos com vestibular ausentes (Geologia, Eng. Elétrica SEE, Biotecnologia, Eng. Agrícola)` =
    sa(antiga$curso == "Geologia" & antiga$ano <= 2022) + sa(antiga$curso == "Engenharia Elétrica - Sistemas Eletrônicos Embarcados") +
    sa(antiga$curso == "Biotecnologia") + sa(antiga$curso == "Engenharia Agrícola"),
  `Linhas faltando (Física bach. matutino, Gestão Pública e Fisioterapia do Litoral)` =
    sa(antiga$curso == "Física" & antiga$grau == "Bacharelado" & antiga$turno == "M") +
    sa(antiga$curso == "Gestão Pública" & antiga$campus == "Campus Litoral (Matinhos)") +
    sa(antiga$curso == "Fisioterapia" & antiga$campus == "Campus Litoral (Matinhos)"),
  `Resíduos (Ciências Exatas e Letras depois de 2020)` =
    sa(antiga$curso == "Ciências Exatas") - sn(str_starts(nova$curso, "Ciências Exatas")) +
    sa(str_starts(antiga$curso, "Letras") & antiga$ano %in% 2020:2025) - sn(str_starts(nova$curso, "Letras") & nova$ano %in% 2020:2025))
stopifnot(sum(motivos) == sum(dif$d))
mot <- tibble(motivo = names(motivos), v = unname(motivos)) |> mutate(motivo = factor(motivo, levels = rev(names(motivos))))
g7a <- ggplot(dif, aes(ano, d)) + faixa() + geom_col(fill = cores[["vinho"]], width = 0.7) +
  geom_text(aes(label = d), vjust = -0.4, size = 3.2) + scale_x_continuous(breaks = 2015:2025) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(subtitle = "Formados a menos na base nova, por ano", x = NULL, y = NULL) + theme(panel.grid.major.x = element_blank())
g7b <- ggplot(mot, aes(v, motivo)) + geom_col(fill = cores[["azul"]], width = 0.65) +
  geom_text(aes(label = v), hjust = -0.2, size = 3.4, fontface = "bold") +
  scale_y_discrete(labels = function(x) str_wrap(x, 38)) + scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(subtitle = paste0("Os ", sum(motivos), " formados separados por motivo"), x = NULL, y = NULL) +
  theme(panel.grid.major.y = element_blank())
g7 <- patchwork::wrap_plots(g7a, g7b, ncol = 2, widths = c(1, 1.15)) +
  patchwork::plot_annotation(title = "Quebra 7: a base nova tem menos formados que a antiga",
                             caption = "Fonte: dados_procura_graduacao_1.xlsx e grad_curso_ano (2015-2025). Mesma conta do bloco 5c do 02_comparacao_bases.R.")
salvar(g7, "q7_bases.png", l = 12, a = 5)
cat("ok: q5_troca_nome, q6_2026, q7_bases | diferença total =", sum(dif$d), "\n")
