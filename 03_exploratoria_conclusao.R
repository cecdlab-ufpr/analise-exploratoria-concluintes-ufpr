#Pacotes

library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(scales)

# ------------------------------------------------------- 0. Parametros e tema
# CAMINHO DOS ARQUIVOS. Se der "path does not exist": Session > Set Working
# Directory > To Source File Location, ou escreva o caminho completo, ou use
# file.choose(). A funcao localizar() ainda tenta achar os arquivos sozinha.
ARQ_NOVA   <- "dados/brutos/dados_procura_graduacao_1.xlsx"
ARQ_ANTIGA <- "dados/brutos/grad_curso_ano_202608281514.csv"   # opcional: so para as figuras de quebra

DIR_FIG <- "figuras/relatorio"
DIR_OUT <- "dados/processados"
ANO_MIN <- 2012
ANO_MAX <- 2025                 # 2026 incompleto
INICIO  <- 2012:2014            # inicio da serie
PRE     <- 2017:2019            # patamar pre-pandemia (referencia principal)
POS     <- 2023:2025            # pos-pandemia
ARTEFATOS <- c("Física | Campus Centro Politécnico")   # series com quebra conhecida

localizar <- function(caminho, padrao, obrigatorio = TRUE) {
  if (file.exists(caminho)) return(caminho)
  pastas <- c(".", dirname(caminho),
              file.path(path.expand("~"), c("Downloads", "Desktop", "Documents",
                                            "Documentos", "Area de Trabalho", "OneDrive")))
  pastas  <- unique(pastas[dir.exists(pastas)])
  achados <- unlist(lapply(pastas, function(p)
    list.files(p, pattern = padrao, full.names = TRUE, ignore.case = TRUE,
               recursive = (p == "."))))
  achados <- achados[file.exists(achados)]
  if (length(achados) > 0) { message("Arquivo encontrado em: ", normalizePath(achados[1])); return(achados[1]) }
  if (!obrigatorio) { message("Arquivo opcional nao encontrado: ", padrao); return(NA_character_) }
  stop("Nao encontrei '", padrao, "'. Pasta de trabalho: ", getwd(),
       "\nEdite o caminho no topo do script ou use file.choose().", call. = FALSE)
}
ARQ_NOVA   <- localizar(ARQ_NOVA,   "dados_procura_graduacao.*\\.xlsx$")
ARQ_ANTIGA <- localizar(ARQ_ANTIGA, "grad_curso_ano.*\\.csv$", obrigatorio = FALSE)

dir.create(DIR_FIG, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_OUT, showWarnings = FALSE, recursive = TRUE)

cores <- c(azul = "#1F3A5F", laranja = "#C8651B", verde = "#2E6F4E",
           vinho = "#8C2F39", cinza = "#8A94A3", areia = "#C9B79C")

theme_set(theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 12.5),
        plot.subtitle = element_text(colour = "grey30", size = 9.5, lineheight = 1.1),
        plot.caption = element_text(colour = "grey45", size = 7.5, hjust = 0),
        panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold", size = 8.5),
        plot.title.position = "plot", plot.caption.position = "plot",
        legend.position = "top"))

num_br <- function(x) format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE)
pct_br <- function(x, d = 1) paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = d, decimal.mark = ","), "%")
fonte  <- "Fonte: dados_procura_graduacao_1.xlsx (aba Dados), 2012-2025."
salvar <- function(g, arq, l = 8.5, a = 4.1) ggsave(file.path(DIR_FIG, arq), g, width = l, height = a, dpi = 170, bg = "white")
faixa_pandemia <- function() annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf, fill = "grey70", alpha = 0.18)
eixo_anos <- scale_x_continuous(breaks = seq(ANO_MIN, ANO_MAX, 2))

N <- list()   # numeros citados no relatorio; exportados em JSON no fim

# ------------------------------------------------------- 1. Leitura e preparo
bruta <- read_excel(ARQ_NOVA, sheet = "Dados") |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, setor = Setor,
         grau = Grau, turno = Turno, chave = Chave, situacao = `Situação`,
         vagas = Vagas, insc = Inscritos, mat = `Matrículas`, evad = Evadidos,
         conc = Concluintes) |>
  mutate(across(c(mat, evad, conc), ~ suppressWarnings(as.numeric(.x))))
stopifnot(nrow(bruta) == 2073)

sem_dup <- bruta |> distinct(across(everything()))
N$conc_2026 <- sum(sem_dup$conc[sem_dup$ano == 2026], na.rm = TRUE)   # so para citar; 2026 fica fora
N$linhas_dup_removidas <- nrow(bruta) - nrow(sem_dup)
stopifnot(N$linhas_dup_removidas == 1)

base <- sem_dup |>
  filter(ano >= ANO_MIN, ano <= ANO_MAX) |>
  group_by(ano, chave) |>
  summarise(curso = first(curso), campus = first(campus), setor = first(setor),
            grau = first(grau), turno = first(turno),
            mat = sum(mat, na.rm = TRUE), evad = sum(evad, na.rm = TRUE),
            conc = sum(conc, na.rm = TRUE), .groups = "drop") |>
  mutate(turno_desc = recode(turno, M = "Matutino", T = "Vespertino", N = "Noturno",
                             I = "Integral", EaD = "EaD"))
stopifnot(abs(sum(base$conc) - sum(sem_dup$conc[sem_dup$ano <= ANO_MAX], na.rm = TRUE)) < 1e-6)

nome_recente <- base |> group_by(chave) |> filter(ano == max(ano)) |> slice(1) |>
  ungroup() |> select(chave, curso_h = curso)
base <- base |> left_join(nome_recente, by = "chave") |>
  mutate(curso_id = paste(curso_h, campus, sep = " | "))

cursos_ano <- base |>
  group_by(curso_id, ano) |>
  summarise(curso = first(curso_h), campus = first(campus), setor = first(setor),
            conc = sum(conc), mat = sum(mat), n_chaves = n_distinct(chave), .groups = "drop")

n_anos <- length(ANO_MIN:ANO_MAX)
cursos_completos <- cursos_ano |> count(curso_id) |> filter(n == n_anos) |> pull(curso_id)
# Painel de analise: cursos presentes em todos os anos, menos as series com
# quebra conhecida (Fisica). E a base de toda comparacao "antes x depois".
painel_ids <- setdiff(cursos_completos, ARTEFATOS)
painel <- cursos_ano |> filter(curso_id %in% painel_ids)

N$n_chaves  <- n_distinct(base$chave)
N$n_cursos  <- n_distinct(cursos_ano$curso_id)
N$n_completos <- length(cursos_completos)
N$n_painel  <- length(painel_ids)
N$cobertura_painel <- round(sum(painel$conc) / sum(cursos_ano$conc) * 100, 1)
N$chaves_sozinhas  <- sum(table(distinct(base, curso_id, chave)$curso_id) == 1)
cat("cursos:", N$n_cursos, "| chaves:", N$n_chaves, "| painel:", N$n_painel,
    "| cobertura:", N$cobertura_painel, "%\n")

media_jan <- function(x, anos, janela) mean(x[anos %in% janela])

# ===================================================== 2. QUEBRAS NAS SERIES
# Q1 - Composicao: quantos cursos aparecem em cada ano, e quanto dos concluintes
# vem de cursos que nao existem em todos os anos.
comp <- cursos_ano |>
  mutate(grupo = ifelse(curso_id %in% cursos_completos,
                        paste0("Cursos presentes em todos os anos (", N$n_completos, ", contando a Física)"),
                        "Cursos que entram ou saem da base")) |>
  group_by(ano, grupo) |> summarise(conc = sum(conc), cursos = n(), .groups = "drop")
N$cursos_por_ano <- cursos_ano |> count(ano) |> tibble::deframe() |> as.list()
N$conc_fora_painel <- comp |> filter(!startsWith(grupo, "Cursos presentes")) |>
  select(ano, conc) |> tibble::deframe() |> as.list()

grp_fixo <- paste0("Cursos presentes em todos os anos (", N$n_completos, ", contando a Física)")
comp <- comp |> mutate(grupo = factor(grupo, levels = c("Cursos que entram ou saem da base", grp_fixo)))
rot_q1 <- comp |> group_by(ano) |> summarise(topo = sum(conc), .groups = "drop") |>
  left_join(cursos_ano |> count(ano, name = "n"), by = "ano")
gq1 <- ggplot(comp, aes(ano, conc, fill = grupo)) +
  geom_col(width = 0.75) +
  geom_text(data = rot_q1, aes(ano, topo, label = paste(n, "cursos")), inherit.aes = FALSE,
            vjust = -0.5, size = 2.5, colour = "grey25") +
  scale_fill_manual(values = setNames(unname(cores[c("laranja", "azul")]), c("Cursos que entram ou saem da base", grp_fixo))) +
  eixo_anos + scale_y_continuous(labels = num_br, expand = expansion(mult = c(0, 0.08))) +
  labs(title = "A base ganha cursos ao longo do tempo",
       subtitle = "Acima de cada barra, quantos cursos aparecem na base naquele ano. A parte laranja são formados de cursos que\nnão existem em todos os anos, quase todos criados ou registrados a partir de 2020",
       x = NULL, y = "Concluintes", fill = NULL, caption = fonte)
salvar(gq1, "q1_composicao.png")

# Q2 - Desmembramento do grau Multiplo: o exemplo da Geografia (Politecnico)
geo <- base |> filter(curso_h == "Geografia", campus == "Campus Centro Politécnico") |>
  mutate(rotulo = paste(grau, "-", turno_desc))
geo_tot <- geo |> group_by(ano) |> summarise(conc = sum(conc), .groups = "drop")
N$geo_2015 <- geo_tot$conc[geo_tot$ano == 2015]; N$geo_2025 <- geo_tot$conc[geo_tot$ano == 2025]
N$geo_n_chaves <- n_distinct(geo$chave)

gq2 <- ggplot() +
  faixa_pandemia() +
  geom_line(data = geo, aes(ano, conc, colour = rotulo), linewidth = 0.8) +
  geom_point(data = geo, aes(ano, conc, colour = rotulo), size = 1.2) +
  geom_line(data = geo_tot, aes(ano, conc), colour = "black", linewidth = 1.4) +
  geom_point(data = geo_tot, aes(ano, conc), colour = "black", size = 2) +
  annotate("text", x = 2012.2, y = max(geo_tot$conc) + 4, label = "Soma do curso (linha preta)",
           hjust = 0, size = 3, fontface = "bold") +
  scale_colour_manual(values = c("#8C2F39", "#C47A83", "#1F3A5F", "#6C8EBF", "#2E6F4E", "#7FB394")) +
  eixo_anos +
  labs(title = "Quebra 1: o desmembramento do grau Múltiplo",
       subtitle = paste0("Geografia (Centro Politécnico) aparece em ", N$geo_n_chaves,
                         " chaves. As de grau Múltiplo caem a zero e as de Bacharelado e Licenciatura\nnascem em 2021, mas o curso somado é estável: ",
                         N$geo_2015, " formados em 2015, ", N$geo_2025, " em 2025"),
       x = NULL, y = "Concluintes", colour = "Chave (grau - turno)", caption = fonte) +
  guides(colour = guide_legend(nrow = 2))
salvar(gq2, "q2_geografia.png", a = 4.5)

# Q3 e Q4 usam a base antiga (opcional)
tem_antiga <- !is.na(ARQ_ANTIGA)
if (tem_antiga) {
  antiga <- read_csv(ARQ_ANTIGA, na = c("", "NA", "\\N"), show_col_types = FALSE) |>
    mutate(curso = str_squish(curso))

  # Q3 - Fisica: troca de turno sem continuidade da chave
  fis <- bind_rows(
    cursos_ano |> filter(curso_id == "Física | Campus Centro Politécnico") |>
      transmute(ano, conc, base_dados = "Base nova (usada na análise)"),
    antiga |> filter(curso == "Física", campus == "Campus Centro Politécnico") |>
      group_by(ano) |> summarise(conc = sum(conc), .groups = "drop") |>
      mutate(base_dados = "Base antiga (2015-2025)"))
  gq3 <- ggplot(fis, aes(ano, conc, colour = base_dados)) +
    faixa_pandemia() +
    annotate("rect", xmin = 2011.5, xmax = 2022.5, ymin = -Inf, ymax = Inf, fill = cores[["vinho"]], alpha = 0.05) +
    geom_line(linewidth = 1.1) + geom_point(size = 1.8) +
    annotate("text", x = 2012, y = 47, hjust = 0, size = 3, colour = cores[["vinho"]],
             label = "Até 2022 a base nova não traz\no Bacharelado matutino") +
    scale_colour_manual(values = unname(cores[c("cinza", "vinho")])) +
    eixo_anos + coord_cartesian(ylim = c(0, 50)) +
    labs(title = "Quebra 2: troca de turno sem continuidade",
         subtitle = "Física (Politécnico): o Bacharelado passou de matutino para integral em 2023. A base nova só tem a chave nova,\nentão o curso parece triplicar em 2023. Na base antiga, que tem as duas, a série é estável",
         x = NULL, y = "Concluintes", colour = NULL, caption = "Fonte: base nova e grad_curso_ano_202608281514.csv.")
  salvar(gq3, "q3_fisica.png", a = 3.7)

  # Q4 - 2020: matricula por semestre
  sem <- antiga |> group_by(ano) |>
    summarise(`1º semestre` = sum(mat_1s, na.rm = TRUE), `2º semestre` = sum(mat_2s, na.rm = TRUE),
              Trancamentos = sum(tranc, na.rm = TRUE), .groups = "drop")
  N$mat1s_2019 <- sem$`1º semestre`[sem$ano == 2019]; N$mat1s_2020 <- sem$`1º semestre`[sem$ano == 2020]
  N$mat2s_2019 <- sem$`2º semestre`[sem$ano == 2019]; N$mat2s_2020 <- sem$`2º semestre`[sem$ano == 2020]
  N$tranc_2019 <- sem$Trancamentos[sem$ano == 2019];  N$tranc_2020 <- sem$Trancamentos[sem$ano == 2020]
  razao <- antiga |> mutate(id = paste(curso, campus)) |> group_by(id, ano) |>
    summarise(m1 = sum(mat_1s, na.rm = TRUE), m2 = sum(mat_2s, na.rm = TRUE), .groups = "drop") |>
    pivot_wider(names_from = ano, values_from = c(m1, m2)) |> filter(m1_2019 >= 30)
  N$razao_1s_mediana <- round(median(razao$m1_2020 / razao$m1_2019, na.rm = TRUE), 2)
  N$razao_2s_mediana <- round(median(razao$m2_2020 / razao$m2_2019, na.rm = TRUE), 2)
  N$cursos_1s_abaixo60 <- sum(razao$m1_2020 / razao$m1_2019 < 0.6, na.rm = TRUE)
  N$cursos_1s_base     <- sum(!is.na(razao$m1_2020 / razao$m1_2019))

  gq4 <- sem |> select(-Trancamentos) |> pivot_longer(-ano, names_to = "semestre", values_to = "mat") |>
    ggplot(aes(ano, mat, colour = semestre)) +
    faixa_pandemia() +
    geom_line(linewidth = 1.1) + geom_point(size = 1.8) +
    scale_colour_manual(values = unname(cores[c("vinho", "azul")])) +
    scale_x_continuous(breaks = 2015:2025) + scale_y_continuous(labels = num_br, limits = c(0, NA)) +
    labs(title = "Quebra 4: o 1º semestre de 2020 quase não foi registrado",
         subtitle = paste0("Matrículas por semestre, na base antiga. Em 2020 o 1º semestre cai para ", num_br(N$mat1s_2020),
                           "\n(eram ", num_br(N$mat1s_2019), " em 2019), mas o 2º semestre fica normal. Se fossem alunos saindo,\na evasão teria subido — e ela é a menor da série"),
         x = NULL, y = "Matrículas", colour = NULL, caption = "Fonte: grad_curso_ano_202608281514.csv (a base nova não separa por semestre).")
  salvar(gq4, "q4_2020_semestres.png", a = 4.0)
}

# ============================================================ 3. NIVEL UFPR
ufpr <- cursos_ano |> group_by(ano) |>
  summarise(conc = sum(conc), mat = sum(mat), .groups = "drop") |>
  mutate(taxa = conc / mat * 100, indice = conc / conc[ano == ANO_MIN] * 100)
ufpr_pn <- painel |> group_by(ano) |> summarise(conc = sum(conc), .groups = "drop") |>
  mutate(indice = conc / conc[ano == ANO_MIN] * 100)

N$ufpr <- ufpr |> select(ano, conc) |> tibble::deframe() |> as.list()
N$painel <- ufpr_pn |> select(ano, conc) |> tibble::deframe() |> as.list()
N$painel_idx <- ufpr_pn |> transmute(ano, i = round(indice, 1)) |> tibble::deframe() |> as.list()
N$taxa <- ufpr |> transmute(ano, t = round(taxa, 1)) |> tibble::deframe() |> as.list()
N$ufpr_pre <- round(media_jan(ufpr$conc, ufpr$ano, PRE)); N$ufpr_pos <- round(media_jan(ufpr$conc, ufpr$ano, POS))
N$painel_pre <- round(media_jan(ufpr_pn$conc, ufpr_pn$ano, PRE)); N$painel_pos <- round(media_jan(ufpr_pn$conc, ufpr_pn$ano, POS))
N$painel_var <- round((N$painel_pos / N$painel_pre - 1) * 100, 1)
N$ufpr_var   <- round((N$ufpr_pos / N$ufpr_pre - 1) * 100, 1)
N$taxa_pre <- round(media_jan(ufpr$taxa, ufpr$ano, PRE), 1); N$taxa_pos <- round(media_jan(ufpr$taxa, ufpr$ano, POS), 1)

gr1 <- ggplot(ufpr, aes(ano, conc)) +
  faixa_pandemia() +
  geom_line(colour = cores["azul"], linewidth = 1.1) + geom_point(colour = cores["azul"], size = 2) +
  geom_label(aes(label = num_br(conc)), nudge_y = 120, size = 2.7, colour = "grey25", fill = "white",
             linewidth = 0, label.padding = unit(0.12, "lines")) +
  eixo_anos + scale_y_continuous(labels = num_br, expand = expansion(mult = c(0.05, 0.13))) +
  labs(title = "Concluintes na graduação da UFPR, 2012-2025",
       subtitle = "Cada ponto é o total de formados no ano. A faixa cinza marca os anos letivos atingidos pela pandemia (2020-2021)",
       x = NULL, y = "Concluintes", caption = fonte)
salvar(gr1, "r1_ufpr_total.png")

gr2 <- bind_rows(ufpr |> transmute(ano, indice, serie = "Todos os cursos"),
                 ufpr_pn |> transmute(ano, indice, serie = paste0("Só os ", N$n_painel, " cursos presentes em todos os anos"))) |>
  ggplot(aes(ano, indice, colour = serie)) +
  faixa_pandemia() +
  annotate("rect", xmin = min(PRE) - 0.4, xmax = max(PRE) + 0.4, ymin = -Inf, ymax = Inf, fill = cores[["areia"]], alpha = 0.25) +
  annotate("rect", xmin = min(POS) - 0.4, xmax = max(POS) + 0.4, ymin = -Inf, ymax = Inf, fill = cores[["areia"]], alpha = 0.25) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.1) + geom_point(size = 1.8) +
  scale_colour_manual(values = unname(cores[c("azul", "laranja")])) +
  eixo_anos +
  labs(title = "Os cursos que já existiam ainda não voltaram ao pico de 2017-2019",
       subtitle = paste0("Índice: 2012 = 100. As faixas bege marcam as janelas comparadas (2017-2019 e 2023-2025).\nNos cursos presentes em todos os anos, a média caiu de ",
                         num_br(N$painel_pre), " para ", num_br(N$painel_pos), " formados por ano (", pct_br(N$painel_var), ")"),
       x = NULL, y = "Índice (2012 = 100)", colour = NULL, caption = fonte)
salvar(gr2, "r2_ufpr_painel.png")

# Sensibilidade: o resultado depende da janela de referencia?
janelas <- list(`2015-2019` = 2015:2019, `2016-2019` = 2016:2019, `2017-2019` = 2017:2019, `2018-2019` = 2018:2019)
P <- painel |> select(curso_id, ano, conc) |> pivot_wider(names_from = ano, values_from = conc)
sinal <- function(k, n) min(1, 2 * pbinom(min(k, n - k), n, 0.5))
sens <- bind_rows(lapply(names(janelas), function(j) {
  pre <- as.character(janelas[[j]]); pos <- as.character(POS)
  a <- rowMeans(P[, pre]); b <- rowMeans(P[, pos])
  k <- sum(b < a); n <- sum(b != a)
  tibble(janela = j, var = (sum(b) / sum(a) - 1) * 100, em_queda = k, n = n, p = sinal(k, n))
}))
N$sens <- lapply(split(sens, sens$janela), function(r) list(var = round(r$var, 1), em_queda = r$em_queda, n = r$n, p = round(r$p, 2)))
print(sens)

gr3 <- ggplot(sens, aes(janela, var, fill = var < 0)) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_text(aes(label = paste0(pct_br(var), "\n", em_queda, " de ", n, " cursos em queda")),
            vjust = ifelse(sens$var < 0, 1.2, -0.3), size = 3, lineheight = 0.95) +
  scale_fill_manual(values = c(`TRUE` = cores[["vinho"]], `FALSE` = cores[["verde"]]), guide = "none") +
  scale_y_continuous(limits = c(-11, 6), labels = function(x) paste0(x, "%")) +
  labs(title = "A queda depende de com quais anos se compara",
       subtitle = paste0("Variação dos formados nos ", N$n_painel, " cursos presentes em todos os anos: média de 2023-2025 contra cada janela anterior à pandemia.\nQuanto mais a janela se concentra no pico (2017-2019, 2018-2019), maior a queda"),
       x = "Janela de referência (antes da pandemia)", y = "Variação em 2023-2025", caption = fonte)
salvar(gr3, "r3_sensibilidade.png", a = 3.9)

gr4 <- ggplot(ufpr, aes(ano, taxa)) +
  faixa_pandemia() +
  geom_line(colour = cores["verde"], linewidth = 1.1) + geom_point(colour = cores["verde"], size = 2) +
  geom_point(data = ~ filter(.x, ano == 2020), colour = cores[["vinho"]], size = 3.6, shape = 21, stroke = 1.1, fill = NA) +
  annotate("text", x = 2020, y = 18.2, label = "2020 não é comparável\n(ver Quebra 4)", size = 2.7, colour = cores[["vinho"]], lineheight = 0.95) +
  eixo_anos +
  labs(title = "Formados a cada 100 matriculados",
       subtitle = "Desconta o tamanho da universidade: mostra que fração do corpo discente se forma no ano",
       x = NULL, y = "Concluintes por 100 matriculados", caption = fonte)
salvar(gr4, "r4_ufpr_taxa.png")

# ============================================================ 4. NIVEL SETOR
setor <- cursos_ano |> group_by(setor, ano) |> summarise(conc = sum(conc), .groups = "drop")
# A comparacao antes x depois usa so os cursos do painel, para nao confundir
# crescimento com entrada de curso novo (ex.: as habilitacoes de Letras so
# aparecem na base a partir de 2020 e inflariam Ciencias Humanas).
setor_pn <- painel |> group_by(setor, ano) |> summarise(conc = sum(conc), .groups = "drop")
resumo_setor <- setor_pn |> group_by(setor) |>
  summarise(inicio = mean(conc[ano %in% INICIO]), pre = mean(conc[ano %in% PRE]),
            pos = mean(conc[ano %in% POS]), .groups = "drop") |>
  mutate(var_longo = ifelse(inicio > 0, (pos / inicio - 1) * 100, NA_real_),
         var_pre   = ifelse(pre > 0,    (pos / pre - 1) * 100, NA_real_)) |>
  arrange(var_pre)
N$setor <- lapply(split(resumo_setor, resumo_setor$setor), function(r)
  list(inicio = round(r$inicio, 1), pre = round(r$pre, 1), pos = round(r$pos, 1),
       var_longo = round(r$var_longo, 1), var_pre = round(r$var_pre, 1)))
N$setores_em_queda_pre <- sum(resumo_setor$var_pre < 0, na.rm = TRUE)
N$setores_com_base_pre <- sum(!is.na(resumo_setor$var_pre))
print(resumo_setor |> mutate(across(where(is.numeric), ~ round(.x, 1))), n = 30)

ordem <- resumo_setor |> arrange(desc(replace(var_pre, is.na(var_pre), Inf))) |> pull(setor)
ordem <- c(ordem, setdiff(unique(setor$setor), ordem))
setor_2 <- bind_rows(setor |> mutate(serie = "Todos os cursos do setor"),
                     setor_pn |> mutate(serie = "Só cursos presentes em todos os anos")) |>
  mutate(setor = factor(setor, levels = ordem))
gr5 <- setor_2 |>
  ggplot(aes(ano, conc, colour = serie)) +
  faixa_pandemia() +
  geom_line(linewidth = 0.75) + geom_point(size = 0.6) +
  scale_colour_manual(values = unname(cores[c("laranja", "azul")])) +
  facet_wrap(~ setor, scales = "free_y", ncol = 4, labeller = label_wrap_gen(width = 26)) +
  scale_x_continuous(breaks = c(2012, 2018, 2025)) + scale_y_continuous(labels = num_br) +
  labs(title = "Concluintes por setor",
       subtitle = "Escala vertical livre (cada painel tem a sua). Onde as duas linhas se separam, há no setor cursos fora do painel\n(cursos novos, cursos que saem da base ou a Física, em Ciências Exatas).\nOrdem: da maior alta para a maior queda entre 2017-2019 e 2023-2025, no painel",
       x = NULL, y = "Concluintes", colour = NULL, caption = fonte)
salvar(gr5, "r5_setor_series.png", l = 9.5, a = 7.6)

primeiro <- setor_pn |> filter(conc > 0) |> group_by(setor) |> summarise(ano1 = min(ano), .groups = "drop")
gr6 <- setor_pn |> left_join(resumo_setor |> select(setor, pre), by = "setor") |>
  left_join(primeiro, by = "setor") |>
  filter(pre > 0) |> mutate(indice = ifelse(ano < ano1, NA, conc / pre * 100),
                            setor = factor(setor, levels = rev(ordem))) |>
  ggplot(aes(ano, setor, fill = indice)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  scale_fill_gradient2(low = cores[["vinho"]], mid = "grey96", high = cores[["verde"]], midpoint = 100,
                       limits = c(25, 175), oob = squish, breaks = c(25, 50, 75, 100, 125, 150, 175),
                       labels = function(x) paste0(x, "%"), na.value = "white") +
  scale_x_continuous(breaks = seq(ANO_MIN, ANO_MAX, 2), expand = c(0, 0)) +
  labs(title = "Cada setor comparado com o próprio patamar de 2017-2019",
       subtitle = "Só cursos presentes em todos os anos. 100% (cinza) = média do setor em 2017-2019.\nVerde: formou mais que esse patamar. Vinho: formou menos. Branco: setor ainda sem formados.\nEscala cortada entre 25% e 175%",
       x = NULL, y = NULL, fill = NULL, caption = fonte) +
  theme(legend.key.width = unit(1.8, "cm"), panel.grid = element_blank())
salvar(gr6, "r6_setor_heatmap.png", l = 9.5, a = 5.6)

# ===================================================== 5. NIVEL GRAU E TURNO
grau_ano <- base |> group_by(grau, ano) |> summarise(conc = sum(conc), .groups = "drop") |>
  mutate(grau = factor(grau, levels = c("Bacharelado", "Licenciatura", "Múltiplo", "Tecnológico", "Segunda Licenciatura")))
N$grau <- lapply(split(grau_ano, grau_ano$grau), function(d) as.list(tibble::deframe(select(d, ano, conc))))

gr7 <- ggplot(grau_ano, aes(ano, conc, colour = grau)) +
  faixa_pandemia() +
  geom_line(linewidth = 1) + geom_point(size = 1.4) +
  scale_colour_manual(values = unname(cores[c("azul", "laranja", "vinho", "verde", "cinza")])) +
  eixo_anos + scale_y_continuous(labels = num_br) +
  labs(title = "Concluintes por grau, como aparece no arquivo",
       subtitle = "Atenção: este gráfico engana. O grau Múltiplo some porque esses cursos foram desmembrados, e parte dos seus\nformados passa a ser contada como Licenciatura e parte como Bacharelado (ver Quebra 1)",
       x = NULL, y = "Concluintes", colour = NULL, caption = fonte)
salvar(gr7, "r7_grau_cru.png")

# Comparacao correta: classificar o CURSO (nao a linha) pelo conjunto de graus
graus_curso <- base |> group_by(curso_id) |> summarise(g = list(unique(grau)), .groups = "drop") |>
  mutate(categoria = sapply(g, function(x) {
    if (all(x %in% c("Licenciatura", "Segunda Licenciatura"))) "Só licenciatura"
    else if ("Múltiplo" %in% x || ("Licenciatura" %in% x && "Bacharelado" %in% x)) "Bacharelado e licenciatura no mesmo curso"
    else "Só bacharelado ou tecnológico" }),
    ex_multiplo = sapply(g, function(x) "Múltiplo" %in% x)) |> select(-g)

cat_ano <- painel |> left_join(graus_curso, by = "curso_id") |>
  group_by(categoria, ano) |> summarise(conc = sum(conc), cursos = n_distinct(curso_id), .groups = "drop")
cat_res <- cat_ano |> group_by(categoria) |>
  summarise(cursos = first(cursos), pre = mean(conc[ano %in% PRE]), pos = mean(conc[ano %in% POS]),
            p1618 = mean(conc[ano %in% 2016:2018]), p1519 = mean(conc[ano %in% 2015:2019]),
            p1619 = mean(conc[ano %in% 2016:2019]), p1819 = mean(conc[ano %in% 2018:2019]), .groups = "drop") |>
  mutate(var_pre = (pos / pre - 1) * 100, var_1618 = (pos / p1618 - 1) * 100, var_1519 = (pos / p1519 - 1) * 100,
         var_1619 = (pos / p1619 - 1) * 100, var_1819 = (pos / p1819 - 1) * 100)
print(cat_res |> mutate(across(where(is.numeric), ~ round(.x, 1))))
N$categorias <- lapply(split(cat_res, cat_res$categoria), function(r)
  list(cursos = r$cursos, pre = round(r$pre), pos = round(r$pos), var_pre = round(r$var_pre, 1),
       var_1618 = round(r$var_1618, 1), var_1519 = round(r$var_1519, 1),
       var_1619 = round(r$var_1619, 1), var_1819 = round(r$var_1819, 1)))

# quanto dos formados dos ex-Multiplo vai para cada grau depois do desmembramento
ex_mult_grau <- base |> left_join(graus_curso, by = "curso_id") |>
  filter(ex_multiplo, ano %in% POS) |> group_by(grau) |> summarise(conc = sum(conc), .groups = "drop")
N$ex_mult_pos_grau <- as.list(tibble::deframe(ex_mult_grau))
lic_mult_grau <- base |> filter(grau %in% c("Licenciatura", "Segunda Licenciatura", "Múltiplo")) |>
  group_by(ano) |> summarise(conc = sum(conc), .groups = "drop")
N$lic_mult_pre <- round(media_jan(lic_mult_grau$conc, lic_mult_grau$ano, PRE))
N$lic_mult_pos <- round(media_jan(lic_mult_grau$conc, lic_mult_grau$ano, POS))
# o que a apresentacao anterior dizia (Licenciatura + Multiplo, por Chave, todos os cursos)
lic_mult_grau <- lic_mult_grau |> left_join(ufpr |> select(ano, total = conc), by = "ano") |> mutate(part = conc / total * 100)
N$lic_mult_2019 <- lic_mult_grau$conc[lic_mult_grau$ano == 2019]; N$lic_mult_2025 <- lic_mult_grau$conc[lic_mult_grau$ano == 2025]
N$lic_mult_part_2019 <- round(lic_mult_grau$part[lic_mult_grau$ano == 2019]); N$lic_mult_part_2025 <- round(lic_mult_grau$part[lic_mult_grau$ano == 2025])

pre_cat <- cat_ano |> group_by(categoria) |> summarise(base = mean(conc[ano %in% PRE]), .groups = "drop")
gr8 <- cat_ano |> left_join(pre_cat, by = "categoria") |>
  mutate(indice = conc / base * 100,
         categoria = paste0(categoria, " (n = ", cursos, " cursos)")) |>
  ggplot(aes(ano, indice, colour = categoria)) +
  faixa_pandemia() +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1) + geom_point(size = 1.4) +
  scale_colour_manual(values = unname(cores[c("verde", "azul", "laranja")])) +
  eixo_anos +
  labs(title = "Formados por tipo de curso, comparados com o próprio patamar de 2017-2019",
       subtitle = paste0("Índice: média 2017-2019 = 100. Cada curso é classificado pelos graus que já ofereceu, o que neutraliza o\ndesmembramento do Múltiplo. Só os ", N$n_painel, " cursos presentes em todos os anos"),
       x = NULL, y = "Índice (2017-2019 = 100)", colour = NULL, caption = fonte)
salvar(gr8, "r8_tipos_de_curso.png", a = 4.5)

turno_ano <- base |> group_by(turno_desc, ano) |> summarise(conc = sum(conc), .groups = "drop")
N$ead <- turno_ano |> filter(turno_desc == "EaD") |> select(ano, conc) |> tibble::deframe() |> as.list()
gr9 <- ggplot(turno_ano, aes(ano, conc, colour = turno_desc)) +
  faixa_pandemia() +
  geom_line(linewidth = 1) + geom_point(size = 1.4) +
  scale_colour_manual(values = unname(cores[c("cinza", "azul", "laranja", "vinho", "verde")])) +
  eixo_anos + scale_y_continuous(labels = num_br) +
  labs(title = "Concluintes por turno",
       subtitle = "O integral é o maior e o noturno vem em seguida. A EaD forma em ondas (turmas que fecham juntas), por isso oscila tanto",
       x = NULL, y = "Concluintes", colour = NULL, caption = fonte)
salvar(gr9, "r9_turno.png")

# ========================================================== 6. NIVEL CURSO
perfil <- cursos_ano |> filter(curso_id %in% cursos_completos) |> group_by(curso_id) |>
  summarise(curso = first(curso), campus = first(campus), setor = first(setor),
            media = mean(conc), dp = sd(conc),
            inicio = mean(conc[ano %in% INICIO]), pre = mean(conc[ano %in% PRE]),
            pos = mean(conc[ano %in% POS]), .groups = "drop") |>
  mutate(var_pre = ifelse(pre > 0, (pos / pre - 1) * 100, NA_real_),
         var_longo = ifelse(inicio > 0, (pos / inicio - 1) * 100, NA_real_),
         artefato = curso_id %in% ARTEFATOS)

ok <- perfil |> filter(!artefato, !is.na(var_pre))
N$cursos_queda_pre <- sum(ok$var_pre < 0); N$cursos_alta_pre <- sum(ok$var_pre > 0)
N$cursos_var_mediana <- round(median(ok$var_pre), 1)
N$cursos_sem_pre <- sum(is.na(perfil$var_pre) & !perfil$artefato)
N$cursos_sem_base_inicio <- sum(perfil$inicio == 0)
N$cursos_media_menor10 <- sum(perfil$media < 10)
N$top_quedas <- ok |> arrange(var_pre) |> slice_head(n = 8) |>
  transmute(curso_id, pre = round(pre, 1), pos = round(pos, 1), var = round(var_pre, 1)) |> as.list()
N$top_altas <- ok |> arrange(desc(var_pre)) |> slice_head(n = 8) |>
  transmute(curso_id, pre = round(pre, 1), pos = round(pos, 1), var = round(var_pre, 1)) |> as.list()
cat("\ncursos em queda / alta (2017-19 -> 2023-25, sem artefatos):", N$cursos_queda_pre, "/", N$cursos_alta_pre,
    "| mediana:", N$cursos_var_mediana, "\n")

gr10 <- perfil |> filter(!is.na(var_pre)) |>
  mutate(rotulo = ifelse(artefato, paste0(curso_id, "  [artefato]"), curso_id),
         rotulo = reorder(rotulo, var_pre),
         cor = case_when(artefato ~ "Artefato (ver Quebra 2)", var_pre < 0 ~ "Formou menos", TRUE ~ "Formou mais"),
         var_plot = pmax(pmin(var_pre, 150), -100)) |>
  ggplot(aes(var_plot, rotulo, colour = cor)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_vline(xintercept = N$cursos_var_mediana, colour = cores[["laranja"]], linetype = "dashed") +
  geom_segment(aes(x = 0, xend = var_plot, yend = rotulo), linewidth = 0.5) +
  geom_point(size = 1.6) +
  scale_colour_manual(values = c("Formou menos" = cores[["vinho"]], "Formou mais" = cores[["verde"]],
                                 "Artefato (ver Quebra 2)" = cores[["cinza"]])) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), breaks = seq(-100, 150, 25)) +
  labs(title = "Variação de cada curso: 2023-2025 contra 2017-2019",
       subtitle = paste0(N$cursos_queda_pre, " cursos formaram menos e ", N$cursos_alta_pre,
                         " formaram mais; ", N$cursos_sem_pre, " não aparecem porque não formavam ninguém em 2017-2019.\nLinha laranja tracejada: mediana (", pct_br(N$cursos_var_mediana),
                         "). Valores acima de +150% aparecem cortados em 150%"),
       x = "Variação da média anual de formados", y = NULL, colour = NULL, caption = fonte) +
  theme(axis.text.y = element_text(size = 5.6), panel.grid.major.y = element_blank())
salvar(gr10, "r10_cursos_variacao.png", l = 8.3, a = 11.2)

top12 <- perfil |> arrange(desc(media)) |> slice_head(n = 12) |> pull(curso_id)
campus_curto <- function(x) str_remove(str_remove(x, "^Campus "), " \\(.*\\)$")
gr11 <- painel |> filter(curso_id %in% top12) |>
  mutate(rotulo = paste0(curso, "\n", campus_curto(campus)),
         rotulo = factor(rotulo, levels = unique(rotulo[order(-ave(conc, curso_id))]))) |>
  ggplot(aes(ano, conc)) +
  faixa_pandemia() +
  geom_line(colour = cores["azul"], linewidth = 0.8) + geom_point(size = 0.7, colour = cores["azul"]) +
  facet_wrap(~ rotulo, scales = "free_y", ncol = 4) +
  scale_x_continuous(breaks = c(2012, 2018, 2025)) +
  labs(title = "Os 12 cursos que mais formam",
       subtitle = "Escala vertical livre. Ordenados pela média anual de formados",
       x = NULL, y = "Concluintes", caption = fonte)
salvar(gr11, "r11_top12.png", l = 9.5, a = 5.9)

norm <- painel |> filter(!curso_id %in% ARTEFATOS) |> group_by(curso_id) |>
  mutate(z = if (sd(conc) > 0) (conc - mean(conc)) / sd(conc) else NA_real_) |> ungroup() |> filter(!is.na(z))
gr12 <- ggplot(norm, aes(ano, z, group = curso_id)) +
  faixa_pandemia() +
  geom_line(alpha = 0.18, colour = cores["azul"], linewidth = 0.5) +
  stat_summary(aes(group = 1), fun = mean, geom = "line", colour = cores["laranja"], linewidth = 1.3) +
  eixo_anos +
  labs(title = "O que o agrupamento vai receber",
       subtitle = paste0("Cada linha azul é um curso (", n_distinct(norm$curso_id),
                         " no total), padronizado para média 0 e desvio 1: some o tamanho e sobra só o formato.\nA linha laranja é a média. O vale de 2020-2021 aparece em quase todos os cursos"),
       x = NULL, y = "Concluintes padronizados (z-score)", caption = fonte)
salvar(gr12, "r12_zscore.png")

# ======================================================== 7. Exportacao
matriz <- painel |> filter(!curso_id %in% ARTEFATOS) |> select(curso_id, ano, conc) |>
  pivot_wider(names_from = ano, values_from = conc) |> arrange(curso_id)
N$matriz_cursos <- nrow(matriz)
write_csv(matriz, file.path(DIR_OUT, "matriz_curso_ano_concluintes.csv"))
write_csv(perfil, file.path(DIR_OUT, "perfil_curso.csv"))
write_csv(resumo_setor, file.path(DIR_OUT, "resumo_setor.csv"))
# todos os cursos (121), com a marca de quem esta no painel usado nas comparacoes
write_csv(cursos_ano |> mutate(no_painel = curso_id %in% painel_ids), file.path(DIR_OUT, "curso_ano_todos.csv"))
jsonlite::write_json(N, file.path(DIR_OUT, "numeros_relatorio.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("\nFIM. Figuras em", DIR_FIG, "| numeros em", file.path(DIR_OUT, "numeros_relatorio.json"), "\n")
