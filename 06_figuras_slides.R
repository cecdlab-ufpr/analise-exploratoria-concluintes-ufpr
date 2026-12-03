suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readr); library(readxl); library(ggplot2); library(stringr)})
ag <- readRDS("dados/processados/agrupamento.rds"); res <- ag$res; Z <- ag$Z
dir.create("figuras/slides", showWarnings = FALSE, recursive = TRUE)
pal <- c("Estáveis ou em alta" = "#2E6F4E", "Em queda depois do pico de 2017-2019" = "#1F3A5F")
tema <- theme_minimal(base_size = 19) + theme(panel.grid.minor = element_blank(), legend.position = "top",
  strip.text = element_text(face = "bold", size = 20), plot.margin = margin(6, 10, 6, 6))

# S3a - formatos
cent <- as.data.frame(Z) |> mutate(curso_id = rownames(Z)) |> pivot_longer(-curso_id, names_to = "ano", values_to = "z") |>
  mutate(ano = as.integer(ano), seg = ano >= 2022) |> left_join(res |> select(curso_id, grupo), by = "curso_id")
med <- cent |> group_by(grupo, ano, seg) |> summarise(z = mean(z), .groups = "drop")
n_g <- res |> count(grupo); lab <- setNames(paste0(n_g$grupo, " (", n_g$n, " cursos)"), n_g$grupo)
lab <- str_replace(lab, "Em queda depois do pico de 2017-2019", "Em queda depois do pico de 2017–19")
g1 <- ggplot(cent, aes(ano, z)) +
  annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey90") +
  annotate("text", x = 2020.5, y = 2.55, label = "2020–21\nfora", size = 5.2, colour = "grey40", lineheight = 0.9) +
  geom_hline(yintercept = 0, colour = "grey55", linetype = "dashed") +
  geom_line(aes(group = interaction(curso_id, seg), colour = grupo), alpha = 0.2, linewidth = 0.6) +
  geom_line(data = med, aes(group = interaction(grupo, seg), colour = grupo), linewidth = 2.4) +
  geom_point(data = med, aes(colour = grupo), size = 3) +
  facet_wrap(~ grupo, nrow = 1, labeller = labeller(grupo = lab)) +
  scale_colour_manual(values = pal, guide = "none") +
  scale_x_continuous(breaks = c(2012, 2016, 2019, 2022, 2025)) + coord_cartesian(ylim = c(-2.4, 2.8)) +
  labs(x = NULL, y = "Formados (padronizado)") + tema
ggsave("figuras/slides/s3a_formatos.png", g1, width = 11.84, height = 6, dpi = 300, bg = "white")

# S3b - procura, matricula e formados
fig <- read_csv("dados/processados/variacao_por_grupo.csv", show_col_types = FALSE) |>
  mutate(medida = factor(medida, levels = c("Inscritos no vestibular", "Vagas no vestibular", "Matrículas", "Concluintes"),
                         labels = c("Inscritos no\nvestibular", "Vagas no\nvestibular", "Matrículas", "Formados")),
         grupo = factor(grupo, levels = names(pal)))
g2 <- ggplot(fig, aes(medida, var, fill = grupo)) +
  geom_col(position = position_dodge(0.78), width = 0.72) + geom_hline(yintercept = 0, colour = "grey35") +
  geom_text(aes(label = paste0(ifelse(var > 0, "+", "−"), formatC(abs(var), format = "f", digits = 0), "%"),
                vjust = ifelse(var < 0, 1.35, -0.45)), position = position_dodge(0.78), size = 7, fontface = "bold") +
  scale_fill_manual(values = pal, labels = c("Estáveis ou em alta", "Em queda depois do pico")) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = 0.16)) +
  labs(x = NULL, y = "2023–25 contra 2017–19", fill = NULL) + tema + theme(panel.grid.major.x = element_blank())
ggsave("figuras/slides/s3b_procura.png", g2, width = 10, height = 5.8, dpi = 300, bg = "white")

# mediana por curso, mesma janela do grafico
g <- read_csv("dados/processados/grupos_cursos.csv", show_col_types = FALSE) |> select(curso_id, grupo)
b <- read_excel("dados/brutos/dados_procura_graduacao_1.xlsx", sheet = "Dados") |> distinct() |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, chave = Chave, turno = Turno, insc = Inscritos) |>
  filter(ano <= 2025, turno != "EaD")
nr <- b |> group_by(chave) |> filter(ano == max(ano)) |> slice(1) |> ungroup() |> select(chave, ch = curso)
pc <- b |> left_join(nr, by = "chave") |> mutate(curso_id = paste(ch, campus, sep = " | ")) |> inner_join(g, by = "curso_id") |>
  group_by(grupo, curso_id, ano) |> summarise(insc = sum(insc, na.rm = TRUE), .groups = "drop") |>
  group_by(grupo, curso_id) |> summarise(a = mean(insc[ano %in% 2017:2019]), d = mean(insc[ano %in% 2023:2025]), .groups = "drop") |>
  filter(a > 0) |> mutate(v = (d / a - 1) * 100)
print(pc |> group_by(grupo) |> summarise(n = n(), mediana = round(median(v), 1), em_queda = sum(v < 0)))

# Apoio 1 - indices de validade (sem o Score Function, ~0 para todo k)
ind <- ag$ind; ks <- as.integer(sub("k=", "", colnames(ind)))
il <- as.data.frame(t(ind)) |> mutate(k = ks) |> select(-SF) |> pivot_longer(-k) |>
  mutate(name = factor(recode(name, Sil = "Silhueta (maior é melhor)", CH = "Calinski-Harabasz (maior é melhor)",
                              DB = "Davies-Bouldin (menor é melhor)", DBstar = "Davies-Bouldin* (menor é melhor)",
                              D = "Dunn (maior é melhor)", COP = "COP (menor é melhor)"),
                       levels = c("Silhueta (maior é melhor)", "Calinski-Harabasz (maior é melhor)", "Davies-Bouldin (menor é melhor)",
                                  "Davies-Bouldin* (menor é melhor)", "Dunn (maior é melhor)", "COP (menor é melhor)")))
g3 <- ggplot(il, aes(k, value)) +
  geom_vline(xintercept = 2, colour = "#A84E15", linetype = "dashed", linewidth = 0.9) +
  geom_line(colour = "#1F3A5F", linewidth = 1.2) + geom_point(colour = "#1F3A5F", size = 3) +
  facet_wrap(~ name, scales = "free_y", ncol = 3, labeller = as_labeller(function(x) sub(" \\(", "\n(", x))) + scale_x_continuous(breaks = 2:7) +
  labs(x = "Número de grupos (k)", y = NULL) + tema + theme(strip.text = element_text(size = 16))
ggsave("figuras/slides/apoio_indices.png", g3, width = 11.5, height = 5.4, dpi = 300, bg = "white")

# Apoio 2 - exemplos: uma linha por grupo, em valores reais
ca_ex <- readRDS("dados/processados/agrupamento.rds")$mg   # so para garantir que o rds existe
ex <- res |> group_by(grupo) |> slice_max(media, n = 3) |> ungroup() |> arrange(grupo, desc(media))
base_ex <- read_excel("dados/brutos/dados_procura_graduacao_1.xlsx", sheet = "Dados") |> distinct() |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, chave = Chave, turno = Turno, conc = Concluintes) |>
  mutate(conc = suppressWarnings(as.numeric(conc))) |> filter(ano <= 2025, turno != "EaD")
nr2 <- base_ex |> group_by(chave) |> filter(ano == max(ano)) |> slice(1) |> ungroup() |> select(chave, ch = curso)
serie_ex <- base_ex |> left_join(nr2, by = "chave") |> mutate(curso_id = paste(ch, campus, sep = " | ")) |>
  filter(curso_id %in% ex$curso_id, !ano %in% 2020:2021) |>
  group_by(curso_id, ano) |> summarise(conc = sum(conc, na.rm = TRUE), .groups = "drop") |>
  left_join(ex |> select(curso_id, grupo), by = "curso_id") |>
  mutate(rot = factor(sub(" \\|.*", "", curso_id), levels = sub(" \\|.*", "", ex$curso_id)), seg = ano >= 2022)
g4 <- ggplot(serie_ex, aes(ano, conc, colour = grupo, group = interaction(rot, seg))) +
  annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_line(linewidth = 1.4) + geom_point(size = 2.2) +
  facet_wrap(~ rot, scales = "free_y", ncol = 3) + expand_limits(y = 0) +
  scale_colour_manual(values = pal, labels = c("Estáveis ou em alta", "Em queda depois do pico de 2017–19")) +
  scale_x_continuous(breaks = c(2012, 2016, 2019, 2022, 2025)) +
  labs(x = NULL, y = "Formados por ano", colour = NULL) + tema
ggsave("figuras/slides/apoio_exemplos.png", g4, width = 11.5, height = 6.2, dpi = 300, bg = "white")
