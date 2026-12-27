library(dplyr)
library(ggplot2)
library(rvest)
library(stringr)

# 1. Scraping
dir.create("data/raw", recursive = TRUE)
raw <- data.frame()
for (s in 2015:2025) {
  url <- paste0("https://www.basketball-reference.com/leagues/NBA_", s, "_per_game.html")
  f <- paste0("data/raw/", s, ".html")
  download.file(url, f)
  tab <- read_html(f) %>%
    html_element("#per_game_stats") %>%
    html_table() %>%
    mutate(across(everything(), as.character), season = s)
  raw <- bind_rows(raw, tab)
  Sys.sleep(4)   # pause pour respecter le site
}

# 2. Nettoyage
nba <- raw %>%
  filter(Rk != "Rk") %>%
  rename(age = Age, mp = MP, three_pa = `3PA`, pts = PTS) %>%
  mutate(across(c(age, G, mp, three_pa, pts), as.numeric)) %>%
  group_by(season, Player) %>%
  filter(n() == 1 | str_detect(Team, "TM|TOT")) %>%   # ligne "total" si transfert
  ungroup() %>%
  filter(G >= 20, mp >= 10)

colSums(is.na(nba[c("age", "mp", "three_pa", "pts")]))   # valeurs manquantes
nba <- nba %>% filter(!is.na(age), !is.na(three_pa), !is.na(pts))

# 3. Statistiques par saison
stats <- nba %>%
  group_by(season) %>%
  summarize(moyenne = mean(three_pa), mediane = median(three_pa),
            ecart_type = sd(three_pa),
            q1 = quantile(three_pa, 0.25), q3 = quantile(three_pa, 0.75),
            aberrants = sum(three_pa > q3 + 1.5 * (q3 - q1)))
stats
nrow(nba)
sum(stats$aberrants)

# 4. Graphiques
ggplot(stats, aes(season, mediane)) + geom_line() + geom_point()
ggsave("fig2.pdf", width = 10, height = 4)

ggplot(nba, aes(factor(season), three_pa)) + geom_boxplot()
ggsave("fig3.pdf", width = 10, height = 4)

ggplot(nba, aes(mp, pts, color = three_pa)) + geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", color = "black")
ggsave("fig4.pdf", width = 10, height = 4)

# 5. Regression
modele <- lm(pts ~ mp + age + three_pa, data = nba)
summary(modele)
cor(nba[c("mp", "age", "three_pa", "pts")])
plot(modele)   # verification des residus
