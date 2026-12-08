
# Création de la variable
qog_data <- readRDS("C:/Users/utilisateur/Desktop/Projet_session/data/quality_governance_1.rds")

# Visualisation de la répartition des données
summary(qog_data[, c("pib_habitant", "liberte_econ")])

# Total des observations utilisables (excluant les données manquantes)
n_complete <- sum(complete.cases(qog_data[, c("pib_habitant", "liberte_econ")]))
cat("Complete observations:", n_complete, "out of", nrow(qog_data), "\n\n")

# Analyse de la régression
ols_model <- lm(pib_habitant ~ liberte_econ, data = qog_data)

summary(ols_model)
confint(ols_model, level = 0.95)

# Visualisation graphique
plot(
  qog_data$liberte_econ,
  qog_data$pib_habitant,
  main = "Relation entre le degré de liberté économique et le PIB par habitant (2010)",
  xlab = "Indice de liberté économique (sur une échelle de 0-100)",
  ylab = "PIB par habitant (En dollars courants de 2010)",
  pch = 19,
  col = rgb(0.15, 0.35, 0.65, 0.7)
)
abline(ols_model, col = "firebrick", lwd = 2)

# Impression du graphique
png("graph/graph_regression.png", width = 1000, height = 800, res = 120)
plot(
  qog_data$liberte_econ,
  qog_data$pib_habitant,
  main = "Relation entre le degré de liberté économique et le PIB par habitant (2010)",
  xlab = "Indice de liberté économique (sur une échelle de 0-100)",
  ylab = "PIB par habitant (En dollars courants de 2010)",
  pch = 19,
  col = rgb(0.15, 0.35, 0.65, 0.7)
)
abline(ols_model, col = "firebrick", lwd = 2)
dev.off()