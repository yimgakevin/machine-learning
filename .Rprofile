# Pas de vérification de synchronisation avec renv.lock ni de recherche de
# mise à jour de renv à chaque démarrage : la première relit toutes les
# dépendances du projet (10 à 15 s par processus R, application comprise), la
# seconde interroge le réseau. Toutes deux restent disponibles à la demande :
# renv::status(), renv::update().
options(renv.config.synchronized.check = FALSE, renv.config.updates.check = FALSE)
source("renv/activate.R")
