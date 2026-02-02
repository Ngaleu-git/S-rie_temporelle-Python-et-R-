#Chargement et Visualisation

# =========================================================================
# PARTIE 1 : ANALYSE DESCRIPTIVE ET GRAPHIQUE
# =========================================================================

# Nettoyage de la mémoire
rm(list=ls())

# Chargement du fichier
# On suppose que le fichier est dans le dossier de travail
setwd("/drive/alumni/iut2502239/SD2/SEMESTRE3/description et prevision de donnees temporelles")
data <- read.csv("monthly_car_sales.csv")
y <- data$sales
#Vérifie si il n'a pas de valeur manquante 
sum(is.na(y))
# Vérifier la classe de la colonne date
class(data$date)
# Méthode avec R Base
data$date <- as.Date(data$date, format="%Y-%m-%d")
#%Y : Année avec 4 chiffres (1992)
#%m : Mois en chiffres (01)
#%d : Jour en chiffres (01)
#%y : Année avec 2 chiffres (92)

# Définition des paramètres temporels
n <- length(y)      # Nombre de points (192)observations (de 1992 à 2007).
t <- 1:n            # Les données sont mensuelles (fréquence = 12).
p <- 12             # La période est donc 12(c'est a dire de janvier jusqu'a decembre). On observe 16 cycles(répétition de l'année 1992 jusqu'a 2007) complets (192 / 12 = 16).

# --- Tracé de la série brute ---
# Pourquoi ? Pour identifier visuellement la tendance et la saisonnalité.
plot(t, y, type="l", col="blue", lwd=2,
     main="Évolution des ventes mensuelles de voitures (1992-2007)",
     xlab="Temps (Mois)", ylab="Ventes")

# Ajout d'une grille pour mieux voir les cycles
grid()

# Pourquoi étudier l'ACF ?
# L'ACF mesure la corrélation entre la série y(t) et sa version décalée y(t-k).
# Cela permet de confirmer scientifiquement la présence de saisonnalité.

acf(y, lag.max = 36, main="ACF de la série brute (Ventes de voitures)")
#Comme tes données sont mensuelles (p=12), utiliser 36 permet de voir 3 années complètes (12, 24 et 36 mois) c'est le mois de chaque fin de ces 3années c a d chaque année

# =========================================================================
# PARTIE 2 Estimation de la Tendance (f_t)
# =========================================================================

# Pourquoi utiliser la Moyenne Mobile ? 
# Elle permet d'éliminer la saisonnalité (p=12) pour isoler la tendance réelle.
# On utilise un filtre centré d'ordre 12 (norme de Caron).
#k=p=12 qui est la période, k=2m et ici c'est m=6
filtre <- c(0.5, rep(1, 11), 0.5) / 12
# POURQUOI UTILISER stats::filter ?
# Nous utilisons 'stats::filter' explicitement car si le package 'dplyr' est chargé,
# la fonction 'filter' par défaut cherchera à filtrer des lignes de tableau 
# au lieu d'appliquer un lissage numérique sur notre vecteur de ventes.
MM12 <- stats::filter(y, filtre)

#Tracer du graphique de la moyenne mobile 
# On trace la série lissée seule pour bien voir la tendance sans le bruit saisonnier
# On trace d'abord la série brute (les points réels) en bleu
plot(t, y, type="l", col="blue", lwd=1,
     main="Ventes brutes et Moyenne Mobile",
     xlab="Temps (Mois)", ylab="Ventes")
# Ajout de la grille
grid()
#On ajoute la Moyenne Mobile sur ce graphique ---
lines(t, MM12, col="red", lwd=3) 
# On ajoute une légende pour distinguer les courbes
legend("topleft", legend=c("Série brute", "Moyenne Mobile"),
       col=c("blue", "red"), lty=1, lwd=c(1, 3))

#L'examen visuel de la série brute montre une tendance qui n'est pas linéaire. On observe une légère courbure vers le haut (convexité), indiquant que la croissance des ventes s'accélère sur la seconde moitié de la période. Un ajustement linéaire ($y=ax+b$) serait inadapté car suppose que la croissance est constante (toujours la même vitesse). L'utilisation d'un modèle quadratique ($y=ax^2+bx+c$) permet de capter cette accélération.
#Cela signifie que si j'utilises une droite pour prévoir l'année suivante, je vais sous-estimer les ventes futures, car la droite ne capte pas cette accélération récente.
#elle passerait probablement au-dessus des données au début.
#Elle passerait en dessous des données au milieu.
#Et surtout, elle finirait par passer en dessous des données à la fin (vers 2007).
#Utiliser lm(data ~ t + I(t^2)) pour trouver a, b, c
# On modélise la MM12 (la courbe rouge) par une parabole
Modele_Quad <- lm(MM12 ~ t + I(t^2))

# Extraction des coefficients
coeffs <- coef(Modele_Quad)
c <- coeffs[1]  # Intercept
b <- coeffs[2]  # Coeff de t
a <- coeffs[3]  # Coeff de t^2

# Construction de la tendance(parabole)
ft <- a * t^2 + b * t + c
plot(t, y, type="l", col="blue", lwd=1,
     main="Ajustement de la Tendance",
     xlab="Temps (Mois)", ylab="Ventes")

#Ajout de la grille
grid()
#On ajoute la Moyenne Mobile (MM12) en ROUGE
lines(t, MM12, col="red", lwd=3) 
# On ajoute l'équation de la Tendance (Parabole) en VERT ---
lines(t, ft, col="green", lwd=3, lty=2) # lty=2 fait des pointillés
#On met à jour la légende pour les 3 courbes
legend("topleft", 
       legend=c("Série brute", "Moyenne Mobile (Lissage)", "Tendance (Parabole)"),
       col=c("blue", "red", "green"), 
       lty=c(1, 1, 2),       # Type de ligne : continu, continu, pointillés
       lwd=c(1, 3, 3))       # Épaisseur

# =========================================================================
# PARTIE 3 : ESTIMATION DE LA SAISONNALITÉ (MULTIPLICATIVE) 
# =========================================================================

# Pourquoi la division ? 
# On cherche le rapport entre la série brute et la tendance : y = ft * st => st = y / ft# Écart à la tendance
#Calcule la série de donnée sans tendance
ratio_detrend <- y / ft

# Calcul des coefficients saisonniers (moyenne par mois(Janvier à Décembre))
# On transforme en matrice pour grouper par mois (12 colonnes)
mat_sj <- matrix(ratio_detrend, ncol=12, byrow=TRUE)
sj <- colMeans(mat_sj, na.rm = TRUE)

# Pourquoi normaliser autour de 1 ?
# Dans un modèle additif, la somme des coefficients doit être 0.
# Dans un modèle MULTIPLICATIF, la MOYENNE des coefficients doit être 1.
# (Si la moyenne est 1.1, cela signifierait que la saisonnalité crée une hausse artificielle de 10% par an).
sj <- sj / mean(sj)
# On crée la série saisonnière complète sur toute la durée
st <- rep(sj, length.out=n)
cat("Coefficients saisonniers (autour de 1) :", sj, "\n")

# =========================================================================
# PARTIE 5  SÉRIE CVS (Corrigée des Variations Saisonnières)  
# =========================================================================

# Formule : CVS = Y_brut / Saisonnalité
CVS <- y / st

# Tracé de la série CVS (Correction des Variations Saisonnières)
plot(t, CVS, type="l", 
     main="Série CVS (Désaisonnalisée) et Tendance", 
     ylab="Ventes désaisonnalisées", 
     xlab="Temps (Mois)",
     col="darkgreen", lwd=1)

# Ajout d'une grille pour la lisibilité
grid()
# Ajout de la tendance T (la courbe rouge)
# On utilise 'lines' car c'est une parabole (courbe), pas une droite.
lines(t, ft, col="red", lwd=2) 
# Légende
legend("topleft", legend=c("Série CVS (sans saisonnalité)", "Tendance (Parabole)"),
       col=c("darkgreen", "red"), lty=1, lwd=c(1, 2))

 # =========================================================================
#PARTIE 5 MODÈLE DÉTERMINISTE ET QUALITÉ (MSE)
# =========================================================================

#Pourquoi ? Le modèle déterministe est la combinaison "parfaite" de notre droite et de nos coefficients c'est a dire tendance*saisonnalité.
#PRÉVISION DÉTERMINISTE ET ERREUR ---
# On reconstruit la série : y_det = Tendance * Saisonnalité
y_det <- ft * st # la partie déterministe du modèle

#Graphique de y_det
plot(t, y, type="l", col="blue", lwd=1,
     main="Ventes brutes et Série Ajustée(tendance*saisonnalité)",
     xlab="Temps (Mois)", ylab="Ventes")
# Ajout de la grille
grid()
#On ajoute la Moyenne Mobile sur ce graphique ---
lines(t, y_det, col="red", lwd=3) 
# On ajoute une légende pour distinguer les courbes
legend("topleft", legend=c("Série brute", "Série Ajustée"),
       col=c("blue", "red"), lty=1, lwd=c(1, 3))

# Calcul de l'erreur (MSE) : toujours la différence au carré entre réel et modèle
mse_det <- mean((y - y_det)^2)
cat("La MSE du modèle déterministe multiplicatif est :", mse_det, "\n")
#Une MSE de 64060.46 indique que le modèle capte correctement la tendance et la saisonnalité,
#mais qu’il subsiste des écarts dus à des chocs non expliqués.
#calcule de RMSE (Root Mean Square Error) pour ramener l'erreur à la même unité que tes données (les ventes de voitures
rmse <- sqrt(mse_det)
rmse
#En moyenne, le modèle se trompe d’environ 253 voitures par rapport aux vraies ventes.

# =========================================================================
# PARTIE 6 : ANALYSE DES RÉSIDUS ET MODÈLE ARMA
# =========================================================================
## modélise une série centrée autour de 0.                     
#y_det prédit le comportement normal et structurel du marché.
#L'ARMA prédit la petite correction à court terme basée sur les erreurs récentes.

#Pourquoi ? Même dans un modèle multiplicatif, l'erreur finale (le résidu) est souvent traitée de façon additive pour l'ARMA, ou alors on étudie le rapport. Ici, nous étudions l'écart restant.
# Les résidus représentent l'écart que le modèle (ft * st) n'a pas pu expliquer.
residus <- y / y_det

# Diagnostic graphique pour choisir les paramètres p et q
par(mfrow=c(1,2))
acf(residus, main="ACF des résidus (Multiplicatif)",lag.max=40)
pacf(residus, main="PACF des résidus (Multiplicatif)",lag.max=40)

# Valeurs de p et q à tester
P <- 0:10
Q <- 0:10

# Tableau des résultats
resultats <- data.frame(
  p = integer(),
  q = integer(),
  RMSE = numeric(), # Précision (Root Mean Square Error)
  AIC = numeric(), # Qualité du modèle (plus petit est mieux)
  Ljung_pvalue = numeric() # Validité statistique (Test de bruit blanc des résidus)
)

# BOUCLE DE CALCUL (GRID SEARCH)
# On teste toutes les combinaisons possibles de p et q
for (p in P) {
  for (q in Q) {
    # Etape A: On ignore le modèle (0,0) car c'est juste du bruit blanc sans prévision    
    if (p == 0 & q == 0) next  # on ignore ARMA(0,0)
    # ÉTAPE B : Tentative d'estimation du modèle
    # On utilise try() pour que la boucle continue même si un modèle échoue (ne converge pas)
    # silent = TRUE empêche R d'afficher des messages d'erreur rouges pendant le calcul 
    modele <- try(arima(residus, order = c(p, 0, q)), silent = TRUE)
    # ÉTAPE C : Si le modèle a fonctionné (pas d'erreur)
    if (!inherits(modele, "try-error")) {
      # 1. Extraction des résidus de ce modèle ARMA
      e <- residuals(modele)
      # 2. Calcul du RMSE (Erreur Moyenne) : mesure la précision pure
      rmse <- sqrt(mean(e^2))
      # 3. Extraction de l'AIC : mesure l'équilibre entre précision et simplicité
      aic  <- AIC(modele)
      # 4. Test de Ljung-Box : Vérifie si les erreurs restantes sont bien du hasard (Bruit Blanc)
      # Si p-value > 0.05, le modèle est statistiquement valide.
      lb <- Box.test(e, lag = 20, type = "Ljung-Box")$p.value
      
      resultats <- rbind(resultats,
                         data.frame(
                           p = p,
                           q = q,
                           RMSE = rmse,
                           AIC = aic,
                           Ljung_pvalue = lb
                         ))
    }
  }
}

# Affichage complet
resultats

# NE GARDER QUE LES MODÈLES VALIDES
# Condition : La p-value de Ljung-Box doit être > 0.05 (les résidus sont un bruit blanc)
modeles_valides <- subset(resultats, Ljung_pvalue > 0.05)

if(nrow(modeles_valides) > 0) {
  best <- modeles_valides[which.min(modeles_valides$AIC), ]
} else {
  # Fallback si aucun modèle n'est parfaitement blanc (rare mais possible)
  best <- resultats[which.min(resultats$AIC), ]
  warning("Aucun modèle ne valide strictement Ljung-Box > 0.05. On prend le meilleur AIC.")
}

#AIC → meilleur compromis biais / variance
#RMSE → meilleure précision brute
# CHOIX FINAL (le plus petit AIC)
best <- modeles_valides[which.min(modeles_valides$AIC), ]
best

# On récupère p et q directement depuis ta variable 'best'
p <- best$p
q <- best$q

cat("Modèle final utilisé : ARMA(", p, ", 0, ", q, ")\n")

# On suppose que l'erreur d'aujourd'hui dépend de celle d'hier (p=1) et d'un choc passé (q=1).
#p = 9 (Partie Auto-Régressive) : L'erreur d'aujourd'hui dépend des erreurs observées au cours des 9 derniers mois (pas juste hier, mais aussi avant-hier, le mois d'avant, etc., jusqu'à 9 mois en arrière).
#q = 9 (Partie Moyenne Mobile) : L'erreur d'aujourd'hui est influencée par la combinaison des "chocs" (bruits blancs) survenus au cours des 9 derniers mois.
# On ajoute optim.control = list(maxit = 1000) pour laisser plus de temps au calcul
model_arma  <- try(arima(residus, order = c(p, 0, q), optim.control = list(maxit = 1000)), silent = TRUE)
# Résidus expliqués par ARMA # Résidus du modèle ARMA (doivent être non autocorrélés)
res_arma <- residuals(model_arma)
# Diagnostic du modèle ARMA
#Résidus du modèle ARMA
par(mfrow=c(1,2))
acf(res_arma, main="ACF résidus ARMA")
pacf(res_arma, main="PACF résidus ARMA")

#utilisation du Test de Ljung-Box (obligatoire académiquement) pour valider acf et pacf
Box.test(res_arma, lag=20, type="Ljung-Box")

#Reconstruction de la série historique
# calcule les résidus ajustés, c’est-à-dire la différence entre les résidus observés (residus) et les résidus prédis par un modèle ARMA (res_arma). 
res_ajust <- residus - res_arma


# On multiplie la partie déterministe par la correction ARMA
y_total <- y_det * res_ajust
mse_total <- mean((y - y_total)^2)
cat("La MSE totale (avec ARMA) est :", mse_total, "\n")
#Après l’ajout du modèle ARMA :
#MSE totale = 72 565
#soit une réduction de l’erreur d’environ 40 %
#Cela montre que le modèle total décrit beaucoup mieux la série observée.
rmse2 <- sqrt(mse_total)
rmse2
#En moyenne, le modèle se trompe d’environ 145 voitures par rapport aux vraies ventes.

# Traçage 
par(mfrow=c(1,1))
plot(t, y, type="l", col="blue", lwd=1,
     main="Ventes brutes et Série Ajustée avec le modèle arma",
     xlab="Temps (Mois)", ylab="Ventes")
# Ajout de la grille
grid()
#On ajoute la série ajustée avec le modèle arma sur ce graphique ---
lines(t, y_total, col="red", lwd=3) 
# On ajoute une légende pour distinguer les courbes
legend("topleft", legend=c("Série brute", "Série Ajustée avec le modèle arma"),
       col=c("blue", "red"), lty=1, lwd=c(1, 3))


# =========================================================================
# PARTIE 7 PRÉVISION TOTALE : DÉTERMINISTE + ALÉATOIRE (ARMA)
# =========================================================================

# 1. Partie Déterministe (Tendance * Saison)
# On veut prédire les 12 prochains mois (une année complète)
h <- 12
t_futur <- (n + 1):(n + h)

tendance_future <- a * t_futur ^2 + b * t_futur  + c

# Pour la saisonnalité, on reprend les coefficients sj des mois correspondants
# Si la série s'arrête en Décembre, on reprend de Janvier à Décembre
saison_future <- sj 

y_det_futur <- tendance_future * saison_future

# 2. Partie Aléatoire (Prédiction des résidus via ARMA)
# Prévision ARMA (composante aléatoire)
pred_object <- predict(model_arma, n.ahead = h)
res_futur <- pred_object$pred

# 3. MODÈLE TOTAL FINAL (La somme des deux)
# Pourquoi y_total ? Parce que c'est la combinaison de toute notre analyse
y_total_futur <- y_det_futur*res_futur

# =========================================================================
# INTERVALLE DE CONFIANCE À 95 %
# =========================================================================

# Ecart-type des résidus du modèle total
sigma <- sd(y - y_total) # Calcule l’écart-type des résidus du modèle complet (y_total). C’est-à-dire, combien les valeurs observées (y) s’écartent en moyenne des valeurs prédites (y_total).

# Coefficient pour un IC à 95 %
alpha <- 1.96 # C’est le coefficient pour un intervalle de confiance à 95 % (issu de la loi normale).

# Bornes de l'intervalle de confiance
#Construisent les bornes inférieure et supérieure de l’intervalle de confiance pour les prévisions futures (y_total_futur).
# → En gros, ça dit : « on est à 95% sûr que la vraie valeur future se trouvera entre ic_inf et ic_sup
ic_inf <- y_total_futur - alpha * sigma
ic_sup <- y_total_futur + alpha * sigma


# On arrondit les valeurs pour un affichage propre
y_labels <- round(y_total_futur, 0)

# ================================
# GRAPHIQUE  
# ================================

par(mfrow=c(1,1))
par(mar=c(5,5,4,2))

plot(t, y,
     type="l",
     lwd=2,
     col="steelblue",
     xlim=c(1, n + h),
     ylim=c(min(c(y, ic_inf)) * 0.9,
            max(c(y, ic_sup)) * 1.1),
     main="Analyse et Prévision des Ventes de Voitures pour l'année à venir",
     xlab="Temps (Mois)",
     ylab="Volume des Ventes",
     frame.plot=FALSE,
     axes=FALSE)

# Axes + grille 
axis(1, at=seq(0, n + h, by=12)) 
axis(2)
grid(col="lightgray", lty="dotted")

# IC 95 % (discrets)
polygon(
  c(t_futur, rev(t_futur)),
  c(ic_inf, rev(ic_sup)),
  col = rgb(0.7, 0.7, 0.7, 0.35),
  border = NA
)

#On ajoute la série ajustée avec le modèle arma sur ce graphique ---
lines(t, y_total, col="red", lwd=3) 


# Prévision
lines(t_futur, y_total_futur,
      col="black",
      lwd=2,
      type="o",
      pch=19)

# Séparation passé / futur
abline(v=n, col="black", lty=2, lwd=1.5)
text(n, max(y)*1.05, "Début prévision", pos=2, cex=0.8)

# Légende 
legend("topleft",
       legend=c("Ventes observées",
                "Série Ajustée avec le modèle arma",
                "Prévisions",
                "IC à 95 %"),
       col=c("steelblue", "firebrick3", "black", "gray"),
       lwd=c(2,2,10),
       pch=c(NA,19,15),
       pt.cex=1,
       bty="n",
       cex=0.9)


# ===================== RESUME MODELES DE PREVISION =====================
#
# 1) Modele sans ARMA (Tendance + Saisonnalite)
# - Explique le comportement "normal" de la serie
# - Suppose que le futur ressemble au passe en moyenne
# - Ne tient PAS compte des erreurs recentes
# - Simple a comprendre et a interpreter
# - Utile pour: vision generale, long terme, explication
#
# 2) Modele avec ARMA (Correction)
# - Ajoute une correction basee sur les erreurs recentes
# - Suppose que ce qui vient d'arriver influence le futur proche
# - Introduit une "memoire courte" dans le modele
# - Plus precis a court terme
# - Plus complexe a expliquer
#
# DIFFERENCE CLE :
# -> ARMA sert a corriger la prevision theorique
#    en utilisant l'information recente non expliquee
#
# REGLE PRATIQUE :
# - Serie stable / but pedagogique -> sans ARMA
# - Variations recentes importantes / precision court terme -> avec ARMA

# ======================================================================
# ---------------------------------------------------------------------
# Tu regardes les residus
#
# - S'ils sont aleatoires -> pas besoin d'ARMA
# - S'ils sont correles dans le temps -> ARMA est justifie
#
# C'est a ce moment-la que ARMA intervient.
#
# ---------------------------------------------------------------------
# Ce que fait ARMA sur les residus
#
# - ARMA modelise la dependance entre annees consecutives
#
#   Exemple :
#   - une anomalie en 2022
#   - peut encore influencer 2023
#   - mais pas directement 2030
#
# L'effet s'attenue avec le temps (memoire courte).
#
# ---------------------------------------------------------------------
# Prediction de l'annee a venir (N+1)
#
# - La tendance donne la direction generale
# - La saisonnalite donne le cycle
# - ARMA ajuste legerement la prevision
#   en tenant compte des dernieres annees
#
# ARMA n'est PAS un correcteur a long terme.
# C'est un ajustement local autour de la tendance.
#
# ---------------------------------------------------------------------
# Formulation academique (pour le projet)
#
# "Le modele ARMA est applique aux residus afin de capturer
# la dependance temporelle de court terme non expliquee
# par la tendance et la saisonnalite, ameliorant ainsi
# la precision de la prevision a un horizon proche
# (annee suivante)."
#
# ---------------------------------------------------------------------
# Points importants a comprendre
#
# - ARMA modelise la structure des residus
# - Meme si les donnees sont anciennes (plusieurs annees)
#
# Exemple :
# - Donnees de 1990 a 2020 : ARMA peut etre utilise
#
# ---------------------------------------------------------------------
# Ce que ARMA ne fait PAS
#
# - ARMA n'utilise PAS toutes les erreurs anciennes
#   pour corriger directement le futur
#
# - Il apprend une STRUCTURE a partir de tout l'historique
# - Mais l'effet reel sur la prevision depend surtout
#   des residus RECENTS
#
# ---------------------------------------------------------------------
# Image mentale
#
# - Les donnees anciennes servent a apprendre le comportement
# - Les donnees recentes servent a ajuster la prevision
#
# - Anciennes annees != correction directe
# - Anciennes annees = apprentissage du modele
#
# ---------------------------------------------------------------------
# Resume en une phrase
#
# ARMA modelise la dependance temporelle des residus
# estimee sur l'ensemble des donnees historiques,
# mais son impact sur la prevision concerne
# principalement les periodes recentes.
# ---------------------------------------------------------------------

# L’analyse graphique de la série et de sa moyenne mobile met en évidence
# une tendance croissante non linéaire, caractérisée par une légère convexité,
# indiquant une accélération progressive des ventes au cours du temps.
# Un modèle linéaire, qui suppose une croissance constante, ne permettrait
# pas de rendre compte correctement de cette évolution.
# L’utilisation d’un ajustement polynomial de degré 2 est donc justifiée,
# car il offre un compromis pertinent entre flexibilité et parcimonie :
# il capte l’accélération de la tendance sans introduire une complexité
# excessive susceptible de conduire à un sur-ajustement.
