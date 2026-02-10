# Projet : Prédiction des achats avec ARIMA

Bienvenue sur mon projet de **prédiction des achats** basé sur le modèle **ARIMA**.  
Ce projet fait partie de mon parcours pour devenir **Data Scientist Junior**, et montre ma capacité à travailler sur des séries temporelles et à interpréter les résultats de manière concrète.

---

## Contexte

Je me suis intéressé à l'analyse des comportements d'achat dans le domaine du marketing au Sénégal.  
L'objectif était de **prédire les achats futurs** à partir de données historiques afin de faciliter la prise de décision stratégique.

Les données comprennent :  

- `date` : date de la mesure  
- `visits` : nombre de visites  
- `clicks` : nombre de clics  
- `conversions` : nombre de conversions  
- `purchases` : montant des achats  
- `mobile_money_usage` : utilisation du mobile money  
- `region` : région du Sénégal  

---

## Méthodologie

Pour ce projet, j'ai suivi les étapes suivantes :  

1. **Exploration des données** :  
   - Vérification des valeurs manquantes et doublons  
   - Analyse statistique de base pour comprendre la distribution des variables  

2. **Préparation de la série temporelle** :  
   - Extraction de la colonne `purchases` avec `date` comme index  
   - Visualisation de l’évolution des achats dans le temps  

3. **Stationnarité et test ADF** :  
   - Test de stationnarité pour vérifier si une différenciation était nécessaire  
   - Transformation si la série n'était pas stationnaire  

4. **Modélisation avec ARIMA** :  
   - Recherche automatique des meilleurs paramètres `(p,d,q)` avec `auto_arima`  
   - Entrainement du modèle ARIMA  
   - Prévision des 30 prochains jours  

5. **Analyse des résultats** :  
   - Visualisation des prévisions comparées aux données historiques  
   - Corrélation entre les variables numériques pour mieux comprendre les relations  

---

## Résultats et interprétation

- Le modèle ARIMA permet de prévoir les achats futurs avec une tendance cohérente par rapport aux données historiques.  
- L’analyse de corrélation montre que `visits`, `clicks` et `purchases` sont fortement liés, ce qui confirme que l’engagement des utilisateurs influence directement les achats.  
- Les visualisations permettent de détecter facilement les tendances et les variations saisonnières éventuelles.  

---

## Technologies et bibliothèques utilisées

- Python  
- pandas, numpy  
- matplotlib, seaborn  
- statsmodels  
- pmdarima  

---

## Conclusion

Ce projet m’a permis de :  

- Appliquer des concepts de **séries temporelles** et de **prévision ARIMA**  
- Comprendre l’importance de la **stationnarité** dans les séries temporelles  
- Présenter les résultats de manière claire et interprétable  

Je suis prêt à appliquer ces compétences sur des **problématiques réelles de Data Science** pour des décisions basées sur les données.  

---

**Je reste ouvert aux commentaires et suggestions pour améliorer ce projet !**

