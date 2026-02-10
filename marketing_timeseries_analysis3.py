# ============================================
# Analyse de séries temporelles - Marketing Sénégal
# ============================================

# --------------------
# Import des librairies
# --------------------
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns
import datetime

sns.set(style="whitegrid")

# --------------------
# Chargement des données
# --------------------
df = pd.read_csv("marketing_senegal_timeseries.csv")

# --------------------
# Préparation des données
# --------------------
df['date'] = pd.to_datetime(df['date'])
df = df.set_index('date')

# --------------------
# Vérifications rapides
# --------------------
df.info()
df.isnull().sum()
df.describe()

# --------------------
# Corrélations
# --------------------
corr_matrix = df.select_dtypes('number').corr()

# --------------------
# Feature engineering temporel
# --------------------
df['Year'] = df.index.year
df['Month'] = df.index.month
df['Day_name'] = df.index.day_name()
df['is_weekend'] = df['Day_name'].isin(['Saturday', 'Sunday'])

# ====================
# VISUALISATIONS
# ====================

# 1. Évolution des achats dans le temps
plt.figure(figsize=(12,6))
plt.plot(df.index, df['purchases'], linewidth=2)
plt.title("Évolution des achats dans le temps")
plt.xlabel("Date")
plt.ylabel("Achats")
plt.show()

# --------------------
# 2. Achats par jour de la semaine
# --------------------
purchases_by_day = (
    df.groupby('Day_name')['purchases']
    .sum()
    .reset_index()
)

order_days = ['Monday','Tuesday','Wednesday','Thursday','Friday','Saturday','Sunday']

plt.figure(figsize=(10,5))
sns.barplot(
    data=purchases_by_day,
    x='Day_name',
    y='purchases',
    order=order_days
)
plt.title("Achats par jour de la semaine")
plt.xlabel("Jour")
plt.ylabel("Achats")
plt.show()

# --------------------
# 3. Achats par mois
# --------------------
purchases_by_month = (
    df.groupby('Month')['purchases']
    .sum()
    .reset_index()
)

plt.figure(figsize=(10,5))
sns.barplot(
    data=purchases_by_month,
    x='Month',
    y='purchases'
)
plt.title("Achats par mois")
plt.xlabel("Mois")
plt.ylabel("Achats")
plt.show()

# --------------------
# 4. Analyse détaillée sur l'année 2021
# --------------------
data_2021 = df.loc['2021'].copy()
data_2021['date'] = data_2021.index

fig, axes = plt.subplots(nrows=3, ncols=1, figsize=(16,10))

sns.scatterplot(data=data_2021, x='date', y='purchases', ax=axes[0])
axes[0].set_title("Achats en 2021")

sns.scatterplot(data=data_2021, x='date', y='visits', ax=axes[1])
axes[1].set_title("Visites en 2021")

sns.scatterplot(data=data_2021, x='date', y='conversions', ax=axes[2])
axes[2].set_title("Conversions en 2021")

for ax in axes:
    ax.set_xlim(data_2021.index.min(), data_2021.index.max())

plt.tight_layout()
plt.show()

# --------------------
# 5. Comparaison achats / visites / conversions (2021)
# --------------------
plt.figure(figsize=(14,6))
sns.lineplot(data=data_2021, x='date', y='purchases', label='Achats')
sns.lineplot(data=data_2021, x='date', y='visits', label='Visites')
sns.lineplot(data=data_2021, x='date', y='conversions', label='Conversions')

plt.title("Évolution des indicateurs marketing - 2021")
plt.xlabel("Date")
plt.ylabel("Valeur")
plt.legend()
plt.show()

# --------------------
# 6. Distribution des achats par mois
# --------------------
plt.figure(figsize=(10,5))
sns.boxplot(data=df, x='Month', y='purchases')
plt.title("Distribution des achats par mois")
plt.xlabel("Mois")
plt.ylabel("Achats")
plt.show()

# --------------------
# Résumé statistique final
# --------------------
summary_stats = {
    "total_visits": df['visits'].sum(),
    "total_clicks": df['clicks'].sum(),
    "total_conversions": df['conversions'].sum(),
    "total_purchases": df['purchases'].sum()
}

# Fin du script
