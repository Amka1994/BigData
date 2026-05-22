import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
import statsmodels.formula.api as smf
from statsmodels.stats.outliers_influence import variance_inflation_factor
from sklearn.model_selection import train_test_split




credits = pd.read_csv('Credit.csv')
cards = pd.read_csv('credit_card_prediction.csv')


# Linear Regression Analysis for 'Credit.csv'
credits.head()
credits.info()
credits.describe()


credits['Student'].value_counts()
print("Оюутны тоо:", (credits['Student'] == 1).sum())


# Өгөгдлийг 50%-50% харьцаагаар хуваах
train_df, val_df = train_test_split(credits, test_size=0.5, random_state=42)

print("Сургалтын өгөгдлийн хэмжээ:", train_df.shape)
print("Баталгаажуулалтын өгөгдлийн хэмжээ:", val_df.shape)


# Тоон хувьсагчдыг сонгох
num_cols = train_df.select_dtypes(include=np.number).columns.tolist()

# Корреляцийн матриц
corr_matrix = train_df[num_cols].corr()
print("\nКорреляцийн матриц:")
print(corr_matrix)

# Хамгийн өндөр корреляцитай хосыг олох (диагональ болон давхардлыг хасах)
corr_pairs = (corr_matrix
              .where(np.triu(np.ones(corr_matrix.shape), k=1).astype(bool))
              .stack()
              .sort_values(key=abs, ascending=False))

print("\nХамгийн өндөр корреляцитай хос:")
print(corr_pairs.head(5))

# Heatmap
plt.figure(figsize=(10, 8))
sns.heatmap(corr_matrix, annot=True, fmt=".2f", cmap="coolwarm", center=0)
plt.title("Сургалтын өгөгдлийн корреляцийн матриц")
plt.tight_layout()
plt.show()


# Олон хүчин зүйлт шугаман регрессийн загвар
# Balance-ээс бусад бүх хувьсагчийг тайлбарлагч болгох
predictors = [col for col in train_df.columns if col != 'Balance']
formula = 'Balance ~ ' + ' + '.join(predictors)

model = smf.ols(formula=formula, data=train_df).fit()
print(model.summary())


# VIF тооцох — multicollinearity шалгах
X = train_df[predictors].select_dtypes(include=np.number).dropna()

vif_df = pd.DataFrame({
    'Хувьсагч': X.columns,
    'VIF': [variance_inflation_factor(X.values, i) for i in range(X.shape[1])]
}).sort_values('VIF', ascending=False).reset_index(drop=True)

print("\nVIF утгууд:")
print(vif_df)

# Limit хувьсагчийн VIF онцгой тайлбар
limit_vif = vif_df.loc[vif_df['Хувьсагч'] == 'Limit', 'VIF'].values
if len(limit_vif) > 0:
    print(f"\nLimit хувьсагчийн VIF: {limit_vif[0]:.2f}")
    if limit_vif[0] > 10:
        print("=> VIF > 10: Limit нь бусад хувьсагчтай хүчтэй шугаман хамааралтай (multicollinearity)")
    elif limit_vif[0] > 5:
        print("=> VIF > 5: Дунд зэргийн multicollinearity байна")
    else:
        print("=> VIF <= 5: Multicollinearity байхгүй")


# Limit хасаад шинэ загвар байгуулах
formula2 = 'Balance ~ Income + Rating + Age + Education + Student + Gender + Married'

model2 = smf.ols(formula=formula2, data=train_df).fit()
print(model2.summary())


# Загварын оношлогооны график
fitted = model2.fittedvalues
residuals = model2.resid

fig, axes = plt.subplots(1, 2, figsize=(14, 5))

# Residual plot — үлдэгдэл санамсаргүй тархсан эсэх
axes[0].scatter(fitted, residuals, alpha=0.5, color='steelblue')
axes[0].axhline(y=0, color='red', linestyle='--')
axes[0].set_xlabel("Таамагласан утга (Fitted values)")
axes[0].set_ylabel("Үлдэгдэл (Residuals)")
axes[0].set_title("Residual Plot")

# Q-Q plot — үлдэгдэл хэвийн тархалттай эсэх
from scipy import stats
(osm, osr), (slope, intercept, r) = stats.probplot(residuals, dist="norm")
axes[1].plot(osm, osr, 'o', alpha=0.5, color='steelblue')
axes[1].plot(osm, slope * np.array(osm) + intercept, 'r--')
axes[1].set_xlabel("Онолын квантиль")
axes[1].set_ylabel("Дээжийн квантиль")
axes[1].set_title("Normal Q-Q Plot")

plt.tight_layout()
plt.show()

print(f"\nÜлдэгдлийн дундаж: {residuals.mean():.4f}")
print(f"Үлдэгдлийн стандарт хазайлт: {residuals.std():.4f}")


# Коэффициент болон p-value шинжлэх
coef_df = pd.DataFrame({
    'Коэффициент': model2.params,
    'p-value':     model2.pvalues
}).drop('Intercept').round(4)

coef_df['Ач холбогдолтой'] = coef_df['p-value'] < 0.05

print("\nХувьсагч бүрийн коэффициент ба p-value:")
print(coef_df.to_string())

sig = coef_df[coef_df['Ач холбогдолтой']].index.tolist()
not_sig = coef_df[~coef_df['Ач холбогдолтой']].index.tolist()

print(f"\nАч холбогдолтой хувьсагчид (p < 0.05): {sig}")
print(f"Ач холбогдолгүй хувьсагчид (p >= 0.05): {not_sig}")


# Зөвхөн ач холбогдолтой хувьсагчдаар шинэ загвар
formula3 = 'Balance ~ ' + ' + '.join(sig)
model3 = smf.ols(formula=formula3, data=train_df).fit()
print(model3.summary())

# Adjusted R² харьцуулалт
print(f"\nАdjusted R² харьцуулалт:")
print(f"  Загвар 2 (7 хувьсагч): {model2.rsquared_adj:.4f}")
print(f"  Загвар 3 (ач холбогдолтой): {model3.rsquared_adj:.4f}")

# Стандартчилсан коэффициент (Beta)
num_sig = [v for v in sig if v in train_df.select_dtypes(include=np.number).columns]
X_std = train_df[num_sig].apply(lambda col: (col - col.mean()) / col.std())
y_std = (train_df['Balance'] - train_df['Balance'].mean()) / train_df['Balance'].std()

formula_std = 'y_std ~ ' + ' + '.join(num_sig)
std_data = X_std.copy()
std_data['y_std'] = y_std.values
model_std = smf.ols(formula=formula_std, data=std_data).fit()

beta_df = pd.DataFrame({
    'Коэффициент': model3.params.drop('Intercept').round(4),
    'Стандартчилсан Beta': model_std.params.drop('Intercept').round(4),
    'p-value': model3.pvalues.drop('Intercept').round(4)
})
print("\nСтандартчилсан коэффициент (Beta):")
print(beta_df.to_string())


# Баталгаажуулалтын өгөгдөл дээр ижил загвар байгуулах
model_val = smf.ols(formula=formula3, data=val_df).fit()
print(model_val.summary())

# Коэффициентүүдийг харьцуулах
compare_df = pd.DataFrame({
    'Сургалт (train)':        model3.params.round(4),
    'Баталгаажуулалт (val)':  model_val.params.round(4),
    'Зөрүү':                  (model3.params - model_val.params).round(4)
})
print("\nКоэффициентийн харьцуулалт:")
print(compare_df.to_string())

# Rating коэффициентийг онцгойлон харьцуулах
if 'Rating' in model3.params:
    train_rating = model3.params['Rating']
    val_rating   = model_val.params['Rating']
    diff         = abs(train_rating - val_rating)
    print(f"\nRating коэффициент:")
    print(f"  Сургалт:          {train_rating:.4f}")
    print(f"  Баталгаажуулалт:  {val_rating:.4f}")
    print(f"  Зөрүү:            {diff:.4f}")
    if diff < 0.5:
        print("  => Коэффициент тогтвортой — загвар хэт тохируулаагүй (overfitting байхгүй)")
    else:
        print("  => Коэффициент их зөрүүтэй — overfitting байж болзошгүй")

# Adjusted R² харьцуулалт
print(f"\nAdjusted R² харьцуулалт:")
print(f"  Сургалт:          {model3.rsquared_adj:.4f}")
print(f"  Баталгаажуулалт:  {model_val.rsquared_adj:.4f}")


# Шинэ карт эзэмшигчдийн Balance таамаглал
new_customers = cards.head(3)

pred = model3.get_prediction(new_customers)
pred_df = pred.summary_frame(alpha=0.05)[['mean', 'obs_ci_lower', 'obs_ci_upper']]
pred_df.columns = ['Таамагласан Balance', '95% PI доод', '95% PI дээд']
pred_df.index = [f"Хэрэглэгч {i+1}" for i in range(len(pred_df))]

print("\nШинэ карт эзэмшигчдийн таамаглал (95% Prediction Interval):")
print(pred_df.round(2).to_string())












