# -*- coding: utf-8 -*-
"""
Machine Learning
"""

# ==============================
# 1. Import required packages
# ==============================
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns

from sklearn.model_selection import (
    StratifiedKFold, cross_val_score, cross_val_predict, train_test_split
)
from sklearn.preprocessing import StandardScaler
from sklearn.metrics import (
    accuracy_score, precision_score, recall_score, f1_score, roc_auc_score,
    confusion_matrix, classification_report
)

from sklearn.neighbors import KNeighborsClassifier
from sklearn.naive_bayes import GaussianNB
from sklearn import tree
from sklearn.linear_model import LogisticRegression as LR
from sklearn.svm import SVC
from sklearn.ensemble import (
    RandomForestClassifier, GradientBoostingClassifier, AdaBoostClassifier
)
from sklearn.neural_network import MLPClassifier
from imblearn.over_sampling import SMOTE
import xgboost as xgb
import warnings
warnings.filterwarnings("ignore")

# ==============================
# 2. Load and preprocess data
# ==============================
file_path = 'XXXX/XXX.xlsx'
dataframe = pd.read_excel(file_path)

# Clean invalid symbols
dataframe.replace({' ': np.nan, '.': np.nan}, inplace=True)
dataframe.fillna(0, inplace=True)

# Ensure all features are numeric
for col in dataframe.columns:
    dataframe[col] = pd.to_numeric(dataframe[col], errors='coerce').fillna(0)

# ==============================
# 3. Feature engineering and labels
# ==============================
badl_cols = [f'BADL {i}' for i in range(1, f'm')]       # m = last_num
iadl_cols = [f'IADL {i}' for i in range(1, f'n')]      # n = last_num

dataframe['ADL'] = dataframe[badl_cols + iadl_cols].mean(axis=1)

# Include social and psychological variables
features = dataframe[
    ['Sex', 'Age', 'Education', 'Employment', 'Marital', 'Children',
     'Smoke', 'Drink', 'Life satisfaction', 'ADL']
]

labels = dataframe[['xxx']]  # Can be replaced with future depression labels

# ==============================
# 4. Train–test split, SMOTE balancing, and standardization
# ==============================
Xtrain, Xtest, Ytrain, Ytest = train_test_split(
    features, labels, test_size=0.2, random_state=42, stratify=labels
)

smote = SMOTE(sampling_strategy='auto', random_state=42)
X_resampled, Y_resampled = smote.fit_resample(Xtrain, Ytrain)

scaler = StandardScaler()
X_resampled = scaler.fit_transform(X_resampled)
Xtest = scaler.transform(Xtest)

# ==============================
# 5. Define optimized model set
# ==============================
models = {
    'KNN': KNeighborsClassifier(n_neighbors=7),
    'GaussianNB': GaussianNB(),
    'DecisionTree': tree.DecisionTreeClassifier(max_depth=6, random_state=42),
    'LogisticRegression': LR(max_iter=1000, class_weight='balanced', random_state=42),
    'SVM': SVC(kernel='rbf', C=2, gamma='scale', probability=True, random_state=42),
    'RandomForest': RandomForestClassifier(
        n_estimators=300, max_depth=10, min_samples_split=5,
        min_samples_leaf=2, class_weight='balanced', random_state=42
    ),
    'GradientBoosting': GradientBoostingClassifier(
        n_estimators=300, learning_rate=0.05, max_depth=3, random_state=42
    ),
    'AdaBoost': AdaBoostClassifier(
        n_estimators=200, learning_rate=0.1, algorithm='SAMME', random_state=42
    ),
    'XGBoost': xgb.XGBClassifier(
        n_estimators=500, learning_rate=0.05, max_depth=5,
        subsample=0.8, colsample_bytree=0.8,
        use_label_encoder=False, eval_metric='auc', random_state=42
    ),
    'MLP': MLPClassifier(
        hidden_layer_sizes=(64, 32), activation='relu', solver='adam',
        alpha=0.001, learning_rate_init=0.001, max_iter=1000, random_state=42
    )
}

# ==============================
# 6. Model training and cross-validation
# ==============================
cv = StratifiedKFold(n_splits=10, shuffle=True, random_state=42)
results = []

for name, model in models.items():
    print(f"\n===== {name} =====")
    acc = cross_val_score(model, X_resampled, Y_resampled, cv=cv, scoring='accuracy').mean()
    f1 = cross_val_score(model, X_resampled, Y_resampled, cv=cv, scoring='f1').mean()
    auc = cross_val_score(model, X_resampled, Y_resampled, cv=cv, scoring='roc_auc').mean()
    results.append([name, acc, f1, auc])
    print(f"Accuracy: {acc:.3f} | F1: {f1:.3f} | AUC: {auc:.3f}")

    y_pred = cross_val_predict(model, X_resampled, Y_resampled, cv=cv)
    cm = confusion_matrix(Y_resampled, y_pred)
    sns.heatmap(cm, annot=True, fmt='d', cmap='Blues')
    plt.title(f'{name} Confusion Matrix')
    plt.xlabel('Predicted')
    plt.ylabel('Observed')
    plt.show()

# ==============================
# 7. Results summary and visualization
# ==============================
df_results = pd.DataFrame(results, columns=['Model', 'Accuracy', 'F1', 'AUC'])
print("\nModel performance comparison:")
print(df_results.sort_values('AUC', ascending=False))

colors = ['#438870', '#DB432C', '#838AAF']
plt.figure(figsize=(18, 10))

ax = df_results.set_index('Model').sort_values('AUC').plot(
    kind='barh', width=0.9, color=colors, edgecolor='black'
)

plt.title('Model Performance Comparison', fontsize=16, pad=15, fontweight='bold')
plt.xlabel('Score', fontsize=13)
plt.ylabel('')
plt.xlim(0, 1)
plt.yticks(fontsize=8)

plt.legend(
    loc='center left', bbox_to_anchor=(1.02, 0.5),
    fontsize=12, frameon=False
)

for container in ax.containers:
    ax.bar_label(container, fmt='%.3f', label_type='edge', fontsize=5, padding=3)

plt.tight_layout(rect=[0, 0, 0.88, 1])

output_path = "XXXX/XXX.pdf"
plt.savefig(output_path, format='pdf', bbox_inches='tight', dpi=600)
plt.show()

print(f"✅ Figure successfully saved as PDF: {output_path}")

# ==============================
# 8. Print feature names
# ==============================
print("\nFeature columns:")
print(features.columns.tolist())


# ==============================
# 9. SHAP interpretation (XGBoost)
# ==============================
import shap

models = {
    'XGBoost': xgb.XGBClassifier(use_label_encoder=False, eval_metric='mlogloss')
}

for model_name, model in models.items():
    accuracy_scores = cross_val_score(model, X_resampled, Y_resampled, cv=10, scoring='accuracy')
    precision_scores = cross_val_score(model, X_resampled, Y_resampled, cv=10, scoring='precision')
    recall_scores = cross_val_score(model, X_resampled, Y_resampled, cv=10, scoring='recall')
    roc_auc_scores = cross_val_score(model, X_resampled, Y_resampled, cv=10, scoring='roc_auc')

    print(f'----- {model_name} -----')
    print("Accuracy:", accuracy_scores.mean())
    print("Precision:", precision_scores.mean())
    print("Recall:", recall_scores.mean())
    print("ROC AUC:", roc_auc_scores.mean())

    y_pred = cross_val_predict(model, X_resampled, Y_resampled, cv=10)
    conf_matrix = confusion_matrix(Y_resampled, y_pred)
    print(f"{model_name} confusion matrix:\n", conf_matrix)

    model.fit(X_resampled, Y_resampled)

    explainer = shap.Explainer(model, X_resampled)
    shap_values = explainer(X_resampled)

# === SHAP summary plot ===
plt.figure()
shap.summary_plot(
    shap_values, X_resampled,
    feature_names=features.columns, show=False
)
plt.tight_layout()
plt.savefig("XXXX/SHAP_summary.pdf", format='pdf', bbox_inches='tight', dpi=600)
plt.close()
print("SHAP summary plot saved: XXXX/SHAP_summary.pdf")

# === SHAP feature importance bar plot ===
plt.figure()
shap.summary_plot(
    shap_values, X_resampled,
    feature_names=features.columns,
    plot_type='bar', show=False
)
plt.tight_layout()
plt.savefig("XXXX/SHAP_importance.pdf", format='pdf', bbox_inches='tight', dpi=600)
plt.close()
print("SHAP feature importance plot saved: XXXX/SHAP_importance.pdf")
