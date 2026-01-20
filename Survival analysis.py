# -*- coding: utf-8 -*-
"""
Kaplan–Meier Survival Curve
"""

import pandas as pd
import numpy as np
from lifelines import KaplanMeierFitter, CoxPHFitter
import matplotlib.pyplot as plt
from matplotlib import rcParams
from lifelines.statistics import logrank_test

# === 1. Global font settings ===
rcParams['font.family'] = 'Calibri'
rcParams['pdf.fonttype'] = 42
rcParams['ps.fonttype'] = 42

# === 2. Load data ===
data = pd.read_excel("XXXX/XXXX")

# === 3. Define survival time and event indicator ===
baseline_year = 2011          # Baseline assessment year
last_followup_year = 2020     # End of follow-up period
data['event'] = data['Time'].notna().astype(int)   # 1 = incident depression
data['survival_time'] = data['Time'].fillna(last_followup_year) - baseline_year

a = 'BADL'

# === 4. Kaplan–Meier survival curves ===
kmf = KaplanMeierFitter()
plt.figure(figsize=(8, 6))

colors = {1: '#e1716e', 0: '#54beaa'}
labels = {1: 'Functional limitation', 0: 'No functional limitation'}

for adl_group in [1, 0]:
    mask = data[f'{a}'] == adl_group
    kmf.fit(
        durations=data.loc[mask, 'survival_time'],
        event_observed=data.loc[mask, 'event'],
        label=labels[adl_group]
    )
    kmf.plot_survival_function(ci_show=False, color=colors[adl_group], lw=2)

# === 5. Axis labels and plot appearance ===
plt.xlabel("Time (Years)", fontsize=12)
plt.ylabel("Survival probability", fontsize=12)
plt.yticks([0.00, 0.25, 0.50, 0.75, 1.00])
plt.xticks(fontsize=11)
plt.yticks(fontsize=11)
plt.grid(False)

# Keep x and y axes; hide only the top and right spines
for spine in ['top', 'right']:
    plt.gca().spines[spine].set_visible(False)

# === 6. Legend settings ===
plt.legend(
    loc='upper center',
    ncol=2,
    frameon=False,
    bbox_to_anchor=(0.5, 1.08),
    fontsize=11
)

# === 7. Cox proportional hazards model ===
cph = CoxPHFitter()
covariates = [
    'ADL',                                   # Model 1
    'Age', 'Sex', 'Education',                # Model 2
    'Marital', 'children', 'Employment', 'Life satisfaction',  # Model 3
    'Smoke', 'Drink'                          # Model 4
]

cph.fit(
    data[['survival_time', 'event'] + covariates],
    duration_col='survival_time',
    event_col='event'
)

# Output full Cox regression results
print("=== Cox regression summary ===")
print(cph.summary)

# === 8. Extract HR, 95% CI, and p-value for ADL ===
hr = cph.hazard_ratios_[f'{a}']
ci_lower = np.exp(cph.confidence_intervals_.loc[f'{a}', '95% lower-bound'])
ci_upper = np.exp(cph.confidence_intervals_.loc[f'{a}', '95% upper-bound'])
p_value = cph.summary.loc[f'{a}', 'p']

print("\n=== ADL hazard ratio statistics ===")
print(f"HR (95% CI): {hr:.2f} ({ci_lower:.2f} – {ci_upper:.2f})")
print(f"p-value: {p_value:.4f}")

# === 9. Log-rank test ===
group1 = data.loc[data[f'{a}'] == 1]
group0 = data.loc[data[f'{a}'] == 0]

results = logrank_test(
    group1['survival_time'],
    group0['survival_time'],
    event_observed_A=group1['event'],
    event_observed_B=group0['event']
)

p_value = results.p_value
print(f"Log-rank test p = {p_value:.4f}")

# === 10. Add HR and CI annotation to the plot (bottom-left, left-aligned) ===
plt.text(
    x=0.5,
    y=0.05,
    s=f'HR (95% CI): {hr:.2f} ({ci_lower:.2f} – {ci_upper:.2f})\nLog-rank p < 0.001',
    fontsize=11,
    ha='left',
    va='bottom',
    bbox=dict(facecolor='white', alpha=0.8, edgecolor='none')
)

# === 11. Save figure as PDF ===
output_path = "XXXX/XXXX"
plt.tight_layout()
plt.savefig(output_path, format='pdf', bbox_inches='tight', dpi=600)
plt.show()

print(f"✅ Figure successfully saved as PDF: {output_path}")
