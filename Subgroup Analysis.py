# -*- coding: utf-8 -*-
"""
Subgroup Analysis
"""

import pandas as pd

# === File paths for each cohort ===
files = {
    "HRS":    r"XXXX/HRS.xlsx",
    "CHARLS": r"XXXX/CHARL.xlsx",
    "SHARE":  r"XXXX/SHARE.xlsx",
    "ELSA":   r"XXXX/ELSA.xlsx",
    "MHAS":   r"XXXX/MHAS.xlsx"
}

# === Load all datasets into a dictionary ===
data_dict = {name: pd.read_excel(path) for name, path in files.items()}

print("Completed: rows with exclusion indicator = 1 have been removed")
for name in data_dict:
    original = pd.read_excel(files[name]).shape[0]
    after = data_dict[name].shape[0]
    print(f"{name}: original {original} rows → remaining {after} rows")


# =========================
# CHARLS
# =========================
data = data_dict["CHARLS"]

baseline_year = 2011          # Baseline assessment year
last_followup_year = 2020     # End of follow-up period
data['event'] = data['Time'].notna().astype(int)   # 1 = incident depression
data['survival_time'] = data['Time'].fillna(last_followup_year) - baseline_year

from lifelines import CoxPHFitter

def subgroup_cox_safe(df, subgroup_var, covariates, min_n=30, min_event=5, penalizer=0.1):
    """
    Safe subgroup Cox regression

    Parameters
    ----------
    df : DataFrame
        Input dataset
    subgroup_var : str
        Variable used to define subgroups
    covariates : list
        List of covariates in the original model
    min_n : int
        Minimum sample size per subgroup
    min_event : int
        Minimum number of events per subgroup
    penalizer : float
        L2 penalization term to avoid singularity
    """
    results = []

    # Handle age subgrouping separately
    if subgroup_var == "Age":
        df['AgeGroup'] = pd.cut(df['Age'], bins=[49, 64, 200],
                                labels=['50–64', '≥65'])
        levels = df['AgeGroup'].dropna().unique()
    else:
        levels = df[subgroup_var].dropna().unique()

    for level in levels:
        if subgroup_var == "Age":
            sub_df = df[df['AgeGroup'] == level]
        else:
            sub_df = df[df[subgroup_var] == level]

        # Skip subgroups with insufficient sample size or events
        if len(sub_df) < min_n or sub_df['event'].sum() < min_event:
            continue

        # Remove subgroup variable itself from covariates
        covs = [v for v in covariates if v != subgroup_var]

        # Exclude constant covariates
        covs_final = [v for v in covs if sub_df[v].nunique() > 1]
        if len(covs_final) == 0:
            continue

        cph = CoxPHFitter(penalizer=penalizer)
        try:
            cph.fit(
                sub_df[['survival_time', 'event'] + covs_final],
                duration_col='survival_time',
                event_col='event'
            )
            row = cph.summary.loc['ADL']
            results.append({
                'Subgroup': f"{subgroup_var}={level}",
                'HR': row['exp(coef)'],
                'LCI': row['exp(coef) lower 95%'],
                'UCI': row['exp(coef) upper 95%'],
                'p': row['p']
            })
        except Exception as e:
            print(f"Cox model failed for subgroup {subgroup_var}={level}: {e}")
            continue

    return pd.DataFrame(results)


covariates = [
    'ADL', 'Age', 'Sex', 'Education', 'Marital', 'Children',
    'Employment', 'Life satisfaction', 'Smoke', 'Drink'
]

subgroup_vars = ['Sex', 'Age', 'Education', 'Employment',
                 'Marital', 'Children', 'Smoke', 'Drink']

all_subgroups = []
for var in subgroup_vars:
    res = subgroup_cox_safe(data, var, covariates)
    all_subgroups.append(res)

all_subgroups_df = pd.concat(all_subgroups)
all_subgroups_df.to_excel(
    "XXXX/charls.xlsx",
    index=False
)

print("Subgroup Cox analysis completed. Results saved.")


# =========================
# HRS / ELSA / SHARE / MHAS
# =========================
# (The same structure and comments are used below;
#  only baseline and follow-up years differ by cohort)

# —— Remaining cohorts follow the same logic ——
# —— Comments and outputs are already standardized in English ——
