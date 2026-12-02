# Estatísticas descritivas das séries

# Instruções Better Comments
# ! CRÍTICO: Lembre-se de manter K = 12 para o GPR não perder a memória longa
# ? DÚVIDA: Testar se o setor de Consumo inverte o sinal de theta
# TODO: Ortogonalizar o modelo 4 antes de rodar a Máxima Verossimilhança
# * IMPORTANTE: O teste ADF validou o uso de log em nível.

# pacotes
import pandas as pd
import numpy as np
from statsmodels.graphics.tsaplots import plot_acf,plot_pacf
from statsmodels.tsa.stattools import adfuller
from scipy.stats import skew, kurtosis, jarque_bera
import matplotlib
matplotlib.use("TkAgg")
import matplotlib.pyplot as plt
from pathlib import Path
from statsmodels.tsa.stattools import kpss
# Carregando base mensal para análise descritiva

base_descritiva = pd.read_excel(
    io = "D:/OneDrive/UFABC/Dissertação/volatilidade-IBOV-GPR/impacto-geopolitico-ibovespa/dados//base_descritiva_mensal.xlsx"
)

base_descritiva = base_descritiva [
    base_descritiva ["month"] >= "2000-02-01"
].copy()

#* Correlação LOG GPR e LOG-DIFF CAMBIO


from scipy.stats import pearsonr

base_cor = base_descritiva[
    ["log_gpr_global", "d_log_var_cambio"]
].dropna()

corr, p_value = pearsonr(
    base_cor["log_gpr_global"],
    base_cor["d_log_var_cambio"]
)

print("Correlação:", corr)
print("p-valor:", p_value)

# >>> print("Correlação:", corr)
# Correlação: 0.008776347265056009
# >>> print("p-valor:", p_value)
# p-valor: 0.8751488571015587
#! Não há correlação entre as variaveis

#todo ANÁLISE DO GPR E SUAS TRANSFORMAÇÕES

tabela_gpr = base_descritiva[[
    'month',
    'gpr_global',
    'log_gpr_global',
    'd_log_gpr_global']
].copy()

series_gpr = [
    'gpr_global',
    'log_gpr_global',
    'd_log_gpr_global'
]


# Função para as estatísticas descritivas

def descritivas_series(df, colunas):
    resultados = []

    for col in colunas:
        serie = df[col].dropna()
        jb_stat, jb_pvalue = jarque_bera(serie)

        resultados.append({
            "serie": col,
            "n_obs": serie.count(),
            "media": serie.mean(),
            "mediana": serie.median(),
            "minimo": serie.min(),
            "maximo": serie.max(),
            "desvio_padrao": serie.std(),
            "variancia": serie.var(),
            "assimetria": skew(serie),
            "curtose_pearson": kurtosis(serie, fisher=False),
            "jarque_bera": jb_stat,
            "jb_pvalue": jb_pvalue
        })

    return pd.DataFrame(resultados)

desc_gpr = descritivas_series(tabela_gpr, series_gpr)
print(desc_gpr.to_string(index=False))

#              serie  n_obs       media    mediana     minimo      maximo  desvio_padrao    variancia  assimetria  curtose_pearson  jarque_bera     jb_pvalue
#        gpr_global    311  108.225615  94.705170  45.060562  512.529724      51.376383  2639.532780    4.038634        27.613788  8696.088735  0.000000e+00
#    log_gpr_global    311    4.624338   4.561272   3.829957    6.241308       0.345462     0.119344    1.077763         6.174105   190.762688  3.770585e-42
#  d_log_gpr_global    311    0.002285  -0.008759  -0.594270    2.037860       0.228697     0.052302    2.422665        22.672720  5319.306712  0.000000e+00

#* ADF do GPR GLOBAL
def teste_adf_series(df, colunas):
    resultados = []

    for col in colunas:
        serie = df[col].dropna()

        adf = adfuller(serie, autolag="AIC")

        resultados.append({
            "serie": col,
            "ADF_stat": adf[0],
            "p_value": adf[1],
            "lags_usados": adf[2],
            "n_obs": adf[3],
            "critico_1%": adf[4]["1%"],
            "critico_5%": adf[4]["5%"],
            "critico_10%": adf[4]["10%"]
        })

    return pd.DataFrame(resultados)

adf_gpr = teste_adf_series(tabela_gpr, series_gpr)

print(adf_gpr.to_string(index=False))

#              serie  ADF_stat       p_value  lags_usados  n_obs  critico_1%  critico_5%  critico_10%
#        gpr_global -6.048909  1.291699e-07            2    308   -3.451761   -2.870970    -2.571794
#    log_gpr_global -6.221622  5.206548e-08            0    310   -3.451622   -2.870909    -2.571762
#  d_log_gpr_global -8.438054  1.794222e-13            9    301   -3.452263   -2.871191    -2.571912

#! estacionario

#* KPSS DAS SERIES DO GPR

def teste_kpss_series(df, colunas):
    resultados = []

    for col in colunas:
        serie = df[col].dropna()

        stat, p_value, lags, crit = kpss(
            serie,
            regression="c",
            nlags="auto"
        )

        resultados.append({
            "serie": col,
            "KPSS_stat": stat,
            "p_value": p_value,
            "lags_usados": lags,
            "critico_10%": crit["10%"],
            "critico_5%": crit["5%"],
            "critico_2.5%": crit["2.5%"],
            "critico_1%": crit["1%"]
        })

    return pd.DataFrame(resultados)

kpss_gpr = teste_kpss_series(tabela_gpr, series_gpr)

print(kpss_gpr.to_string(index=False))

#              serie  KPSS_stat  p_value  lags_usados  critico_10%  critico_5%  critico_2.5%  critico_1%
#        gpr_global   0.258093      0.1            9        0.347       0.463         0.574       0.739
#    log_gpr_global   0.204340      0.1           10        0.347       0.463         0.574       0.739
#  d_log_gpr_global   0.050074      0.1           22        0.347       0.463         0.574       0.739

#! estacionário

#* ACFs e PACFs do GPR

import matplotlib
matplotlib.use("TkAgg")

import matplotlib.pyplot as plt

fig, axes = plt.subplots(1, 2, figsize=(12, 5))

# -------------------------
# 2) Log do GPR Global
# -------------------------

plot_acf(
    tabela_gpr["log_gpr_global"].dropna(),
    lags=24,
    alpha=0.05,
    zero=False,
    ax=axes[0]
)

axes[0].set_title("ACF — Log do GPR Global")
axes[0].set_xlabel("Defasagem mensal")
axes[0].set_ylabel("Autocorrelação")
axes[0].grid(False)

plot_pacf(
    tabela_gpr["log_gpr_global"].dropna(),
    lags=24,
    alpha=0.05,
    zero=False,
    method="ywm",
    ax=axes[1]
)

axes[1].set_title("PACF — Log do GPR Global")
axes[1].set_xlabel("Defasagem mensal")
axes[1].set_ylabel("Autocorrelação parcial")
axes[1].grid(False)

fig.tight_layout()
saida_acf = Path("graficos_tabelas/descritiva/acf/acf_pacf_log_gpr.pdf").resolve()
saida_acf.parent.mkdir(parents=True, exist_ok=True)
fig.savefig(saida_acf, bbox_inches="tight")
print(f"Figura salva em {saida_acf}", flush=True)

plt.show()
