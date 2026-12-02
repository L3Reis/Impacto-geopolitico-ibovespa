"""Gera um PDF com os log-retornos diários do Ibovespa e dos quatro setores."""

from pathlib import Path

import matplotlib.pyplot as plt
from matplotlib.ticker import MultipleLocator
import numpy as np
import pandas as pd


RAIZ = Path(__file__).resolve().parents[1]
DADOS = RAIZ / "dados"
SAIDA = RAIZ / "graficos_tabelas" / "descritiva" / "series" / "log_retornos_ibovespa_setores.pdf"
INICIO_AMOSTRA = pd.Timestamp("2000-02-02")
COR_EIXO = "#39434C"

# As três primeiras cores são as da figura dos componentes da variância.
SERIES = [
    ("ret_ibov", "Ibovespa", "#0072B2"),
    ("consumer_log_ret", "Consumo", "#D55E00"),
    ("basic_products_log_ret", "Bens básicos", "#009E73"),
    ("finance_log_ret", "Financeiro", "#75528E"),
    ("energy_log_ret", "Energia", "#82651F"),
]


def ler_retornos(arquivo, colunas):
    base = pd.read_excel(
        DADOS / arquivo, usecols=["date", *colunas], parse_dates=["date"],
    )
    retornos = base.set_index("date").sort_index().loc[INICIO_AMOSTRA:]
    if retornos.empty or not retornos.index.is_unique:
        raise ValueError(f"{arquivo} deve ter observações com datas únicas na amostra.")
    if not np.isfinite(retornos.to_numpy()).all():
        raise ValueError(f"{arquivo} contém retornos ausentes ou inválidos na amostra.")
    return retornos


def criar_figura(ibov, setores):
    # O Ibovespa vem em fração. Os retornos setoriais já vêm em percentual.
    retornos = {**(ibov * 100).to_dict("series"), **setores.to_dict("series")}
    maior_retorno = max(serie.abs().max() for serie in retornos.values())
    limite = np.ceil(maior_retorno + 1)
    fim = max(serie.index.max() for serie in retornos.values())
    anos = pd.date_range("2004-01-01", fim, freq=pd.offsets.YearBegin(4))

    fig, eixos = plt.subplots(len(SERIES), 1, figsize=(10.6, 8.15), sharex=True, sharey=True)
    fig.subplots_adjust(left=0.091, right=0.983, top=0.955, bottom=0.087, hspace=0.30)
    fig.supylabel("Log-retorno diário (%)", x=0.021, fontsize=11, color=COR_EIXO)

    for eixo, (coluna, nome, cor) in zip(eixos, SERIES):
        serie = retornos[coluna]
        eixo.set_title(
            nome, loc="center", fontsize=11.5, fontfamily="Segoe UI", fontweight="semibold", pad=5,
        )
        eixo.set_axisbelow(True)
        eixo.grid(axis="y", color="#E3E8EC", linewidth=0.55)
        eixo.axhline(0, color="#626B73", linewidth=0.65, linestyle=(0, (4, 3)), zorder=2)
        eixo.plot(serie.index, serie, color=cor, linewidth=0.7, zorder=3)
        eixo.tick_params(axis="both", labelsize=10, colors=COR_EIXO, length=3)
        for borda in eixo.spines.values():
            borda.set(visible=True, color=COR_EIXO, linewidth=0.75)

    eixos[-1].set_ylim(-limite, limite)
    eixos[-1].yaxis.set_major_locator(MultipleLocator(10))
    eixos[-1].set_xticks([INICIO_AMOSTRA, *anos], [INICIO_AMOSTRA.strftime("%Y"), *anos.strftime("%Y")])
    eixos[-1].set_xlim(INICIO_AMOSTRA, fim + pd.Timedelta(days=80))
    eixos[-1].set_xlabel("Data", fontsize=10, color=COR_EIXO, labelpad=5)
    return fig


def main():
    ibov = ler_retornos("base_mfgarch_completa.xlsx", ["ret_ibov"])
    setores = ler_retornos("base_setores_final.xlsx", [coluna for coluna, _, _ in SERIES[1:]])

    with plt.rc_context({"pdf.fonttype": 42}):
        fig = criar_figura(ibov, setores)
        SAIDA.parent.mkdir(parents=True, exist_ok=True)
        try:
            fig.savefig(SAIDA, metadata={"Title": "Log-retornos diários do Ibovespa e dos setores"})
        except PermissionError:
            print(f"Não foi possível salvar o PDF em {SAIDA}.")
            print("Se ele estiver aberto, feche o arquivo e execute novamente.")
        else:
            print(f"Figura salva em {SAIDA}")

    plt.show(block=True)
    plt.close(fig)


if __name__ == "__main__":
    main()
