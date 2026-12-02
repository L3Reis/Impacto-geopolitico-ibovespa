"""Gera a figura do GPR global mensal para a dissertação."""

from pathlib import Path



import matplotlib.pyplot as plt
from matplotlib.ticker import MultipleLocator
import numpy as np
import pandas as pd


RAIZ = Path(__file__).resolve().parents[1]
BASE = RAIZ / "dados" / "base_descritiva_mensal.xlsx"
SAIDA = RAIZ / "graficos_tabelas" / "descritiva" / "series" / "gpr_log_eventos.pdf"
INICIO_AMOSTRA = pd.Timestamp("2000-02-01")

# Cada entrada contém o mês do evento e a posição do rótulo no gráfico.
# A coordenada do marcador é determinada pela série mensal.
EVENTOS = [
    ("2001-09", "Atentados de 11 de Setembro", (0.105, 0.86), "left"),
    ("2003-03", "Invasão do Iraque", (0.18, 0.69), "left"),
    ("2022-02", "Invasão russa da Ucrânia", (0.75, 0.70), "right"),
    ("2023-10", "Guerra em Gaza", (0.924, 0.79), "right"),
    ("2025-06", "Conflito Israel-Irã", (0.979, 0.92), "right"),
]
MESES = "jan. fev. mar. abr. mai. jun. jul. ago. set. out. nov. dez.".split()
COR_SERIE = "#204F73"
COR_PICO = "#963C29"
COR_EIXO = "#39434C"


def mes_ano(mes):
    return f"{MESES[mes.month - 1]} {mes.year}"


def criar_figura(gpr):
    """Marca o máximo observado entre o mês de cada evento e o mês seguinte."""
    picos = []
    for data, nome, posicao, alinhamento in EVENTOS:
        evento = pd.Period(data, freq="M").start_time
        janela = gpr.loc[evento : evento + pd.offsets.MonthBegin(1)]
        if len(janela) != 2:
            raise ValueError(f"Faltam observações na janela de {nome} ({mes_ano(evento)}).")
        picos.append((janela.idxmax(), nome, posicao, alinhamento))

    gpr_log = np.log1p(gpr)
    limite_inferior = 3.65
    fig, eixo = plt.subplots(figsize=(10.6, 4.05))
    fig.subplots_adjust(left=0.085, right=0.983, top=0.92, bottom=0.12)
    eixo.set_ylabel("log(GPR)", fontsize=10, labelpad=8)
    eixo.set_ylim(limite_inferior, 6.67)
    eixo.yaxis.set_major_locator(MultipleLocator(0.5))
    eixo.yaxis.set_major_formatter(lambda valor, _: f"{valor:.1f}".replace(".", ","))

    for borda in eixo.spines.values():
        borda.set(visible=True, color=COR_EIXO, linewidth=0.75)
    eixo.tick_params(axis="both", labelsize=10, colors=COR_EIXO, length=3)
    eixo.set_axisbelow(True)
    eixo.grid(axis="y", color="#E3E8EC", linewidth=0.55)
    eixo.plot(gpr_log.index, gpr_log, color=COR_SERIE, linewidth=1.15, zorder=3)

    media = gpr_log.mean()
    media_texto = f"{media:.2f}".replace(".", ",")
    eixo.axhline(
        media, color="#626B73", linewidth=0.8, linestyle=(0, (4, 3)),
        label=f"Média = {media_texto}", zorder=2,
    )
    eixo.legend(
        loc="lower right", bbox_to_anchor=(1.0, 1.01), frameon=False,
        fontsize=9, labelcolor=COR_EIXO, borderaxespad=0, borderpad=0.18,
    )

    for pico, nome, posicao, alinhamento in picos:
        valor = gpr_log.at[pico]
        eixo.vlines(pico, limite_inferior, valor, color=COR_PICO, alpha=0.4,
                    linewidth=0.75, linestyles="dotted", zorder=2)
        eixo.scatter(pico, valor, s=24, color=COR_PICO, edgecolors="white",
                     linewidths=0.65, zorder=5)
        eixo.annotate(
            nome, xy=(pico, valor), xytext=posicao,
            textcoords="axes fraction", ha=alinhamento, va="center",
            fontsize=10, color=COR_PICO,
            arrowprops={
                "arrowstyle": "-", "color": COR_PICO, "linewidth": 0.75,
                "shrinkA": 3, "shrinkB": 4,
            },
            zorder=4,
        )

    inicio, fim = gpr.index.min(), gpr.index.max()
    anos = pd.date_range(f"{inicio.year + 4}-01-01", fim, freq=pd.offsets.YearBegin(4))
    eixo.set_xticks([inicio, *anos], [inicio.strftime("%Y"), *anos.strftime("%Y")])
    eixo.set_xlim(inicio, fim + pd.Timedelta(days=80))
    return fig, picos


def main():
    base = pd.read_excel(BASE, usecols=["month", "gpr_global"])
    base["month"] = pd.to_datetime(base["month"]).dt.to_period("M").dt.to_timestamp()
    gpr = base.set_index("month")["gpr_global"].sort_index().loc[INICIO_AMOSTRA:]
    valores_validos = np.isfinite(gpr) & gpr.ge(0)
    if gpr.index.hasnans or not gpr.index.is_unique or not valores_validos.all():
        raise ValueError("A base deve ter datas mensais únicas e valores de GPR finitos e não negativos.")

    with plt.rc_context({"pdf.fonttype": 42}):
        fig, picos = criar_figura(gpr)
        SAIDA.parent.mkdir(parents=True, exist_ok=True)
        try:
            fig.savefig(
                SAIDA,
                metadata={
                    "Title": "GPR global mensal em log",
                    "Subject": "Dados de Caldara e Iacoviello (2022), doi:10.1257/aer.20191823",
                },
            )
        except PermissionError:
            print(f"Não foi possível salvar o PDF em {SAIDA}.")
            print("Se ele estiver aberto, feche o arquivo e execute novamente.")
        else:
            print(f"Figura salva em {SAIDA}")

    for pico, nome, _, _ in picos:
        valor = f"{gpr.at[pico]:.2f}".replace(".", ",")
        print(f"{nome}: {mes_ano(pico)} (GPR = {valor})")

    plt.show(block=True)
    plt.close(fig)


if __name__ == "__main__":
    main()
