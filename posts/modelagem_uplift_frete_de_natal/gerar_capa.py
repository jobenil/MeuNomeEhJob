# Gera a capa do post: os quatro tipos de cliente da modelagem de uplift.
# Uso: python gerar_capa.py  (salva images/capa_uplift.png ao lado deste script)
from pathlib import Path

import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch

saida = Path(__file__).resolve().parent / "images" / "capa_uplift.png"

fig = plt.figure(figsize=(12, 6.75), dpi=150)
fig.patch.set_facecolor("#fbf7f0")
ax = fig.add_axes([0, 0, 1, 1])
ax.set_xlim(0, 12)
ax.set_ylim(0, 6.75)
ax.axis("off")

ax.text(0.6, 6.05, "Quem merece o último frete expresso do Natal?",
        fontsize=26, fontweight="bold", color="#191919", va="center")
ax.text(0.6, 5.45, "Modelagem de Uplift no Python: os quatro tipos de cliente",
        fontsize=16, color="#555555", va="center")

# quadrantes: (x, y, cor, título, frase, rótulo de ação)
x0, y0, w, h, gap = 3.0, 0.55, 4.1, 2.0, 0.15
celulas = [
    (x0, y0 + h + gap, "#257de0", "Persuadíveis", "só compram COM o cupom", "MANDE O CUPOM"),
    (x0 + w + gap, y0 + h + gap, "#f47230", "Certos", "compram de qualquer jeito", "desconto desperdiçado"),
    (x0, y0, "#8c8c8c", "Perdidos", "não compram nem com cupom", "vaga desperdiçada"),
    (x0 + w + gap, y0, "#ec4647", "Cães adormecidos", "o contato faz desistir", "NÃO MEXA"),
]
for x, y, cor, titulo, frase, acao in celulas:
    ax.add_patch(FancyBboxPatch((x, y), w, h, boxstyle="round,pad=0,rounding_size=0.12",
                                facecolor=cor, edgecolor="none", alpha=0.95))
    ax.text(x + 0.25, y + h - 0.45, titulo, fontsize=21, fontweight="bold", color="white", va="center")
    ax.text(x + 0.25, y + h - 1.0, frase, fontsize=14, color="white", va="center")
    ax.text(x + 0.25, y + 0.35, acao, fontsize=12, color="white", va="center", fontweight="bold", alpha=0.9)

# eixos dos quadrantes
ax.text(x0 + w / 2, 0.3, "Sem cupom: NÃO compra", ha="center", fontsize=12, color="#555555")
ax.text(x0 + w + gap + w / 2, 0.3, "Sem cupom: compra", ha="center", fontsize=12, color="#555555")
ax.text(2.8, y0 + h + gap + h / 2, "Com cupom:\ncompra", ha="right", va="center", fontsize=12, color="#555555")
ax.text(2.8, y0 + h / 2, "Com cupom:\nNÃO compra", ha="right", va="center", fontsize=12, color="#555555")

fig.savefig(saida, facecolor=fig.get_facecolor())
print("capa salva em", saida)
