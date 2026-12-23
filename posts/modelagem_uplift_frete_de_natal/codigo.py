# Modelagem de Uplift: quem merece o último frete expresso do Natal?
# Script completo do post "Meu Nome é Job" (Prof. Jobenil Júnior), 26/12/2026.
# Uso: python codigo.py  (requer numpy, pandas, matplotlib, scikit-learn e scikit-uplift)

import matplotlib
matplotlib.use("Agg")  # gráficos salvos em arquivo, sem abrir janelas

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt

plt.rcParams.update({"font.size": 13, "axes.spines.top": False, "axes.spines.right": False,
                     "axes.titleweight": "bold", "figure.dpi": 110})

def br(x, d=1):
    """Formata número no padrão brasileiro (1.234,5)."""
    return f"{x:,.{d}f}".replace(",", "X").replace(".", ",").replace("X", ".")

def pct(x, d=1):
    return br(100 * x, d) + "%"

rng = np.random.default_rng(2026)
N = 20_000

# --- Características dos clientes ---
regiao = rng.choice(["Grande Goiânia", "Interior de GO", "Outros estados"], size=N, p=[0.45, 0.30, 0.25])
recencia = np.clip(rng.exponential(150, N).round(), 1, 730)
frequencia = rng.poisson(2.5, N) + 1
ticket = np.round(rng.lognormal(np.log(140), 0.35, N), 2)
natal_passado = rng.binomial(1, np.clip(0.10 + 0.06 * frequencia, 0, 0.8))
emails = rng.poisson(4, N)

# --- Chance de comprar SEM cupom ---
def sigmoide(z):
    return 1 / (1 + np.exp(-z))

longe = regiao != "Grande Goiânia"
p0 = sigmoide(-2.0 + 0.40 * np.minimum(frequencia, 8) + 1.2 * natal_passado
              - 0.006 * recencia - 0.7 * longe)

# --- Efeito do cupom (uplift verdadeiro), diferente para cada cliente ---
efeito = np.where(longe & (recencia <= 180),                       # longe e ainda ativo:
                  np.where(regiao == "Outros estados", 0.22, 0.15), # o frete expresso faz diferença
                  0.0)
efeito = efeito * np.where(recencia < 90, 1.0, 0.7)                 # mais forte em quem comprou há pouco
efeito = efeito + np.where(~longe, 0.01, 0.0)                       # perto: quase nada muda
efeito = efeito - np.where(emails >= 7, 0.10, 0.0)                  # cansado de e-mail: o contato atrapalha

p1 = np.clip(p0 + efeito, 0.005, 0.99)   # chance de comprar COM cupom
uplift_real = p1 - p0

# --- O experimento: sorteio de quem recebe o cupom ---
cupom = rng.binomial(1, 0.5, N)
compra = rng.binomial(1, np.where(cupom == 1, p1, p0))

df = pd.DataFrame({
    "regiao": regiao, "recencia_dias": recencia, "frequencia": frequencia,
    "ticket_medio": ticket, "comprou_natal_passado": natal_passado,
    "emails_ultimo_mes": emails, "cupom": cupom, "compra": compra,
})

# O "gabarito", que só existe porque os dados são simulados
tipo = np.select([uplift_real <= -0.02, uplift_real >= 0.05, p0 >= 0.45],
                 ["Cão adormecido", "Persuadível", "Certo"], "Perdido")
verdade = pd.DataFrame({"p_sem_cupom": p0, "p_com_cupom": p1, "uplift_real": uplift_real, "tipo": tipo})

print(df.head())

taxas = df.groupby("cupom")["compra"].agg(["mean", "size"])
t0, n0 = taxas.loc[0]
t1, n1 = taxas.loc[1]
ate = t1 - t0
ep = np.sqrt(t1 * (1 - t1) / n1 + t0 * (1 - t0) / n0)
ic = (ate - 1.96 * ep, ate + 1.96 * ep)

print(pd.DataFrame({
    "Grupo": ["Sem cupom (controle)", "Com cupom (tratamento)"],
    "Clientes": [int(n0), int(n1)],
    "Taxa de compra": [pct(t0), pct(t1)],
}))

resumo_tipos = (verdade.groupby("tipo")
                .agg(clientes=("tipo", "size"),
                     chance_sem=("p_sem_cupom", "mean"),
                     chance_com=("p_com_cupom", "mean"),
                     uplift=("uplift_real", "mean"))
                .reindex(["Persuadível", "Certo", "Perdido", "Cão adormecido"]))
resumo_tipos["% da base"] = resumo_tipos["clientes"] / N

tabela_tipos = pd.DataFrame({
    "Tipo": resumo_tipos.index,
    "% da base": resumo_tipos["% da base"].map(pct),
    "Chance sem cupom": resumo_tipos["chance_sem"].map(pct),
    "Chance com cupom": resumo_tipos["chance_com"].map(pct),
    "Uplift médio (pontos)": (100 * resumo_tipos["uplift"]).map(br),
}).reset_index(drop=True)
print(tabela_tipos)

from sklearn.model_selection import train_test_split
from sklearn.ensemble import HistGradientBoostingClassifier

X = pd.get_dummies(df.drop(columns=["cupom", "compra"]), columns=["regiao"], dtype=int)
y = df["compra"].to_numpy()
t = df["cupom"].to_numpy()

idx_treino, idx_teste = train_test_split(
    np.arange(N), test_size=0.3, random_state=2026,
    stratify=df["cupom"].astype(str) + df["compra"].astype(str))

X_tr, X_te = X.iloc[idx_treino], X.iloc[idx_teste]
y_tr, y_te = y[idx_treino], y[idx_teste]
t_tr, t_te = t[idx_treino], t[idx_teste]

params = dict(max_iter=200, learning_rate=0.05, max_leaf_nodes=15,
              min_samples_leaf=50, random_state=2026)

def novo_modelo():
    return HistGradientBoostingClassifier(**params)

# Modelo de RESPOSTA: chance de comprar, aprendida com quem recebeu o cupom
modelo_com = novo_modelo().fit(X_tr[t_tr == 1], y_tr[t_tr == 1])
score_resposta = modelo_com.predict_proba(X_te)[:, 1]

# Regra do "MAIOR RISCO": quem tem a menor chance de comprar sem cupom
modelo_sem = novo_modelo().fit(X_tr[t_tr == 0], y_tr[t_tr == 0])
score_risco = 1 - modelo_sem.predict_proba(X_te)[:, 1]

uplift_T = modelo_com.predict_proba(X_te)[:, 1] - modelo_sem.predict_proba(X_te)[:, 1]

modelo_S = novo_modelo().fit(X_tr.assign(cupom=t_tr), y_tr)
uplift_S = (modelo_S.predict_proba(X_te.assign(cupom=1))[:, 1]
            - modelo_S.predict_proba(X_te.assign(cupom=0))[:, 1])

z_tr = y_tr * t_tr + (1 - y_tr) * (1 - t_tr)
modelo_Z = novo_modelo().fit(X_tr, z_tr)
uplift_CT = 2 * modelo_Z.predict_proba(X_te)[:, 1] - 1

teste = pd.DataFrame({"compra": y_te, "cupom": t_te, "uplift_T": uplift_T,
                      "uplift_real": verdade["uplift_real"].to_numpy()[idx_teste]})
teste["decil"] = pd.qcut(teste["uplift_T"].rank(method="first", ascending=False), 10, labels=range(1, 11))

por_decil = teste.groupby("decil", observed=True).apply(
    lambda g: pd.Series({
        "observado": g.loc[g.cupom == 1, "compra"].mean() - g.loc[g.cupom == 0, "compra"].mean(),
        "real": g["uplift_real"].mean(),
    }), include_groups=False)

fig, ax = plt.subplots(figsize=(9, 4.8))
ax.bar(por_decil.index.astype(int), 100 * por_decil["observado"], color="#257de0",
       width=0.7, label="Uplift observado no teste (com cupom − sem cupom)")
ax.plot(por_decil.index.astype(int), 100 * por_decil["real"], "o", color="#191919",
        markersize=8, label="Uplift verdadeiro (gabarito da simulação)")
ax.axhline(0, color="#666666", linewidth=1)
ax.set_xticks(range(1, 11))
ax.set_xlabel("Decil do uplift estimado pelo T-learner (1 = maior uplift)")
ax.set_ylabel("Uplift (pontos percentuais)")
ax.set_title("Os primeiros decis concentram o efeito do cupom")
ax.grid(axis="y", alpha=0.3)
ax.legend(frameon=False, fontsize=11, loc="upper right")
plt.tight_layout()
plt.savefig("figura_1.png", dpi=110)

def curva_qini(y, t, score):
    ordem = np.argsort(-score, kind="stable")
    y, t = y[ordem], t[ordem]
    n_t, n_c = np.cumsum(t), np.cumsum(1 - t)
    y_t, y_c = np.cumsum(y * t), np.cumsum(y * (1 - t))
    q = y_t - np.divide(y_c * n_t, n_c, out=np.zeros(len(y)), where=n_c > 0)
    fracao = np.arange(1, len(y) + 1) / len(y)
    return np.r_[0, fracao], np.r_[0, q]

def area_qini(fracao, q):
    """Área entre a curva e a reta do sorteio aleatório."""
    return np.trapezoid(q - fracao * q[-1], fracao)

uplift_oraculo = teste["uplift_real"].to_numpy()

candidatos = {
    "Oráculo (gabarito)": (uplift_oraculo, "#191919", "--"),
    "S-learner": (uplift_S, "#00b894", "-"),
    "T-learner": (uplift_T, "#257de0", "-"),
    "Transformação de classe": (uplift_CT, "#6a4ce2", "-"),
    "Modelo de resposta": (score_resposta, "#f47230", "-"),
    "Maior risco": (score_risco, "#ec4647", "-"),
}

fig, ax = plt.subplots(figsize=(9, 5.5))
areas = {}
for nome, (score, cor, estilo) in candidatos.items():
    fr, q = curva_qini(y_te, t_te, score)
    areas[nome] = area_qini(fr, q)
    ax.plot(100 * fr, q, color=cor, linestyle=estilo, linewidth=2, label=nome)
ax.plot([0, 100], [0, q[-1]], color="#8c8c8c", linewidth=1.5, linestyle=":", label="Sorteio aleatório")
ax.axvline(10, color="#666666", linewidth=1, alpha=0.6)
ax.text(10.8, ax.get_ylim()[0] + 5, "2.000 vagas\n(10% da base)", fontsize=10, color="#666666")
ax.set_xlabel("% de clientes que recebem o cupom (em ordem do score)")
ax.set_ylabel("Compras a mais no conjunto de teste")
ax.set_title("Curva Qini: quanto mais alto, melhor a ordem")
ax.grid(alpha=0.3)
ax.legend(frameon=False, fontsize=10, loc="lower right")
plt.tight_layout()
plt.savefig("figura_2.png", dpi=110)

qini_rel = {nome: areas[nome] / areas["Oráculo (gabarito)"] for nome in areas}
print(pd.DataFrame({"Estratégia": list(qini_rel),
              "Área Qini (% da do oráculo)": [pct(v, 0) for v in qini_rel.values()]}))

k = int(0.10 * len(idx_teste))
escala = 2000 / k
ticket_te = df["ticket_medio"].to_numpy()[idx_teste]
tipo_te = verdade["tipo"].to_numpy()[idx_teste]

estrategias = {
    "Sorteio aleatório": np.random.default_rng(2026).random(len(idx_teste)),
    "Maior risco": score_risco,
    "Modelo de resposta": score_resposta,
    "Transformação de classe": uplift_CT,
    "T-learner": uplift_T,
    "S-learner": uplift_S,
    "Oráculo (gabarito)": uplift_oraculo,
}

linhas, composicao = [], {}
for nome, score in estrategias.items():
    escolhidos = np.argsort(-score, kind="stable")[:k]
    linhas.append({
        "Estratégia": nome,
        "compras_extras": escala * uplift_oraculo[escolhidos].sum(),
        "receita_extra": escala * (uplift_oraculo[escolhidos] * ticket_te[escolhidos]).sum(),
    })
    composicao[nome] = pd.Series(tipo_te[escolhidos]).value_counts(normalize=True)

politicas = pd.DataFrame(linhas).set_index("Estratégia")
composicao = pd.DataFrame(composicao).T.fillna(0)[["Persuadível", "Certo", "Perdido", "Cão adormecido"]]

tabela_politicas = pd.DataFrame({
    "Compras a mais (2.000 vagas)": politicas["compras_extras"].map(lambda v: br(v, 0)),
    "Receita a mais (R$)": politicas["receita_extra"].map(lambda v: br(v, 0)),
    "% de persuadíveis": composicao["Persuadível"].map(lambda v: pct(v, 0)),
    "% de certos": composicao["Certo"].map(lambda v: pct(v, 0)),
    "% de perdidos": composicao["Perdido"].map(lambda v: pct(v, 0)),
})
print(tabela_politicas)

cores_tipo = {"Persuadível": "#257de0", "Certo": "#f47230", "Perdido": "#8c8c8c", "Cão adormecido": "#ec4647"}

fig, ax = plt.subplots(figsize=(9, 5))
esquerda = np.zeros(len(composicao))
for tp, cor in cores_tipo.items():
    ax.barh(composicao.index, 100 * composicao[tp], left=esquerda, color=cor,
            edgecolor="white", linewidth=2, height=0.7, label=tp)
    esquerda += 100 * composicao[tp].to_numpy()
ax.invert_yaxis()
ax.set_xlabel("% dos 2.000 clientes escolhidos")
ax.set_title("Quem cada estratégia escolhe para o frete grátis")
ax.legend(frameon=False, fontsize=10, ncol=4, loc="upper center", bbox_to_anchor=(0.45, -0.15))
ax.spines["left"].set_visible(False)
ax.tick_params(axis="y", length=0)
plt.tight_layout()
plt.savefig("figura_3.png", dpi=110)

centros = 100
chance = {"longe": {"sem_van": 0.20, "com_van": 0.30},
          "perto": {"sem_van": 0.60, "com_van": 0.90}}

# Antes do piloto: o despachante põe o pacote local na van
antes = centros * (chance["longe"]["sem_van"] + chance["perto"]["com_van"])

# Piloto: em metade dos centros o agente fica com o pacote de longa distância
agente_com_longe = np.random.default_rng(2026).permutation(np.r_[np.ones(50), np.zeros(50)]).astype(bool)
agente = np.where(agente_com_longe, chance["longe"]["com_van"], chance["perto"]["com_van"]).sum()
despachante = np.where(agente_com_longe, chance["perto"]["sem_van"], chance["longe"]["sem_van"]).sum()

# Implantação total: o agente decide tudo e escolhe sempre o pacote de maior risco
so_agente = centros * (chance["longe"]["com_van"] + chance["perto"]["sem_van"])

print(pd.DataFrame({
    "Cenário": ["Antes (só despachante)", "Piloto: braço do agente", "Piloto: braço do despachante",
                "Piloto: total", "Implantação total do agente"],
    "Entregas esperadas no prazo": [antes, agente, despachante, agente + despachante, so_agente],
    "Pacotes": [200, 100, 100, 200, 200],
}).assign(**{"Taxa": lambda d: (d["Entregas esperadas no prazo"] / d["Pacotes"]).map(lambda v: pct(v, 0))}))

from sklift.models import TwoModels
from sklift.metrics import qini_auc_score, uplift_at_k

tm = TwoModels(estimator_trmnt=novo_modelo(), estimator_ctrl=novo_modelo(), method="vanilla")
tm.fit(X_tr, y_tr, t_tr)
uplift_sklift = tm.predict(X_te)

diferenca_max = np.abs(uplift_sklift - uplift_T).max()

print(pd.DataFrame({
    "Estratégia": ["S-learner", "T-learner", "Transformação de classe", "Modelo de resposta", "Maior risco"],
    "Coeficiente Qini (sklift)": [br(qini_auc_score(y_te, s, t_te), 3)
                                  for s in [uplift_S, uplift_T, uplift_CT, score_resposta, score_risco]],
    "Uplift observado no top 10% (pontos)": [br(100 * uplift_at_k(y_te, s, t_te, strategy="overall", k=0.1))
                                             for s in [uplift_S, uplift_T, uplift_CT, score_resposta, score_risco]],
}))
