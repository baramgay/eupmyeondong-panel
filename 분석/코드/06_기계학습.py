# LightGBM: 시작 연도 2018~2020, 5년. 조정값은 학습 자료 안 시군구 묶음 교차검증으로 고름. 결과: 기계학습_<연도>.csv
import os, numpy as np, pandas as pd, lightgbm as lgb
from sklearn.model_selection import GroupKFold
od = os.environ.get("OUT_DIR", "분석/결과"); F = pd.read_csv(f"{od}/특징.csv")
X = ["size","old","yng","kid","eup","idx","nat","mid","g","tr","tr1","vol","hp","nb"]
for T0 in (2018, 2019, 2020):
    tr = F[F["T0"] <= T0 - 5]; te = F[F["T0"] == T0]; out = {"i": te["i"]}
    for c in (10, 20):
        y = (tr["g5"] <= np.log(1 - c / 100)).astype(int); best = None
        for leaves in (4, 8, 16):
            for mc in (50, 200):
                p = dict(objective="binary", num_leaves=leaves, min_child_samples=mc, learning_rate=.03, feature_fraction=.7, bagging_fraction=.8, bagging_freq=1, lambda_l2=5, verbosity=-1, num_threads=4, seed=1, deterministic=True)
                cv = lgb.cv(p, lgb.Dataset(tr[X], y, params={"verbosity": -1}), 800, folds=list(GroupKFold(5).split(tr, groups=tr["sgg"])), callbacks=[lgb.early_stopping(50, verbose=False)])
                s = cv["valid binary_logloss-mean"]; s = (s[-1], len(s), p)
                if best is None or s[0] < best[0]: best = s
        out[f"기계5_{c}"] = lgb.train(best[2], lgb.Dataset(tr[X], y), best[1]).predict(te[X]); print(T0, c, best[:2], best[2]["num_leaves"], best[2]["min_child_samples"])
    pd.DataFrame(out).to_csv(f"{od}/기계학습_{T0}.csv", index=False, encoding="utf-8-sig")
