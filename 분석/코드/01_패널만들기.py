"""2008~2025년 12월 주민등록 읍면동 인구를 18년 동일 구역(uid)으로 묶는다. 실행: C:\\Python\\python.exe 01_패널만들기.py"""
import csv, os, re, subprocess, sys, itertools, collections as C
from pathlib import Path
import pandas as pd, geopandas as gpd

if __name__ == "__main__" and os.environ.get("PYTHONHASHSEED") != "0":  # 집합 순서를 고정해 다시 돌려도 같은 파일
    sys.exit(subprocess.call([sys.executable, *sys.argv], env={**os.environ, "PYTHONHASHSEED": "0"}))

ROOT = Path(__file__).resolve().parents[2]
D = ROOT / "분석" / "자료"
YEARS = range(2008, 2026)
AGES = [f"{s}{a}" for s in "mf" for a in range(0, 101, 5)]


def read_pop(y):
    """{코드: (이름, [남 21칸 + 여 21칸])} 와 합계 행. 원자료 내부 합(연령=총, 남+여=계)도 검사."""
    emd, tot = {}, {}
    with open(D / "주민등록" / f"age_{y}12.csv", encoding="cp949", newline="") as f:
        rows = csv.reader(f)
        head = next(rows)
        assert len(head) == 70 and head[3].endswith("계_0~4세") and head[26].endswith("남_0~4세") and head[49].endswith("여_0~4세")
        for r in rows:
            m = re.match(r"(.*?)\s*\((\d{10})\)", r[0])
            v = [int(x.replace(",", "")) for x in r[1:]]
            total, age, male, female = v[0], v[2:23], v[25:46], v[48:69]
            assert sum(age) == total and [a + b for a, b in zip(male, female)] == age, (y, r[0])
            (tot if m[2][5:] == "00000" else emd)[m[2]] = (" ".join(m[1].split()), male + female)
    return emd, tot


pop, total = {}, {}
for y in YEARS:
    pop[y], total[y] = read_pop(y)

# 원자료 누락 1건: 2008년 한반도면쌍용출장소 행이 없고 영월군 합계에는 들어 있음 → 합계-행합 잔차로 복원
rest = [v - sum(x) for v, x in zip(total[2008]["4275000000"][1], zip(*(a for c, (n, a) in pop[2008].items() if c[:5] == "42750")))]
assert sum(rest) == 2216 and min(rest) >= 0 and "4275035900" not in pop[2008]
pop[2008]["4275035900"] = ("강원도 영월군 한반도면쌍용출장소", rest)

# ---------- 원자료 검증 ----------
raw_check = []
for y in YEARS:
    sido = [v for c, v in total[y].items() if c[2:] == "0" * 8]
    nat = [sum(x) for x in zip(*(a for n, a in sido))]
    got = [sum(x) for x in zip(*(a for n, a in pop[y].values()))]
    assert nat == got, (y, "전국 합 불일치", sum(nat), sum(got))
    bad = 0
    for c, (n, a) in total[y].items():
        if c[2:] == "0" * 8 or sum(a) == 0:
            continue
        sub = [v for k, (_, v) in pop[y].items() if k[:5] == c[:5]]
        if not sub:  # 구가 있는 시의 합계 행
            sub = [v for k, (_, v) in pop[y].items() if k[:4] == c[:4]]
        bad += [sum(x) for x in zip(*sub)] != a
    raw_check.append((y, sum(nat), bad))

# ---------- 코드표 ----------
tdir = D / "코드표_mois"
mix = pd.read_excel(next(tdir.glob("KIKmix*.xlsx")), dtype=str).fillna("")
H = pd.read_excel(next(tdir.glob("KIKcd_H*.xlsx")), dtype=str).fillna("")
mix.columns = "h sido sgg emd b ri born dead".split()
H.columns = "h sido sgg emd born dead".split()


def active(d, y):
    t = f"{y}1231"
    return d[(d.born <= t) & ((d.dead == "") | (d.dead > t))]


stem = lambda s: re.sub(r"(읍|면)$", "", s)
base = lambda s: re.sub(r"(?<=..)(읍|면|리|동|시|군)$", "", s)
snap = {y: active(mix, y)[lambda d: (d.h.str[5:] != "00000") & (d.b.str[5:] != "00000")] for y in YEARS}

# 법정동·리 코드 승계(시군구 코드 변경, 읍 승격 등으로 코드만 바뀐 것)를 하나의 canon 으로
canon, unmatched_legal = {}, C.Counter()
cn = lambda b: canon.get(b, b)
for y in list(YEARS)[1:]:
    a = snap[y - 1].drop_duplicates("b").set_index("b")
    b = snap[y].drop_duplicates("b").set_index("b")
    gone, new = list(a.index.difference(b.index)), list(b.index.difference(a.index))
    keys = [lambda r: (r.ri if r.ri != r.emd else stem(r.ri), stem(r.emd), r.sgg),
            lambda r: (stem(r.ri), stem(r.emd)),
            lambda r: (stem(r.ri), r.sgg),
            lambda r: (stem(r.ri), r.sido[:2]),
            lambda r: stem(r.ri),
            lambda r: (base(r.ri), base(r.sgg)),   # 시 승격: 당진읍 읍내리 → 당진시 읍내동
            lambda r: (base(r.ri), r.sido[:2])]
    for key in keys:
        g, n = C.defaultdict(list), C.defaultdict(list)
        for x in gone: g[key(a.loc[x])].append(x)
        for x in new: n[key(b.loc[x])].append(x)
        for k in g.keys() & n.keys():
            if len(g[k]) == 1 and len(n[k]) == 1:
                canon[n[k][0]] = cn(g[k][0])
                gone.remove(g[k][0]); new.remove(n[k][0])
    unmatched_legal.update({y: len(gone)})

# ---------- 과거 경계(2012~): 법정동 공유로 생기는 헛연결을 거르고, 새로 생긴 동의 모체를 찾는다 ----------
VERS = []  # (판 날짜, {코드: 다각형})
sq = lambda s: re.sub(r"제(?=\d)", "", re.sub(r"\W", "", s))  # 옛 판은 "우1동", 인구자료는 "우제1동"
for f in sorted((D / "경계" / "이력").glob("*.geojson")) + sorted((D / "경계").glob("*.geojson")):
    v = f.stem[-8:]
    g = gpd.read_file(f).to_crs(5179)
    col = "adm_cd2" if "adm_cd2" in g else "adm_cd" if len(str(g.adm_cd.iat[0])) == 10 else None
    if col:
        codes = g[col].astype(str)
    else:  # 옛 판은 통계청 코드라 그해 이름으로 맞춤
        y = max(2008, int(v[:4]) - (v[4:] < "0701"))
        by = {sq(n): c for c, (n, _) in pop[y].items()}
        codes = g.adm_nm.map(lambda n: by.get(sq(n)))
    VERS.append((v, {c: p for c, p in zip(codes, g.geometry.make_valid()) if isinstance(c, str)}))


legal = {}
for y in YEARS:
    m = C.defaultdict(set)
    for h, b in zip(snap[y].h, snap[y].b):
        m[h].add(cn(b))
    legal[y] = m


def poly(code, y, before):
    """y년 말 구역의 다각형. before=True(변경 전)는 y년까지의 판만, False(변경 후)는 y년부터의 판만 쓴다(3년 이내, 법정동 구성 같을 때).
    변경 뒤 경계를 변경 전 경계로 쓰면 '겹침 없음'이 되어 분동을 끊는다. 없으면 None(거르지 않음)."""
    best = None
    for v, d in VERS:
        vy = min(max(int(v[:4]) - (v[4:] < "0701"), 2008), 2025)  # 판이 나타내는 연말
        if (vy <= y if before else vy >= y) and code in d and abs(vy - y) <= 3 and legal[vy].get(code) == legal[y].get(code) \
                and (best is None or abs(vy - y) < best[0]):
            best = (abs(vy - y), d[code])
    return best and best[1]


def overlap(o, n, y, of=None):
    """y-1→y 사이 옛 o 와 새 n 의 겹침 비율(of 기준, 없으면 작은 쪽). 경계가 없으면 None."""
    p, q = poly(o, y - 1, True), poly(n, y, False)
    if p is None or q is None:
        return None
    if not p.intersects(q):
        return 0.0
    return p.intersection(q).area / (min(p.area, q.area) if of is None else (p if of == "o" else q).area)


# ---------- 연결 ----------
nodes = {c for y in YEARS for c in pop[y]}
name_of = {c: pop[y][c][0] for y in YEARS for c in pop[y]}   # 마지막 연도 이름이 남음
years_of = {c: [y for y in YEARS if c in pop[y]] for c in nodes}
edges = []  # (코드, 코드, 이유, 연도)


def link(codes, why, y):
    codes = sorted(codes)
    edges.extend((codes[0], c, why, y) for c in codes[1:])


for y in list(YEARS)[1:]:
    cov = []
    for s in (snap[y - 1], snap[y]):
        m = C.defaultdict(set)  # 행정동 → 법정동·리
        nm = {}
        for h, b, emd in zip(s.h, s.b, s.emd):
            m[h].add(cn(b)); nm[h] = emd
        cov.append((m, nm))
    (m0, n0), (m1, n1) = cov
    gone, born = set(m0) - set(m1), set(m1) - set(m0)
    alias = {}
    for test in (lambda o, n: m0[o] == m1[n] and stem(n0[o]) == stem(n1[n]),
                 lambda o, n: stem(n0[o]) == stem(n1[n]) and len(m0[o] & m1[n]) * 2 >= len(m0[o] | m1[n]),
                 lambda o, n: m0[o] == m1[n]):
        pairs = [(o, n) for o in gone for n in born if m0[o] & m1[n] and test(o, n)]
        co, cn_ = C.Counter(o for o, _ in pairs), C.Counter(n for _, n in pairs)
        for o, n in pairs:
            if co[o] == 1 and cn_[n] == 1:
                alias[o] = n
                gone.discard(o); born.discard(n)
                why = "읍 승격" if n0[o].endswith("면") and n1[n].endswith("읍") else "명칭 변경" if n0[o] != n1[n] else "코드 변경"
                link([o, n], why, y)
    old, new = C.defaultdict(set), C.defaultdict(set)
    for h, bs in m0.items():
        for b in bs: old[b].add(h)
    for h, bs in m1.items():
        for b in bs: new[b].add(h)
    # 통째 통합·개명은 인구가 보존됨: 없어진 동 1~3개의 인구 합 ≈ 받은 동의 증가분(4% 안)이면 그 짝만 잇는다
    N0, N1 = ({c: sum(a) for c, (_, a) in pop[t].items()} for t in (y - 1, y))
    gone_pop = [o for o in set(m0) - set(m1) - set(alias) if o in N0]
    cand = []
    for r in set(m1) & set(N1):
        was = next((o for o, n in alias.items() if n == r), r)
        d = N1[r] - N0.get(was, 0)
        if d < 500:
            continue
        near = [o for o in gone_pop if o[:4] == r[:4] and m0[o] & m1[r]]
        for k in (1, 2, 3):
            for sub in itertools.combinations(near, k):
                t = sum(N0[o] for o in sub)
                if abs(t / d - 1) < 0.04:
                    cand.append((abs(t / d - 1), r, sub))
    done, got = set(), set()
    for _, r, sub in sorted(cand):
        if r not in got and not done & set(sub):
            got.add(r); done.update(sub)
            for o in sub:
                link([o, r], "통합·개명(인구 보존)", y)
    pairs = {}
    for b in old.keys() & new.keys():
        o, n = {alias.get(h, h) for h in old[b]}, new[b]
        if o != n:
            why = "분동·신설" if n - o and not o - n else "통합·폐지" if o - n and not n - o else "관할 조정·개편"
            for p in old[b]:
                for q in n:
                    # 없어지거나 새로 낀 쪽이 있는 짝만(그대로 남은 동끼리는 잇지 않음)
                    changed = alias.get(p, p) not in n or q not in o
                    if changed and alias.get(p, p) != q and p not in done and not (q in got and q not in m0):
                        pairs[p, q] = why
    kept = set()
    for (p, q), why in sorted(pairs.items()):
        ov = overlap(p, q, y)
        if ov is None or ov >= 0.05:
            link([p, q], why, y); kept |= {p, q}
    # 법정동·리 하나가 통째로 옮겨 간 것(KIKmix)은 옛 경계 겹침과 무관하게 잇는다
    for b in old.keys() & new.keys():
        if len(old[b]) == 1 and len(new[b]) == 1:
            (p,), (q,) = old[b], new[b]
            if alias.get(p, p) != q and p in N0 and q in N1:
                link([p, q], "법정동 이관", y); kept |= {p, q}
    # 새 동이 겹침 기준에 다 걸러지면 법정동 후보 가운데 가장 많이 겹치는 동(없으면 전부)을 남긴다
    for q in (born - got - kept) & nodes:
        cs = {p: overlap(p, q, y) or 0 for p, r in pairs if r == q}
        for p, v in cs.items():
            if v == max(cs.values()):
                link([p, q], pairs[p, q], y)
    # 없어진 동도 마찬가지: 승계 동이 하나도 안 남으면 가장 많이 겹치는 동에 붙인다
    for p in (gone - done - kept) & nodes:
        cs = {q: overlap(p, q, y) or 0 for r, q in pairs if r == p}
        for q, v in cs.items():
            if v == max(cs.values()):
                link([p, q], pairs[p, q], y)
    # 새 코드·없어진 코드는 법정동이 통째로 바뀌어도 경계 겹침으로 모체·승계 동을 찾는다
    for q in (born - got) & nodes:
        for p in set(m0) & nodes:
            if p[:2] == q[:2] and (overlap(p, q, y, "n") or 0) >= 0.10:
                link([p, q], "경계 겹침(신설)", y)
    for p in (gone - done) & nodes:
        for q in set(m1) & nodes:
            if p[:2] == q[:2] and (overlap(p, q, y, "o") or 0) >= 0.10:
                link([p, q], "경계 겹침(폐지)", y)

# 출장소 → 모 읍면. 이름으로 못 찾는 곳은 법정동 겹침
by_name = {}
for y in YEARS:
    for c, (n, _) in pop[y].items():
        by_name[n] = c
office_alone = []
for c in sorted(x for x in nodes if "출장" in name_of[x]):
    par = None
    for y in years_of[c]:
        n = pop[y][c][0]
        m = re.match(r"(.*? \S+?[읍면])(?=\S*(출장|지소))", n)
        par = m and next((k for k, (kn, _) in pop[y].items() if kn == m[1]), None)
        if not par:
            s = snap[y]
            share = s[s.b.isin(s[s.h == c].b) & (s.h != c) & s.h.isin(pop[y]) & (s.h.str[:5] == c[:5])].h
            par = share.mode().iat[0] if len(share) else None
        if par:
            link([c, par], "출장소", y)
            break
    if not par:
        office_alone.append(name_of[c])

# 코드표 연결이 없는 새 코드·사라진 코드(법정동이 통째로 새로 생긴 신도시 등)는 아래에서 검사해 수동 연결
MANUAL = D / "수동연결.csv"  # code1,code2,year,근거
if MANUAL.exists():
    for r in pd.read_csv(MANUAL, dtype=str, encoding="utf-8-sig").itertuples():
        assert r.code1 in nodes and r.code2 in nodes, r
        link([r.code1, r.code2], "수동: " + r.근거, int(r.year))

# 그래도 시작이 늦은 묶음(법정동이 새로 생긴 혁신도시 등): 생기기 전 가장 가까운 경계에서 10% 넘게 겹치는 읍면동이 모체
def first_years():
    g = C.defaultdict(set)
    for x in nodes: g[find(x)].add(x)
    return {k: (min(years_of[c][0] for c in v), v) for k, v in g.items()}


parent = {}


def find(x):
    while parent.setdefault(x, x) != x:
        parent[x] = parent[parent[x]]; x = parent[x]
    return x


for a, b, *_ in edges:
    parent[find(a)] = find(b)
for y0, g in list(first_years().values()):
    old = [d for v, d in VERS if v <= f"{y0 - 1}1231"]
    if y0 == 2008 or not old:
        continue
    for q in [c for c in g if years_of[c][0] == y0]:
        qp = next((d[q] for v, d in VERS if v >= f"{y0}1231" and q in d), None)
        if qp is None:
            continue
        for p, pp in old[-1].items():
            if p in pop[y0 - 1] and p[:5] == q[:5] and pp.intersects(qp) and pp.intersection(qp).area >= 0.10 * qp.area:
                link([p, q], "경계 겹침(이전 판, 모체)", y0)
                parent[find(q)] = find(p)
groups = C.defaultdict(set)
for x in list(parent) + list(nodes):
    groups[find(x)].add(x)
groups = [g & nodes for g in groups.values() if g & nodes]

# uid = 2025년에 가장 인구가 많은 구성 읍면동 코드
uid_of, rep = {}, {}
for g in groups:
    last = max(y for c in g for y in years_of[c])
    cand = [c for c in g if c in pop[last]]
    u = max(cand, key=lambda c: ("출장" not in name_of[c], sum(pop[last][c][1]), c))
    rep[u] = g
    for c in g: uid_of[c] = u

incomplete = {u: sorted({y for c in g for y in years_of[c] if sum(pop[y][c][1])}) for u, g in rep.items()}
incomplete = {u: v for u, v in incomplete.items() if len(v) != len(YEARS)}

if "--debug" in __import__("sys").argv:
    print("uid", len(rep), "미충족", len(incomplete))
    for u, v in incomplete.items():
        print(f"{v[0]}-{v[-1]}", len(v), [(name_of[c].split(" ", 1)[1], c, years_of[c][0], years_of[c][-1]) for c in sorted(rep[u])])
    for g in sorted(rep.values(), key=len, reverse=True)[:10]:
        print(len(g), sorted({name_of[c].split()[-1] for c in g}), C.Counter(w + str(y) for a, b, w, y in edges if a in g).most_common(6))
    print(C.Counter(min(len(g) // 5 * 5, 50) for g in rep.values()))
    print([(v, len(d)) for v, d in VERS])
    raise SystemExit

# ---------- 패널 ----------
sgg_name = {c[:5]: n for c, (n, _) in total[2025].items() if c[2:] != "0" * 8}
sido_name = {c[:2]: n for c, (n, _) in total[2025].items() if c[2:] == "0" * 8}
kind = lambda cs: (lambda s: s.pop() if len(s) == 1 else "혼합" if s else "")({name_of[c][-1] for c in cs if "출장" not in name_of[c]} and
    {{"읍": "읍", "면": "면"}.get(name_of[c][-1], "동") for c in cs if "출장" not in name_of[c]})
rows = []
for u, g in sorted(rep.items()):
    t25, t08 = kind([c for c in g if c in pop[2025]] or g), kind([c for c in g if c in pop[2008]] or g)
    for y in YEARS:
        cs = [c for c in g if c in pop[y]]
        v = [sum(x) for x in zip(*(pop[y][c][1] for c in cs))] if cs else [0] * 42
        rows.append([u, y, u[:2], sido_name[u[:2]], u[:5], sgg_name[u[:5]].removeprefix(sido_name[u[:2]]).strip() or sido_name[u[:2]],
                     pop[2025][u][0].split()[-1], t25, t08, sum("출장" not in name_of[c] for c in cs), sum(v)] + v)
panel = pd.DataFrame(rows, columns="uid year sido_cd sido sigungu_cd sigungu name type_2025 type_2008 n_member N".split() + AGES)

assert (panel[AGES].sum(axis=1) == panel.N).all()
assert (panel[AGES[:21]].sum(axis=1) + panel[AGES[21:]].sum(axis=1) == panel.N).all()
for y, nat, _ in raw_check:
    assert panel.loc[panel.year == y, "N"].sum() == nat, y
panel.to_csv(D / "panel.csv", index=False, encoding="utf-8")

# ---------- 경계·인접 ----------
geo = gpd.read_file(next((D / "경계").glob("*.geojson"))).to_crs(5179)
geo["uid"] = geo.adm_cd2.map(uid_of)
geo_unmatched = sorted(geo[geo.uid.isna()].adm_nm)
dis = geo.dropna(subset=["uid"]).dissolve("uid")[["geometry"]].reset_index()
dis["geometry"] = dis.geometry.make_valid()
buf = dis.copy(); buf["geometry"] = buf.buffer(10)  # shortcut: 10 m 이내면 이웃(경계선 틈 보정). 연륙교·바다 건너는 이웃 아님
j = gpd.sjoin(buf, dis, predicate="intersects")
adj = sorted({tuple(sorted(p)) for p in zip(j.uid_left, j.uid_right) if p[0] != p[1]})
pd.DataFrame(adj, columns=["uid1", "uid2"]).to_csv(D / "adj.csv", index=False)
cen = dis.centroid
ll = cen.to_crs(4326)
pd.DataFrame({"uid": dis.uid, "x": cen.x.round(1), "y": cen.y.round(1), "lon": ll.x.round(6), "lat": ll.y.round(6)}).to_csv(D / "xy.csv", index=False)
no_geo = sorted(set(rep) - set(dis.uid))
isolated = sorted(set(dis.uid) - {u for p in adj for u in p})

# ---------- 경계 조정 의심 ----------
N = panel.pivot(index="uid", columns="year", values="N")
nb = C.defaultdict(set)
for a, b in adj:
    nb[a].add(b); nb[b].add(a)
flags = C.defaultdict(set)
for y in list(YEARS)[1:]:
    d = N[y] - N[y - 1]
    r = d / N[y - 1]
    for u in N.index[(d <= -500) & (r <= -0.10)]:
        for v in nb[u]:
            if v[:5] == u[:5] and r[v] >= 0.10 and 0.7 <= d[v] / -d[u] <= 1.3:
                flags[u].add(y); flags[v].add(y)

# 쌍별 판정(분석/자료/판정.csv): 근거로 실제 변화가 확인된 쌍은 표시를 지우고, 근거를 못 찾은 쌍은 표시한다
for r in pd.read_csv(D / "판정.csv", dtype=str, encoding="utf-8").itertuples():
    y, u, v = int(r.year), uid_of[r.code1], uid_of[r.code2]
    assert u != v, r
    for x in (u, v):
        flags[x].discard(y) if r.판정 == "실제변화" else flags[x].add(y)

comp = []
why = C.defaultdict(set)
for a, b, w, y in edges:
    why[a].add(f"{w}({y})"); why[b].add(f"{w}({y})")
for u, g in sorted(rep.items()):
    for c in sorted(g):
        ys = years_of[c]
        comp.append([u, c, name_of[c], f"{ys[0]}-{ys[-1]}" + ("" if len(ys) == ys[-1] - ys[0] + 1 else "(중간 빔)"),
                     "; ".join(sorted(why[c])) or "단독",
                     "flag_boundary:" + " ".join(map(str, sorted(flags[u]))) if flags[u] else ""])
pd.DataFrame(comp, columns=["uid", "원코드", "이름", "연도범위", "묶은 이유", "flag"]).to_csv(D / "uid_구성.csv", index=False, encoding="utf-8")
panel["flag_boundary"] = [int(y in flags[u]) for u, y in zip(panel.uid, panel.year)]
panel.to_csv(D / "panel.csv", index=False, encoding="utf-8")


# ---------- 보고 ----------
def jumps(series):  # {키: {연도: N}}
    n = [(abs(s[y] / s[y - 1] - 1) > 0.2) for s in series for y in s if y - 1 in s and s[y - 1] > 0 and s[y] > 0]
    return sum(n), len(n)


before = jumps([{y: sum(pop[y][c][1]) for y in years_of[c]} for c in nodes if "출장" not in name_of[c]])
after = jumps([dict(N.loc[u]) for u in N.index])
size = C.Counter(len([c for c in g if "출장" not in name_of[c]]) for g in rep.values())
print("uid", len(rep), "원코드", len(nodes), "| 18년 미충족", len(incomplete))
print("구성 읍면동 수 분포", sorted(size.items()))
print("해마다 (연도, 전국합, 원자료 시군구 불일치)", raw_check)
print("±20% 전", before, "후", after)
print("법정동 승계 못 찾음", dict(unmatched_legal))
print("단독 출장소", office_alone)
print("경계 없는 uid", len(no_geo), [name_of[u] for u in no_geo], "| uid 없는 경계", len(geo_unmatched), geo_unmatched)
print("이웃 없는 uid", len(isolated), "| 인접쌍", len(adj), "| flag uid", sum(bool(v) for v in flags.values()), "flag 행", int(panel.flag_boundary.sum()))
sg = panel[panel.year == 2025].groupby("sigungu_cd").N.sum()
raw_sg = C.Counter()
for c, (n, a) in pop[2025].items(): raw_sg[c[:5]] += sum(a)
print("2025 시군구 합 불일치(uid 기준)", sum(sg.get(k, 0) != v for k, v in raw_sg.items()), "/", len(raw_sg),
      "| 여러 시군구에 걸친 uid", sum(len({c[:5] for c in g if c in pop[2025]}) > 1 for g in rep.values()))
print("\n[큰 묶음]")
for u, g in sorted(rep.items(), key=lambda kv: -len(kv[1]))[:12]:
    print(len(g), name_of[u], sorted({name_of[c].split()[-1] for c in g})[:40])
    print("    이유", C.Counter(w + str(y) for a, b, w, y in edges if a in g).most_common(8))
print("\n[18년 미충족]")
for u, v in incomplete.items():
    print(u, f"{v[0]}-{v[-1]}", len(v), [(name_of[c], years_of[c][0], years_of[c][-1]) for c in rep[u]])
