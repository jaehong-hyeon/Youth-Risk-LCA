"""포트폴리오 정리 시 추가한 독립 검산. Python 3, numpy, openpyxl 필요."""
import argparse
import csv
from pathlib import Path

import numpy as np
from openpyxl import load_workbook

GAMBLING = ["Q8", "Q8_N2", "Q8_N3", "Q8_N4", "Q8_N5"]
FIELDS = ["DM3", "Q2", *GAMBLING, "Q18", "Q20", "Q4_N7", "Q7",
          "Q7_N2", "Q4_N3", "Q22", "Q22_N2", "Q23_N3"]
# 정렬 기준은 계층에 배정된 사람 수. 결과변수를 적합에 사용하지 않는다.
EXPECTED = [(112, 13, 74), (917, 4, 698), (945, 8, 687), (8721, 12, 6358)]
METRICS = {2: (47654.84, 47778.55), 3: (46894.64, 47083.85), 4: (46641.50, 46896.22)}


def read_data(path):
    book = load_workbook(path, read_only=True, data_only=True)
    try:
        rows = book["데이터"].values
        header = next(rows)
        columns = [header.index(name) for name in FIELDS]
        records = []
        for row_id, row in enumerate(rows, start=2):
            grade = str(row[columns[0]]).strip()
            if row_id == 2 and "학교급" in grade:
                continue
            if grade not in ("1", "2", "3"):
                raise ValueError(f"학교급 확인 필요, 엑셀 {row_id}행")
            if grade == "1":
                continue
            record = [int(row[i]) for i in columns[1:]]
            if not set(record) <= {1, 2}:
                raise ValueError(f"응답 코드 확인 필요, 엑셀 {row_id}행")
            records.append(record)
    finally:
        book.close()
    yes = dict(zip(FIELDS[1:], (np.asarray(records) == 1).T))
    x = np.column_stack([
        yes["Q2"], np.logical_or.reduce([yes[name] for name in GAMBLING]),
        yes["Q18"], yes["Q20"], yes["Q4_N7"], yes["Q7"], yes["Q7_N2"], yes["Q4_N3"]
    ]).astype(float)
    y = np.column_stack([yes["Q22"] | yes["Q22_N2"], yes["Q23_N3"]])
    return x, y


def fit(x, k):
    # 같은 응답 패턴은 한 번만 계산하고 해당 패턴의 빈도를 곱해 EM을 갱신한다.
    patterns, index, weights = np.unique(x, axis=0, return_inverse=True, return_counts=True)
    rng = np.random.default_rng(123)
    best = None
    for _ in range(20):
        prob = rng.uniform(.02, .98, (x.shape[1], k))
        share = np.full(k, 1 / k)
        last = -np.inf
        for _ in range(3000):
            prob = np.clip(prob, 1e-14, 1 - 1e-14)
            log_cond = patterns @ np.log(prob) + (1 - patterns) @ np.log1p(-prob)
            joint = np.exp(log_cond) * share
            marginal = joint.sum(axis=1)
            ll = weights @ np.log(marginal)
            if abs(ll - last) < 1e-10:
                if best is None or ll > best[0]:
                    best = ll, prob.T.copy(), joint.argmax(axis=1)[index.ravel()]
                break
            last = ll
            mass = (weights / marginal)[:, None] * joint
            share = mass.sum(axis=0) / len(x)
            prob = (patterns.T @ mass) / mass.sum(axis=0)
    if best is None:
        raise RuntimeError(f"{k}계층 모형 수렴 실패")
    return best


def main(path):
    x, y = read_data(path)
    print("중·고등학생 표본", len(x))
    for k in range(2, 5):
        ll, profiles, labels = fit(x, k)
        params = k * (x.shape[1] + 1) - 1
        pair = -2 * ll + np.array([2, np.log(len(x))]) * params
        print(f"{k}계층 AIC {pair[0]:.2f}  BIC {pair[1]:.2f}")
        if not np.allclose(pair, METRICS[k], atol=.005, rtol=0):
            raise ValueError("보고서의 적합도와 불일치")
    order = np.argsort(np.bincount(labels))
    counts = [(int(sum(labels == i)), *map(int, y[labels == i].sum(axis=0))) for i in order]
    if counts != EXPECTED:
        raise ValueError("보고서의 집계표와 불일치")
    dest = Path("outputs")
    dest.mkdir(exist_ok=True)
    with (dest / "independent_profiles.csv").open("w", newline="", encoding="utf-8") as f:
        writer = csv.writer(f)
        writer.writerow(["n", "use", "education", "adult_content", "gambling", "alcohol",
                         "smoking", "anonymous_app", "personal_request", "personal_provide", "random_chat"])
        for group, row in zip(order, counts):
            writer.writerow([*row, *profiles[group]])
    print("적합도와 두 교차표가 보고서와 일치합니다.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("xlsx", type=Path)
    main(parser.parse_args().xlsx)
