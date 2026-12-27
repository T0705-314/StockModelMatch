"""Build the offline HTML report and a static GitHub overview from the original tables."""
import csv
from html import escape
import json
from pathlib import Path
from statistics import mean

ROOT = Path(__file__).resolve().parents[1]
DOCS = ROOT / "docs"


def load_table(name):
    with (ROOT / "reference" / (name + ".csv")).open(encoding="utf-8") as fp:
        rows = list(csv.DictReader(fp))
    for row in rows:
        for key, value in row.items():
            if key in {"name", "ts_code", "best", "model", "recommended"}:
                row[key] = escape(value)
            else:
                row[key] = float(value)
    return rows


def overview(data):
    selection = data["selection"]
    validation = data["validation"]
    order = ["RF", "LR", "XGB"]
    hits = sum(r[r["recommended"]] == max(r[m] for m in order) for r in validation)
    recommended = mean(r[r["recommended"]] for r in validation)
    top_fixed = max(mean(r[m] for r in validation) for m in order)
    assert hits == 9 and abs(recommended - 0.66) < 1e-10
    parts = ['''<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1080 394" role="img">
<title>40 只股票的模型对比与 15 只验证股的选模结果</title>
<rect width="1080" height="394" rx="20" fill="#f0f6f5"/>
<g font-family="Microsoft YaHei, PingFang SC, Noto Sans CJK SC, sans-serif" fill="#143444">
<text x="42" y="54" font-weight="bold" font-size="25">开发样本　40 只股票</text>
<text x="42" y="98" font-size="18" fill="#496672">模型</text>
<text x="206" y="98" font-size="18" fill="#496672">最佳标签数</text>
<text x="567" y="98" font-size="18" fill="#496672" text-anchor="end">平均准确率</text>
<line x1="42" x2="567" y1="121" y2="121" stroke="#c3d8d5"/>''']
    for i, label in enumerate(["随机森林", "逻辑回归", "XGBoost"]):
        model = order[i]
        wins = sum(r["best"] == model for r in selection)
        accuracy = mean(r[model] for r in selection)
        y = 167 + i * 63
        color = "#007569" if i == 0 else "#7194a2"
        parts.append(f'''<text x="42" y="{y}" font-size="22">{label}</text>
<rect x="206" y="{y-16}" width="185" height="15" rx="4" fill="#dce9e7"/>
<rect x="206" y="{y-16}" width="{wins*185/40}" height="15" rx="4" fill="{color}"/>
<text x="430" y="{y}" text-anchor="end" font-size="22" font-weight="bold">{wins}</text>
<text x="567" y="{y}" text-anchor="end" font-size="22" font-weight="bold"
fill="{'#007569' if i == 1 else '#143444'}">{accuracy:.2%}</text>''')
    parts.append(f'''<text x="42" y="355" font-size="17" fill="#496672">按论文表 8 统计，胜出次数与平均准确率的排序不同。</text>
<rect x="614" y="20" width="446" height="354" rx="15" fill="#103f48"/>
<g fill="#fff"><text x="648" y="67" font-size="24" font-weight="bold">独立验证　15 只股票</text>
<text x="645" y="151" font-size="64" font-weight="bold">{hits} / 15</text>
<text x="648" y="190" fill="#bfe7df" font-size="18">选中该股最优模型，含 1 只并列</text>
<line x1="648" x2="1023" y1="218" y2="218" stroke="#51777b"/>
<text x="648" y="260" font-size="18">推荐方案</text><text x="1023" y="260" font-size="23" text-anchor="end">{recommended:.2%}</text>
<text x="648" y="302" font-size="18">固定模型最高均值</text><text x="1023" y="302" font-size="23" text-anchor="end">{top_fixed:.3%}</text>
<text x="648" y="348" fill="#bfe7df" font-size="16">按论文表 11 的逐股分类准确率等权复算</text>
</g></g></svg>''')
    return "\n".join(parts)


def main():
    data = {name: load_table(name) for name in ["selection", "validation", "index"]}
    assert [len(rows) for rows in data.values()] == [40, 15, 3]
    template = Path(__file__).with_name("report_template.html").read_text(encoding="utf-8")
    payload = json.dumps(data, ensure_ascii=False, separators=(",", ":"), allow_nan=False)
    DOCS.mkdir(exist_ok=True)
    (DOCS / "report.html").write_text(template.replace("__DATA__", payload), encoding="utf-8", newline="\n")
    (DOCS / "overview.svg").write_text(overview(data) + "\n", encoding="utf-8", newline="\n")


if __name__ == "__main__":
    main()
