# 42_revised_docx_add_explore.py
# 목적: 조원의 '논문_수정본_수정반영.pdf'(22쪽, Word 원본 없음)를 Word로 바꾼 뒤,
#       Table 3과 Figure 3에 '홍조 소실 vs 지속 홍조(탐색)' 비교를 추가한다.
# 순서: ① pdf2docx로 PDF → docx 변환 ② Table 3에 탐색 비교 두 줄(남·여) 추가 ③ Figure 3 그림을 탐색 패널이 있는 새 그림으로 교체
#       ④ 본문 3.3의 탐색 문장, Table 3 제목·각주, Figure 3 캡션 수정
# 입력: output/최종발표/논문_수정본_수정반영.pdf, output/final_analysis/11_effects_by_flush.csv·10_interaction_tests.csv,
#       output/final_analysis/fig4_주질문_부질문_forest.png(code/39가 만든 새 Figure 3)
# 출력: output/최종발표/논문_수정본_수정반영_탐색추가.docx
# 실행: python code/42_revised_docx_add_explore.py   (pdf2docx 필요: python -m pip install pdf2docx)
# 주의: PDF → Word 변환이라 쪽 나눔·줄 간격 등 서식이 원본 PDF와 조금 다를 수 있다. 생성형 AI(Claude) 도움으로 작성.

import copy
import csv
import sys
import tempfile
from pathlib import Path

from docx import Document
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.shared import Cm
from pdf2docx import Converter

sys.stdout.reconfigure(encoding="utf-8")
SRC = Path("output/최종발표/논문_수정본_수정반영.pdf")
OUT = Path("output/최종발표/논문_수정본_수정반영_탐색추가.docx")
FIG = Path("output/final_analysis/fig4_주질문_부질문_forest.png")
FA = Path("output/final_analysis")


def rd(p):
    with open(p, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


eff, tst = rd(FA / "11_effects_by_flush.csv"), rd(FA / "10_interaction_tests.csv")
AN = {"Crude": "비교: 보정 없음", "Model 2": "주분석", "Model 3": "추가 보정: M3S"}


def ratio(an, s):
    r = next(x for x in eff if x["분석"] == an and x["성별"] == s and x["홍조이력"] == "홍조 소실 ÷ 지속 홍조" and "OR의 비" in x["음주"])
    return f'{float(r["추정치"]):.2f} ({float(r["CI하한"]):.2f}–{float(r["CI상한"]):.2f})', "10명" in r["비고"]


def pval(an, s):
    r = next(x for x in tst if x["분석"] == an and x["질문"].startswith("부질문 1(탐색)") and x["대상"] == s)
    p = float(r["p"])
    return ("<0.001" if p < 0.001 else f"{p:.3f}") + ("*" if p < 0.05 else ""), "10명" in r["비고"]


# ① 변환
tmp = Path(tempfile.gettempdir()) / "knhanes_revised_converted.docx"
cv = Converter(str(SRC)); cv.convert(str(tmp)); cv.close()
doc = Document(str(tmp))


def set_text(par, text):                     # 첫 run의 서식을 살리고 글자만 바꾼다
    runs = par.runs
    if not runs:
        par.add_run(text); return
    runs[0].text = text
    for r in runs[1:]:
        r.text = ""


def find_par(start):
    return next(p for p in doc.paragraphs if p.text.strip().startswith(start))


# ② Table 3: 머리줄이 '비교 / 성별 / OR 의 비: Crude …'인 표
t3 = next(t for t in doc.tables if t.rows[0].cells[0].text.strip() == "비교" and "OR" in t.rows[0].cells[2].text)
assert len(t3.rows) == 5, "Table 3의 줄 수가 예상(머리줄 + 4줄)과 다릅니다."
for s, lab in [("남자", "남"), ("여자", "여")]:
    vals = []
    for m in ["Crude", "Model 2", "Model 3"]:
        v, few = ratio(AN[m], s)
        vals.append("†" if few else v)
    ps = []
    for m in ["Crude", "Model 2", "Model 3"]:
        v, few = pval(AN[m], s)
        ps.append("†" if few else v)       # 조원 판처럼 사례 10명 미만이면 p도 †만 적는다
    row = [f"홍조 소실 vs 지속 홍조(탐색)", lab] + vals + ps
    new_tr = copy.deepcopy(t3.rows[-1]._tr)  # 마지막 줄 서식을 그대로 복사
    t3._tbl.append(new_tr)
    for c, txt in zip(t3.rows[-1].cells, row):
        set_text(c.paragraphs[0], txt)
        for extra in c.paragraphs[1:]:
            set_text(extra, "")

# ④ 제목·각주·본문·캡션
set_text(find_par("Table 3."), "Table 3. 홍조 이력에 따른 효과수정: 오즈비의 비와 교호작용 p")
note = find_par("곱셈 척도 교호작용 항의 Wald 검정")
set_text(note, "OR 의 비 = 비교하는 홍조군의 OR ÷ 기준 홍조군의 OR(주질문·부질문의 기준은 비홍조군, 탐색 비교의 기준은 지속 홍조군). " + note.text)
m_ratio, _ = ratio(AN["Model 2"], "남자")
m_p, _ = pval(AN["Model 2"], "남자")
body = next(p for p in doc.paragraphs if "(탐색, p = " in p.text)
set_text(body, body.text.replace("(탐색, p = ", f"(탐색, OR 의 비 {m_ratio}, p = "))
cap = find_par("Figure 3.")
set_text(cap, cap.text.replace("Figure 3. 주질문·부질문의 오즈비의 비 포레스트 플롯",
                               "Figure 3. 주질문(지속 홍조 vs 비홍조), 부질문(홍조 소실 vs 비홍조), 탐색 비교(홍조 소실 vs 지속 홍조)의 오즈비의 비 포레스트 플롯"))

# ③ Figure 3 그림 교체: 캡션 바로 앞의 그림 문단
pars = doc.paragraphs
ci = next(i for i, p in enumerate(pars) if p.text.strip().startswith("Figure 3."))
pi = next(i for i in range(ci - 1, -1, -1) if pars[i]._p.xpath(".//pic:pic"))
fig_par = pars[pi]
for r in list(fig_par.runs):
    if r._r.xpath(".//pic:pic"):
        r._r.getparent().remove(r._r)
# 변환본은 원래 그림 위치에 맞춘 왼쪽 들여쓰기가 남아 있어 새 그림이 오른쪽으로 밀린다 → 들여쓰기를 없애고 가운데 정렬,
# 폭은 그 쪽의 본문 폭(쪽 폭 − 좌우 여백)에 맞춘다 [2026-11-30]
pf = fig_par.paragraph_format
pf.left_indent = pf.right_indent = pf.first_line_indent = Cm(0)
fig_par.alignment = WD_ALIGN_PARAGRAPH.CENTER
sec = next(s for s in doc.sections)                       # 모든 구역의 쪽 폭·여백이 거의 같다(본문 폭 약 15.6 cm)
text_w = min(s.page_width - s.left_margin - s.right_margin for s in doc.sections)
fig_par.add_run().add_picture(str(FIG), width=text_w)

doc.save(str(OUT))
print("저장:", OUT, "| Table 3 줄 수:", len(t3.rows), "| 남 탐색 OR의 비(Model 2):", m_ratio, "p =", m_p)
