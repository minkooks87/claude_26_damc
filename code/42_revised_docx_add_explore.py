# 42_revised_docx_add_explore.py
# 목적: 조원의 '논문_수정본_수정반영.pdf'(22쪽, Word 원본 없음)를 Word로 바꾼 뒤,
#       Table 3과 Figure 3에 '홍조 소실 vs 지속 홍조(탐색)' 비교를 추가한다.
# 순서: ① pdf2docx로 PDF → docx 변환 ② Table 3에 탐색 비교 두 줄(남·여) 추가 ③ Figure 3 그림을 탐색 패널이 있는 새 그림으로 교체
#       ④ 본문 3.3의 탐색 문장, Table 3 제목·각주, Figure 3 캡션 수정
# 입력: output/최종발표/논문_수정본_수정반영.pdf, output/final_analysis/11_effects_by_flush.csv·10_interaction_tests.csv,
#       output/final_analysis/fig4_주질문_부질문_forest.png(code/39가 만든 새 Figure 3)
# 출력: output/최종발표/논문_수정본_수정반영_탐색추가.docx
# 실행: python code/42_revised_docx_add_explore.py   (pdf2docx 필요: python -m pip install pdf2docx)
# 2026-11-30 개정(김준현 요청): 주 모형을 Model 2 → Model 3로 바꿈. ⑤단계에서 초록·결과·고찰·결론 문장, 표 2·3 머리글, 표 4(민감도)와
#       부록 표 S5 값, Figure 2·3 그림을 Model 3 기준으로 고친다. 숫자는 결과 파일에서 읽는다.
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
FIG2 = Path("output/final_analysis/fig1_고요산혈증_OR_홍조이력별_논문표기.png")   # Figure 2(주 모형 M3S, 논문 표기)
GCRIT = Path("Result/2026-11-18_ptest_전체표_조건과p.csv")
FA = Path("output/final_analysis")


def rd(p):
    with open(p, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


eff, tst = rd(FA / "11_effects_by_flush.csv"), rd(FA / "10_interaction_tests.csv")
AN = {"Crude": "비교: 보정 없음", "Model 2": "비교: M2S", "Model 3": "주분석"}   # 2026-11-30: 주 모형 = Model 3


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
m_ratio, _ = ratio(AN["Model 3"], "남자")
m_p, _ = pval(AN["Model 3"], "남자")
# 3.3절 본문의 탐색 문장은 ⑤단계에서 3.3절 전체를 Model 3 기준으로 다시 쓰면서 넣는다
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

# ⑤ 주 모형 Model 3 반영 [2026-11-30]
from docx.oxml.ns import qn
from docx.shared import Emu


def E(an, s, g):                               # 고음주 OR(95% CI)
    r = next(x for x in eff if x["분석"] == an and x["성별"] == s and x["홍조이력"] == g and x["음주"] == "고음주")
    return f'{float(r["추정치"]):.2f} ({float(r["CI하한"]):.2f}–{float(r["CI상한"]):.2f})'


def RT(an, s, g):                              # OR의 비(95% CI). g = '지속 홍조' 등(비홍조 대비) 또는 '홍조 소실 ÷ 지속 홍조'
    gname = g if "÷" in g else f"{g} ÷ 비홍조"
    r = next(x for x in eff if x["분석"] == an and x["성별"] == s and x["홍조이력"] == gname and "OR의 비" in x["음주"])
    return r


def RC(an, s, g):
    r = RT(an, s, g)
    return f'{float(r["추정치"]):.2f} ({float(r["CI하한"]):.2f}–{float(r["CI상한"]):.2f})'


def RV(an, s, g):
    return f'{float(RT(an, s, g)["추정치"]):.2f}'


def PV(an, q, s):                              # q: 주질문 · 부질문 1: · 탐색
    r = next(x for x in tst if x["분석"] == an and x["질문"].startswith(q) and x["대상"] == s)
    return float(r["p"])


def F(p):
    return "<0.001" if p < 0.001 else f"{p:.3f}"


M, M2, SENS = AN["Model 3"], AN["Model 2"], ["민감도: 1잔 8 g", "민감도: 1잔 10 g", "민감도: 대푯값 전체 하한(L)", "민감도: 대푯값 전체 상한(U)"]
Q1, Q2, Q3 = "주질문", "부질문 1:", "부질문 1(탐색)"
sm_p = [PV(a, Q1, "남자") for a in SENS]; ss_p = [PV(a, Q2, "남자") for a in SENS]
sm_r = [float(RT(a, "남자", "지속 홍조")["추정치"]) for a in SENS]; ss_r = [float(RT(a, "남자", "홍조 소실")["추정치"]) for a in SENS]
KO_N = {0: "어느 분석에서도", 1: "한 분석에서", 2: "두 분석에서", 3: "세 분석에서", 4: "네 분석 모두에서"}
n_sm, n_ss = sum(p < 0.05 for p in sm_p), sum(p < 0.05 for p in ss_p)


def par_of(start):
    return next(p for p in doc.paragraphs if p.text.strip().startswith(start))


def set_body(par, text):                       # 굵은 머리말(예: '결과:')은 살리고 나머지 글자만 바꾼다
    runs = par.runs
    if len(runs) >= 2 and runs[0].bold and runs[0].text.strip().endswith((":", ".")):
        runs[1].text = text
        for r in runs[2:]:
            r.text = ""
    else:
        set_text(par, text)


def drop(par):                                 # PDF 줄바꿈으로 나뉜 이어지는 문단을 지운다(구역 설정이 있으면 글자만 지움)
    if par._p.xpath(".//w:sectPr"):
        set_text(par, "")
    else:
        par._p.getparent().remove(par._p)


def sub(par, old, new):
    assert old in par.text, f"문구를 찾지 못함: {old[:40]}"
    runs = par.runs
    hit = next((r for r in runs if old in r.text), None)
    if hit is not None:
        hit.text = hit.text.replace(old, new)
    else:
        set_body(par, par.text.split(runs[0].text, 1)[1] if runs[0].bold else par.text)
        sub(par, old, new)


pm, pl, pf = PV(M, Q1, "남자"), PV(M, Q2, "남자"), PV(M, Q1, "여자")
# 초록
set_body(par_of("결과:"), f" 남성 비홍조군에서 적정 음주 초과와 고요산혈증은 연관되지 않았다(OR {E(M, '남자', '비홍조').split(' ')[0]}). 지속 홍조군의 OR은 비홍조군의 {RV(M, '남자', '지속 홍조')}배(95% 신뢰구간 {RC(M, '남자', '지속 홍조').split('(')[1][:-1]}, p = {F(pm)}), 홍조 소실군은 {RV(M, '남자', '홍조 소실')}배(95% 신뢰구간 {RC(M, '남자', '홍조 소실').split('(')[1][:-1]}, p = {F(pl)})로 두 군 모두 유의하게 컸으며, 네 가지 민감도 분석에서도 같은 방향이었다. 여성은 홍조 이력에 따른 차이가 없었다(OR 의 비 {RV(M, '여자', '지속 홍조')}, p = {F(pf)}). ")
set_body(par_of("결론:"), " 처음 술을 마실 때 홍조가 있었던 남성은 현재 홍조가 계속되든(지속 홍조) 사라졌든(홍조 소실) 적정 음주 초과와 고요산혈증의 연관이 비홍조군보다 컸다. 지속 홍조군의 차이는 p 값이 경계 근처였고, 홍조 소실군의 차이는 여러 민감도 분석에서도 일관되었다. 음주 상담에서 현재 홍조뿐 아니라 과거 홍조 이력도 함께 확인할 필요가 있으며, ALDH2 유전자형과 종단 자료를 이용한 후속 연구로 확인해야 한다. ")
set_body(par_of("Results:"), f" In men, drinking above the limit was not associated with hyperuricemia in never flushers (OR {E(M, '남자', '비홍조').split(' ')[0]}). Compared with never flushers, the OR was {RV(M, '남자', '지속 홍조')} times higher in persistent flushers (95% CI {RC(M, '남자', '지속 홍조').split('(')[1][:-1]}, P = {F(pm)}) and {RV(M, '남자', '홍조 소실')} times higher in former flushers (95% CI {RC(M, '남자', '홍조 소실').split('(')[1][:-1]}, P = {F(pl)}), with the same direction in four sensitivity analyses. In women, the association did not differ by flushing history (ratio of ORs {RV(M, '여자', '지속 홍조')}, P = {F(pf)}). ")
set_body(par_of("Conclusions:"), " In men with a history of flushing, whether persistent or lost, the association between drinking above the moderate limit and hyperuricemia was stronger than in never flushers. The difference was of borderline significance for persistent flushers and consistent across sensitivity analyses for former flushers. Asking about past as well as current flushing may be useful in alcohol counseling, and these findings should be confirmed with ALDH2 genotype and longitudinal data. ")
# 2.2 보정변수, 2.3, 2.5
pv = par_of("보정변수.")
sub(pv, "주 모형(Model 2)은 연령", "Model 2 는 연령")
sub(pv, "체질량지수(HE_BMI), 고혈압", "주 모형(Model 3)은 Model 2 에 체질량지수(HE_BMI), 고혈압")
sub(pv, "계산)은 음주와 고요산혈증 사이의 매개변수일 수 있어 추가 보정 모형(Model 3)에만 넣었다.",
    "계산)을 더하였다. 이 네 변수는 고요산혈증과 밀접하게 관련된 대사 요인이어서[20] 주 모형에 포함하였고, 음주와 고요산혈증 사이의 매개변수일 가능성도 있어 이를 뺀 Model 2 의 결과를 함께 제시하였다.")
sub(par_of("보정변수를 넣지 않은 모형(Crude)"), "보정변수를 넣지 않은 모형(Crude), 주 모형(Model 2), 대사 관련 변수를 더한 Model 3 의 세 가지로",
    "보정변수를 넣지 않은 모형(Crude), Model 2, 대사 관련 변수를 더한 주 모형(Model 3)의 세 가지로")
sub(par_of("음주 기준, 1잔의 알코올 양"), "검토한 뒤(2026년 11월 16–23일) 확정하였다.", "검토한 뒤 확정하였다.")
# 3.2
sub(par_of("남성 비홍조군에서는 적정 음주 이내와 초과의"),
    "주 모형에서 남성 비홍조군의 적정 음주 초과 OR 은 1.06 (0.85–1.31)로 유의한 연관이 관찰되지 않았고, 지속 홍조군은 1.53 (1.02–2.30), 홍조 소실군은 2.10 (1.13–3.91)이었다(Figure 2). 여성은 비홍조군 1.65 (1.13–2.40), 지속 홍조군 1.66 (0.88–3.16)였고",
    f"주 모형에서 남성 비홍조군의 적정 음주 초과 OR 은 {E(M, '남자', '비홍조')}로 유의한 연관이 관찰되지 않았고, 지속 홍조군은 {E(M, '남자', '지속 홍조')}, 홍조 소실군은 {E(M, '남자', '홍조 소실')}이었다(Figure 2). 여성은 비홍조군 {E(M, '여자', '비홍조')}, 지속 홍조군 {E(M, '여자', '지속 홍조')}였고")
# 3.3 (PDF 줄바꿈으로 두 문단에 나뉘어 있어 앞 문단에 모으고 뒤 문단을 지운다)
p33a, p33b = par_of("남성 지속 홍조군의 OR 은 비홍조군의"), par_of("매개변수일 수 있어 참고로만 해석하였다.")
set_text(p33a, f"남성 지속 홍조군의 OR 은 비홍조군의 {RV(M, '남자', '지속 홍조')} 배였고(OR 의 비 {RC(M, '남자', '지속 홍조')}, 주질문 p = {F(pm)}), 남성 홍조 소실군의 OR은 비홍조군의 {RV(M, '남자', '홍조 소실')}배였다(OR의 비 {RC(M, '남자', '홍조 소실')}, 부질문 p = {F(pl)}). 여성은 지속 홍조군과 비홍조군의 OR 이 비슷하였다(OR 의 비 {RC(M, '여자', '지속 홍조')}, p = {F(pf)}). 대사 변수를 보정하지 않은 Model 2 에서도 남성의 OR 의 비는 같은 방향이었다(주질문 {RC(M2, '남자', '지속 홍조')}, p = {F(PV(M2, Q1, '남자'))}; 부질문 {RC(M2, '남자', '홍조 소실')}, p = {F(PV(M2, Q2, '남자'))}). 남성 홍조 소실군과 지속 홍조군 사이의 차이는 유의하지 않았다(탐색, OR 의 비 {RC(M, '남자', '홍조 소실 ÷ 지속 홍조')}, p = {F(PV(M, Q3, '남자'))})(Table 3, Figure 3). ")
drop(p33b)
# 표 2·3 머리글
t2 = next(t for t in doc.tables if any("Model 2(주 모형)" in c.text for c in t.rows[0].cells))
for c in t2.rows[0].cells:
    if c.text.strip() == "Model 2(주 모형)":
        set_text(c.paragraphs[0], "Model 2")
    elif c.text.strip() == "Model 3":
        set_text(c.paragraphs[0], "Model 3(주 모형)")
for c in t3.rows[0].cells:
    if c.text.strip() in ("OR 의 비: Model 3", "p: Model 3"):
        set_text(c.paragraphs[0], c.text.strip() + "(주 모형)")
sub(par_of("Figure 3."), "빨간색이 주 모형(Model 2)이다.", "빨간색이 주 모형(Model 3)이다.")
# 3.4 민감도 + 표 4
set_text(par_of("1 잔의 알코올 양과 음주 대푯값을 바꾼 네 분석에서"),
         f"1 잔의 알코올 양과 음주 대푯값을 바꾼 네 분석에서 남성의 OR 의 비는 지속 홍조군 {min(sm_r):.2f}–{max(sm_r):.2f}, 홍조 소실군 {min(ss_r):.2f}–{max(ss_r):.2f}로 주분석({RC(M, '남자', '지속 홍조')}, {RC(M, '남자', '홍조 소실')})과 비슷하였다(Table 4, Figure 3). 부질문 p 는 {min(ss_p):.3f}–{max(ss_p):.3f}로 {KO_N[n_ss]} 0.05 미만이었고, 주질문 p 는 {min(sm_p):.3f}–{max(sm_p):.3f}로 {KO_N[n_sm]} 0.05 미만이었다. 여성 주질문의 결과는 모든 민감도 분석에서 주분석과 같았다. ")
sub(par_of("Table 4."), "(고요산혈증, Model 2)", "(고요산혈증, Model 3)")
t4 = next(t for t in doc.tables if t.rows[0].cells[0].text.strip() == "분석" and "주질문" in t.rows[0].cells[1].text)
star = lambda p: F(p) + ("*" if p < 0.05 else "")
for row, an in zip(t4.rows[1:], [M] + SENS):
    vals = [RC(an, "남자", "지속 홍조"), star(PV(an, Q1, "남자")), RC(an, "남자", "홍조 소실"), star(PV(an, Q2, "남자")),
            RC(an, "여자", "지속 홍조"), star(PV(an, Q1, "여자"))]
    for c, v in zip(row.cells[1:], vals):
        set_text(c.paragraphs[0], v)
# 4.1
set_text(par_of("한국 성인 음주자를 대표하는 표본에서"),
         f"한국 성인 음주자를 대표하는 표본에서, 처음 술을 마실 때 홍조가 있었던 남성은 현재 홍조가 계속되는 지속 홍조군(주질문, OR 의 비 {RC(M, '남자', '지속 홍조')})과 홍조가 사라진 홍조 소실군(부질문, OR 의 비 {RC(M, '남자', '홍조 소실')}) 모두 적정 음주 초과와 고요산혈증의 연관이 비홍조군보다 컸다. 홍조 소실군의 크기는 1 잔의 알코올 양과 음주 대푯값을 바꾸어도 비슷하게 유지되었고, 지속 홍조군도 모든 민감도 분석에서 같은 방향이었으나 p 값은 0.05 경계 근처였다. 여성은 비홍조군에서도 적정 음주 초과와 고요산혈증이 연관되었고, 홍조 이력에 따른 차이는 뚜렷하지 않았다. ")
# 4.2, 4.3, 4.4
sub(par_of("반면 역학 연구에서는"), "적정 음주 초과 OR(지속 홍조 1.53, 홍조 소실 2.10)이 비홍조군(1.06)보다",
    f"적정 음주 초과 OR(지속 홍조 {E(M, '남자', '지속 홍조').split(' ')[0]}, 홍조 소실 {E(M, '남자', '홍조 소실').split(' ')[0]})이 비홍조군({E(M, '남자', '비홍조').split(' ')[0]})보다")
p43 = par_of("건강검진 남성을 대상으로 한 선행연구는")
sub(p43, "본 연구의 남성 지속 홍조군도 같은 방향이었으나, 전국 표본에서 통계적으로 유의한 차이를 확인하지는 못하였다.",
    f"본 연구의 남성 지속 홍조군도 같은 방향이었다(OR 의 비 {RC(M, '남자', '지속 홍조')}).")
sub(p43, "홍조에 따른 효과수정이 있더라도 크기가 작으면 현재 표본 크기로는 검출하기 어렵다. 특히 지속 홍조군은 술을 적게 마셔 남성 적정 음주 초과자가 194명(사례 44명)에 그쳤다.",
    "다만 지속 홍조군은 술을 적게 마셔 남성 적정 음주 초과자가 194명(사례 44명)에 그쳐 추정의 정밀도가 낮았다.")
p44 = par_of("여성은 비홍조군에서도 적정 음주 초과와")
sub(p44, "(OR 1.65 (1.13–2.40))", f"(OR {E(M, '여자', '비홍조')})")
sub(p44, "신뢰구간이 넓으므로(0.47–2.16)", f"신뢰구간이 넓으므로({RC(M, '여자', '지속 홍조').split('(')[1][:-1]})")
sub(p44, "남성의 추정치(1.45)", f"남성의 추정치({RV(M, '남자', '지속 홍조')})")
# 4.5 강점·한계
sub(par_of("재현성을 확인하여 분석의 정확성을 점검하였으며"), "보정변수는 추정치의 변화가 아니라 선행 근거와 인과 구조를 바탕으로 선정하였다.", "보정변수는 선행 근거를 바탕으로 선정하였다.")
p45 = par_of("셋째, 분석 조건은 여러 기준의 결과를 검토한 뒤")
sub(p45, "남성 홍조 소실군의 결과는 민감도 분석에서도 OR의 비의 방향과 크기가 일관되었으나, 유의성은 경계 수준이었고 소실군의 규모(남성 341 명, 여성 236 명)도 크지 않았다. 따라서 이 결과는 후속 연구로 확인할 가설로 보는 것이 적절하다.",
    f"남성 지속 홍조군의 결과는 민감도 분석에서도 OR의 비의 방향이 일관되었으나 p 값은 경계 수준이었고, 홍조 소실군은 규모(남성 341 명, 여성 236 명)가 크지 않았다. 따라서 이 결과는 후속 연구로 확인할 가설로 보는 것이 적절하다. 주 모형에 넣은 체질량지수, 고혈압, 당뇨병, eGFR 은 음주와 고요산혈증 사이의 매개변수일 수 있으나, 이를 뺀 Model 2 에서도 OR 의 비의 방향은 같았다(주질문 {RV(M2, '남자', '지속 홍조')}, 부질문 {RV(M2, '남자', '홍조 소실')}).")
# 4.6
set_text(par_of("홍조가 사라진 남성에서 음주와 고요산혈증의 연관이"),
         "처음 술을 마실 때 홍조가 있었던 남성에서 음주와 고요산혈증의 연관이 비홍조군보다 컸다는 결과는, 홍조라는 경고 반응이 지금은 사라진 사람도 음주의 영향에서 자유롭지 않을 가능성을 보여 준다. 따라서 음주 상담에서 현재 홍조뿐 아니라 과거 홍조 이력도 함께 확인하는 것이 도움이 될 수 있으며, ALDH2 유전자형 정보와 반복 측정 자료를 이용한 종단 연구로 이를 확인할 필요가 있다. ")
# 5. 결론 (PDF 줄바꿈으로 다섯 문단에 나뉘어 있음)
c0 = par_of("국민건강영양조사 2019–2021 년 성인 음주자에서")
rest = [par_of(x) for x in ("비 1.99 (1.02–3.88), p = 0.043)", "유지되었다. 주질문인 지속 홍조군도", "따른 차이가 없었다. 이 결과는", "보여 주며, ALDH2 유전자형과 반복 측정")]
set_text(c0, f"국민건강영양조사 2019–2021 년 성인 음주자에서, 처음 술을 마실 때 얼굴이 붉어졌던 남성은 지금도 붉어지는 지속 홍조군(OR 의 비 {RC(M, '남자', '지속 홍조')}, p = {F(pm)})과 지금은 붉어지지 않는 홍조 소실군(OR 의 비 {RC(M, '남자', '홍조 소실')}, p = {F(pl)}) 모두 적정 음주 초과와 고요산혈증의 연관이 비홍조군보다 컸다. 홍조 소실군의 결과는 1잔의 알코올 양과 음주량 계산 방식을 바꾸어도 일관되었고, 여성에서는 홍조 이력에 따른 차이가 없었다. 이 결과는 음주 상담에서 현재 홍조뿐 아니라 과거 홍조 이력도 함께 확인할 필요성을 보여 주며, ALDH2 유전자형과 반복 측정 자료를 이용한 후속 연구로 확인해야 한다. ")
for x in rest:
    drop(x)
# 부록 표 S5: 주 모형(M3S) 보정 묶음의 p로 바꾼다
gc = {x["기준"][:3]: x for x in rd(GCRIT) if x["단계"] == "G" and x["보정묶음"] == "M3S" and x["결과변수"].startswith("고요산")}
clean = lambda v: (v.replace("*", "").replace("†", "") + " †") if "†" in v else v
t5 = next(t for t in doc.tables if t.rows[0].cells[0].text.strip() == "번호")
for row in t5.rows[1:]:
    k = row.cells[0].text.strip()
    x = gc[k]
    for c, v in zip(row.cells[3:7], [x["주 남"], x["부1 남"], x["주 여"], x["부1 여"]]):
        set_text(c.paragraphs[0], clean(v))
sub(par_of("Supplementary Table S5."), "(고요산혈증, 흡연 3 범주 보정 모형)", "(고요산혈증, 주 모형인 Model 3 보정)")
# Figure 2 그림 교체(원래 그림 폭 그대로)
pars = doc.paragraphs
ci2 = next(i for i, p in enumerate(pars) if p.text.strip().startswith("Figure 2."))
pi2 = next(i for i in range(ci2 - 1, -1, -1) if pars[i]._p.xpath(".//pic:pic"))
f2p = pars[pi2]
cx = int(f2p._p.xpath(".//wp:extent")[0].get("cx"))
for r in list(f2p.runs):
    if r._r.xpath(".//pic:pic"):
        r._r.getparent().remove(r._r)
f2p.add_run().add_picture(str(FIG2), width=Emu(cx))

doc.save(str(OUT))
print("저장:", OUT, "| Table 3 줄 수:", len(t3.rows), "| 남 탐색 OR의 비(Model 3):", m_ratio, "p =", m_p)
