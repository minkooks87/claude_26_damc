# 50_fix_review_points.py — 5차 점검에서 찾은 이상한 점 1–4를 고치고 참고문헌 번호를 다시 매긴다
# 요청(2026-12-02): "네, 고쳐 주세요"(5차 변경 내역 4절의 1–4번).
#  1) 2부 2.2: '1잔 7 g'은 지침서에 없음(154쪽에는 '소주 1병은 7잔'만) → 7 g은 가정이고, 지침서는 잔 수 기준만 인용하도록 문장 수정
#  2) 2부 2.4: 서면 동의 문장이 다른 연구(Kang & Oh 2023)를 인용 → 국건영 소개 논문 Kweon 2014(IJE)로 교체.
#     Kweon 2014는 'All the surveys are conducted with the participants' consent'라고만 써서 '서면'을 뺀다.
#     (지침서 전체에서 참여자 서면 동의 문구를 찾지 못함: 312쪽의 동의서는 자료 이용자용 서식)
#  3) 2부 2.2: '의료진의 권고 등으로'는 인용 문헌(Liang 2011, Shaper 1988)이 직접 말하지 않음 → 그 구절을 뺀다
#  4) 4부 4.3: '남성에서만 관찰되었다는 보고'에서 남성만 연구한 Zhang 2018을 뺀다(Jee 2019·Wu 2021은 남녀 비교로 남성에서만 확인)
# 그 뒤 code/48의 add_refs(code/47 사용)로 Kweon 2014를 넣고 처음 인용 순서대로 번호를 다시 매긴다.
# 입력: output/최종발표/연구보고서_통합본_수정반영_5차.docx → 출력: …_6차.docx, 대응표 참고문헌_번호대응표_6차.csv
# 실행: python code/50_fix_review_points.py
# 생성형 AI(Claude) 도움으로 작성, 조원 검토 필요.
import os, sys, zipfile, tempfile, importlib.util
from lxml import etree
spec = importlib.util.spec_from_file_location("ar", os.path.join(os.path.dirname(__file__), "48_add_ref_placeholder.py"))
ar = importlib.util.module_from_spec(spec); spec.loader.exec_module(ar)
rn = ar.rn; q = rn.q
SRC = "output/최종발표/연구보고서_통합본_수정반영_5차.docx"
OUT = "output/최종발표/연구보고서_통합본_수정반영_6차.docx"
MAP_CSV = "output/최종발표/참고문헌_번호대응표_6차.csv"
TEMP_MARK = "[신규K]"
EDITS = [
    ("설문의 잔 수 기준(1잔당 7 g, 소주 1병 = 7잔)[18, p.154]으로 환산하면",
     "1잔 7 g 가정과 설문의 잔 수 기준(소주 1병 = 7잔)[18, p.154]으로 환산하면"),
    ("모든 참여자는 조사 전에 서면 동의하였다[11]", "모든 참여자는 조사 전에 동의하였다" + TEMP_MARK),
    ("진단받은 뒤에는 의료진의 권고 등으로 음주를", "진단받은 뒤에는 음주를"),
    ("남성에서만 관찰되었다는 보고[8, 34, 35]", "남성에서만 관찰되었다는 보고[8, 35]"),
]
KWEON = "Kweon S, Kim Y, Jang MJ, Kim Y, Kim K, Choi S, et al. Data resource profile: the Korea National Health and Nutrition Examination Survey (KNHANES). Int J Epidemiol. 2014;43(1):69-77. doi: 10.1093/ije/dyt228"

def main(log=None):
    sys.stdout.reconfigure(encoding="utf-8")
    zin = zipfile.ZipFile(SRC); root = etree.fromstring(zin.read("word/document.xml"))
    paras = list(root.find(q("body")).iter(q("p")))
    for old, new in EDITS:
        hits = [p for p in paras if old in rn.ptext(p)]
        assert len(hits) == 1, (old, len(hits))
        t = rn.ptext(hits[0]); i = t.index(old)
        rn.replace_span(hits[0], i, i + len(old), new)
        print("고침:", old[:40], "→", new[:40])
    xml = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    tmp = os.path.join(tempfile.mkdtemp(), "step1.docx")
    with zipfile.ZipFile(tmp, "w", zipfile.ZIP_DEFLATED) as zo:
        for info in zin.infolist():
            if info.filename.endswith("/"): continue
            zo.writestr(info, xml if info.filename == "word/document.xml" else zin.read(info.filename))
    ar.add_refs(tmp, OUT, MAP_CSV, TEMP_MARK, [KWEON], "5차", log or "renumber_log_6.json")

if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else None)
