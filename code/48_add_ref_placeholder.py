# 48_add_ref_placeholder.py — 1부 서론 첫 문장의 인용 자리표시 '[신규]'에 문헌을 넣고 참고문헌 번호를 다시 매긴다
# 요청(2026-12-02): "[신규]도 인용 논문을 찾아 참고문헌에 추가하고, 자리표시를 없애고, 참고문헌을 다시 정리".
# 문장: "고요산혈증은 통풍의 주된 원인이며, 신장질환, 심혈관질환, 대사증후군의 위험 증가와도 관련된다[신규]."
# 고른 문헌(PubMed 초록으로 내용 확인):
#  - Dalbeth 2021 Lancet 'Gout': 고요산혈증이 통풍 발생의 가장 중요한 위험요인 → '통풍의 주된 원인'
#  - Borghi 2020 Eur J Intern Med: 고요산혈증이 고혈압·만성콩팥병·죽상경화성 심질환·대사증후군·2형 당뇨병과 관련되고
#    이들의 발생을 예측 → '신장질환, 심혈관질환, 대사증후군의 위험 증가'
# 방법: '[신규]'를 임시 번호 [44, 45]로 바꾸고 목록 끝에 두 문헌을 붙인 뒤, code/47로 처음 인용 순서대로 다시 번호를 매긴다.
# 입력: output/최종발표/연구보고서_통합본_수정반영_3차.docx → 출력: output/최종발표/연구보고서_통합본_수정반영_4차.docx
# 실행: python code/48_add_ref_placeholder.py
# 생성형 AI(Claude) 도움으로 작성, 조원 검토 필요.
import sys, re, zipfile, copy, tempfile, os, importlib.util
from lxml import etree
spec = importlib.util.spec_from_file_location("rn", os.path.join(os.path.dirname(__file__), "47_renumber_citations.py"))
rn = importlib.util.module_from_spec(spec); spec.loader.exec_module(rn)
q = rn.q
SRC = "output/최종발표/연구보고서_통합본_수정반영_3차.docx"
OUT = "output/최종발표/연구보고서_통합본_수정반영_4차.docx"
MAP_CSV = "output/최종발표/참고문헌_번호대응표_4차.csv"
PLACEHOLDER = "[신규]"
NEW_REFS = [
    "Dalbeth N, Gosling AL, Gaffo A, Abhishek A. Gout. Lancet. 2021;397(10287):1843-55. doi: 10.1016/S0140-6736(21)00569-9",
    "Borghi C, Agabiti-Rosei E, Johnson RJ, Kielstein JT, Lurbe E, Mancia G, et al. Hyperuricaemia and gout in cardiovascular, metabolic and kidney disease. Eur J Intern Med. 2020;80:1-11. doi: 10.1016/j.ejim.2020.07.006",
]

def add_refs(src, out, map_csv, placeholder, new_refs, prev_label, log):
    # 자리표시 하나를 새 문헌(들)로 채우고 처음 인용 순서대로 번호를 다시 매긴다(code/49에서도 사용)
    sys.stdout.reconfigure(encoding="utf-8")
    zin = zipfile.ZipFile(src)
    root = etree.fromstring(zin.read("word/document.xml"))
    body = root.find(q("body"))
    paras = list(body.iter(q("p")))
    hidx = next(i for i, p in enumerate(paras) if rn.ptext(p).strip() == "참고문헌")
    refs = [p for p in paras[hidx + 1:] if re.match(r"^\d+\. ", rn.ptext(p))]
    last_no = int(re.match(r"^(\d+)\.", rn.ptext(refs[-1])).group(1))
    hits = [p for p in paras[:hidx] if placeholder in rn.ptext(p)]
    assert len(hits) == 1, len(hits)
    t = rn.ptext(hits[0]); s = t.index(placeholder)
    temp_nums = list(range(last_no + 1, last_no + 1 + len(new_refs)))
    rn.replace_span(hits[0], s, s + len(placeholder), "[" + ", ".join(map(str, temp_nums)) + "]")
    anchor = refs[-1]
    for n, txt in zip(temp_nums, new_refs):
        p = copy.deepcopy(anchor)
        ts = list(p.iter(q("t"))); ts[0].text = f"{n}. {txt}"
        for x in ts[1:]: x.text = ""
        anchor.addnext(p); anchor = p
    xml = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    tmpdir = tempfile.mkdtemp(); tmp = os.path.join(tmpdir, "step1.docx")
    with zipfile.ZipFile(tmp, "w", zipfile.ZIP_DEFLATED) as zo:
        for info in zin.infolist():
            if info.filename.endswith("/"): continue
            zo.writestr(info, xml if info.filename == "word/document.xml" else zin.read(info.filename))
    print(f"'{placeholder}' → 임시 번호 {temp_nums}, 목록 끝에 {len(new_refs)}개 추가 후 번호 다시 매김")
    rn.main(tmp, out, map_csv, log)
    # 대응표 정리: 이전 번호는 3차 기준이고, 새로 넣은 문헌의 임시 번호는 '새로 추가'로 표시
    import csv
    rows = list(csv.reader(open(map_csv, encoding="utf-8-sig")))
    rows[0] = ["새 번호", f"이전 번호({prev_label})", "참고문헌"]
    for r in rows[1:]:
        if r[1].isdigit() and int(r[1]) in temp_nums: r[1] = "새로 추가"
    with open(map_csv, "w", encoding="utf-8-sig", newline="") as f: csv.writer(f).writerows(rows)

def main(log=None):
    add_refs(SRC, OUT, MAP_CSV, PLACEHOLDER, NEW_REFS, "3차", log or "renumber_log_4.json")

if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else None)
