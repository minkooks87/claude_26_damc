# 49_add_ref_sae2.py — 2부 2.2의 인용 자리표시 '[새2]'에 문헌을 넣고 참고문헌 번호를 다시 매긴다
# 요청(2026-12-02): "[새2]도 채우고, 순서가 실제 논문처럼인지 다시 확인".
# 문장: "…당뇨병 등을 진단받은 뒤에는 의료진의 권고 등으로 음주를 줄이거나 끊을 수 있으므로[새2], 최근 1년의 음주를 측정한…"
# 고른 문헌(PubMed 초록으로 내용 확인):
#  - Liang 2011 Addiction: 당뇨병·고혈압 진단을 받은 사람은 최근 12개월 사이 음주를 줄이거나 끊었을 가능성이 더 높았다.
#  - Shaper 1988 Lancet: 의사가 진단한 질환이 있는 남성이 비음주·가끔 음주 쪽으로 옮겨 가 음주–사망 관계가 왜곡된다(이른바 sick quitter).
#  ※ 두 초록 모두 '의료진의 권고'라는 이유를 직접 말하지는 않는다. 문장의 그 부분은 조원 확인이 필요하다.
# 검토했으나 쓰지 않은 문헌: Ro 2026(한국 KoGES, 당뇨병 진단 뒤 음주 감소가 진단받지 않은 사람과 다르지 않음 → 반대 근거),
#                         Newsom 2012(미국 HRS, 음주 변화가 작고 일부 질환에서만 감소 → 근거가 약함).
# 함께 고친 형식(점검에서 발견): 33번 Brenner 1997에 Crossref DOI 추가, Table 2 주석의 '7잔 [18, p.154]' 괄호 앞 빈칸 삭제.
# 입력: output/최종발표/연구보고서_통합본_수정반영_4차.docx → 출력: …_5차.docx, 대응표 참고문헌_번호대응표_5차.csv
# 실행: python code/49_add_ref_sae2.py
# 생성형 AI(Claude) 도움으로 작성, 조원 검토 필요.
import os, sys, importlib.util
spec = importlib.util.spec_from_file_location("ar", os.path.join(os.path.dirname(__file__), "48_add_ref_placeholder.py"))
ar = importlib.util.module_from_spec(spec); spec.loader.exec_module(ar)
NEW_REFS = [
    "Liang W, Chikritzhs T. Reduction in alcohol consumption and health status. Addiction. 2011;106(1):75-81. doi: 10.1111/j.1360-0443.2010.03164.x",
    "Shaper AG, Wannamethee G, Walker M. Alcohol and mortality in British men: explaining the U-shaped curve. Lancet. 1988;2(8623):1267-73. doi: 10.1016/s0140-6736(88)92890-5",
]
FIXES = [("Controlling for continuous confounders in epidemiologic research. Epidemiology. 1997;8(4):429-34.",
          "Controlling for continuous confounders in epidemiologic research. Epidemiology. 1997;8(4):429-34. doi: 10.1097/00001648-199707000-00014"),
         ("소주 1병 = 7잔 [", "소주 1병 = 7잔[")]

def apply_fixes(path):
    import zipfile
    from lxml import etree
    rn = ar.rn; q = rn.q
    zin = zipfile.ZipFile(path); root = etree.fromstring(zin.read("word/document.xml"))
    done = {}
    for p in root.find(q("body")).iter(q("p")):
        t = rn.ptext(p)
        for old, new in FIXES:
            i = t.find(old)
            if i >= 0:
                rn.replace_span(p, i, i + len(old), new); done[old] = done.get(old, 0) + 1; t = rn.ptext(p)
    assert all(done.get(o) == 1 for o, _ in FIXES), done
    xml = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    data = {i.filename: (xml if i.filename == "word/document.xml" else zin.read(i.filename)) for i in zin.infolist() if not i.filename.endswith("/")}
    infos = [i for i in zin.infolist() if not i.filename.endswith("/")]; zin.close()
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as zo:
        for i in infos: zo.writestr(i, data[i.filename])
    print("형식 수정:", {k[:30]: v for k, v in done.items()})

if __name__ == "__main__":
    ar.add_refs("output/최종발표/연구보고서_통합본_수정반영_4차.docx", "output/최종발표/연구보고서_통합본_수정반영_5차.docx",
                "output/최종발표/참고문헌_번호대응표_5차.csv", "[새2]", NEW_REFS, "4차",
                sys.argv[1] if len(sys.argv) > 1 else "renumber_log_5.json")
    apply_fixes("output/최종발표/연구보고서_통합본_수정반영_5차.docx")
