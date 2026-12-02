# 45_merge_report_parts.py — 연구보고서 1–4부(docx)를 한 파일로 합치고 용어를 일괄 수정한다
# 요청(2026-12-02): (1) 주질문·부질문 → 주목적·부목적, (2) 알데히드 → 알데하이드, (3) Crude를 Model 1로(기존 Model 1 삭제),
#                   (4) 적정 음주 초과·이내 → 고음주·저음주, (5) 민감도 분석 수치를 Model 3로.
#   (3)·(5)는 원본이 이미 그렇게 되어 있음을 확인함: Model 1 = 보정 없음(Crude)이고 다른 Model 1은 없음,
#   Table 2–4의 수치 69개가 최종 분석 결과(Crude·M2S·M3S, 민감도는 M3S)와 모두 일치. 그래서 이 스크립트는 (1)(2)(4)만 바꾼다.
#   3부 Figure 2는 그림 안에 '적정 음주 이내/초과' 글자가 있어 code/44_fig2_low_high_drinking.R로 다시 그린 그림으로 바꾼다.
# 방법: 서식(styles·settings 등)은 2부 파일을 바탕으로 쓰고(2–4부가 같은 서식 틀), 1–4부 본문을 차례로 붙인다.
#       각 부의 마지막 구역 설정(용지·여백)은 구역 나누기로 보존하므로 각 부는 새 쪽에서 시작한다.
#       원본 파일은 읽기만 하고 바꾸지 않는다.
# 실행: python code/45_merge_report_parts.py <1부> <2부> <3부> <4부> <새 Figure 2 png> <출력 docx>
# 생성형 AI(Claude) 도움으로 작성, 조원 검토 필요.
import sys, re, zipfile, copy, collections
from lxml import etree

W = "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
R = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
WP = "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
A = "http://schemas.openxmlformats.org/drawingml/2006/main"
MC = "http://schemas.openxmlformats.org/markup-compatibility/2006"
W14 = "http://schemas.microsoft.com/office/word/2010/wordml"
XML = "http://www.w3.org/XML/1998/namespace"
q = lambda ns, t: f"{{{ns}}}{t}"

# 용어 바꾸기 규칙(위에서부터 차례로 적용). 긴 구절을 먼저 바꿔 '초과군'처럼 뒷부분만 남는 일을 막는다.
RULES = [
    ("적정 음주 이내군 대비 초과군", "저음주군 대비 고음주군"),
    ("적정 음주 이내군/초과군", "저음주군/고음주군"),
    ("적정 음주 초과군", "고음주군"),
    ("적정 음주 이내군", "저음주군"),
    ("적정 음주 초과", "고음주"),
    ("적정 음주 이내", "저음주"),
    ("적정 음주를 넘을 때", "고음주일 때"),
    ("drinking above the moderate limit", "high-level drinking"),
    ("주질문", "주목적"),
    ("부질문", "부목적"),
    ("알데히드", "알데하이드"),
]

def read_part(path):
    z = zipfile.ZipFile(path)
    doc = etree.fromstring(z.read("word/document.xml"))
    rels = etree.fromstring(z.read("word/_rels/document.xml.rels"))
    return z, doc, rels

def body_children(doc):
    body = doc.find(q(W, "body"))
    kids = list(body)
    final_sect = kids[-1] if kids and kids[-1].tag == q(W, "sectPr") else None
    if final_sect is not None:
        kids = kids[:-1]
    return kids, final_sect

def sect_break_paragraph(sect):
    p = etree.Element(q(W, "p")); ppr = etree.SubElement(p, q(W, "pPr")); ppr.append(copy.deepcopy(sect))
    return p

def replace_in_paragraph(p, counts):
    # 문단 안의 w:t(같은 문단에 속한 것만)를 이어 붙여 찾고, 런 경계를 넘는 구절도 바꾼다
    ts = [t for t in p.iter(q(W, "t")) if next(a for a in t.iterancestors(q(W, "p"))) is p]
    if not ts: return
    for old, new in RULES:
        while True:
            full = "".join(t.text or "" for t in ts)
            i = full.find(old)
            if i < 0: break
            counts[old] += 1
            # 시작 위치가 든 w:t와 오프셋 찾기
            pos = 0; start_k = None
            for k, t in enumerate(ts):
                L = len(t.text or "")
                if start_k is None and i < pos + L:
                    start_k, off = k, i - pos
                pos += L
            remain = len(old)
            for k in range(start_k, len(ts)):
                txt = ts[k].text or ""
                o = off if k == start_k else 0
                take = min(remain, len(txt) - o)
                ins = new if k == start_k else ""
                ts[k].text = txt[:o] + ins + txt[o + take:]
                ts[k].set(q(XML, "space"), "preserve")
                remain -= take
                if remain == 0: break

def main(p1, p2, p3, p4, fig2, out):
    parts = [read_part(p) for p in (p1, p2, p3, p4)]
    base_z, base_doc, base_rels = parts[1]           # 서식 바탕: 2부
    # 네임스페이스 합치기(모든 부의 루트 선언을 모음)
    nsmap = dict(base_doc.nsmap)
    for _, d, _ in parts:
        for k, v in d.nsmap.items():
            if k not in nsmap: nsmap[k] = v
    ign = []
    for _, d, _ in parts:
        for x in (d.get(q(MC, "Ignorable")) or "").split():
            if x not in ign and x in nsmap: ign.append(x)
    root = etree.Element(base_doc.tag, nsmap=nsmap)
    for k, v in base_doc.attrib.items():
        if k != q(MC, "Ignorable"): root.set(k, v)
    if ign: root.set(q(MC, "Ignorable"), " ".join(ign))
    body = etree.SubElement(root, q(W, "body"))

    # 관계(rId) 정리: 2부 그림은 바탕 파일에 그대로 있음. 3부 그림은 새 그림으로 바꿔 새 rId로 넣는다.
    rel_ids = {r.get("Id") for r in base_rels}
    new_media = {}
    def check_rids(elems, allowed):
        for e in elems:
            for el in e.iter():
                for k, v in el.attrib.items():
                    if k.startswith(f"{{{R}}}") and v not in allowed:
                        raise SystemExit(f"처리하지 않은 관계 참조: {k}={v}")
    for idx, (z, d, rels) in enumerate(parts):
        kids, sect = body_children(d)
        if idx == 2:   # 3부: 그림 관계 바꾸기
            rmap = {}
            for r in rels:
                if r.get("Type").endswith("/image"):
                    nid = "rIdMergedFig2"; assert nid not in rel_ids
                    rmap[r.get("Id")] = nid
                    new_media[nid] = ("media/image_fig2_lowhigh.png", open(fig2, "rb").read())
            for e in kids:
                for el in e.iter():
                    for k, v in list(el.attrib.items()):
                        if k.startswith(f"{{{R}}}") and v in rmap: el.set(k, rmap[v])
            check_rids(kids, set(rmap.values()))
        elif idx == 1:
            check_rids(kids, rel_ids)
        else:
            check_rids(kids, set())
        for e in kids:
            body.append(copy.deepcopy(e))
        if idx < 3:
            body.append(sect_break_paragraph(sect))
        else:
            body.append(copy.deepcopy(sect))

    # 그림 docPr id를 문서 전체에서 겹치지 않게 다시 매김
    for n, el in enumerate(body.iter(q(WP, "docPr")), start=1):
        el.set("id", str(n))
    # w14:paraId·textId 중복 제거(부마다 따로 만들어져 겹칠 수 있음)
    seen = set(); cnt = 0x10000000
    for el in body.iter(q(W, "p")):
        for att in (q(W14, "paraId"), q(W14, "textId")):
            v = el.get(att)
            if v is None: continue
            if v in seen:
                while f"{cnt:08X}" in seen: cnt += 1
                el.set(att, f"{cnt:08X}"); v = f"{cnt:08X}"
            seen.add(v)

    # 용어 바꾸기
    counts = collections.Counter()
    for p in body.iter(q(W, "p")):
        replace_in_paragraph(p, counts)

    # 관계 파일에 3부 그림 추가
    for nid, (target, _) in new_media.items():
        r = etree.SubElement(base_rels, f"{{http://schemas.openxmlformats.org/package/2006/relationships}}Relationship")
        r.set("Id", nid); r.set("Type", "http://schemas.openxmlformats.org/officeDocument/2006/relationships/image"); r.set("Target", target)

    doc_xml = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    rels_xml = etree.tostring(base_rels, xml_declaration=True, encoding="UTF-8", standalone=True)
    with zipfile.ZipFile(out, "w", zipfile.ZIP_DEFLATED) as zo:
        for info in base_z.infolist():
            if info.filename.endswith("/"): continue
            if info.filename == "word/document.xml": zo.writestr("word/document.xml", doc_xml); continue
            if info.filename == "word/_rels/document.xml.rels": zo.writestr(info.filename, rels_xml); continue
            zo.writestr(info, base_z.read(info.filename))
        for nid, (target, data) in new_media.items():
            zo.writestr("word/" + target, data)
    print("저장:", out)
    for old, new in RULES:
        print(f"  {counts[old]:>3}회  {old} → {new}")

if __name__ == "__main__":
    sys.stdout.reconfigure(encoding="utf-8")
    main(*sys.argv[1:7])
