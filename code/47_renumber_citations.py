# 47_renumber_citations.py — 연구보고서 통합본의 참고문헌 번호를 본문에 처음 인용된 순서대로 다시 매긴다
# 요청(2026-12-02): "인용 순서를 실제 논문과 비슷한 순서대로, 이전 순서는 고려하지 말 것" → 밴쿠버 방식(처음 인용 순서) 번호.
# 입력: output/최종발표/연구보고서_통합본_수정반영_2차.docx (code/46_references_english.py 결과)
# 출력: output/최종발표/연구보고서_통합본_수정반영_3차.docx, 번호 대응표 output/최종발표/참고문헌_번호대응표_3차.csv
# 규칙:
#  - 본문(참고문헌 제목 앞까지)의 인용 괄호를 문서 순서대로 읽어, 처음 나온 문헌부터 1, 2, 3…을 준다.
#  - 괄호 안 번호는 새 번호 순으로 정렬하고, 3개 이상 이어지면 '–'로 묶는다(예: [3–5]). 구분은 ', '로 통일.
#  - 쪽 표시(예: [16, p.83–84], [16, p.83, 85])는 그 문헌 번호에 붙여 그대로 둔다.
#  - '[신규]', '[새2]' 같은 자리표시와 인용이 아닌 괄호(한글이 든 것)는 건드리지 않는다.
#  - 본문에서 한 번도 인용하지 않은 문헌은 목록에서 뺀다(논문 형식).
#  - 다른 스크립트에서 main(src, out, map_csv, log)로 불러 쓸 수 있다(code/48 참고).
# 실행: python code/47_renumber_citations.py
# 생성형 AI(Claude) 도움으로 작성, 조원 검토 필요.
import sys, re, zipfile, csv
from lxml import etree
W = "http://schemas.openxmlformats.org/wordprocessingml/2006/main"; XML = "http://www.w3.org/XML/1998/namespace"
q = lambda t: f"{{{W}}}{t}"
SRC = "output/최종발표/연구보고서_통합본_수정반영_2차.docx"
OUT = "output/최종발표/연구보고서_통합본_수정반영_3차.docx"
MAP_CSV = "output/최종발표/참고문헌_번호대응표_3차.csv"
BR = re.compile(r"\[([^\[\]]+)\]")
CITE_OK = re.compile(r"^[\d\s,–\-p.]+$")

def ptext(p): return "".join(t.text or "" for t in p.iter(q("t")))

def parse(content):
    # 괄호 내용 → [(문헌번호, 쪽표시 또는 None), ...]; 인용이 아니면 None
    if re.search(r"[가-힣]", content) or not CITE_OK.match(content): return None
    items = []; toks = [x.strip() for x in content.split(",")]; i = 0
    while i < len(toks):
        tk = toks[i]
        m = re.match(r"^(\d+)\s*[–-]\s*(\d+)$", tk)
        if m: items += [(n, None) for n in range(int(m.group(1)), int(m.group(2)) + 1)]; i += 1; continue
        if re.match(r"^\d+$", tk):
            n = int(tk); i += 1
            if i < len(toks) and toks[i].startswith("p."):
                pages = [toks[i]]; i += 1
                while i < len(toks) and re.match(r"^[\d–\-]+$", toks[i]): pages.append(toks[i]); i += 1   # 'p.83, 85'의 85
                items.append((n, ", ".join(pages)))
            else:
                items.append((n, None))
            continue
        return None
    return items

def render(items, mp):
    new = sorted(((mp[n], pg) for n, pg in items), key=lambda x: x[0])
    out = []; k = 0
    while k < len(new):
        n, pg = new[k]
        if pg: out.append(f"{n}, {pg}"); k += 1; continue
        j = k
        while j + 1 < len(new) and new[j + 1][1] is None and new[j + 1][0] == new[j][0] + 1: j += 1
        if j - k >= 2: out.append(f"{new[k][0]}–{new[j][0]}")
        else: out += [str(new[x][0]) for x in range(k, j + 1)]
        k = j + 1
    return "[" + ", ".join(out) + "]"

def replace_span(p, start, end, new):
    ts = [t for t in p.iter(q("t")) if next(a for a in t.iterancestors(q("p"))) is p]
    pos = 0; remain = end - start; k0 = None
    for k, t in enumerate(ts):
        L = len(t.text or "")
        if k0 is None and start < pos + L: k0, off = k, start - pos
        pos += L
    for k in range(k0, len(ts)):
        txt = ts[k].text or ""; o = off if k == k0 else 0
        take = min(remain, len(txt) - o)
        ts[k].text = txt[:o] + (new if k == k0 else "") + txt[o + take:]
        ts[k].set(f"{{{XML}}}space", "preserve"); remain -= take
        if remain == 0: break

def main(src=None, out=None, map_csv=None, log=None):
    sys.stdout.reconfigure(encoding="utf-8")
    src = src or SRC; out = out or OUT; map_csv = map_csv or MAP_CSV
    zin = zipfile.ZipFile(src)
    root = etree.fromstring(zin.read("word/document.xml"))
    body = root.find(q("body"))
    paras = list(body.iter(q("p")))
    hidx = next(i for i, p in enumerate(paras) if ptext(p).strip() == "참고문헌")
    text_paras, ref_paras = paras[:hidx], paras[hidx + 1:]
    refs = {}
    for p in ref_paras:
        m = re.match(r"^(\d+)\. ", ptext(p))
        if m: refs[int(m.group(1))] = p
    # 1) 처음 인용 순서
    mp = {}
    for p in text_paras:
        for m in BR.finditer(ptext(p)):
            items = parse(m.group(1))
            if items is None: continue
            for n, _ in items:
                if n not in refs: raise SystemExit(f"목록에 없는 번호 [{n}] 인용: {m.group(0)}")
                if n not in mp: mp[n] = len(mp) + 1
    uncited = sorted(set(refs) - set(mp))
    # 2) 본문 인용 바꾸기(문단마다 뒤에서부터)
    changes = []
    for p in text_paras:
        t = ptext(p); reps = []
        for m in BR.finditer(t):
            items = parse(m.group(1))
            if items is None: continue
            new = render(items, mp)
            if new != m.group(0): reps.append((m.start(), m.end(), m.group(0), new))
        for s, e, old, new in sorted(reps, reverse=True):
            replace_span(p, s, e, new)
        for s, e, old, new in reps:
            changes.append((t[max(0, s - 30):s], old, new, t[e:e + 10]))
    # 3) 참고문헌 목록 다시 정렬
    inv = {v: k for k, v in mp.items()}
    anchor = ref_paras[0].getprevious() if ref_paras else None
    for p in refs.values(): p.getparent().remove(p)
    heading = paras[hidx]; parent = heading.getparent(); at = parent.index(heading) + 1
    for new_no in range(1, len(mp) + 1):
        p = refs[inv[new_no]]
        first = next(p.iter(q("t")))
        first.text = re.sub(r"^\d+\. ", f"{new_no}. ", first.text)
        parent.insert(at, p); at += 1
    xml = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    with zipfile.ZipFile(out, "w", zipfile.ZIP_DEFLATED) as zo:
        for info in zin.infolist():
            if info.filename.endswith("/"): continue
            zo.writestr(info, xml if info.filename == "word/document.xml" else zin.read(info.filename))
    with open(map_csv, "w", encoding="utf-8-sig", newline="") as f:
        w = csv.writer(f); w.writerow(["새 번호", "이전 번호(2차)", "참고문헌"])
        for new_no in range(1, len(mp) + 1):
            o = inv[new_no]; w.writerow([new_no, o, re.sub(r"^\d+\. ", "", ptext(refs[o]))])
        for o in uncited: w.writerow(["(삭제: 본문 인용 없음)", o, re.sub(r"^\d+\. ", "", ptext(refs[o]))])
    print("저장:", out)
    print("문헌 수:", len(mp), "| 목록에서 뺀 문헌(인용 없음):", uncited)
    print("본문 인용 괄호 바뀐 곳:", len(changes))
    print("번호 대응(이전→새):", ", ".join(f"{o}→{n}" for o, n in sorted(mp.items())))
    import json; json.dump({"map": mp, "uncited": uncited, "changes": changes}, open(log or (sys.argv[1] if len(sys.argv) > 1 else "renumber_log.json"), "w", encoding="utf-8"), ensure_ascii=False, indent=1)

if __name__ == "__main__":
    main()
