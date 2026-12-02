# 51_md_to_pdf.py — 마크다운 문서(표·목록·제목·굵은 글씨·코드 표기)를 HTML로 바꾼 뒤 Edge 헤드리스 인쇄로 PDF를 만든다
# 요청(2026-12-02): 연구보고서_원본대비_최종본_변경내역.md를 PDF로.
# 이 PC에는 pandoc·LibreOffice·python markdown이 없어, 이 문서에 쓰인 문법만 처리하는 작은 변환기를 둔다.
# 실행: python code/51_md_to_pdf.py <입력.md> <출력.pdf>
# 생성형 AI(Claude) 도움으로 작성.
import sys, re, html, os, subprocess, tempfile
from pathlib import Path
EDGE = r"C:\Program Files (x86)\Microsoft\Edge\Application\msedge.exe"
CSS = """
@page { size: A4 landscape; margin: 12mm 12mm 14mm 12mm; }
body { font-family: 'Malgun Gothic', sans-serif; font-size: 8.6pt; line-height: 1.45; color: #111; }
h1 { font-size: 15pt; margin: 0 0 8pt; } h2 { font-size: 12pt; margin: 14pt 0 6pt; border-bottom: 1px solid #999; padding-bottom: 2pt; }
h3 { font-size: 10.5pt; margin: 10pt 0 4pt; } p { margin: 4pt 0; } ul, ol { margin: 3pt 0 3pt 16pt; padding: 0; } li { margin: 1pt 0; }
table { border-collapse: collapse; width: 100%; margin: 4pt 0 8pt; table-layout: auto; }
th, td { border: 0.6pt solid #888; padding: 2.5pt 4pt; vertical-align: top; word-break: keep-all; overflow-wrap: anywhere; }
th { background: #eef1f5; font-weight: bold; } tr { page-break-inside: avoid; } thead { display: table-header-group; }
code { font-family: Consolas, 'Malgun Gothic', monospace; font-size: 8pt; background: #f3f3f3; padding: 0 2pt; }
strong { font-weight: bold; }
.nw { white-space: nowrap; }
"""
def inline(s):
    s = html.escape(s, quote=False)
    s = re.sub(r"`([^`]+)`", r"<code>\1</code>", s)
    s = re.sub(r"\*\*(.+?)\*\*", r"<strong>\1</strong>", s)
    return s
def cells(line):
    return [c.strip() for c in line.strip().strip("|").split("|")]
def md_to_html(md):
    lines = md.splitlines(); out = []; i = 0
    while i < len(lines):
        ln = lines[i]
        if not ln.strip(): i += 1; continue
        m = re.match(r"^(#{1,3}) (.*)", ln)
        if m: out.append(f"<h{len(m.group(1))}>{inline(m.group(2))}</h{len(m.group(1))}>"); i += 1; continue
        if ln.lstrip().startswith("|") and i + 1 < len(lines) and re.match(r"^\s*\|[\s\-:|]+\|\s*$", lines[i + 1]):
            head = cells(ln); i += 2; rows = []
            while i < len(lines) and lines[i].lstrip().startswith("|"): rows.append(cells(lines[i])); i += 1
            out.append("<table><thead><tr>" + "".join((f"<th class='nw'>{inline(c)}</th>" if len(c) <= 6 else f"<th>{inline(c)}</th>") for c in head) + "</tr></thead><tbody>")
            td = lambda c: f"<td class='nw'>{inline(c)}</td>" if len(c) <= 6 else f"<td>{inline(c)}</td>"   # 짧은 값(번호 등)은 줄바꿈하지 않음
            out += ["<tr>" + "".join(td(c) for c in r) + "</tr>" for r in rows]
            out.append("</tbody></table>"); continue
        if re.match(r"^\s*- ", ln):
            out.append("<ul>")
            while i < len(lines) and re.match(r"^\s*- ", lines[i]): out.append(f"<li>{inline(re.sub(r'^\s*- ', '', lines[i]))}</li>"); i += 1
            out.append("</ul>"); continue
        if re.match(r"^\s*\d+\. ", ln):
            out.append("<ol>")
            while i < len(lines) and re.match(r"^\s*\d+\. ", lines[i]): out.append(f"<li>{inline(re.sub(r'^\s*\d+\. ', '', lines[i]))}</li>"); i += 1
            out.append("</ol>"); continue
        para = [ln.strip()]; i += 1
        while i < len(lines) and lines[i].strip() and not re.match(r"^(#{1,3} |\s*\||\s*- |\s*\d+\. )", lines[i]): para.append(lines[i].strip()); i += 1
        out.append(f"<p>{inline(' '.join(para))}</p>")
    return "\n".join(out)
def main(src, dst):
    md = Path(src).read_text(encoding="utf-8")
    title = next((l[2:] for l in md.splitlines() if l.startswith("# ")), Path(src).stem)
    doc = f"<!DOCTYPE html><html lang='ko'><head><meta charset='utf-8'><title>{html.escape(title)}</title><style>{CSS}</style></head><body>{md_to_html(md)}</body></html>"
    tmp = Path(tempfile.mkdtemp()); page = tmp / "page.html"; page.write_text(doc, encoding="utf-8")
    out = Path(dst).resolve()
    cmd = [EDGE, "--headless=new", "--disable-gpu", "--no-pdf-header-footer", f"--user-data-dir={tmp / 'edge'}",
           f"--print-to-pdf={out}", page.as_uri()]
    subprocess.run(cmd, check=True, timeout=180, capture_output=True)
    print("저장:", out, out.stat().st_size, "bytes")
if __name__ == "__main__":
    sys.stdout.reconfigure(encoding="utf-8"); main(sys.argv[1], sys.argv[2])
