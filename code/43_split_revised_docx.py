# 43_split_revised_docx.py
# 목적: 논문 수정 반영판 Word(논문_수정본_수정반영_탐색추가.docx)를 조원이 나눠 읽고 고칠 수 있게 4개 Word 파일로 나눈다.
# 범위: 제목부터 '5. 결론'까지(생성형 AI 사용, 참고문헌, 부록은 넣지 않음) [2026-11-30 조원 요청]
# 기준: 절마다 글자 수를 '고칠 일의 양'으로 보되, 크게 바꾸지 않을 연구방법은 가중치 0.3으로 낮춰
#       4부분의 가중 분량이 비슷하도록 절 경계에서 자른다.
# 입력: output/최종발표/논문_수정본_수정반영_탐색추가.docx (code/42가 만듦)
# 출력: output/최종발표/분할/논문_수정반영_{n}부_….docx 4개, 나눈 기준표를 화면에 출력
# 실행: python code/43_split_revised_docx.py
# 생성형 AI(Claude) 도움으로 작성.

import copy
import re
import sys
from pathlib import Path

from docx import Document
from docx.oxml.ns import qn

sys.stdout.reconfigure(encoding="utf-8")
SRC = Path("output/최종발표/논문_수정본_수정반영_탐색추가.docx")
OUTD = Path("output/최종발표/분할")
OUTD.mkdir(parents=True, exist_ok=True)
W_METHOD, W_BACK = 0.3, 0.1                 # 연구방법, 참고문헌·부록 가중치

HEAD = re.compile(r"^(초록|Abstract|\d\.\s?\S.{0,30}|\d\.\d\s.{0,30}|참고문헌|부록|생성형 AI 사용)$")


def text_of(el):
    return "".join(t.text or "" for t in el.iter(qn("w:t")))


doc = Document(str(SRC))
body = list(doc.element.body.iterchildren())
heads = []                                  # (body 위치, 절 제목)
for i, el in enumerate(body):
    t = text_of(el).strip()
    if el.tag == qn("w:p") and len(t) < 40 and HEAD.match(t):
        heads.append((i, t))
pos = {t: i for i, t in heads}


def at(prefix):                             # 제목이 prefix로 시작하는 절의 시작 위치
    return next(i for i, t in heads if t.startswith(prefix))


# 나누는 경계(절 단위). 위치는 절 제목으로 찾아 쪽·문단 번호가 바뀌어도 그대로 동작한다.
END = at("생성형 AI 사용")                 # 5. 결론 다음 절. 여기서부터(참고문헌·부록 포함)는 넣지 않는다
PARTS = [
    ("1부_초록_서론", [(0, at("2. 연구 방법"))]),
    ("2부_연구방법", [(at("2. 연구 방법"), at("3. 결과"))]),
    ("3부_결과", [(at("3. 결과"), at("4. 고찰"))]),             # 2026-11-30: 3.1은 3부로, 4.1은 4부로(조원 요청)
    ("4부_고찰_결론", [(at("4. 고찰"), END)]),
]


def weight(i):                              # 그 위치가 속한 절의 가중치
    sec = max((h for h in heads if h[0] <= i), default=(0, "(표지)"))[1]
    if re.match(r"^2\.", sec):
        return W_METHOD
    if sec in ("참고문헌", "부록"):
        return W_BACK
    return 1.0


chars = [len(re.sub(r"\s", "", text_of(el))) for el in body]
print(f"{'부분':<28}{'글자 수':>8}{'가중 분량':>10}  들어가는 절")
for name, ranges in PARTS:
    idx = [i for a, b in ranges for i in range(a, b)]
    secs = [t for i, t in heads if any(a <= i < b for a, b in ranges)]
    print(f"{name:<28}{sum(chars[i] for i in idx):>8,}{round(sum(chars[i] * weight(i) for i in idx)):>10,}  {secs[0]} ~ {secs[-1]}")
    # 원본을 다시 열어, 범위 밖 요소를 지운다(마지막 sectPr은 쪽 설정이라 남긴다)
    part = Document(str(SRC))
    els = list(part.element.body.iterchildren())
    keep = set(idx)
    for i, el in enumerate(els):
        if i == len(els) - 1 and el.tag == qn("w:sectPr"):
            continue
        if i not in keep:
            part.element.body.remove(el)
    part.save(str(OUTD / f"논문_수정반영_{name}.docx"))
print("저장:", OUTD)
