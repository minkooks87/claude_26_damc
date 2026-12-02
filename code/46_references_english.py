# 46_references_english.py — 연구보고서 통합본의 참고문헌을 영어 밴쿠버(NLM) 형식으로 정리하고, 효소 이름을 '탈수소화효소'로 통일한다
# 요청(2026-12-02): 참고문헌을 모두 영어로, 논문 형식으로 바꾸기 / 효소 이름은 '탈수소화효소'로.
# 입력: output/최종발표/연구보고서_통합본_수정반영.docx (code/45_merge_report_parts.py 결과)
# 출력: output/최종발표/연구보고서_통합본_수정반영_2차.docx
# 내용:
#  1) 본문의 '탈수소효소' → '탈수소화효소'
#  2) 참고문헌 번호 겹침 해소: 2부가 [39]–[41]에 쓴 문헌(Kim Y 2018, Shin & Chang 2025, Kim K 2026)과
#     4부 '추가할 참고문헌' 39–42번(Jung 2010, Jung 2012, Muscelli 1996, Brecher 1996)이 겹쳐,
#     2부 번호는 그대로 두고 4부 4.4절의 인용을 [18, 39, 40]→[18, 42, 43], [41]→[44], [42]→[45]로 바꾼다.
#  3) 4부 끝의 '추가할 참고문헌(…)' 안내와 39–42번을 지우고 '참고문헌' 제목과 1–45번 전체 목록을 넣는다.
#     1–38번은 조원 논문 수정본(논문_수정본_수정반영_탐색추가.docx)의 번호와 같다.
#     서지정보는 PubMed(제1저자·연도·제목으로 찾은 기록)와 Crossref에서 확인했다. 한국어 문헌(10, 11, 15, 16번)은
#     영어 제목이 있으면 그것을 쓰고, 없으면 번역 제목을 대괄호에 넣고 끝에 'Korean.'을 붙였다(NLM 규칙).
# 실행: python code/46_references_english.py
# 생성형 AI(Claude) 도움으로 작성, 조원 검토 필요.
import sys, re, zipfile, copy, collections
from lxml import etree
W = "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
XML = "http://www.w3.org/XML/1998/namespace"
q = lambda t: f"{{{W}}}{t}"
SRC = "output/최종발표/연구보고서_통합본_수정반영.docx"
OUT = "output/최종발표/연구보고서_통합본_수정반영_2차.docx"
REFS = [
 "1. Faller J, Fox IH. Ethanol-induced hyperuricemia: evidence for increased urate production by activation of adenine nucleotide turnover. N Engl J Med. 1982;307(26):1598-602. doi: 10.1056/NEJM198212233072602",
 "2. Yamamoto T, Moriwaki Y, Takahashi S. Effect of ethanol on metabolism of purine bases (hypoxanthine, xanthine, and uric acid). Clin Chim Acta. 2005;356(1-2):35-57. doi: 10.1016/j.cccn.2005.01.024",
 "3. Choi HK, Atkinson K, Karlson EW, Willett W, Curhan G. Alcohol intake and risk of incident gout in men: a prospective study. Lancet. 2004;363(9417):1277-81. doi: 10.1016/S0140-6736(04)16000-5",
 "4. Nakamura K, Sakurai M, Miura K, Morikawa Y, Yoshita K, Ishizaki M, et al. Alcohol intake and the risk of hyperuricaemia: a 6-year prospective study in Japanese men. Nutr Metab Cardiovasc Dis. 2012;22(11):989-96. doi: 10.1016/j.numecd.2011.01.003",
 "5. Ma W, Ye G, Liu Y, Sun W, Huang X, Hu L, et al. Impact of alcohol consumption on hyperuricemia and gout: a systematic review and meta-analysis. Front Nutr. 2025;12:1588980. doi: 10.3389/fnut.2025.1588980",
 "6. Jee YH, Jung KJ, Park YB, Spiller W, Jee SH. Causal effect of alcohol consumption on hyperuricemia using a Mendelian randomization design. Int J Rheum Dis. 2019;22(10):1912-9. doi: 10.1111/1756-185X.13668",
 "7. Brooks PJ, Enoch MA, Goldman D, Li TK, Yokoyama A. The alcohol flushing response: an unrecognized risk factor for esophageal cancer from alcohol consumption. PLoS Med. 2009;6(3):e50. doi: 10.1371/journal.pmed.1000050",
 "8. Shin CM, Kim N, Cho SI, Sung J, Lee HJ. Validation of alcohol flushing questionnaires in determining inactive aldehyde dehydrogenase-2 and its clinical implication in alcohol-related diseases. Alcohol Clin Exp Res. 2018;42(2):387-96. doi: 10.1111/acer.13569",
 "9. Kang DE, Oh SN. Association between alcohol consumption and metabolic dysfunction-associated steatotic liver disease based on alcohol flushing response in men: the Korea National Health and Nutrition Examination Survey 2019-2021. Nutrients. 2023;15(18):3901. doi: 10.3390/nu15183901",
 "10. Kim EC, Kim JS, Uh WC, Choi SY, Lee SK, Jeong BS. The relationship between uric acid and homocysteine levels based on alcohol-related facial flushing. Korean J Health Promot. 2015;15(3):91-7. Korean. doi: 10.15384/kjhp.2015.15.3.91",
 "11. Kim EC. [The role of alcohol-related facial flushing in the development of hyperuricemia according to alcohol consumption] [dissertation]. Daejeon: Chungnam National University; 2016. Korean.",
 "12. Yokoyama A, Yokoyama T, Mizukami T, Matsui T, Kimura M, Matsushita S, et al. Alcohol dehydrogenase-1B (rs1229984) and aldehyde dehydrogenase-2 (rs671) genotypes and alcoholic ketosis are associated with the serum uric acid level in Japanese alcoholic men. Alcohol Alcohol. 2016;51(3):268-74. doi: 10.1093/alcalc/agv123",
 "13. Jeon S, Kang H, Cho I, Cho SI. The alcohol flushing response is associated with the risk of depression. Sci Rep. 2022;12(1):12569. doi: 10.1038/s41598-022-16276-2",
 "14. Park YS, Kang SH, Park EC, Jang SY. Association between changes in facial flushing and hypertension across drinking behavior patterns in South Korean adults. J Clin Hypertens (Greenwich). 2022;24(5):611-20. doi: 10.1111/jch.14475",
 "15. Korea Disease Control and Prevention Agency. Korea National Health and Nutrition Examination Survey [Internet]. Cheongju: Korea Disease Control and Prevention Agency; [cited 2026 Nov 29]. Available from: https://knhanes.kdca.go.kr",
 "16. Korea Disease Control and Prevention Agency. [Guidebook for data users of the eighth Korea National Health and Nutrition Examination Survey (KNHANES VIII), 2019-2021]. Cheongju: Korea Disease Control and Prevention Agency; 2023 [updated 2026 Feb]. Korean.",
 "17. Lee S, Kim J, Kim JS. Current status of Korean alcohol drinking in accordance with the Korean alcohol guidelines for moderate drinking based on facial flushing. Korean J Fam Med. 2023;44(3):129-42. doi: 10.4082/kjfm.23.0024",
 "18. Lee S, Kim JS, Jung JG, Oh MK, Chung TH, Kim J. Korean alcohol guidelines for moderate drinking based on facial flushing. Korean J Fam Med. 2019;40(4):204-11. doi: 10.4082/kjfm.19.0059",
 "19. Yook HJ, Lee GN, Lee JH, Han K, Park YM. Epidemiologic relationship between alcohol flushing and smoking in the Korean population: the Korea National Health and Nutrition Examination Survey. Sci Rep. 2024;14(1):15710. doi: 10.1038/s41598-024-66521-z",
 "20. Bae J, Park KY, Son S, Huh Y, Nam GE. Associations between obesity parameters and hyperuricemia by sex, age, and diabetes mellitus: a nationwide study in Korea. Obes Res Clin Pract. 2023;17(5):405-10. doi: 10.1016/j.orcp.2023.09.007",
 "21. VanderWeele TJ. Principles of confounder selection. Eur J Epidemiol. 2019;34(3):211-9. doi: 10.1007/s10654-019-00494-6",
 "22. Kim SK, Choe JY. Association between smoking and serum uric acid in Korean population: data from the seventh Korea National Health and Nutrition Examination Survey 2016. Medicine (Baltimore). 2019;98(7):e14507. doi: 10.1097/MD.0000000000014507",
 "23. Hak AE, Choi HK. Menopause, postmenopausal hormone use and serum uric acid levels in US women—the Third National Health and Nutrition Examination Survey. Arthritis Res Ther. 2008;10(5):R116. doi: 10.1186/ar2519",
 "24. Levey AS, Stevens LA, Schmid CH, Zhang YL, Castro AF 3rd, Feldman HI, et al. A new equation to estimate glomerular filtration rate. Ann Intern Med. 2009;150(9):604-12. doi: 10.7326/0003-4819-150-9-200905050-00006",
 "25. Brenner H, Blettner M. Controlling for continuous confounders in epidemiologic research. Epidemiology. 1997;8(4):429-34.",
 "26. Puig JG, Fox IH. Ethanol-induced activation of adenine nucleotide turnover. Evidence for a role of acetate. J Clin Invest. 1984;74(3):936-41. doi: 10.1172/JCI111512",
 "27. Gibson T, Rodgers AV, Simmonds HA, Toseland P. Beer drinking and its effect on uric acid. Br J Rheumatol. 1984;23(3):203-9. doi: 10.1093/rheumatology/23.3.203",
 "28. Yamanaka H, Kamatani N, Hakoda M, Terai C, Kawaguchi R, Kashiwazaki S. Analysis of the genotypes for aldehyde dehydrogenase 2 in Japanese patients with primary gout. Adv Exp Med Biol. 1994;370:53-6. doi: 10.1007/978-1-4615-2584-4_13",
 "29. Sakiyama M, Matsuo H, Nakaoka H, Yamamoto K, Nakayama A, Nakamura T, et al. Identification of rs671, a common variant of ALDH2, as a gout susceptibility locus. Sci Rep. 2016;6:25360. doi: 10.1038/srep25360",
 "30. Sakiyama M, Matsuo H, Akashi A, Shimizu S, Higashino T, Kawaguchi M, et al. Independent effects of ADH1B and ALDH2 common dysfunctional variants on gout risk. Sci Rep. 2017;7(1):2500. doi: 10.1038/s41598-017-02528-z",
 "31. Cho SK, Kim B, Myung W, Chang Y, Ryu S, Kim HN, et al. Polygenic analysis of the effect of common and low-frequency genetic variants on serum uric acid levels in Korean individuals. Sci Rep. 2020;10(1):9179. doi: 10.1038/s41598-020-66064-z",
 "32. Zhang D, Yang M, Zhou D, Li Z, Cai L, Bao Y, et al. The polymorphism rs671 at ALDH2 associated with serum uric acid levels in Chinese Han males: a genome-wide association study. Gene. 2018;651:62-9. doi: 10.1016/j.gene.2018.01.064",
 "33. Liu YR, Tantoh DM, Lin CC, Hsiao CH, Liaw YP. Risk of gout among Taiwanese adults with ALDH-2 rs671 polymorphism according to BMI and alcohol intake. Arthritis Res Ther. 2021;23(1):115. doi: 10.1186/s13075-021-02497-9",
 "34. Hu S, Dalbeth N, Li Z, Chen Y, Dong B, Wang C, et al. Associations of the ALDH2 rs671 polymorphism and alcohol intake with early-onset gout in a Chinese male cohort. Joint Bone Spine. 2025;92(4):105876. doi: 10.1016/j.jbspin.2025.105876",
 "35. Zhu B, Li Y, Shi Y, Song N, Fang Y, Ding X. Long-term drinking behavior change patterns and its association with hyperuricemia in Chinese adults: evidence from China Health and Nutrition Survey. BMC Public Health. 2022;22(1):1230. doi: 10.1186/s12889-022-13637-4",
 "36. Wu J, Ma C, Yi J, Chen Y, Ye A, Kong L, et al. Analysis of gender-specific associations between aldehyde dehydrogenase 2 (ALDH2) rs671 genetic polymorphisms and serum uric acid levels in Han Chinese. Ann Transl Med. 2021;9(9):772. doi: 10.21037/atm-20-7113",
 "37. Knol MJ, VanderWeele TJ. Recommendations for presenting analyses of effect modification and interaction. Int J Epidemiol. 2012;41(2):514-20. doi: 10.1093/ije/dyr218",
 "38. Frezza M, di Padova C, Pozzato G, Terpin M, Baraona E, Lieber CS. High blood alcohol levels in women. The role of decreased gastric alcohol dehydrogenase activity and first-pass metabolism. N Engl J Med. 1990;322(2):95-9. doi: 10.1056/NEJM199001113220205",
 "39. Kim Y, Kang J, Kim GT. Prevalence of hyperuricemia and its associated factors in the general Korean population: an analysis of a population-based nationally representative sample. Clin Rheumatol. 2018;37(9):2529-38. doi: 10.1007/s10067-018-4130-2",
 "40. Shin Y, Chang E. Consumption of fruits, vegetables, and nuts influences the association between serum uric acid and hypertension in Korean adults: a nationwide survey (KNHANES 2016-2021). Asia Pac J Clin Nutr. 2025;34(1):131-40. doi: 10.6133/apjcn.202502_34(1).0013",
 "41. Kim K, Han K, Kim IY, Lee K, Ahn YB, Ko SH, et al. Association between diabetes duration and hyperuricemia: Korea National Health and Nutrition Examination Survey 2016 to 2021. Korean J Intern Med. 2026;41(1):143-51. doi: 10.3904/kjim.2024.436",
 "42. Jung JG, Kim JS, Oh MK. The role of the flushing response in the relationship between alcohol consumption and insulin resistance. Alcohol Clin Exp Res. 2010;34(10):1699-704. doi: 10.1111/j.1530-0277.2010.01256.x",
 "43. Jung JG, Kim JS, Yoon SJ, Oh MK. Relationships among alcohol consumption, facial flushing response, and metabolic syndrome in healthy men. Ann Epidemiol. 2012;22(7):480-6. doi: 10.1016/j.annepidem.2012.04.014",
 "44. Muscelli E, Natali A, Bianchi S, Bigazzi R, Galvan AQ, Sironi AM, et al. Effect of insulin on renal sodium and uric acid handling in essential hypertension. Am J Hypertens. 1996;9(8):746-52. doi: 10.1016/0895-7061(96)00098-2",
 "45. Brecher AS, Lehti MD. A hypothesis linking hypoglycemia, hyperuricemia, lactic acidemia, and reduced gluconeogenesis in alcoholics to inactivation of glucose-6-phosphatase activity by acetaldehyde. Alcohol. 1996;13(6):553-7. doi: 10.1016/s0741-8329(96)00067-5"
]

TEXT_RULES = [("탈수소효소", "탈수소화효소")]
CITE_RULES = [("[18, 39, 40]", "[18, 42, 43]"), ("요산의 배설을 줄인다[41]", "요산의 배설을 줄인다[44]"), ("실험 결과가 있다[42]", "실험 결과가 있다[45]")]

def p_text(p):
    return "".join(t.text or "" for t in p.iter(q("t")))

def replace_in_paragraph(p, rules, counts):
    ts = [t for t in p.iter(q("t")) if next(a for a in t.iterancestors(q("p"))) is p]
    if not ts: return
    for old, new in rules:
        while True:
            full = "".join(t.text or "" for t in ts)
            i = full.find(old)
            if i < 0: break
            counts[old] += 1
            pos = 0; start_k = None
            for k, t in enumerate(ts):
                L = len(t.text or "")
                if start_k is None and i < pos + L: start_k, off = k, i - pos
                pos += L
            remain = len(old)
            for k in range(start_k, len(ts)):
                txt = ts[k].text or ""; o = off if k == start_k else 0
                take = min(remain, len(txt) - o)
                ts[k].text = txt[:o] + (new if k == start_k else "") + txt[o + take:]
                ts[k].set(f"{{{XML}}}space", "preserve"); remain -= take
                if remain == 0: break

def make_par(template_p, text):
    # 서식(문단·첫 글자 런 속성)은 본뜨고 글자만 새로 넣는다
    p = etree.Element(q("p"))
    ppr = template_p.find(q("pPr"))
    if ppr is not None:
        ppr = copy.deepcopy(ppr)
        for s in ppr.findall(q("sectPr")): ppr.remove(s)
        p.append(ppr)
    r = etree.SubElement(p, q("r"))
    r0 = template_p.find(".//" + q("r"))
    rpr = r0.find(q("rPr")) if r0 is not None else None
    if rpr is not None: r.append(copy.deepcopy(rpr))
    t = etree.SubElement(r, q("t")); t.text = text; t.set(f"{{{XML}}}space", "preserve")
    return p

def main():
    zin = zipfile.ZipFile(SRC)
    root = etree.fromstring(zin.read("word/document.xml"))
    body = root.find(q("body"))
    counts = collections.Counter()
    paras = list(body.iter(q("p")))
    for p in paras: replace_in_paragraph(p, TEXT_RULES, counts)
    # 4부 4.4절 인용 번호(각 문구는 문서 안에 한 번만 있어야 함)
    for old, new in CITE_RULES:
        hits = [p for p in paras if old in p_text(p)]
        assert len(hits) == 1, (old, len(hits))
        replace_in_paragraph(hits[0], [(old, new)], counts)
    # 참고문헌 영역 바꾸기
    kids = list(body)
    note = [p for p in kids if p.tag == q("p") and p_text(p).startswith("추가할 참고문헌")]
    assert len(note) == 1
    note = note[0]; i0 = kids.index(note)
    old_refs = []
    for p in kids[i0 + 1:]:
        if p.tag == q("p") and re.match(r"^4[0-2]\.|^39\.", p_text(p)): old_refs.append(p)
        elif p.tag == q("p") and not p_text(p).strip(): continue
        else: break
    assert [p_text(p)[:3] for p in old_refs] == ["39.", "40.", "41.", "42."], [p_text(p)[:3] for p in old_refs]
    head_tpl = [p for p in kids if p.tag == q("p") and p_text(p).strip() == "5. 결론"]
    assert len(head_tpl) == 1
    heading = make_par(head_tpl[0], "참고문헌")
    # 제목이 쪽 끝에 홀로 남지 않도록 다음 문단(1번 문헌)과 같은 쪽에 두기
    hppr = heading.find(q("pPr"))
    if hppr is None: hppr = etree.Element(q("pPr")); heading.insert(0, hppr)
    if hppr.find(q("keepNext")) is None:
        ps = hppr.find(q("pStyle")); kn = etree.Element(q("keepNext"))
        hppr.insert(1 if ps is not None else 0, kn)
    entry_tpl = old_refs[0]
    new_nodes = [heading] + [make_par(entry_tpl, s) for s in REFS]
    for p in old_refs: body.remove(p)
    pos = list(body).index(note); body.remove(note)
    for k, n in enumerate(new_nodes): body.insert(pos + k, n)
    xml = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    with zipfile.ZipFile(OUT, "w", zipfile.ZIP_DEFLATED) as zo:
        for info in zin.infolist():
            if info.filename.endswith("/"): continue
            zo.writestr(info, xml if info.filename == "word/document.xml" else zin.read(info.filename))
    sys.stdout.reconfigure(encoding="utf-8")
    print("저장:", OUT)
    for old, new in TEXT_RULES + CITE_RULES: print(f"  {counts[old]}회  {old} → {new}")
    print(f"  참고문헌: 안내 문단 1개와 39–42번 4개를 지우고 제목 1개 + {len(REFS)}개 항목을 넣음")

if __name__ == "__main__":
    main()
