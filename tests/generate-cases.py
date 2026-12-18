import re2, sys
cases = [
 # literals and concatenation
 ("abc","xabcy"),("abc","ab"),("", "abc"),("a","")
 ,("a|b","cab"),("ab|cd","xcdab"),("a|ab","ab"),("ab|a","ab"),("|a","a"),("a|","a")
 # quantifiers
 ,("a*","aaa"),("a*","baaa"),("a+","baaa"),("a?","aa"),("a*?","aaa"),("a+?","aaa"),("a??","aa")
 ,("a{2}","aaaa"),("a{2,}","aaaaa"),("a{2,3}","aaaaa"),("a{2,3}?","aaaaa"),("a{0}b","ab"),("a{,2}","a{,2}")
 ,("a{","a{"),("a{1","a{1"),("x{2}y","xxy"),("(ab){2}","ababab"),("(a|b){3}","abba")
 ,("(a*)*","b"),("(a*)+","b"),("(a|b)*","abab"),("(a+|b+)*c","aabbc"),("(a*)(a*)","aaa"),("(a*?)(a*)","aaa")
 ,("(a+)(b+)?","aab"),("(a)|b","b"),("x*y+z?","xxyyy")
 # classes
 ,("[abc]+","xxbcay"),("[^abc]+","abxyzc"),("[a-c]+","zzabcz"),("[]a]+","a]a"),("[^]a]+","a]bcd"),("[a-]+","a-a"),("[-a]+","-a-")
 ,(r"[\d]+","ab123"),(r"[\w.]+","  a.b_c  "),(r"[^\s]+","  abc  "),("[[:alpha:]]+","12ab34"),("[[:^alpha:]]+","ab12cd"),("[[:digit:][:upper:]]+","aB1Cd")
 ,(r"[\x41-\x43]+","ABCD"),(r"[\n]","a\nb"),("[.]","a.b"),("[a-z0-9_]+","Hello_World9!")
 ,(r"\d+","abc123def"),(r"\D+","123abc456"),(r"\w+","!!foo_bar9!!"),(r"\W+","foo!?bar"),(r"\s+","a \t\nb"),(r"\S+","  ab  ")
 # dot
 ,(".","\n"),(".+","ab\ncd"),("(?s).+","ab\ncd"),("a.c","abc"),("a.c","a\nc")
 # anchors
 ,("^abc","abcabc"),("^abc","xabc"),("abc$","abcabc"),("abc$","abc\n"),("^$",""),("^$","a")
 ,("(?m)^b","a\nb"),("(?m)a$","a\nb"),("(?m)^$","a\n\nb"),(r"\Aab","ab"),(r"ab\z","abab"),("^","abc"),("$","abc")
 ,(r"\bfoo\b","a foo b"),(r"\bfoo\b","afoob"),(r"\Bfoo\B","afoob"),(r"\b","abc"),(r"\B","abc")
 ,("x*$","abxx"),("(^a|b)+","aab")
 # escapes
 ,(r"\.","a.b"),(r"\*\+\?","a*+?b"),(r"\x41","zA"),(r"\x{263a}","a\u263ab"),(r"\t","a\tb"),(r"\n","a\nb"),(r"\0","a\0b"),(r"\101","A"),(r"\QA.B\E","xA.By"),(r"\Qa.b","a.b"),(r"\Qab\E+","abbb")
 ,(r"a\-b","a-b"),(r"\#","#")
 # case folding
 ,("(?i)abc","xABCx"),("(?i)[a-c]+","xAbCx"),("(?i)k","\u212a"),("(?i)s","\u017f"),("(?i:a)b","Ab"),("(?i:a)b","AB"),("a(?i)b|c","aB"),("a(?i)b|c","C"),("(?i)[^a]","A"),("(?i)[^a]","b")
 # flags
 ,("(?U)a+","aaa"),("(?U)a+?","aaa"),("(?i)a(?-i)b","AB"),("(?i)a(?-i)b","Ab"),("(?ims)a","A"),("(?i-m)a","A")
 # groups
 ,("(a)(b)(c)","abc"),("(?:a)(b)","ab"),("(?P<first>a)(?P<second>b)","ab"),("(?<x>a)","a"),("((a)(b))","ab"),("(a)|(b)","b"),("(a(b)?)+","aba")
 # leftmost-first priority
 ,("(a|ab)(c|bcd)(d*)","abcd"),("(a+)(b+)","aaabbb"),("(.*)(\\d+)","abc123"),("(.*?)(\\d+)","abc123"),("(a*)+$","aab"),("(a|b)*?c","abc")
 # unicode
 ,("\u00e9+","caf\u00e9\u00e9"),(".","\u263a"),("[\u0100-\u0200]+","a\u0150\u0180b"),(r"\w+","\u00e9abc")
]
def dy(s):
    if s is None: return "#f"
    if any(ord(c)>255 for c in s):
        return "ustr(%s)" % ", ".join(str(ord(c)) for c in s)
    out=[]
    for ch in s:
        c=ord(ch)
        if ch=='"': out.append('\\"')
        elif ch=='\\': out.append('\\\\')
        elif 32<=c<127: out.append(ch)
        else: out.append("\\<%x>"%c)
    return '"'+''.join(out)+'"'
print("define constant $search-cases = vector(")
lines=[]
for p,s in cases:
    m=re2.compile(p).search(s)
    exp = "#f" if m is None else "vector(" + ", ".join(dy(g) for g in (m.group(0),)+m.groups()) + ")"
    lines.append("  vector(%s, %s, %s)" % (dy(p), dy(s), exp))
print(",\n".join(lines))
print(");")
fcases=[("abc","abc"),("abc","abcd"),("a|ab","ab"),("a*","aaa"),("a*?","aaa"),("(a+)(a*)","aaa"),("(a*?)(a*?)","aa"),(r"\d+","123"),(r"\d+","12a"),("","")]
print("\ndefine constant $full-match-cases = vector(")
lines=[]
for p,s in fcases:
    m=re2.compile(p).fullmatch(s)
    exp = "#f" if m is None else "vector(" + ", ".join(dy(g) for g in (m.group(0),)+m.groups()) + ")"
    lines.append("  vector(%s, %s, %s)" % (dy(p), dy(s), exp))
print(",\n".join(lines))
print(");")
errs=["(","(a",")","a)","[a","[z-a]","*","a**","a*+","+a","?","a{1001}","a{2,1}",r"\1",r"\8",r"\y",r"\p{Greek}" if False else r"\x{110000}",r"\xZ1","(?P<n>a)(?P<n>b)","(?P<>a)","(?P=n)","(?=a)","(?!a)","(?<=a)","(?<!a)","(?z)","(?i-)","(?)","[[:foo:]]","x{2}{3}","a\\", "{2}"]
print("\ndefine constant $error-cases = vector(")
lines=[]
for p in errs:
    try:
        re2.compile(p); print("NOT ERROR", p, file=sys.stderr)
    except Exception as e:
        lines.append("  "+dy(p))
print(",\n".join(lines))
print(");")
