#!/usr/bin/env python3
"""corpus.py DIR: writes messages of every common shape in DIR's folders
Inbox, Archive, Sent, Drafts, Trash, Spam and Lists, and odd and hostile ones
in Odd. All people and domains are made up."""
import base64
import io
import os
import random
import struct
import sys
import zipfile
import zlib
from datetime import datetime, timedelta, timezone
from email.message import EmailMessage
from email.policy import default as LF_LINES
from email.utils import format_datetime

ME = "Robin Vale <robin@work.example>"
NOW = datetime(2026, 12, 21, 18, 0, tzinfo=timezone(timedelta(hours=-8)))
rng = random.Random(7)


def png(width, height, rgb):
    def chunk(kind, data):
        return (struct.pack(">I", len(data)) + kind + data
                + struct.pack(">I", zlib.crc32(kind + data)))
    light = bytes(min(255, c + 40) for c in rgb)
    rows = b"".join(b"\x00" + b"".join(bytes(rgb) if (x // 16 + y // 16) % 2 else light for x in range(width))
                    for y in range(height))
    return (b"\x89PNG\r\n\x1a\n"
            + chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0))
            + chunk(b"IDAT", zlib.compress(rows)) + chunk(b"IEND", b""))


def pdf(title):
    return (f"%PDF-1.4\n1 0 obj<</Type/Catalog/Pages 2 0 R>>endobj\n"
            f"2 0 obj<</Type/Pages/Kids[3 0 R]/Count 1>>endobj\n"
            f"3 0 obj<</Type/Page/Parent 2 0 R/MediaBox[0 0 200 100]>>endobj\n"
            f"% {title}\ntrailer<</Root 1 0 R>>\n%%EOF\n").encode()


def archive(names):
    out = io.BytesIO()
    with zipfile.ZipFile(out, "w") as z:
        for name in names:
            z.writestr(zipfile.ZipInfo(name, (2026, 12, 1, 0, 0, 0)), "x\n")
    return out.getvalue()


class Corpus:
    def __init__(self, root):
        self.root = root
        self.count = 0
        for folder in ("Inbox", "Archive", "Sent", "Drafts", "Trash", "Spam", "Lists", "Odd"):
            for sub in ("cur", "new", "tmp"):
                os.makedirs(os.path.join(root, folder, sub), exist_ok=True)

    def put(self, data, when, folder, flags):
        self.count += 1
        base = f"{int(when.timestamp())}.{self.count:04d}.corpus"
        if flags is None:
            path = os.path.join(self.root, folder, "new", base)
        else:
            path = os.path.join(self.root, folder, "cur", f"{base}:2,{flags}")
        with open(path, "wb") as f:
            f.write(data)
        os.utime(path, (when.timestamp(), when.timestamp()))


def message(mid, sender, subject, hours_ago, to=ME, cc=None, reply_to_ids=(), headers=()):
    m = EmailMessage(policy=LF_LINES)
    m["From"] = sender
    m["To"] = to
    if cc:
        m["Cc"] = cc
    m["Subject"] = subject
    when = NOW - timedelta(hours=hours_ago)
    m["Date"] = format_datetime(when)
    m["Message-ID"] = f"<{mid}@corpus.example>"
    if reply_to_ids:
        m["In-Reply-To"] = f"<{reply_to_ids[-1]}@corpus.example>"
        m["References"] = " ".join(f"<{i}@corpus.example>" for i in reply_to_ids)
    for name, value in headers:
        m[name] = value
    m.corpus_when = when
    return m


def build(corpus):
    remote = "http://127.0.0.1:9"

    def add(m, folder="Inbox", flags="S"):
        corpus.put(m.as_bytes(), m.corpus_when, folder, flags)

    def plain(mid, sender, subject, hours_ago, body, folder="Inbox", flags="S",
              cte=None, charset="utf-8", **kw):
        m = message(mid, sender, subject, hours_ago, **kw)
        m.set_content(body, charset=charset, cte=cte)
        add(m, folder, flags)
        return m

    ana = "Ana Lima <ana@work.example>"
    ben = "Ben Okafor <ben@work.example>"
    chi = "Chiara Rossi <chiara@work.example>"
    dee = "Dee Park <dee@vendor.example>"

    # A work thread of eight with branches, quoting both ways, and two unread.
    plain("plan-1", ana, "Q1 launch plan", 80,
          "Robin, Ben,\n\nHere is the draft of the Q1 launch plan. Three things need a decision:\n\n"
          "1. the launch date (I propose 14 February)\n2. who writes the docs\n3. whether we keep the old importer\n\n"
          "Ana\n-- \nAna Lima | Product | +1 555 0100\n", cc=ben, to=ME)
    plain("plan-2", ben, "Re: Q1 launch plan", 78,
          "> 1. the launch date (I propose 14 February)\n\n14 February works.\n\n"
          "> 2. who writes the docs\n\nI can take the API half.\n\nBen\n",
          to=ana, cc=ME, reply_to_ids=("plan-1",))
    plain("plan-3", ME, "Re: Q1 launch plan", 76,
          "I'd drop the old importer. It has had 2 users this year.\n\nRobin\n",
          folder="Sent", to=ana, cc=ben, reply_to_ids=("plan-1",))
    plain("plan-4", chi, "Re: Q1 launch plan", 50,
          "Jumping in: one of those 2 users is our largest account.\n\n"
          "On Sat, 19 Dec 2026 Robin Vale wrote:\n> I'd drop the old importer. It has had 2 users this year.\n> \n> Robin\n",
          to=ana, cc=f"{ME}, {ben}", reply_to_ids=("plan-1", "plan-3"))
    plain("plan-5", ana, "Re: Q1 launch plan", 30,
          "Good catch. Keep it for one more release, then drop it?\n\n"
          "> Jumping in: one of those 2 users is our largest account.\n",
          to=chi, cc=f"{ME}, {ben}", reply_to_ids=("plan-1", "plan-3", "plan-4"))
    plain("plan-6", ben, "Re: Q1 launch plan", 28, "Fine by me.\n\nSent from my phone\n\n"
          "> Good catch. Keep it for one more release, then drop it?\n",
          to=ana, cc=f"{ME}, {chi}", reply_to_ids=("plan-1", "plan-3", "plan-4", "plan-5"))
    plain("plan-7", ana, "Re: Q1 launch plan", 6,
          "Then we are decided. Robin, can you write the announcement by Wednesday?\n\nAna\n",
          to=ME, cc=f"{ben}, {chi}", flags=None,
          reply_to_ids=("plan-1", "plan-3", "plan-4", "plan-5", "plan-6"))
    plain("plan-8", chi, "Importer: numbers (was: Q1 launch plan)", 5,
          "Numbers for the account, for the record: 41,200 rows imported in November.\n",
          to=ana, cc=ME, flags=None, reply_to_ids=("plan-1", "plan-3", "plan-4"))

    # A mailing list: patches and a deep chain.
    lst = "tinyhttp-devel@lists.example"

    def lheaders(extra=()):
        return (("List-Id", "tinyhttp development <tinyhttp-devel.lists.example>"),
                ("List-Post", f"<mailto:{lst}>"),
                ("List-Unsubscribe", "<mailto:tinyhttp-devel-leave@lists.example>"),
                ("Precedence", "list")) + tuple(extra)

    chain = []
    people = ["Sam Reyes <sam@dev.example>", "Ilse Vogel <ilse@uni.example>",
              "Kofi Mensah <kofi@isp.example>"]
    for i in range(12):
        mid = f"list-{i}"
        body = "\n".join(f"{'>' * (i - d)} point made at depth {d}" for d in range(i - 1, -1, -1))
        body += f"\n\nReply number {i}: keep-alive should time out after {15 + i} s.\n\n-- \n{people[i % 3].split(' <')[0]}\n"
        plain(mid, people[i % 3],
              ("" if i == 0 else "Re: ") + "[tinyhttp] RFC: default keep-alive timeout",
              60 - i * 3, body, folder="Lists", to=lst, reply_to_ids=tuple(chain),
              flags="S" if i < 8 else None, headers=lheaders())
        chain.append(mid)

    diff = ("Signed-off-by: Sam Reyes <sam@dev.example>\n---\n src/conn.c | 4 ++--\n"
            " 1 file changed, 2 insertions(+), 2 deletions(-)\n\n"
            "diff --git a/src/conn.c b/src/conn.c\nindex 1111111..2222222 100644\n"
            "--- a/src/conn.c\n+++ b/src/conn.c\n@@ -10,4 +10,4 @@ int conn_init(struct conn *c)\n"
            "-    c->timeout = 0;\n-    return 0;\n+    c->timeout = 15;\n+    return c->fd < 0 ? -1 : 0;\n }\n-- \n2.51.0\n")
    plain("patch-0", people[0], "[PATCH v2 1/2] conn: give keep-alive a timeout", 20, diff,
          folder="Lists", flags=None, to=lst, headers=lheaders())
    plain("patch-1", people[0], "[PATCH v2 2/2] docs: say what the default is", 19.9, diff.replace("conn.c", "conn.md"),
          folder="Lists", flags=None, to=lst, headers=lheaders())
    plain("list-inbox", "Weekly Digest <digest@lists.example>", "[announce] tinyhttp 3.0 released", 47,
          "tinyhttp 3.0 is out.\n\nChanges: https://tinyhttp.example/changes/3.0\n",
          to="announce@lists.example", flags=None,
          headers=(("List-Id", "<announce.lists.example>"),
                   ("List-Unsubscribe", "<https://lists.example/u/8812>, <mailto:leave@lists.example>"),
                   ("List-Unsubscribe-Post", "List-Unsubscribe=One-Click")))

    # HTML newsletters: table layout, remote pictures, tracking pixel.
    def newsletter(mid, sender, subject, hours_ago, headline, text_part, flags=None):
        html = f"""<!doctype html><html><head><style>
body{{background:#f2f2f2;margin:0}} .card{{background:#fff;border-radius:8px}}
h1{{font:700 28px Georgia;color:#1a1a1a}} .btn{{background:#d6336c;color:#fff;padding:12px 20px}}
@media (max-width:480px){{.col{{display:block;width:100%}}}}</style></head><body>
<div style="display:none">Preheader text nobody is meant to see</div>
<table width="600" align="center" cellpadding="0" class="card"><tr><td>
<img src="{remote}/{mid}/banner.png" width="600" height="120" alt="Winter sale banner">
<h1>{headline}</h1><p>Everything in the shop is reduced until <b>31 December</b>.</p>
<table><tr><td class="col"><img src="{remote}/{mid}/kettle.png" width="120" alt="Kettle"><br>Kettle, <s>$40</s> <b>$28</b></td>
<td class="col"><img src="{remote}/{mid}/lamp.png" width="120" alt="Lamp"><br>Lamp, <s>$25</s> <b>$19</b></td></tr></table>
<p><a class="btn" href="https://shop.example/sale?utm_source=mail&amp;utm_campaign=w26&amp;id=9f8a7b6c5d4e3f2a1b0c">Shop the sale</a></p>
<p style="font-size:11px;color:#999">You get this because you bought from us.
<a href="https://shop.example/unsubscribe?u=abc">Unsubscribe</a></p>
<img src="{remote}/{mid}/open.gif?u=robin" width="1" height="1" alt="">
</td></tr></table></body></html>"""
        m = message(mid, sender, subject, hours_ago, headers=(
            ("List-Unsubscribe", "<https://shop.example/unsubscribe?u=abc>"),
            ("List-Unsubscribe-Post", "List-Unsubscribe=One-Click")))
        if text_part:
            m.set_content(text_part)
            m.add_alternative(html, subtype="html")
        else:
            m.set_content(html, subtype="html")
        add(m, flags=flags)

    newsletter("news-1", "Northwind Shop <news@shop.example>", "❄️ Winter sale: up to 40% off everything", 9,
               "Winter sale", "View this email in your browser.\n")
    newsletter("news-2", "Northwind Shop <news@shop.example>", "Last chance: the sale ends tonight", 3,
               "Last chance", None)
    newsletter("news-3", "The Morning Brief <brief@paper.example>", "Morning Brief: rates, rail and rain", 11,
               "Rates, rail and rain", "Rates held. Rail strike off. Rain tomorrow.\n", flags="S")

    # HTML-only, no styling at all.
    m = message("html-only", "HR System <noreply@hr.work.example>", "Your leave request was approved", 14)
    m.set_content("<html><body><p>Hello Robin,</p><p>Your leave from <b>2 January</b> to "
                  "<b>9 January</b> was approved.</p><ul><li>Approver: Ana Lima</li><li>Days: 6</li></ul>"
                  f"<p><a href='https://hr.work.example/leave/4411'>View request</a></p></body></html>\n",
                  subtype="html")
    add(m, flags=None)

    # Misleading links.
    m = message("phish", "Your Bank <security@yourbank-alerts.example>", "Urgent: confirm your account", 8)
    m.set_content("Confirm your account at https://www.yourbank.example/login\n")
    m.add_alternative(f"""<html><body><p>Dear customer, your account will be closed in 24 hours.</p>
<p>Confirm it here: <a href="http://login.yourbank.example.attacker.test/verify">https://www.yourbank.example/login</a></p>
<p>Or <a href="http://192.0.2.7/x">sign in to yourbank.example</a>.</p>
<p>Help: <a href="https://xn--yourbnk-6fg.example/">https://yourb&#1072;nk.example/</a></p>
<p><a href="javascript:alert(1)">Privacy</a> <a href="file:///etc/passwd">Terms</a></p>
<form action="http://attacker.test/post"><input name="pin" type="password"><input type="submit" value="Verify"></form>
</body></html>""", subtype="html")
    add(m, flags=None)

    # Receipts.
    m = message("receipt-1", "City Transit <receipts@transit.example>", "Your receipt: monthly pass, $92.00", 26)
    m.set_content("Receipt 88-1204\nMonthly pass, January 2027: $92.00\nCard ending 4242\n")
    m.add_alternative("<table border=1><tr><th>Item</th><th>Amount</th></tr>"
                      "<tr><td>Monthly pass, January 2027</td><td align=right>$92.00</td></tr>"
                      "<tr><td>Total</td><td align=right><b>$92.00</b></td></tr></table>", subtype="html")
    m.add_attachment(pdf("receipt"), maintype="application", subtype="pdf", filename="receipt-88-1204.pdf")
    add(m, flags=None)
    plain("receipt-2", "Cloud Host <billing@host.example>", "Invoice INV-2026-12 is paid", 70,
          "Invoice INV-2026-12: $12.40, paid 18 December.\n")
    plain("receipt-3", "Bookshop <orders@books.example>", "Your order #5531 has shipped", 100,
          "Your order shipped. Track it: https://books.example/track/5531?t=aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\n")

    # Attachments, several at once, awkward names.
    m = message("attach-1", dee, "Contract and floor plans", 4, cc=ana)
    m.set_content("Robin,\n\nContract (PDF), floor plan (picture) and the sources (zip) attached.\n"
                  "Please sign page 3.\n\nDee\n")
    m.add_attachment(pdf("contract"), maintype="application", subtype="pdf", filename="Contract 2027 (final) v3.pdf")
    m.add_attachment(png(320, 200, (60, 110, 180)), maintype="image", subtype="png", filename="floor plan.png")
    m.add_attachment(archive(["a.c", "b.c"]), maintype="application", subtype="zip", filename="sources.zip")
    add(m, flags=None)

    m = message("attach-names", "Mallory <m@odd.example>", "Files with difficult names", 33)
    m.set_content("Three files with difficult names.\n")
    m.add_attachment(b"echo hi\n", maintype="application", subtype="octet-stream", filename="../../.bashrc")
    m.add_attachment(b"r\n", maintype="application", subtype="octet-stream", filename="Résumé – 履歴書.txt")
    m.add_attachment(b"MZ\x00\x00", maintype="application", subtype="pdf", filename="invoice.pdf\u202egpj.exe")
    add(m, flags="S")

    inner = message("fwd-inner", "Old Client <old@client.example>", "Original complaint", 500)
    inner.set_content("The export has been broken since Tuesday.\n")
    m = message("attach-eml", ben, "Fwd: Original complaint (attached)", 40)
    m.set_content("Attached as a message.\n")
    m.add_attachment(inner)
    add(m)

    # Inline pictures (cid).
    m = message("inline-1", chi, "Screenshots of the layout bug", 7)
    m.set_content("The sidebar overlaps the text. [image: before]\n\nAfter my fix: [image: after]\n")
    m.add_alternative("<html><body><p>The sidebar overlaps the text:</p><p><img src='cid:before@c' alt='before'></p>"
                      "<p>After my fix:</p><p><img src='cid:after@c' alt='after'></p><p>Chiara</p></body></html>",
                      subtype="html")
    html_part = m.get_payload()[1]
    html_part.add_related(png(400, 160, (190, 70, 60)), "image", "png", cid="<before@c>", filename="before.png")
    html_part.add_related(png(400, 160, (60, 150, 90)), "image", "png", cid="<after@c>", filename="after.png")
    add(m, flags=None)

    m = message("photo-1", "Mum <mum@home.example>", "photos from Sunday", 45)
    m.set_content("Love, Mum\n")
    for i, rgb in enumerate([(200, 160, 40), (90, 60, 150), (40, 140, 140)]):
        m.add_attachment(png(640, 480, rgb), maintype="image", subtype="png",
                         filename=f"IMG_{2210 + i}.png", disposition="inline")
    add(m)

    # Long subject, long recipient list, long line.
    everyone = ", ".join(f"Person Number{i} <person{i}@work.example>" for i in range(40))
    plain("long-1", "Facilities <facilities@work.example>",
          "Reminder: the third-floor kitchen, the meeting rooms 3.01 through 3.14 and both lifts on the east side "
          "of the building will be closed for maintenance from Monday 4 January until further notice", 22,
          "Please plan around it. " * 60 + "\n", to=f"{ME}, {everyone}", flags=None)

    # Other scripts and charsets.
    plain("ja-1", "山田太郎 <taro@jp.example>", "打ち合わせの日程について", 13,
          "ロビン様\n\nお世話になっております。来週の打ち合わせは火曜日の午後3時でいかがでしょうか。\n\n山田\n",
          charset="iso-2022-jp", cte="7bit", flags=None)
    plain("zh-1", "王伟 <wei@cn.example>", "发票和付款信息", 55,
          "您好，\n\n附件是十二月的发票。请在月底前付款。\n\n王伟\n", charset="gb2312", cte="base64")
    plain("ko-1", "김민지 <minji@kr.example>", "회의록 공유드립니다", 57,
          "안녕하세요,\n\n지난 회의록을 공유드립니다.\n", charset="euc-kr", cte="base64")
    plain("ru-1", "Ольга Петрова <olga@ru.example>", "Отчёт за декабрь", 58,
          "Здравствуйте,\n\nОтчёт готов, посмотрите, пожалуйста.\n", charset="koi8-r", cte="8bit")
    plain("el-1", "Νίκος <nikos@gr.example>", "Καλές γιορτές", 59, "Χρόνια πολλά σε όλους!\n")
    plain("emoji-1", "🎉 Party Committee <party@work.example>", "🎄🎁 Holiday party: RSVP by Friday 🥳", 15,
          "Food 🍜, music 🎶, no speeches 🙅. Family welcome 👨‍👩‍👧.\n", flags=None)

    # Right to left.
    plain("he-1", "דנה כהן <dana@il.example>", "פגישה ביום חמישי", 16,
          "שלום רובין,\n\nהאם אפשר להיפגש ביום חמישי בשעה 10:00? צירפתי את הקישור: https://meet.example/abc\n\nדנה\n",
          flags=None)
    plain("ar-1", "ليلى حسن <layla@eg.example>", "تقرير المشروع", 62,
          "مرحباً روبن،\n\nالتقرير جاهز. عدد الصفحات 24 والموعد النهائي 31 December.\n\nليلى\n")

    # Calendar invitation.
    ics = ("BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//corpus//EN\r\nMETHOD:REQUEST\r\nBEGIN:VEVENT\r\n"
           "UID:review-42@work.example\r\nSEQUENCE:0\r\nDTSTAMP:20261221T120000Z\r\n"
           "DTSTART:20270105T180000Z\r\nDTEND:20270105T190000Z\r\nSUMMARY:Launch review\r\n"
           "LOCATION:Room 3.02\r\nORGANIZER;CN=Ana Lima:mailto:ana@work.example\r\n"
           "ATTENDEE;CN=Robin Vale;RSVP=TRUE;PARTSTAT=NEEDS-ACTION:mailto:robin@work.example\r\n"
           "ATTENDEE;CN=Ben Okafor;PARTSTAT=ACCEPTED:mailto:ben@work.example\r\n"
           "END:VEVENT\r\nEND:VCALENDAR\r\n")
    m = message("invite-1", ana, "Invitation: Launch review @ Tue 5 Jan 2027 10:00", 2)
    m.set_content("Ana Lima invites you to: Launch review\nWhen: Tue 5 Jan 2027 10:00-11:00 PST\nWhere: Room 3.02\n")
    m.add_alternative(ics, subtype="calendar", params={"method": "REQUEST"})
    add(m, flags=None)

    # Large enough for its size to be told in MB.
    m = message("big-1", dee, "Site survey video", 17)
    m.set_content("The survey video is attached. It is large.\n")
    m.add_attachment(rng.randbytes(1200000), maintype="video", subtype="mp4", filename="survey.mp4")
    add(m, flags=None)

    # format=flowed, Reply-To, Mail-Followup-To.
    m = message("flowed-1", "Kofi Mensah <kofi@isp.example>", "Lunch next week?", 18)
    m.set_content("This paragraph is sent as format=flowed, so a reader that knows it \n"
                  "joins these lines into one and wraps them to the window, and one that \n"
                  "does not shows hard breaks.\n\n> and this quoted line continues \n> onto the next\n")
    m.set_param("format", "flowed")
    add(m, flags=None)
    plain("replyto-1", "Events via Meetup <noreply@events.example>", "Ilse Vogel sent you a message", 21,
          "Are you coming on the 8th?\n", headers=(("Reply-To", "Ilse Vogel <ilse@uni.example>"),), flags=None)

    # A signed message.
    m = message("signed-1", "Ilse Vogel <ilse@uni.example>", "Signed: the release checksums", 36)
    m.set_content("sha256  5f70bf18a08660070e7a...  tinyhttp-3.0.tar.gz\n")
    m.make_mixed()
    m.replace_header("Content-Type",
                     'multipart/signed; protocol="application/pgp-signature"; micalg=pgp-sha256')
    m.add_attachment(b"-----BEGIN PGP SIGNATURE-----\n\nnot a real signature\n-----END PGP SIGNATURE-----\n",
                     maintype="application", subtype="pgp-signature", filename="signature.asc")
    add(m)

    # Broken messages.
    corpus.put(b"From: broken@odd.example\nTo: robin@work.example\nSubject: =?utf-8?B?not-base64!!?= broken one\n"
               b"MIME-Version: 1.0\nContent-Type: multipart/mixed; boundary=\"nope\"\n\n"
               b"--something-else\nContent-Type: text/plain; charset=utf-8\n\n"
               b"The boundary does not match and this byte is not UTF-8: \xff\xfe\n",
               NOW - timedelta(hours=25), "Inbox", None)
    corpus.put(b"From: =?x-unknown?Q?Nobody?= <nobody@odd.example>\nSubject: truncated attachment, no date, no id\n"
               b"MIME-Version: 1.0\nContent-Type: multipart/mixed; boundary=b\n\n--b\n"
               b"Content-Type: text/plain; charset=made-up-charset\n\nThe file below is cut off.\n--b\n"
               b"Content-Type: application/pdf\nContent-Transfer-Encoding: base64\n"
               b"Content-Disposition: attachment; filename=cut.pdf\n\nJVBERi0xLjQKMSAwIG9iajw8L1R5cGUvQ2F0YWx",
               NOW - timedelta(hours=38), "Inbox", "S")

    # A draft, older sent mail, archive, trash, spam.
    plain("draft-1", ME, "Announcement draft", 1,
          "Hello all,\n\nOn 14 February we launch\n", folder="Drafts", flags="DS", to="all@work.example")
    plain("sent-1", ME, "Re: Lunch next week?", 200, "Tuesday works.\n", folder="Sent",
          to="Kofi Mensah <kofi@isp.example>")
    for i, (who, what) in enumerate([
            (ana, "Notes from the offsite"), (ben, "The build is red again"), (chi, "Design tokens, round two"),
            (dee, "Quote for the chairs"), (ana, "Holiday cover rota")]):
        plain(f"old-{i}", who, what, 300 + 40 * i, f"{what}: details inside. The importer is mentioned here.\n",
              folder="Archive")
    plain("trash-1", "Promo <p@promo.example>", "You have been selected", 90, "No.\n", folder="Trash", flags="ST")
    plain("spam-1", "Prince <prince@spam.example>", "Confidential business proposal", 91,
          "Dear friend, the importer of gold...\n", folder="Spam", flags=None)

    plain("flagged-1", ana, "Expense report due 31 December", 48,
          "Submit your expenses by the 31st.\n", flags="FS")


def odd(corpus):
    sent = b"Tue, 01 Dec 2026 09:00:00 +0000"

    def headers(name, subject=None, extra=b"", sender=b"Al <al@odd.example>", date=sent):
        return (b"From: " + sender + b"\nTo: robin@work.example\nSubject: " + (subject or name) + b"\nMessage-ID: <" + name
                + b"@odd.example>\nDate: " + date + b"\nMIME-Version: 1.0\n" + extra)

    def put(data):
        corpus.put(data, NOW, "Odd", "S")

    def parts(kind, *items, boundary=b"b"):
        return (b"Content-Type: multipart/" + kind + b"; boundary=" + boundary + b"\n\n"
                + b"".join(b"--" + boundary + b"\n" + item + b"\n" for item in items) + b"--" + boundary + b"--\n")

    text = b"Content-Type: text/plain\n\n"
    html = b"Content-Type: text/html\n\n"
    eight_bit = b"Content-Transfer-Encoding: 8bit\n\n"
    utf8 = b"Content-Type: text/plain; charset=utf-8\n"

    put(headers(b"latin-as-utf8") + utf8 + eight_bit + b"caf\xe9 na\xefve\n")
    put(headers(b"unknown-charset") + b"Content-Type: text/plain; charset=x-foo\n" + eight_bit + b"caf\xe9 \xff\xfe\n")
    put(headers(b"raw-header", b"raw \xe9\xff header", sender=b"R\xe9mi <remi@odd.example>") + text + b"x\n")
    put(headers(b"control", b"nul \x00 subject") + utf8 + b"\na\x00b\x01\x1b[31m\n")
    put(headers(b"surrogate") + utf8 + eight_bit + b"x \xed\xa0\x80 y \xf4\x90\x80\x80 z\n")
    put(headers(b"file-name") + parts(b"mixed", b"Content-Type: application/pdf; name=\"caf\xe9.pdf\"\n"
                                      b"Content-Disposition: attachment; filename=\"caf\xe9.pdf\"\n\nx"))
    for depth in (50, 300, 600):
        inner = text + b"bottom"
        for i in range(depth):
            inner = parts(b"mixed", inner, boundary=b"b%d" % i)
        put(headers(b"deep-%d" % depth) + inner)
    put(headers(b"many-parts") + parts(b"mixed", *([b"\nx"] * 50000)))
    put(b"\nno headers at all\n")
    put(b"From: a@odd.example\nMessage-ID: <no-date@odd.example>\nTo: robin@work.example\n\nno subject and no date\n")
    put(headers(b"year-9999", date=b"Fri, 31 Dec 9999 23:59:59 +0000") + text + b"x\n")
    put(headers(b"year-1900", date=b"Mon, 01 Jan 1900 00:00:00 +0000") + text + b"x\n")
    put(headers(b"long-subject", b"L" * 200000) + text + b"x\n")
    put(b"From: al@odd.example\nTo: " + b",\n ".join(b"p%d@odd.example" % i for i in range(20000))
        + b"\nSubject: 20000 recipients\nMessage-ID: <recipients@odd.example>\nDate: " + sent + b"\n\nx\n")
    put(headers(b"forwarded") + parts(b"mixed", text + b"see", b"Content-Type: message/rfc822\n\n" + headers(b"inner")
        + parts(b"alternative", text + b"inner text", html + b"<p>inner page</p>", boundary=b"c")))
    put(headers(b"calendar") + b"Content-Type: text/calendar; method=REQUEST\n\nBEGIN:VCALENDAR\nEND:VCALENDAR\n")
    put(headers(b"csv") + parts(b"mixed", text + b"see", b"Content-Type: text/csv\nContent-Disposition: attachment; filename=big.csv\n\n"
                                + b"a,b,c\n" * 500000))
    put(headers(b"encrypted") + b"Content-Type: multipart/encrypted; protocol=\"application/pgp-encrypted\"; boundary=b\n\n--b\n"
        b"Content-Type: application/pgp-encrypted\n\nVersion: 1\n--b\nContent-Type: application/octet-stream\n\n"
        b"-----BEGIN PGP MESSAGE-----\nabc\n-----END PGP MESSAGE-----\n--b--\n")
    put(headers(b"signed") + b"Content-Type: multipart/signed; protocol=\"application/pgp-signature\"; micalg=pgp-sha1; boundary=b\n\n--b\n"
        + text + b"signed text\n--b\nContent-Type: application/pgp-signature\n\n-----BEGIN PGP SIGNATURE-----\nabc\n"
        b"-----END PGP SIGNATURE-----\n--b--\n")
    put(headers(b"twice", b"first copy") + text + b"the real one\n")
    put(headers(b"twice", b"second copy", sender=b"Mallory <m@odd.example>") + text + b"the forged one\n")
    put(headers(b"list", extra=b"List-Id: <l.example>\nList-Unsubscribe: <mailto:u@l.example>\n") + text + b"x\n")
    put(headers(b"plain") + text + b"fine\n")
    put(headers(b"heavy", extra=b"In-Reply-To: <plain@odd.example>\nReferences: <plain@odd.example>\n") + utf8 + b"\n"
        + (b"\x01" * 900 + b"\n") * 13300)
    put(headers(b"apple") + parts(b"alternative", text + b"plain version, no files", parts(
        b"mixed", html + b"<p>before the file</p>",
        b"Content-Type: application/pdf; name=contract.pdf\nContent-Disposition: inline; filename=contract.pdf\n\nPDF",
        html + b"<p>after the file: please sign page 3</p>", boundary=b"c")))
    put(headers(b"content-id") + parts(b"mixed", html + b"<p>See the attached contract.</p>",
        b"Content-Type: application/pdf; name=contract.pdf\nContent-Disposition: attachment; filename=contract.pdf\n"
        b"Content-ID: <f_abc123>\n\nPDF"))
    put(headers(b"two-texts") + parts(b"mixed", text + b"first part", text + b"second part: the real answer"))
    put(headers(b"wrong-boundary") + b"Content-Type: multipart/mixed; boundary=WRONG\n\n--RIGHT\n" + text + b"lost text\n--RIGHT--\n")
    put(headers(b"related") + parts(b"alternative", text + b"see the chart", parts(
        b"related", html + b"<p>the chart: <img src='cid:chart' alt='chart'></p>",
        b"Content-Type: image/png\nContent-ID: <chart>\nContent-Disposition: inline; filename=chart.png\nContent-Transfer-Encoding: base64\n\n"
        b"iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAAAAAA6fptVAAAACklEQVR4nGNgAAAAAgABSK+kcQAAAABJRU5ErkJggg==", boundary=b"c")))
    put(headers(b"three-forms") + parts(b"alternative", text + b"the plain form", html + b"<p>an earlier page</p>",
                                        html + b"<p>the last page</p>"))


corpus = Corpus(sys.argv[1])
build(corpus)
odd(corpus)
