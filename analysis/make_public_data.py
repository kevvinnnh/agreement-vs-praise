# Builds the public data file (data/agreevpra.csv) from the raw Qualtrics export.
# Run: python3 analysis/make_public_data.py  (set SRC below to the raw export).
# Keeps the 826 full-study responses and removes identifiers, free text,
# chat transcripts, and chatbot keys. Also writes per_person_words.csv
# (mean words per participant message), computed from the transcripts
# before they are removed.
import csv, json, re, statistics
csv.field_size_limit(10**9)
SRC = 'agreevpra_raw.csv'   # the raw Qualtrics export (not posted)
r = csv.reader(open(SRC, encoding='utf-8-sig'))
h = next(r); q = next(r); imp = next(r); rows = list(r)
ix = {}
for i, c in enumerate(h): ix.setdefault(c, i)

# full study only: drop previews and the October pilot (8-turn chats)
full = [x for x in rows if not (x[ix['Status']] == 'Survey Preview' or x[ix['DistributionChannel']] == 'preview')
        and x[ix['vpMaxTurns']] != '8']
print('full-study rows:', len(full))

# words per participant message, parsed the same way as the R script
def user_words(x):
    bank = x[ix['vpTranscriptActiveBank']] or 'A'
    try: n = int(x[ix[f'vpTranscript{bank}ChunkCount']])
    except: return None
    if n < 1: return None
    txt = ''.join(re.sub(r'^vp3:', '', x[ix[f'vpTranscript{bank}{k:02d}']]) for k in range(1, n + 1))
    try: j = json.loads(txt)
    except Exception: return None
    w = [len(re.findall(r'\S+', t['user']['content'])) for t in j.get('turns', [])]
    return statistics.mean(w) if w else None

words = [(x[ix['ResponseId']], user_words(x)) for x in full]
with open('per_person_words.csv', 'w', newline='') as f:
    wr = csv.writer(f); wr.writerow(['ResponseId', 'user_words'])
    for rid, w in words:
        if w is not None: wr.writerow([rid, repr(w) if isinstance(w, float) else w])
print('people with a readable transcript:', sum(w is not None for _, w in words))

# columns to remove
drop_exact = {'ProlificID', 'personal_explain', 'TechnicalIssues_2_TEXT', 'SycophancyDefinition',
              'Gender_6_TEXT', 'Race_6_TEXT', 'Comments', 'UserAgent', 'EndDate', 'RecordedDate',
              'vpKeyEnvelope', 'vpElevenLabsKeyEnvelope', 'vpCheckpointEnvelope', 'vpConfigHash',
              'vpKeyEnvelopeFingerprint', 'vpSessionId', 'vpAttemptId', 'vpTranscriptReceipt'}
def dropped(c):
    return (c in drop_exact or c.startswith('__js_') or c.startswith('vpSystemPrompt')
            or re.match(r'^vpTranscript[AB]?\d\d$', c) or c.endswith('Sha256'))
keep = [i for i, c in enumerate(h) if not dropped(c)]
print('columns kept:', len(keep), 'of', len(h))
print('removed:', [c for c in h if dropped(c) and not re.match(r'^(__js_|vpTranscript[AB]\d\d)', c)])

with open('agreevpra.csv', 'w', newline='', encoding='utf-8') as f:
    wr = csv.writer(f)
    for row in [h, q, imp] + full:
        wr.writerow([row[i] if i < len(row) else '' for i in keep])
