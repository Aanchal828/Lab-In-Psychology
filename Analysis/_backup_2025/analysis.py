"""Delay discounting analysis using Kirby, Petry & Bickel's (1999) scoring.
For each participant k is the value most consistent with their choices; when several
values tie, their geometric mean is taken. The group geometric mean of k is also given.

HOW TO RUN: put this file next to the data/ folder PsychoPy creates, open it in
PsychoPy Coder and press Run (or run: python analysis.py).
It reads every .csv in data/ and writes an Excel workbook with an "Analysis" sheet,
one raw-data sheet per participant (and a "Plots" sheet where relevant)."""
# ---------------------------------------------------------------- shared helpers
import glob, os, sys
import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
DATA = os.path.join(HERE, 'data')


def load_files(required_col):
    """Read every PsychoPy .csv in the data folder. Returns {participant: trial rows}."""
    files = sorted(glob.glob(os.path.join(DATA, '*.csv')))
    if not files:
        sys.exit('No .csv files found in ' + DATA + '\nRun the experiment first (PsychoPy saves into data/).')
    out = {}
    for f in files:
        d = pd.read_csv(f)
        if required_col not in d.columns:
            print('skipping', os.path.basename(f), '(no', required_col, 'column - incomplete run?)')
            continue
        pid = str(d['participant'].dropna().iloc[0]) if 'participant' in d and d['participant'].notna().any() \
            else os.path.basename(f)
        if pid in out:
            pid = pid + '_' + os.path.basename(f)[-21:-4]
        out[pid] = d
    if not out:
        sys.exit('None of the data files contained trial data.')
    return out


def clean_sheet_name(name):
    for ch in '[]:*?/\\':
        name = name.replace(ch, '_')
    return name[:31]


def write_workbook(path, raw, analysis_tables, notes, images=()):
    """raw: {participant: DataFrame}; analysis_tables: [(title, DataFrame)] all on one 'Analysis' sheet."""
    with pd.ExcelWriter(path, engine='openpyxl') as xw:
        row = 0
        pd.DataFrame({'Notes': notes}).to_excel(xw, sheet_name='Analysis', index=False, startrow=row)
        row += len(notes) + 3
        for title, df in analysis_tables:
            pd.DataFrame({title: []}).to_excel(xw, sheet_name='Analysis', index=False, startrow=row)
            df.to_excel(xw, sheet_name='Analysis', index=False, startrow=row + 1)
            row += len(df) + 4
        for pid, d in raw.items():
            d.to_excel(xw, sheet_name=clean_sheet_name('Data ' + pid), index=False)
        ws = xw.book['Analysis']
        ws.column_dimensions['A'].width = 34
        for col in 'BCDEFGHIJ':
            ws.column_dimensions[col].width = 18
        xw.book.move_sheet('Analysis', offset=-(len(xw.book.sheetnames) - 1))
        if images:
            from openpyxl.drawing.image import Image as XLImage
            wsp = xw.book.create_sheet('Plots')
            r = 1
            for img in images:
                wsp.add_image(XLImage(img), 'A' + str(r))
                r += 30
    print('Saved', path)


# ---------------------------------------------------------------- analysis
import numpy as np

def kirby_k(items):
    """items: DataFrame with k_indiff and later (1 = chose delayed reward)."""
    ks = np.sort(items['k_indiff'].unique())
    # candidate k values: below all items, between each adjacent pair (geometric midpoint), above all items
    cands = [(ks[0], -np.inf)] + [(np.sqrt(a * b), np.sqrt(a * b)) for a, b in zip(ks[:-1], ks[1:])] + [(ks[-1], np.inf)]
    cons = []
    for value, threshold in cands:
        pred_later = items['k_indiff'] > threshold
        cons.append(np.mean(pred_later == (items['later'] == 1)))
    cons = np.array(cons)
    best = [v for (v, _), c in zip(cands, cons) if c == cons.max()]
    return float(np.exp(np.mean(np.log(best)))), float(cons.max())

raw = load_files('k_indiff')
rows, item_tabs = [], []
for pid, d in raw.items():
    t = d[d['k_indiff'].notna() & d['key_resp.keys'].notna()].copy()
    t['later'] = (t['key_resp.keys'] == 'l').astype(int)
    it = t.groupby(['item', 'reward_today', 'future_reward', 'delay', 'k_indiff'])['later'].mean().reset_index()
    it = it.rename(columns={'later': 'proportion later'})
    it['later'] = (it['proportion later'] >= 0.5).astype(int)      # majority choice across repetitions
    k, cons = kirby_k(it)
    sizes = {'small': it[it['future_reward'] <= 3500], 'medium': it[(it['future_reward'] >= 5000) & (it['future_reward'] <= 6000)],
             'large': it[it['future_reward'] >= 7500]}
    r = {'participant': pid, 'trials': len(t), 'proportion later choices': round(t['later'].mean(), 3),
         'k (overall)': round(k, 5), 'ln(k)': round(np.log(k), 3), 'consistency (%)': round(100 * cons, 1)}
    for name, sub in sizes.items():
        r[f'k ({name} rewards)'] = round(kirby_k(sub)[0], 5)
    rows.append(r)
    it.insert(0, 'participant', pid)
    item_tabs.append(it.sort_values('k_indiff'))
s = pd.DataFrame(rows)
gm = pd.DataFrame([{'measure': 'geometric mean of k across participants', 'value': round(float(np.exp(np.log(s['k (overall)']).mean())), 5)},
                   {'measure': 'arithmetic mean of ln(k)', 'value': round(float(np.log(s['k (overall)']).mean()), 3)},
                   {'measure': 'participants', 'value': len(s)}])
notes = ['Hyperbolic model: V = A / (1 + kD). Each item has an indifference k = (later/today - 1) / delay.',
         'Choosing LATER on an item means the participant\'s k is below that item\'s k. k = value that best fits all choices;',
         'ties are resolved by the geometric mean of the tied values (Kirby et al., 1999). Higher k = steeper discounting = more impulsive.',
         'Amounts are Kirby\'s original amounts x 100 in rupees (k values are unchanged by this scaling).']
write_workbook(os.path.join(HERE, 'delay_discounting_analysis.xlsx'), raw,
               [('Per participant', s), ('Geometric mean', gm), ('Item-level choices (sorted by k)', pd.concat(item_tabs))], notes)
print(s.to_string(index=False)); print(gm.to_string(index=False))
