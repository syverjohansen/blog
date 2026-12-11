"""Presentation only; consume the saved optimized lineup without recalculating it."""
from html import escape

CSS = '''
.fxc-lineup{margin:1.5rem 0 2rem;font-variant-numeric:tabular-nums}
.fxc-lineup *{box-sizing:border-box}
.fxc-lineup .fxc-summary{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:16px;padding:18px 0;border-top:2px solid currentColor;border-bottom:1px solid color-mix(in srgb,currentColor 18%,transparent);margin:0 0 28px}
.fxc-lineup .fxc-label{display:block;font-size:13px;line-height:1.5;opacity:.75}
.fxc-lineup .fxc-value{display:block;font-size:22px;font-weight:700;line-height:1.6}
.fxc-lineup h4{font-size:18px;margin:28px 0 12px}
.fxc-lineup .fxc-count{font-size:14px;font-weight:400;opacity:.7;margin-left:8px}
.fxc-lineup table{width:100%;border-collapse:collapse;table-layout:fixed;margin:0 0 26px;font-size:16px;line-height:1.5}
.fxc-lineup th,.fxc-lineup td{padding:12px 14px!important;text-align:left;vertical-align:top;border-bottom:1px solid color-mix(in srgb,currentColor 14%,transparent);white-space:normal;overflow-wrap:break-word}
.fxc-lineup th{font-size:13px;font-weight:600;opacity:.75;background:color-mix(in srgb,currentColor 4%,transparent)}
.fxc-lineup .fxc-team{font-weight:650}
.fxc-lineup .fxc-member{display:block}
.fxc-lineup .fxc-number{text-align:right;white-space:nowrap}
.fxc-lineup col:nth-child(1){width:24%}.fxc-lineup col:nth-child(2){width:42%}.fxc-lineup col:nth-child(3){width:16%}.fxc-lineup col:nth-child(4){width:18%}
.fxc-lineup .fxc-note{font-size:14px;line-height:1.6;opacity:.78;margin-top:16px}
@media(max-width:600px){
.fxc-lineup .fxc-summary{grid-template-columns:repeat(2,minmax(0,1fr));gap:12px}.fxc-lineup .fxc-summary>div:first-child{grid-column:1/-1}.fxc-lineup .fxc-value{font-size:20px}.fxc-lineup .fxc-label{font-size:13px}
.fxc-lineup table,.fxc-lineup tbody{display:block}.fxc-lineup colgroup,.fxc-lineup thead{display:none}
.fxc-lineup tr{display:grid;grid-template-columns:1fr 1fr;gap:0 16px;padding:16px 0;border-bottom:1px solid color-mix(in srgb,currentColor 18%,transparent)}
.fxc-lineup td{display:block;border:0;padding:4px 0!important}.fxc-lineup td:first-child,.fxc-lineup td:nth-child(2){grid-column:1/-1}
.fxc-lineup .fxc-team{font-size:16px}.fxc-lineup td:nth-child(2){padding-bottom:10px!important;opacity:.85}
.fxc-lineup .fxc-number{text-align:left}.fxc-lineup .fxc-number:before{content:attr(data-label);display:block;font-size:13px;opacity:.7;margin-bottom:3px}
}
'''

def render_lineup(result):
    rows=result['rows']
    assert len(rows)==sum(result['counts'].values())
    assert sum(r['price'] for r in rows)==result['total_price']
    remaining=result['budget']-result['total_price']
    output=['### Recommended FantasyXC lineup','', '<style>'+CSS+'</style>',
            '<section class="fxc-lineup" aria-label="Recommended FantasyXC team lineup">',
            '<div class="fxc-summary">']
    for label,value in [('Budget used',f"{result['total_price']:,} / {result['budget']:,}"),
                        ('Budget remaining',f'{remaining:,}'),
                        ('Projected points',f"{result['expected_points']:.2f}")]:
        output.append(f'<div><span class="fxc-label">{label}</span><span class="fxc-value">{value}</span></div>')
    output.append('</div>')
    for sex,title in [('M','Men'),('L','Women')]:
        selected=sorted((r for r in rows if r['sex']==sex),key=lambda r:(-r['expected_points'],r['game_team_id']))
        output.append(f'<h4>{title} <span class="fxc-count">{len(selected)} teams selected</span></h4>')
        output.append(f'<table aria-label="{title} selected teams"><colgroup><col/><col/><col/><col/></colgroup><thead><tr><th scope="col">Team</th><th scope="col">Athletes</th><th scope="col" class="fxc-number">Price</th><th scope="col" class="fxc-number">Projected pts</th></tr></thead><tbody>')
        for r in selected:
            name=r['team'].rsplit(' ',1);display=name[0].title()+' '+name[1]
            members=''.join('<span class="fxc-member">'+escape(n)+'</span>' for n in r['members'])
            output.append(f'<tr data-game-id="{int(r["game_team_id"])}"><td class="fxc-team">{escape(display)}</td><td>{members}</td><td class="fxc-number" data-label="Price">{r["price"]:,}</td><td class="fxc-number" data-label="Projected points">{r["expected_points"]:.2f}</td></tr>')
        output.append('</tbody></table>')
    output.append('<p class="fxc-note">Sorted by projected points within each group. The lineup is optimized across both groups together, with up to six teams per group. Projections are estimates, not guaranteed scores.</p></section>')
    output.append('\nGame closes **'+escape(result['trading_close'])+'**. [FantasyXC rules](https://www.fantasyxc.se/info/rules).\n')
    return '\n'.join(output)+'\n'
