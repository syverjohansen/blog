/* Official finish places and rating order are separate source facts. */
(function (root) {
    'use strict';
    const names=root.AlpineDisplayNames||(typeof module!=='undefined'&&module.exports?require('./alpine-display-names.js'):null);
    const labels = {FINISHED:'Finished', DNF2:'DNF — run 2', DNS2:'DNS — run 2', DSQ2:'DSQ — run 2', DNQ:'Did not qualify', DNF1:'DNF — run 1', DSQ1:'DSQ — run 1', DNS1:'DNS — run 1'};
    function visibleRows(input) {
        if (!Array.isArray(input)) throw new Error('Invalid race result payload');
        const modern=input.some(row=>row.result_status!==undefined);
        if (modern && input.some(row=>!Object.hasOwn(labels,row.result_status))) throw new Error('Mixed or invalid race observation statuses');
        return input.filter(row=>row.result_status!=='DNS1').slice().sort((a,b)=>modern?a.elo_order-b.elo_order:a.place-b.place);
    }
    function number(value) { return Number.isFinite(value)?value.toFixed(1):'Not recorded'; }
    function cell(doc,row,value) {
        const td=doc.createElement('td');td.className='px-6 py-4';
        td.textContent=value===null||value===undefined||value===''?'—':String(value);row.appendChild(td);return td;
    }
    function positive(value) { return /^[0-9]+$/.test(String(value)) && BigInt(String(value))>0n; }
    function render(doc,body,input,gender) {
        const rows=visibleRows(input);body.textContent='';
        rows.forEach(result=>{
            const tr=doc.createElement('tr');tr.className='hover:bg-gray-50';
            const place=cell(doc,tr,placeLabel(result));
            if(result.result_status)place.title=labels[result.result_status];
            const name=cell(doc,tr,null);name.textContent='';
            if(positive(result.id)&&['L','M'].includes(gender)) {
                const link=doc.createElement('a');link.className='text-blue-600 hover:text-blue-800';link.href='/alpine/skiers/skier/?id='+encodeURIComponent(result.id)+'&gender='+gender;link.textContent=names.name(result);name.appendChild(link);
            } else { const text=doc.createElement('span');text.textContent=names.name(result);name.appendChild(text); }
            cell(doc,tr,result.nation);
            cell(doc,tr,number(result.previous_elo));cell(doc,tr,number(result.new_elo));
            const change=cell(doc,tr,Number.isFinite(result.change)?(result.change>0?'+':'')+result.change.toFixed(1):'Not recorded');
            if(Number.isFinite(result.change))change.className+=' '+(result.change>0?'text-green-600':'text-red-600');body.appendChild(tr);
        });
        if(!rows.length){const tr=doc.createElement('tr');const td=cell(doc,tr,'No race observations to display');td.colSpan=6;body.appendChild(tr);}
        return rows;
    }
    function placeLabel(row) { return names.place(row); }
    function caption(rows,raceZero) {
        if(raceZero)return 'Season-opening rating comparison.';
        const snapshot=rows.find(r=>r.qualified_snapshot_as_of);
        return rows.length+' participants'+(snapshot?' · Corrected ratings through '+snapshot.qualified_snapshot_as_of:'')+'.';
    }
    function context(rows,raceZero) {
        if(raceZero)return 'These are season-opening rating ranks, not official race places.';
        if(!rows.some(row=>row.result_status!==undefined))return 'Classified archive only; non-classified starts are not available in this payload.';
        const snapshot=rows.find(r=>r.qualified_snapshot_as_of);
        return 'Finishers retain their official places. Other starts show DNF, DNQ, DSQ or DNS2, in the reviewed comparison order; these labels are not invented finish places. DNS1 is excluded. '+
            (snapshot?'Earlier history remains conditional; later history and current ratings have not been rebuilt from the '+snapshot.qualified_snapshot_as_of+' snapshot. ':'')+
            'Names use accepted athlete labels by ID; original source spelling is used only when a display label is unavailable.';
    }
    const api={visibleRows,render,caption,context,placeLabel,number};if(typeof module!=='undefined'&&module.exports)module.exports=api;root.AlpineRaceResults=api;
})(typeof window!=='undefined'?window:globalThis);
