/* Official finish places and rating order are separate source facts. */
(function (root) {
    'use strict';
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
            cell(doc,tr,result.official_place===undefined?result.place:result.official_place);
            const status=cell(doc,tr,result.result_status||'Not recorded');if(result.result_status)status.title=labels[result.result_status];
            cell(doc,tr,result.elo_order);
            const name=cell(doc,tr,null);name.textContent='';
            if(positive(result.id)&&['L','M'].includes(gender)) {
                const link=doc.createElement('a');link.className='text-blue-600 hover:text-blue-800';link.href='/alpine/skiers/skier/?id='+encodeURIComponent(result.id)+'&gender='+gender;link.textContent=result.skier;name.appendChild(link);
            } else { const text=doc.createElement('span');text.textContent=result.skier;name.appendChild(text); }
            if(positive(result.fis_competitor_id)) {
                const native=doc.createElement('div');native.className='text-sm text-gray-600';
                const link=doc.createElement('a');link.href='https://www.fis-ski.com/DB/general/athlete-biography.html?sectorcode=AL&competitorid='+result.fis_competitor_id;link.textContent='FIS profile '+result.fis_competitor_id;native.appendChild(link);
                const code=doc.createElement('span');code.textContent=' · code '+String(result.fis_code);native.appendChild(code);name.appendChild(native);
            }
            cell(doc,tr,result.nation);cell(doc,tr,result.run1_time||result.run1_status);cell(doc,tr,result.run2_time||result.run2_status);
            cell(doc,tr,number(result.previous_elo));cell(doc,tr,number(result.new_elo));
            const change=cell(doc,tr,Number.isFinite(result.change)?(result.change>0?'+':'')+result.change.toFixed(1):'Not recorded');
            if(Number.isFinite(result.change))change.className+=' '+(result.change>0?'text-green-600':'text-red-600');body.appendChild(tr);
        });
        if(!rows.length){const tr=doc.createElement('tr');const td=cell(doc,tr,'No race observations to display');td.colSpan=10;body.appendChild(tr);}
        return rows;
    }
    function caption(rows,raceZero) {
        if(rows.some(r=>r.qualified_snapshot_as_of))return rows.length+' eligible participants. Corrected snapshot through '+rows[0].qualified_snapshot_as_of+'. Official finish places and Elo order are separate. Earlier history is conditional; later history/current ratings are not a corrected continuation.';
        if(raceZero)return 'Season-opening rating comparison; these ranks are not official race places.';
        if(!rows.some(row=>row.result_status!==undefined))return 'Classified archive only. Non-classified two-run observations and their statuses are not available in this payload.';
        return rows.length+' participants shown. Official finish place and Elo comparison order are separate. DNS1 is not displayed; DNS2 remains visible. Unrecorded Elo values are not zero.';
    }
    const api={visibleRows,render,caption,number};if(typeof module!=='undefined'&&module.exports)module.exports=api;root.AlpineRaceResults=api;
})(typeof window!=='undefined'?window:globalThis);
