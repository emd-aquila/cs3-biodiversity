import fs from 'node:fs/promises';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { createRequire } from 'node:module';

const cache = process.env.PREDICTS_CACHE_DIR ??
  path.resolve(path.dirname(fileURLToPath(import.meta.url)), '../tmp/balanced_bray_curtis');
const folder = path.join(cache, 'composition_cap_test');
const bundledRequire = createRequire(path.join(folder, 'package.json'));
const { Workbook, SpreadsheetFile } = await import(bundledRequire.resolve('@oai/artifact-tool'));
const specs = JSON.parse(await fs.readFile(path.join(folder, 'workbooks.json'), 'utf8'));
const letter = n => { let s = ''; for(n++; n; n = Math.floor((n-1)/26)) s = String.fromCharCode(65+(n-1)%26)+s; return s; };
await fs.mkdir(path.join(folder, 'previews'), { recursive: true });
for (const spec of specs) {
  if(process.argv.includes('--delta-only') && path.basename(spec.output)!=='bii_delta.xlsx') continue;
  const wb = Workbook.create();
  for (const section of spec.sheets) {
    const sheet = wb.worksheets.add(section.name);
    sheet.showGridLines = false;
    sheet.tabColor = '#28465E';
    const cols = section.headers.length;
    const last = letter(cols-1);
    const end = section.rows.length+5;
    const entire = sheet.getRange(`A1:${last}${end}`);
    entire.format.font = {name:'Arial',size:11,color:'#243547'};
    entire.format.verticalAlignment = 'center';
    entire.format.rowHeight = 25;
    entire.format.columnWidthPx = 138;
    sheet.getRange(`A1:A${end}`).format.columnWidthPx = section.name.includes('R2') ? 85 : 290;
    sheet.getRange('A2').values = [[section.title]];
    sheet.getRange('A2').format.font = {name:'Arial',size:16,bold:true,color:'#243547'};
    sheet.getRange(`A3:${last}3`).format.borders = {bottom:{style:'thin',color:'#8295A5'}};
    sheet.getRange(`A5:${last}5`).values = [section.headers.map(h => h.replace(/R2/g, 'R²'))];
    const head = sheet.getRange(`A5:${last}5`);
    head.format = {fill:'#28465E',font:{name:'Arial',size:11,bold:true,color:'#FFFFFF'},
      horizontalAlignment:'center',verticalAlignment:'center',wrapText:true,rowHeight:52};
    sheet.getRange(`A6:${last}${end}`).values = section.rows;
    sheet.getRange(`B6:${last}${end}`).format.horizontalAlignment = 'right';
    for(let c=0;c<cols;c++) sheet.getRange(`${letter(c)}6:${letter(c)}${end}`).setNumberFormat(section.formats[c]);
    for(let row=6;row<=end;row++) if(row%2===0) sheet.getRange(`A${row}:${last}${row}`).format.fill = '#F3F6F9';
    if (section.global_delta) {
      for(let row=6;row<=end;row++) {
        sheet.getRange(`D${row}`).formulas = [[`=(C${row}-B${row})*100`]];
        sheet.getRange(`E${row}`).formulas = [[`=(C${row}-B${row})/B${row}`]];
      }
    } else if(section.original_rows) {
      let starts = [];
      for(const [index,kind] of ['original','capped'].entries()) {
        const titleRow = index===0 ? end+3 : starts[0]+section.rows.length+3;
        const start = titleRow+2;
        starts.push(start);
        const finish = start+section.rows.length-1;
        sheet.getRange(`A${titleRow}`).values = [[kind==='original'?'Original BII':'Composition-capped BII']];
        sheet.getRange(`A${titleRow}`).format.font = {name:'Arial',size:11,bold:true};
        sheet.getRange(`A${titleRow+1}:${last}${titleRow+1}`).values = [section.input_headers];
        sheet.getRange(`A${titleRow+1}:${last}${titleRow+1}`).format = {
          fill:'#E5ECF2',font:{name:'Arial',size:11,bold:true},wrapText:true,rowHeight:44,
          verticalAlignment:'center',horizontalAlignment:'center'};
        sheet.getRange(`A${start}:${last}${finish}`).values = section[`${kind}_rows`];
        sheet.getRange(`A${start}:${last}${finish}`).format.font = {name:'Arial',size:11};
        sheet.getRange(`A${start}:${last}${finish}`).format.rowHeight=25;
        sheet.getRange(`B${start}:${last}${finish}`).setNumberFormat('0.00%');
        sheet.getRange(`B${start}:${last}${finish}`).format.horizontalAlignment='right';
      }
      for(let c=1;c<cols;c++) {
        const col=letter(c);
        sheet.getRange(`${col}6:${col}${end}`).formulas = section.rows.map((_,i)=>[`=(${col}${starts[1]+i}-${col}${starts[0]+i})*100`]);
      }
    }
    if(section.name.includes('R2')) {
      for(const c of ['D','E','H','I']) sheet.getRange(`${c}6:${c}${end}`).conditionalFormats.add('cellIs',
        {operator:'lessThan',formula:0,format:{font:{color:'#9A422F'}}});
      for(const c of ['B','C','F','G']) sheet.getRange(`${c}5:${c}${end}`).format.columnWidthPx=128;
    }
    // Essential definitions alongside the table, with an unfilled spacer column.
    const noteCol = letter(cols+1);
    sheet.getRange(`${noteCol}5`).values = [['Notes']];
    sheet.getRange(`${noteCol}5`).format.font = {name:'Arial',size:11,bold:true};
    sheet.getRange(`${noteCol}6:${noteCol}${5+section.notes.length}`).values = section.notes.map(n=>[n]);
    sheet.getRange(`${noteCol}5:${noteCol}${5+section.notes.length}`).format.columnWidthPx = 660;
    if(end>15) { sheet.freezePanes.freezeRows(5); sheet.freezePanes.freezeColumns(1); }
  }
  wb.recalculate();
  const inspection = await wb.inspect({kind:'table',range:`'${spec.sheets[0].name}'!A5:${letter(spec.sheets[0].headers.length-1)}8`,
    include:'values,formulas',tableMaxRows:4,tableMaxCols:9,maxChars:3000});
  await fs.writeFile(path.join(folder,`${path.basename(spec.output)}.verification.ndjson`),inspection.ndjson);
  // Assert every exported result matches independently computed CSV values.
  for(const section of spec.sheets) {
    const sheet = wb.worksheets.getItem(section.name);
    const values = sheet.getRange(`A6:${letter(section.headers.length-1)}${section.rows.length+5}`).values;
    for(let r=0;r<values.length;r++) for(let c=0;c<values[r].length;c++) {
      const expected=section.rows[r][c], actual=values[r][c];
      if(typeof expected==='number') {
        if(typeof actual!=='number'||Math.abs(actual-expected)>1e-9) throw new Error(`${section.name} ${r},${c}: ${actual} != ${expected}`);
      } else if(actual!==expected) throw new Error(`Label mismatch: ${section.name} ${r},${c}`);
    }
    const preview = await wb.render({sheetName:section.name,range:`A1:${letter(section.headers.length)}${section.rows.length+5}`,scale:1,format:'png'});
    await fs.writeFile(path.join(folder,'previews',`${path.basename(spec.output,'.xlsx')}_${section.name.replaceAll(' ','_')}.png`),new Uint8Array(await preview.arrayBuffer()));
    if(section.original_rows) {
      const end=section.rows.length+5;
      const support=await wb.render({sheetName:section.name,range:`A${end+3}:${letter(section.headers.length)}${end+9+2*section.rows.length}`,
        scale:1,format:'png'});
      await fs.writeFile(path.join(folder,'previews',`inputs_${section.name.replaceAll(' ','_')}.png`),new Uint8Array(await support.arrayBuffer()));
    }
  }
  const errors=await wb.inspect({kind:'match',searchTerm:'#REF!|#DIV/0!|#VALUE!|#NAME\\?|#N/A|#NUM!|#NULL!|#SPILL!|#CALC!',
    options:{useRegex:true,maxResults:20},summary:'Formula error scan'});
  console.log(errors.ndjson);
  await (await SpreadsheetFile.exportXlsx(wb)).save(spec.output);
  await fs.rename(`${spec.output}.inspect.ndjson`,path.join(folder,`${path.basename(spec.output)}.inspect.ndjson`));
  console.log(`Verified and exported ${spec.output}`);
}
