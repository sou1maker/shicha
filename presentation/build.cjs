// Run with Node from the repository root. R owns every quantitative graphic.
'use strict';
const fs = require('node:fs');
const path = require('node:path');
const os = require('node:os');
const {createRequire} = require('node:module');
const {execFileSync} = require('node:child_process');
const {pathToFileURL} = require('node:url');
const base = path.resolve(__dirname, '..');
const studio = process.env.PPT_STUDIO || 'D:/Projects/作业/ppt_studio';
const studioRequire = createRequire(path.resolve(studio, 'package.json'));
function dependency(pkg) {
  try { return require(pkg); } catch (e) { if (e.code !== 'MODULE_NOT_FOUND') throw e; }
  return studioRequire(pkg);
}
const Pptx = dependency('pptxgenjs');
const Zip = dependency('jszip');
const out = path.resolve(process.argv[2] || path.join(__dirname, '作业时差.pptx'));
const work = path.resolve(process.argv[3] || process.env.SHICHA_WORK ||
  (process.platform==='win32' ? 'D:/CodexWork/shicha-ppt-20261222' : path.join(os.tmpdir(),'shicha-ppt')));
fs.mkdirSync(work,{recursive:true});
const hero = path.join(work,'hourglass.png');
const rEnv = {...process.env, TMPDIR:work};
if (process.platform === 'win32') {
  for(const key of ['LANG','LC_ALL','LC_CTYPE']) if(rEnv[key]==='C.UTF-8') delete rEnv[key];
}
const content = execFileSync('Rscript',['presentation/figures.R',hero],{
  cwd:base, env:rEnv, encoding:'utf8', windowsHide:true, maxBuffer:4*1024*1024
});
const pages = JSON.parse(content);
const pres = new Pptx();
pres.layout = 'LAYOUT_WIDE';
pres.title = pres.author = pres.subject = pres.company = '';
const theme = {
  name:'作业时差',headFontFace:'Noto Sans SC',bodyFontFace:'Noto Sans SC',
  colors:{dk1:'142F34',lt1:'FFFFFF',dk2:'496469',lt2:'F6F9F8',
    accent1:'00776F',accent2:'C74721',accent3:'00867C',accent4:'DD5025',
    accent5:'B8C9C9',accent6:'DBE6E6',hlink:'006860',folHlink:'006860'}
};
pres.theme={headFontFace:theme.headFontFace,bodyFontFace:theme.bodyFontFace,lang:'zh-CN'};
const C=pres.SchemeColor;
const ink=theme.colors.dk1, muted=theme.colors.dk2;
const mapColor = color => ({
  [ink]:C.text1, [muted]:C.text2, [theme.colors.lt1]:C.background1,
  [theme.colors.lt2]:C.background2,[theme.colors.accent1]:C.accent1,[theme.colors.accent2]:C.accent2,
  [theme.colors.accent3]:C.accent3,[theme.colors.accent4]:C.accent4,
  [theme.colors.accent5]:C.accent5,[theme.colors.accent6]:C.accent6
})[color] || color;
const serif='Source Han Serif SC Heavy', latin='Times New Roman', body=theme.bodyFontFace;
const box = (x,y,w,h) => ({x:x/72,y:y/72,w:w/72,h:h/72});
const coords = a => box(a.x,a.y,a.w,a.h);
const baseText = {margin:0,align:'left',valign:'middle',wrap:false,
                  paraSpaceBefore:0,paraSpaceAfter:0,lang:'zh-CN',bold:false,
                  breakLine:false,isTextBox:true};
const layouts = {
  '封面': {fill:theme.colors.lt2,title:[61,155,401,113],font:serif,size:76},
  '正文': {fill:'FFFFFF',title:[54,24,859,70],font:body,size:35},
  '模型': {fill:'F0F7F5',title:[54,24,859,70],font:body,size:35},
  '追问': {fill:theme.colors.lt2,title:[54,24,859,70],font:body,size:35}
};
for(const [layout, frame] of Object.entries(layouts)){
  const titlePage=layout==='封面';
  const objects=[{placeholder:{options:{
      ...baseText,...box(...frame.title),name:'title',type:'title',fontFace:frame.font,
      fontSize:frame.size,bold:!titlePage,color:C.text1,objectName:'页标题'
    },text:''}}];
  if(!titlePage){
    objects.push({placeholder:{options:{...baseText,...box(56,90,850,43),name:'caption',
         type:'body',fontFace:body,fontSize:18,color:C.text2,objectName:'引句'},text:''}});
  }
  pres.defineSlideMaster({title:layout,background:{color:frame.fill},objects});
}
function textRuns(label,style){
  // Keep Chinese in the East Asian font, numerals and Latin in the figure font.
  return label.split(/([A-Za-z0-9]+(?:[.,:–][0-9]+)*%?|β)/g).filter(Boolean)
    .map(t=>({text:t,options:{fontFace:t==='β'?'Cambria Math':
          (/^[0-9A-Za-z]/.test(t)||style==='num')?latin:body}}));
}
const charts=[];
const bandSets=[];
const source='https://codebench.icomp.ufam.edu.br/dataset/';
let sectionTitle='';
for(const [idx,p] of pages.entries()){
  if(p.section){sectionTitle=p.section;pres.addSection({title:sectionTitle});}
  const s=pres.addSlide({masterName:p.style,sectionTitle});
  const isCover=p.style==='封面';
  s.addText(isCover?p.title:textRuns(p.title),{placeholder:'title',objectName:'页标题'});
  if(!isCover){
    s.addText(textRuns(p.caption),{placeholder:'caption',objectName:'引句'});
  }
  for(const a of p.objects) {
    const opts={...coords(a),objectName:a.name};
    if(a.kind==='text'){
      const font=a.font==='num'?latin:body;
      s.addText(a.font==='num'?a.label:textRuns(a.label,a.font),
          {...baseText,...opts,fontFace:font,fontSize:a.size,color:mapColor(a.col),bold:a.bold,align:a.align});
    } else if(a.kind==='rule'){
      s.addShape(pres.ShapeType.line,{...opts,line:{color:mapColor(a.col),width:a.lwd}});
    } else if(a.kind==='bins'){
      const width=(a.w-(a.count-1)*a.gap)/a.count;
      const id='bins'+idx+'_'+bandSets.length;
      bandSets.push({id,slide:idx+1,...a});
      for(let i=0;i<a.count;i++){
        const drawn=i>=a.count-a.filled;
        s.addShape(pres.ShapeType.rect,{...box(a.x+i*(width+a.gap),a.y,width,a.h),
          objectName:id+'_'+(i+1),fill:{color:mapColor(drawn?a.col:a.base)},
          line:{transparency:100,width:0,color:a.base}});
      }
    } else if(a.kind==='chart'){
      // The connector creates the editable chart relationship and its workbook.
      // Complete ChartML and cell coordinates come from charts.R.
      s.addChart(pres.ChartType.bar,[{name:a.name,labels:['分数'],values:[0]}],
                 {...opts,showTitle:false,showLegend:false,altText:a.name});
      charts.push(a);
    } else if(a.kind==='cover') {
      s.addImage({...opts,path:hero,altText:'以两股交织的线条构成沙漏'});
    } else if(a.kind==='math') {
      s.addText('REGRESSION_MATH',{...baseText,...opts,fontFace:'Cambria Math',fontSize:44,
           align:'center',color:C.text1});
    } else throw Error(a.kind);
  }
  if(!isCover){
    s.addText(idx===2?'巴西亚马孙联邦大学    CodeBench 1.81    2017–2018':'CodeBench 1.81    2017–2018',
      {...baseText,...box(56,490,597,25),fontFace:idx===2?body:latin,
       fontSize:12,color:C.text2,objectName:'数据来源',hyperlink:{url:source}});
    s.addText(String(idx+1),{...baseText,...box(858,490,40,25),align:'right',
           fontFace:latin,fontSize:14,color:C.text2,objectName:'页码'});
  }
}

const esc = s=>String(s).replaceAll('&','&amp;').replaceAll('<','&lt;').replaceAll('>','&gt;').replaceAll('"','&quot;');
const mRun=(t,color=ink,normal=false)=>{
  const font='<a:latin typeface="Cambria Math"/><a:ea typeface="Cambria Math"/>';
  const fmt='<a:rPr lang="en-US" sz="4450"><a:solidFill><a:srgbClr val="'+color+'"/></a:solidFill>'+font+'</a:rPr>';
  return '<m:r><m:rPr><m:sty m:val="'+(normal?'p':'i')+'"/></m:rPr>'+fmt+
         '<m:t>'+esc(t)+'</m:t></m:r>';
};
const sub=(b,index,color=ink)=>'<m:sSub><m:sSubPr/><m:e>'+mRun(b,color)+'</m:e><m:sub>'+mRun(index,color)+'</m:sub></m:sSub>';
function formula(){
  const plus=mRun('+',ink,true),red=theme.colors.accent2;
  return '<a14:m xmlns:a14="http://schemas.microsoft.com/office/drawing/2010/main" xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math">'+
    '<m:oMathPara><m:oMathParaPr><m:jc m:val="center"/></m:oMathParaPr><m:oMath>'+
    sub('Y','ia')+mRun('=',ink,true)+sub('α','a')+plus+mRun('β',red)+sub('G','ia',red)+plus+
    mRun('γ')+sub('e','ia')+plus+sub('ε','ia')+'</m:oMath></m:oMathPara></a14:m>';
}

// A minimal single-sheet, macro-free package. Cache entries and worksheet
// coordinates have the same source so that PowerPoint's Edit Data stays usable.
const header='<?xml version="1.0" encoding="UTF-8" standalone="yes"?>';
const rel='http://schemas.openxmlformats.org/officeDocument/2006/relationships';
const pkg='http://schemas.openxmlformats.org/package/2006/relationships';
const ct='http://schemas.openxmlformats.org/package/2006/content-types';
const ss='http://schemas.openxmlformats.org/spreadsheetml/2006/main';
const ssmime='application/vnd.openxmlformats-officedocument.spreadsheetml.';
function pack(zip) {
  // Store package parts only. Folder entries are not Open XML parts.
  for (const [name,entry] of Object.entries(zip.files)) {
    if (entry.dir) delete zip.files[name];
  }
  return zip.generateAsync({type:'nodebuffer',compression:'DEFLATE'});
}
async function workbook(cols) {
  const z=new Zip();
  const put=(p,t)=>z.file(p,header+t);
  put('[Content_Types].xml','<Types xmlns="'+ct+'">'+
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>'+
    '<Default Extension="xml" ContentType="application/xml"/>'+
    '<Override PartName="/xl/workbook.xml" ContentType="'+ssmime+'sheet.main+xml"/>'+
    '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="'+ssmime+'worksheet+xml"/></Types>');
  const link=(t,v)=>'<Relationships xmlns="'+pkg+'"><Relationship Id="rId1" Type="'+rel+'/'+t+'" Target="'+v+'"/></Relationships>';
  put('_rels/.rels',link('officeDocument','xl/workbook.xml'));
  put('xl/_rels/workbook.xml.rels',link('worksheet','worksheets/sheet1.xml'));
  put('xl/workbook.xml','<workbook xmlns="'+ss+'" xmlns:r="'+rel+'"><sheets><sheet name="Sheet1" sheetId="1" r:id="rId1"/></sheets></workbook>');
  const rows=[];
  for(let i=0;i<=Math.max(...cols.map(v=>v.values.length));i++){
    const cells=cols.map(({header,values},j)=>{
      const val=i?values[i-1]:header;
      const cell='<c r="'+String.fromCharCode(65+j)+(i+1)+'"';
      if(val===undefined) return '';
      return typeof val==='number'?cell+'><v>'+val+'</v></c>':
        cell+' t="inlineStr"><is><t>'+esc(val)+'</t></is></c>';
    });
    rows.push('<row r="'+(i+1)+'">'+cells.join('')+'</row>');
  }
  put('xl/worksheets/sheet1.xml','<worksheet xmlns="'+ss+'"><cols><col min="1" max="'+cols.length+
    '" width="30" customWidth="1"/></cols><sheetData>'+rows.join('')+'</sheetData></worksheet>');
  return pack(z);
}
function groupBins(xml,a,number){
  const shapes=[...xml.matchAll(/<p:sp>[\s\S]*?<\/p:sp>/g)].map(m=>m[0])
         .filter(shape=>shape.includes('name="'+a.id+'_'));
  if(shapes.length!==a.count || !xml.includes(shapes.join(''))) throw Error('Lost editing-bin shapes');
  const [x,y,w,h]=[a.x,a.y,a.w,a.h].map(n=>Math.round(n*12700));
  const off=' x="'+x+'" y="'+y+'"/>', extent=' cx="'+w+'" cy="'+h+'"/>';
  const ch=shapes.map((shape,i)=>shape.replace('name="'+a.id+'_'+(i+1)+'"',
             'name="时段 '+(i+1)+'"')).join('');
  const group='<p:grpSp><p:nvGrpSpPr><p:cNvPr id="'+(501+number)+'" name="'+esc(a.name)+
     '" descr="'+a.count+' 个活跃时段，其中 '+a.filled+' 个在截止前 24 小时"/>'+
     '<p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr><p:grpSpPr><a:xfrm><a:off'+off+
     '<a:ext'+extent+'<a:chOff'+off+'<a:chExt'+extent+'</a:xfrm></p:grpSpPr>'+ch+'</p:grpSp>';
  return xml.replace(shapes.join(''),()=>group);
}
function fixTheme(t){
  const colors=Object.entries(theme.colors).map(([k,c])=>'<a:'+k+'><a:srgbClr val="'+c+'"/></a:'+k+'>').join('');
  return t.replace(/<a:clrScheme\b[\s\S]*?<\/a:clrScheme>/,
                   '<a:clrScheme name="'+theme.name+'">'+colors+'</a:clrScheme>')
    .replace(/(<a:(?:theme|fontScheme)\b[^>]*?\bname=")[^"]*"/g,'$1'+theme.name+'"')
    .replace(/<a:font script="Hans" typeface="[^"]*"\/>/g,'<a:font script="Hans" typeface="'+body+'"/>')
    .replace(/<a:ea typeface=""\/>/g,'<a:ea typeface="'+body+'"/>');
}
async function finish(){
  const zip=await Zip.loadAsync(await pres.write({outputType:'nodebuffer'}));
  const get=key=>zip.file(key).async('string');
  for(let i=0;i<charts.length;i++){
    const c=charts[i];
    const part='ppt/charts/chart'+(i+1)+'.xml';
    const sheet='ppt/embeddings/Microsoft_Excel_Worksheet'+(i+1)+'.xlsx';
    if(!zip.file(part)||!zip.file(sheet)) throw Error('Missing chart package '+(i+1));
    zip.file(part,c.content);
    zip.file(sheet,await workbook(c.cols));
  }
  const themeFile='ppt/theme/theme1.xml';
  zip.file(themeFile,fixTheme(await get(themeFile)));
  for(let i=1;i<=pages.length;i++){
    const part='ppt/slides/slide'+i+'.xml';
    let raw=await get(part);
    if(raw.includes('REGRESSION_MATH')) {
      raw=raw.replace(/<a:r>(?:(?!<\/a:r>)[\s\S])*?<a:t>REGRESSION_MATH<\/a:t><\/a:r>/,formula());
      if(!raw.includes('<m:oMath>') || raw.includes('REGRESSION_MATH')) throw Error('Missing formula');
    }
    for(const [j,a] of bandSets.entries()) if(a.slide===i) raw=groupBins(raw,a,j);
    // Declare the language and typefaces explicitly so that East Asian glyphs
    // do not silently change when the deck opens on a different Windows PC.
    raw=raw.replace(/<a:ea typeface="Times New Roman"\/>/g,'<a:ea typeface="'+body+'"/>')
      .replace(/<a:(rPr|endParaRPr)\b[^>]*>(?:(?!<\/a:(?:rPr|endParaRPr)>)[\s\S])*?<\/a:\1>/g,
        block=>block.includes('<a:hlinkClick') ? block.replace(/ u="sng"/g,' u="none"') : block);
    zip.file(part,raw);
  }
  // No notes, author details, comments or editor properties travel with the deck.
  for(const name of Object.keys(zip.files)){
    if(name.startsWith('ppt/notesSlides/') || name.startsWith('ppt/notesMasters/')){
      zip.remove(name);continue;
    }
    if(!name.endsWith('.rels') && name!=='[Content_Types].xml' && name!=='ppt/presentation.xml')continue;
    let raw=await get(name);
    raw=raw.replace(/<Relationship\b[^>]*?\/relationships\/notes(?:Master|Slide)"[^>]*?\/>/g,'')
      .replace(/<Override\b[^>]*?PartName="\/ppt\/notes(?:Masters|Slides)\/[^>]*?\/>/g,'')
      .replace(/<p:notesMasterIdLst\b[\s\S]*?<\/p:notesMasterIdLst>/g,'');
    zip.file(name,raw);
  }
  zip.file('docProps/core.xml',header+'<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties"/>');
  zip.file('docProps/app.xml',header+'<Properties xmlns="http://schemas.openxmlformats.org/officeDocument/2006/extended-properties"><Slides>'+pages.length+'</Slides></Properties>');
  fs.mkdirSync(path.dirname(out),{recursive:true});
  fs.writeFileSync(out,await pack(zip));
  // The workstation's shared cleaner is optional for teammates with a local
  // installation. The package above is also metadata-free without that helper.
  const cleaner=path.join(studio,'scripts','cleanPptxMeta.ts');
  if(fs.existsSync(cleaner) && Number(process.versions.node.split('.')[0])>=24){
    const {cleanPptxMetadata}=await import(pathToFileURL(cleaner).href);
    await cleanPptxMetadata(out);
    fs.writeFileSync(out,await pack(await Zip.loadAsync(fs.readFileSync(out))));
  }
  console.log(out+' ('+pages.length+' slides, '+charts.length+' Office charts, '+bandSets.length+' editable ribbons)');
}
finish().catch(err=>{console.error(err); process.exitCode=1;});
