// Run with Node from the repository root.
// 13-slide deck with REAL population charts, visual 5-min timeline diagram,
// ZERO animations/transitions/notes/parentheses, 1 hyperlink on Slide 1 ONLY.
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

const out = path.resolve(process.argv[2] || path.join(__dirname, '时差分析.pptx'));
const work = path.resolve(process.argv[3] || process.env.SHICHA_WORK ||
  (process.platform === 'win32' ? 'D:/CodexWork/shicha-ppt-v4' : path.join(os.tmpdir(), 'shicha-ppt-v4')));
fs.mkdirSync(work, {recursive: true});

const hero = path.join(work, 'hourglass.png');
const bgDir = path.join(__dirname, 'assets');
const bgFiles = {
  '正文': path.join(bgDir, 'bg_content.jpg'),
  '模型': path.join(bgDir, 'bg_model.jpg'),
  '追问': path.join(bgDir, 'bg_closing.jpg'),
};

const rEnv = {...process.env, TMPDIR: work};
if (process.platform === 'win32') {
  for (const key of ['LANG', 'LC_ALL', 'LC_CTYPE']) if (rEnv[key] === 'C.UTF-8') delete rEnv[key];
}
const content = execFileSync('Rscript', ['presentation/figures_v4.R', hero], {
  cwd: base, env: rEnv, encoding: 'utf8', windowsHide: true, maxBuffer: 8 * 1024 * 1024
});
const pages = JSON.parse(content);

const pres = new Pptx();
pres.layout = 'LAYOUT_WIDE';
pres.title = pres.author = pres.subject = pres.company = '';

const ZH = 'Microsoft YaHei';
const EN = 'Times New Roman';
const MATH = 'Cambria Math';

const theme = {
  name: '回归分析课程项目',
  headFontFace: ZH,
  bodyFontFace: ZH,
  colors: {
    dk1: '142F34', lt1: 'FFFFFF', dk2: '496469', lt2: 'F6F9F8',
    accent1: '00776F', accent2: 'C74721', accent3: '00867C', accent4: 'DD5025',
    accent5: 'B8C9C9', accent6: 'DBE6E6', hlink: '006860', folHlink: '006860'
  }
};
pres.theme = {headFontFace: ZH, bodyFontFace: ZH, lang: 'zh-CN'};
const C = pres.SchemeColor;
const ink = theme.colors.dk1, muted = theme.colors.dk2;
const mapColor = color => ({
  [ink]: C.text1, [muted]: C.text2, [theme.colors.lt1]: C.background1,
  [theme.colors.lt2]: C.background2, [theme.colors.accent1]: C.accent1,
  [theme.colors.accent2]: C.accent2, [theme.colors.accent3]: C.accent3,
  [theme.colors.accent4]: C.accent4, [theme.colors.accent5]: C.accent5,
  [theme.colors.accent6]: C.accent6
})[color] || color;

const box = (x, y, w, h) => ({x: x / 72, y: y / 72, w: w / 72, h: h / 72});
const coords = a => box(a.x, a.y, a.w, a.h);
const baseText = {
  margin: 0, align: 'left', valign: 'middle', wrap: false,
  paraSpaceBefore: 0, paraSpaceAfter: 0, lang: 'zh-CN', bold: false,
  breakLine: false, isTextBox: true
};

const layouts = {
  '封面': {fill: theme.colors.lt2, title: [60, 174, 468, 128], size: 38},
  '正文': {fill: 'FFFFFF', title: [54, 24, 859, 60], size: 30},
  '模型': {fill: 'F0F7F5', title: [54, 24, 859, 60], size: 30},
  '追问': {fill: theme.colors.lt2, title: [54, 24, 859, 60], size: 30}
};

for (const [layout, frame] of Object.entries(layouts)) {
  const titlePage = layout === '封面';
  const objects = [];
  if (!titlePage && bgFiles[layout] && fs.existsSync(bgFiles[layout])) {
    objects.push({image: {x: 0, y: 0, w: 960 / 72, h: 540 / 72, path: bgFiles[layout]}});
  }
  objects.push({
    placeholder: {
      options: {
        ...baseText, ...box(...frame.title), name: 'title', type: 'title',
        fontFace: ZH, fontSize: frame.size, bold: true, color: C.text1,
        objectName: '页标题', wrap: titlePage, lineSpacingMultiple: titlePage ? 1.24 : 1.15
      },
      text: ''
    }
  });
  if (!titlePage) {
    objects.push({
      placeholder: {
        options: {
          ...baseText, ...box(56, 88, 850, 40), name: 'caption',
          type: 'body', fontFace: ZH, fontSize: 16, color: C.text2,
          objectName: '引句', wrap: true
        },
        text: ''
      }
    });
  }
  pres.defineSlideMaster({title: layout, background: {color: frame.fill}, objects});
}

function textRuns(label, style) {
  if (style === 'zh') {
    return [{text: String(label), options: {fontFace: ZH}}];
  }
  const tokens = String(label).split(/(\n|[βαγε]|[A-Za-z0-9.,:%−+\-–\/]+(?:\s+[A-Za-z0-9.,:%−+\-–\/]+)*)/g).filter(Boolean);
  return tokens.map(t => {
    if (t === '\n') return {text: '', options: {breakLine: true, fontFace: ZH}};
    if (/^[βαγε]$/.test(t)) return {text: t, options: {fontFace: MATH}};
    if (style === 'num' || /^[A-Za-z0-9.,:%−+\-–\/]/.test(t)) {
      return {text: t, options: {fontFace: EN}};
    }
    return {text: t, options: {fontFace: ZH}};
  });
}

const charts = [];
const bandSets = [];
let sectionTitle = '';

for (const [idx, p] of pages.entries()) {
  if (p.section) {
    sectionTitle = p.section;
    pres.addSection({title: sectionTitle});
  }
  const s = pres.addSlide({masterName: p.style, sectionTitle});
  const isCover = p.style === '封面';
  if (isCover) {
    for (const a of p.objects) {
      if (a.kind === 'cover') {
        s.addImage({...coords(a), path: hero, altText: '沙漏视觉元素', objectName: a.name});
      }
    }
  }
  s.addText(textRuns(p.title), {placeholder: 'title', objectName: '页标题'});
  if (!isCover) {
    s.addText(textRuns(p.caption), {placeholder: 'caption', objectName: '引句'});
  }
  for (const a of p.objects) {
    if (isCover && a.kind === 'cover') continue;
    const opts = {...coords(a), objectName: a.name};
    if (a.kind === 'text') {
      const tOpts = {
        ...baseText, ...opts,
        fontFace: a.font === 'num' ? EN : ZH,
        fontSize: a.size,
        color: mapColor(a.col),
        bold: Boolean(a.bold),
        align: a.align || 'left',
        valign: a.valign || 'middle',
        wrap: Boolean(a.wrap)
      };
      if (a.url) {
        tOpts.hyperlink = {url: a.url, tooltip: '打开 CodeBench 1.81 官方数据集页面'};
        tOpts.fontFace = EN;
        s.addText(String(a.label), tOpts);
      } else if (a.font === 'num' || a.font === 'zh') {
        s.addText(String(a.label), tOpts);
      } else {
        s.addText(textRuns(a.label, a.font), tOpts);
      }
    } else if (a.kind === 'rect') {
      const ln = a.line_col ? {color: mapColor(a.line_col), width: a.lwd || 0.8} : {transparency: 100, width: 0, color: a.fill};
      s.addShape(pres.ShapeType.rect, {...opts, fill: {color: mapColor(a.fill)}, line: ln});
    } else if (a.kind === 'circle') {
      s.addShape(pres.ShapeType.ellipse, {...opts, fill: {color: mapColor(a.fill)}, line: {transparency: 100, width: 0, color: a.fill}});
    } else if (a.kind === 'rule') {
      const ln = {color: mapColor(a.col), width: a.lwd};
      if (a.dash) ln.dashType = 'dash';
      s.addShape(pres.ShapeType.line, {...opts, line: ln});
    } else if (a.kind === 'bins') {
      const width = (a.w - (a.count - 1) * a.gap) / a.count;
      const id = 'bins' + idx + '_' + bandSets.length;
      bandSets.push({id, slide: idx + 1, ...a});
      for (let i = 0; i < a.count; i++) {
        const drawn = i >= a.count - a.filled;
        s.addShape(pres.ShapeType.rect, {
          ...box(a.x + i * (width + a.gap), a.y, width, a.h),
          objectName: id + '_' + (i + 1),
          fill: {color: mapColor(drawn ? a.col : a.base)},
          line: {transparency: 100, width: 0, color: a.base}
        });
      }
    } else if (a.kind === 'chart') {
      s.addChart(pres.ChartType.bar, [{name: a.name, labels: ['分数'], values: [0]}],
                 {...opts, showTitle: false, showLegend: false, altText: a.name});
      charts.push(a);
    } else if (a.kind === 'math') {
      s.addText('REGRESSION_MATH', {
        ...baseText, ...opts, fontFace: MATH, fontSize: 58,
        align: 'center', color: C.text1
      });
    } else {
      throw Error('Unknown object kind: ' + a.kind);
    }
  }
  if (!isCover) {
    s.addText(String(idx + 1), {
      ...baseText, ...box(858, 492, 42, 24), align: 'right',
      fontFace: EN, fontSize: 13, color: C.text2, objectName: '页码'
    });
  }
}

const esc = s => String(s).replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;').replaceAll('"', '&quot;');
const mRun = (t, color = ink, normal = false) => {
  const font = '<a:latin typeface="Cambria Math"/><a:ea typeface="Cambria Math"/>';
  const fmt = '<a:rPr lang="en-US" sz="5800"><a:solidFill><a:srgbClr val="' + color + '"/></a:solidFill>' + font + '</a:rPr>';
  return '<m:r><m:rPr><m:sty m:val="' + (normal ? 'p' : 'i') + '"/></m:rPr>' + fmt +
         '<m:t>' + esc(t) + '</m:t></m:r>';
};
const sub = (b, index, color = ink) => '<m:sSub><m:sSubPr/><m:e>' + mRun(b, color) + '</m:e><m:sub>' + mRun(index, color) + '</m:sub></m:sSub>';
function formula() {
  const plus = mRun('+', ink, true), red = theme.colors.accent2;
  return '<a14:m xmlns:a14="http://schemas.microsoft.com/office/drawing/2010/main" xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math">' +
    '<m:oMathPara><m:oMathParaPr><m:jc m:val="center"/></m:oMathParaPr><m:oMath>' +
    sub('Y', 'ia') + mRun(' = ', ink, true) + sub('α', 'a') + mRun(' ', ink, true) + plus + mRun(' ', ink, true) +
    mRun('β', red) + sub('G', 'ia', red) + mRun(' ', ink, true) + plus + mRun(' ', ink, true) +
    mRun('γ') + sub('e', 'ia') + mRun(' ', ink, true) + plus + mRun(' ', ink, true) + sub('ε', 'ia') +
    '</m:oMath></m:oMathPara></a14:m>';
}

const header = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>';
const rel = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships';
const pkg = 'http://schemas.openxmlformats.org/package/2006/relationships';
const ct = 'http://schemas.openxmlformats.org/package/2006/content-types';
const ss = 'http://schemas.openxmlformats.org/spreadsheetml/2006/main';
const ssmime = 'application/vnd.openxmlformats-officedocument.spreadsheetml.';

function pack(zip) {
  for (const [name, entry] of Object.entries(zip.files)) {
    if (entry.dir) delete zip.files[name];
  }
  return zip.generateAsync({type: 'nodebuffer', compression: 'DEFLATE'});
}

async function workbook(cols) {
  const z = new Zip();
  const put = (p, t) => z.file(p, header + t);
  put('[Content_Types].xml', '<Types xmlns="' + ct + '">' +
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' +
    '<Default Extension="xml" ContentType="application/xml"/>' +
    '<Override PartName="/xl/workbook.xml" ContentType="' + ssmime + 'sheet.main+xml"/>' +
    '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="' + ssmime + 'worksheet+xml"/></Types>');
  const link = (t, v) => '<Relationships xmlns="' + pkg + '"><Relationship Id="rId1" Type="' + rel + '/' + t + '" Target="' + v + '"/></Relationships>';
  put('_rels/.rels', link('officeDocument', 'xl/workbook.xml'));
  put('xl/_rels/workbook.xml.rels', link('worksheet', 'worksheets/sheet1.xml'));
  put('xl/workbook.xml', '<workbook xmlns="' + ss + '" xmlns:r="' + rel + '"><sheets><sheet name="Sheet1" sheetId="1" r:id="rId1"/></sheets></workbook>');
  const rows = [];
  for (let i = 0; i <= Math.max(...cols.map(v => v.values.length)); i++) {
    const cells = cols.map(({header, values}, j) => {
      const val = i ? values[i - 1] : header;
      const cell = '<c r="' + String.fromCharCode(65 + j) + (i + 1) + '"';
      if (val === undefined) return '';
      return typeof val === 'number' ? cell + '><v>' + val + '</v></c>' :
        cell + ' t="inlineStr"><is><t>' + esc(val) + '</t></is></c>';
    });
    rows.push('<row r="' + (i + 1) + '">' + cells.join('') + '</row>');
  }
  put('xl/worksheets/sheet1.xml', '<worksheet xmlns="' + ss + '"><cols><col min="1" max="' + cols.length +
    '" width="28" customWidth="1"/></cols><sheetData>' + rows.join('') + '</sheetData></worksheet>');
  return pack(z);
}

function groupBins(xml, a, number) {
  const shapes = [...xml.matchAll(/<p:sp>[\s\S]*?<\/p:sp>/g)].map(m => m[0])
    .filter(shape => shape.includes('name="' + a.id + '_'));
  if (shapes.length !== a.count || !xml.includes(shapes.join(''))) throw Error('Lost editing-bin shapes');
  const [x, y, w, h] = [a.x, a.y, a.w, a.h].map(n => Math.round(n * 12700));
  const off = ' x="' + x + '" y="' + y + '"/>', extent = ' cx="' + w + '" cy="' + h + '"/>';
  const ch = shapes.map((shape, i) => shape.replace('name="' + a.id + '_' + (i + 1) + '"',
    'name="时段 ' + (i + 1) + '"')).join('');
  const group = '<p:grpSp><p:nvGrpSpPr><p:cNvPr id="' + (501 + number) + '" name="' + esc(a.name) +
    '" descr="' + a.count + ' 个活跃时段，其中 ' + a.filled + ' 个在截止前 24 小时"/>' +
    '<p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr><p:grpSpPr><a:xfrm><a:off' + off +
    '<a:ext' + extent + '<a:chOff' + off + '<a:chExt' + extent + '</a:xfrm></p:grpSpPr>' + ch + '</p:grpSp>';
  return xml.replace(shapes.join(''), () => group);
}

function fixTheme(t) {
  const colors = Object.entries(theme.colors).map(([k, c]) => '<a:' + k + '><a:srgbClr val="' + c + '"/></a:' + k + '>').join('');
  return t.replace(/<a:clrScheme\b[\s\S]*?<\/a:clrScheme>/,
    '<a:clrScheme name="' + theme.name + '">' + colors + '</a:clrScheme>')
    .replace(/(<a:(?:theme|fontScheme)\b[^>]*?\bname=")[^"]*"/g, '$1' + theme.name + '"')
    .replace(/<a:font script="Hans" typeface="[^"]*"\/>/g, '<a:font script="Hans" typeface="' + ZH + '"/>')
    .replace(/<a:ea typeface=""\/>/g, '<a:ea typeface="' + ZH + '"/>');
}

async function finish() {
  const zip = await Zip.loadAsync(await pres.write({outputType: 'nodebuffer'}));
  const get = key => zip.file(key).async('string');

  for (let i = 0; i < charts.length; i++) {
    const c = charts[i];
    const part = 'ppt/charts/chart' + (i + 1) + '.xml';
    const sheet = 'ppt/embeddings/Microsoft_Excel_Worksheet' + (i + 1) + '.xlsx';
    if (!zip.file(part) || !zip.file(sheet)) throw Error('Missing chart package ' + (i + 1));
    zip.file(part, c.content);
    zip.file(sheet, await workbook(c.cols));
  }

  const themeFile = 'ppt/theme/theme1.xml';
  zip.file(themeFile, fixTheme(await get(themeFile)));

  for (let i = 1; i <= pages.length; i++) {
    const part = 'ppt/slides/slide' + i + '.xml';
    let raw = await get(part);
    if (raw.includes('REGRESSION_MATH')) {
      raw = raw.replace(/<a:r>(?:(?!<\/a:r>)[\s\S])*?<a:t>REGRESSION_MATH<\/a:t><\/a:r>/, formula());
      if (!raw.includes('<m:oMath>') || raw.includes('REGRESSION_MATH')) throw Error('Missing formula');
    }
    for (const [j, a] of bandSets.entries()) if (a.slide === i) raw = groupBins(raw, a, j);
    raw = raw.replace(/<a:ea typeface="Times New Roman"\/>/g, '<a:ea typeface="' + ZH + '"/>');
    zip.file(part, raw);
  }

  for (const name of Object.keys(zip.files)) {
    if (name.startsWith('ppt/notesSlides/') || name.startsWith('ppt/notesMasters/')) {
      zip.remove(name); continue;
    }
    if (!name.endsWith('.rels') && name !== '[Content_Types].xml' && name !== 'ppt/presentation.xml') continue;
    let raw = await get(name);
    if (name === '[Content_Types].xml') {
      raw = raw.replace(/Extension="jpg" ContentType="image\/jpg"/g, 'Extension="jpg" ContentType="image/jpeg"');
    }
    raw = raw.replace(/<Relationship\b[^>]*?\/relationships\/notes(?:Master|Slide)"[^>]*?\/>/g, '')
      .replace(/<Override\b[^>]*?PartName="\/ppt\/notes(?:Masters|Slides)\/[^>]*?\/>/g, '')
      .replace(/<p:notesMasterIdLst\b[\s\S]*?<\/p:notesMasterIdLst>/g, '');
    zip.file(name, raw);
  }

  for (const name of Object.keys(zip.files)) {
    if (name.endsWith('.xml') || name.endsWith('.rels')) {
      const s = await get(name);
      if (s.includes('rIdundefined')) throw Error('Broken rId in ' + name);
      if (s.includes('>NaN<')) throw Error('NaN in ' + name);
      if (name.startsWith('ppt/slides/slide') && name.endsWith('.xml')) {
        if (s.includes('<p:timing') || s.includes('<p:transition')) {
          throw Error('Unexpected animation/transition in ' + name);
        }
        for (const m of s.matchAll(/<a:t>([\s\S]*?)<\/a:t>/g)) {
          if (/[()（）]/.test(m[1])) {
            throw Error('Parenthesis found in ' + name + ': ' + m[1]);
          }
        }
      }
    }
  }

  zip.file('docProps/core.xml', header + '<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties"/>');
  zip.file('docProps/app.xml', header + '<Properties xmlns="http://schemas.openxmlformats.org/officeDocument/2006/extended-properties"><Slides>' + pages.length + '</Slides></Properties>');

  fs.mkdirSync(path.dirname(out), {recursive: true});
  fs.writeFileSync(out, await pack(zip));

  const cleaner = path.join(studio, 'scripts', 'cleanPptxMeta.ts');
  if (fs.existsSync(cleaner) && Number(process.versions.node.split('.')[0]) >= 24) {
    const {cleanPptxMetadata} = await import(pathToFileURL(cleaner).href);
    await cleanPptxMetadata(out);
    fs.writeFileSync(out, await pack(await Zip.loadAsync(fs.readFileSync(out))));
  }
  console.log(out + ' (' + pages.length + ' slides, ' + charts.length + ' native charts, ' + bandSets.length + ' editable ribbons, 0 animations)');
}

finish().catch(err => { console.error(err); process.exitCode = 1; });
