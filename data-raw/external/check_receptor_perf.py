"""Paired Windows Viewer smoke timings. Run from candidate root with data root and baseline checkout."""
import csv, json, os, re, socket, subprocess, sys, time
from pathlib import Path
import psutil
from playwright.sync_api import sync_playwright

root = Path(sys.argv[1])
dataset = sys.argv[3] if len(sys.argv)>3 else 'ren'
file, variable, keyword = {
    'mapped': ('immune-checks/million/cerebro_COVID19_ALL.crb', 'CEREBRO_REN_DEMO_CRB', 'Ren et al.'),
    'ren': ('ren/viewer/h5/cerebro_COVID19_ALL.crb', 'CEREBRO_REN_DEMO_CRB', 'Ren et al.'),
    '1m': ('1m/viewer/h5/cerebro_mouse_brain_1m.crb', 'CEREBRO_1M_DEMO_CRB', '10x E18'),
}[dataset]
out = root / 'immune-checks' / ('performance' if dataset=='ren' else 'performance-'+dataset)
same = '--same-pack' in sys.argv
profile = '--profile' in sys.argv
brush_only = '--brush-only' in sys.argv
if brush_only and (not same or profile or '--assignments' in sys.argv or '--cache' in sys.argv):
    raise ValueError('Use --brush-only with mapped --same-pack alone')
if same:
    assert dataset == 'mapped'
    out = out / ('profile' if profile else 'same-pack') / time.strftime('%Y%m%d-%H%M%S')
out.mkdir(parents=True, exist_ok=True)
data_file = root / file
cache_probe = '--cache' in sys.argv
if cache_probe:
    out = out / 'cache'
    out.mkdir(exist_ok=True)
pack = data_file.with_suffix('.viewer')
n = json.loads((pack / 'manifest.json').read_text())['n_cells']
pack_bytes = sum(f.stat().st_size for f in pack.rglob('*') if f.is_file())
clock = time.perf_counter

def run(browser, name, cwd, rep):
    with socket.socket() as sock:
        sock.bind(('127.0.0.1', 0))
        port = sock.getsockname()[1]
    result = dict(variant=name, repeat=rep, cells=n, pack_bytes=pack_bytes)
    page = browser.new_page(viewport={'width':1580,'height':1000})
    page.set_default_timeout(90000)
    cmd = f"pkgload::load_all(quiet=TRUE,export_all=FALSE,helpers=FALSE);shiny::runApp('inst',port={port},host='127.0.0.1',launch.browser=FALSE)"
    if profile:
        cmd = cmd.replace("shiny::runApp", f"Rprof('{(out / (name+'.prof')).as_posix()}',interval=0.005,event='elapsed');shiny::runApp")
    log = out / f'{name}-{rep}.log'
    with log.open('w') as stream:
        start = clock()
        proc = subprocess.Popen(['Rscript','--vanilla','-e',cmd], cwd=cwd,
            env={**os.environ,variable:str(data_file)},stdout=stream,stderr=subprocess.STDOUT)
        try:
            while 'Listening on' not in log.read_text(errors='replace'):
                if proc.poll() is not None or clock()-start>90: raise RuntimeError(log)
                time.sleep(.1)
            page.goto(f'http://127.0.0.1:{port}/')
            select=page.locator('#crb_file_selector-selectized')
            select.fill(keyword)
            page.locator('.selectize-dropdown .option:visible').filter(has_text=keyword).first.wait_for()
            switch=clock()
            page.keyboard.press('Enter')
            tab='coordinated_views' if dataset!='1m' else 'overview'
            page.locator(f'a[data-value={tab}]').click()
            desc=page.locator('#cv-description-a')
            desc.filter(has_text=str(n)+' points').wait_for(state='attached')
            page.locator('#cv-cv-a').wait_for()
            done=clock()
            result.update(start_s=done-start,switch_s=done-switch)
            brushes = ((.25,.62),(.44,.78))
            if dataset=='mapped' and (same or name=='candidate'):
                page.get_by_text('161,225 clonotypes',exact=False).first.wait_for()
                result["rank_ready_s"]=clock()-start
            if dataset=='mapped':
                # Normalise canvas dimensions and fractional pixel offsets across layouts.
                if same:
                    for step in range(4):
                        box=page.locator('#cv-cv-a').bounding_box()
                        print(name,step,box,flush=True)
                        w,h=round(520-box['width']),round(530-box['height'])
                        if abs(w)+abs(h)==0:break
                        screen=page.viewport_size
                        page.set_viewport_size(dict(width=screen['width']+2*w,height=screen['height']+h))
                        page.wait_for_timeout(800)
                    page.evaluate("""() => {
                        const el=document.querySelector('#cv-cv-a').closest('.cv-pane');
                        const r=document.querySelector('#cv-cv-a').getBoundingClientRect();
                        el.style.translate=(Math.round(r.x)-r.x)+'px '+(Math.round(r.y)-r.y)+'px';
                    }""")
                    page.wait_for_timeout(650)
                    box=page.locator('#cv-cv-a').bounding_box()
                    assert (box['width'],box['height'])==(520,530), box
                    assert box['x']%1==0 and box['y']%1==0, box
                brushes=((.25,.62),(.49,.54))
            if brush_only:
                brushes *= 6
            for i,(lo,hi) in enumerate(brushes):
                if brush_only and i:
                    # Let the previous selection reach Shiny outside the timer.
                    page.wait_for_timeout(500)
                box=page.locator('#cv-cv-a').bounding_box()
                def move(x,y):
                    page.mouse.move(box['x']+box['width']*x,box['y']+box['height']*y,steps=4)
                old=desc.text_content()
                move(lo,lo)
                page.mouse.down()
                for x,y in [(hi,lo),(hi,hi),(lo,hi),(lo,lo)]: move(x,y)
                t=clock()
                page.mouse.up()
                page.wait_for_function("""old=>{let s=document.querySelector('#cv-description-a').textContent;return s!==old && /[1-9][0-9]* selected/.test(s)}""",arg=old,timeout=20000)
                result[f'select{i+1}_ms']=(clock()-t)*1000
                result[f'n{i+1}']=int(re.search(r'(\d+) selected',desc.text_content())[1])
            if brush_only:
                for i in range(3, len(brushes) + 1):
                    assert result[f'n{i}'] == result[f'n{i-2}']
                return result
            if dataset=='mapped':
                result.update(first_export_s='',rank_ready_s=result.get("rank_ready_s",""),paired_ms="",back_ms="")
                if same or name=="candidate":
                    picker=page.locator("#cv_receptor_mode")
                    def snapshot(label):
                        page.locator('#cv-config-open').click()
                        with page.expect_download(timeout=30000) as ev:
                            page.locator('#cv-config-download').click()
                        state=json.loads(Path(ev.value.path()).read_text())
                        page.keyboard.press('Escape')
                        cells=set(state['selection']['cells'])
                        assert len(cells)==result['n2']
                        assert json.loads(state['receptor_definition'])['label']==label
                        return cells
                    t=clock()
                    before=snapshot('TRB CDR3 AA')
                    result['first_export_s']=clock()-t
                    if same:
                        (out / f"{name}-{rep}.json").write_text(json.dumps(sorted(before)))
                    for key,opt,count,label in [('paired_ms','2','163,064','TRA+TRB CDR3 AA'),('back_ms','1','161,225','TRB CDR3 AA')]:
                        t=clock()
                        picker.select_option(opt)
                        page.get_by_text(count+' clonotypes',exact=False).first.wait_for()
                        result[key]=(clock()-t)*1000
                        assert before==snapshot(label)
            result['peak_r_mib']=psutil.Process(proc.pid).memory_info().peak_wset/2**20
            if same and "--assignments" in sys.argv:
                t = clock()
                page.locator('a[data-value=immune_repertoire]').click()
                # Legacy builds land directly on the assignment table.
                tab_link = page.locator('#ir_tabs a[data-value="Assignments"]')
                table = page.locator('#ir_explicit_table tbody tr td:first-child')
                tab_link.or_(table.first).first.wait_for()
                if tab_link.is_visible():
                    tab_link.click()
                table.first.wait_for()
                page.locator('#ir_explicit_summary').filter(has_text='220968').wait_for()
                result["assignments_s"] = clock() - t
                result["peak_with_ir_mib"] = psutil.Process(proc.pid).memory_info().peak_wset / 2**20
            if cache_probe:
                t=clock()
                page.reload()
                select.fill(keyword)
                page.locator('.selectize-dropdown .option:visible').filter(has_text=keyword).first.wait_for()
                page.keyboard.press('Enter')
                page.locator(f'a[data-value={tab}]').click()
                desc.filter(has_text=str(n)+' points').wait_for(state='attached')
                page.locator('#cv-cv-a').wait_for()
                result['reopen_s']=clock()-t
                if same:
                    page.get_by_text('161,225 clonotypes',exact=False).first.wait_for()
                    result['reopen_rank_s']=clock()-t
            return result
        except Exception:
            print(page.locator('body').inner_text()[:750],flush=True)
            page.screenshot(path=str(out/'diagnostic.png'))
            raise
        finally:
            page.close()
            if proc.poll() is None:
                for child in psutil.Process(proc.pid).children(recursive=True):
                    try: child.terminate()
                    except psutil.NoSuchProcess: pass
                proc.terminate()
                proc.wait(timeout=10)

with sync_playwright() as pw:
    browser=pw.chromium.launch(channel='chrome',headless=True)
    order=[('baseline',sys.argv[2]),('candidate',str(Path.cwd()))]
    if profile:
        order=order[:1]
    for rep in range(1,2 if profile or (cache_probe and not same) else (5 if same else 4)):
        for name,cwd in order:
            if dataset=='mapped':
                data_file=root/('ren/viewer/h5/cerebro_COVID19_ALL.crb' if name=='baseline' and not same else file)
                pack_bytes=sum(f.stat().st_size for f in data_file.with_suffix('.viewer').rglob('*') if f.is_file())
            if same:
                cwd=str(Path(cwd).resolve())
            row=run(browser,name,cwd,rep)
            print(row,flush=True)
            with (out/'results.csv').open('w' if rep==1 and name=='baseline' else 'a',newline='') as f:
                w=csv.DictWriter(f,fieldnames=sorted(row))
                if f.tell()==0:w.writeheader()
                w.writerow(row)
        order.reverse()
    if brush_only:
        with (out / 'results.csv').open() as stream:
            counts = {(r['n1'], r['n2']) for r in csv.DictReader(stream)}
        assert len(counts) == 1
    elif same:
        snapshots = [p.read_bytes() for p in out.glob("*.json")]
        assert len(snapshots)==rep*len(order) and len(set(snapshots))==1
    browser.close()
