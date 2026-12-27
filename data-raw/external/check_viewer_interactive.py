"""Ren interactive regression. Run from a checkout with absolute paths:
python check_viewer_interactive.py DATA_ROOT CANDIDATE_LIB BASELINE_LIB PAIRS
The last two libraries each contain an installed CerebroNexus directory.
Only use local output locations. JSON contains the selected cell IDs.
"""
import csv,json,os,socket,subprocess,sys,time,statistics
from pathlib import Path
from playwright.sync_api import sync_playwright
root=Path(sys.argv[1])/'immune-checks'
out=root/'interactive-pairs'/time.strftime('%Y%m%d-%H%M%S')
out.mkdir(parents=True)
crb=root/'million'/'cerebro_COVID19_ALL.crb'
clock=time.perf_counter
# Measure in the renderer. Large socket frames can hold up CDP replies long
# after the browser has drawn. Exercise the actual pointer handlers on screen.
PROBE = r"""
window.trace = {epoch: performance.timeOrigin};
document.addEventListener('click', e=>{
  if(e.target.closest('a[data-value=coordinated_views]')) trace.click=performance.now();
},true);
function tick(){
  const cv=document.querySelector('#cv-cv-a');
  const desc=document.querySelector('#cv-description-a');
  const linked=!!trace.click, key=linked?'link':trace.switchStart?'switch':'home';
  const switched=key==='switch';
  const rank=document.querySelector('#cv-meta');
  if (cv && desc && (!switched || desc.textContent.includes('1462702 points')) && cv.offsetWidth && !trace[key+'Done'] &&
      (!linked || (rank && rank.textContent.includes('161,225 clonotypes') &&
        !document.querySelector('.linked-views-page.cv-workspace-pending')))){
    if(linked && !trace.rank) trace.rank=performance.now();
    const box=cv.getBoundingClientRect();
    const target=document.elementFromPoint(box.x+box.width*.5,box.y+box.height*.5);
    if(target && target.closest('.cv-pane') && target.closest('.cv-pane').contains(cv) && desc.textContent.includes('points') && !trace[key+'Sent']){
      trace[key+'Sent']=performance.now();
      trace[key+'Target']=target.tagName+'.'+target.className;
      const emit=(type,x,y)=>target.dispatchEvent(new PointerEvent(type,{
        bubbles:true,cancelable:true,isPrimary:true,pointerType:'mouse',pointerId:1,
        button:0,buttons:type==='pointerup'?0:1,
        clientX:box.left+x*box.width,clientY:box.top+y*box.height}));
      const lo=linked?.49:.28, hi=linked?.54:.64;
      emit('pointerdown',lo,lo);
      for(const [x,y] of [[hi,lo],[hi,hi],[lo,hi],[lo,lo]])emit('pointermove',x,y);
      emit('pointerup',lo,lo);
    }
    const match=desc.textContent.match(/([1-9][0-9]*) selected/);
    if(match && trace[key+'Sent'] && (switched ? +match[1]!==trace.homeN : +match[1]!==trace.switchN)){
      trace[key+'N']=+match[1];trace[key+'Done']=performance.now();
    }
  }
  if(!trace.linkDone)requestAnimationFrame(tick);
}
requestAnimationFrame(tick);
"""
def run(browser,route,rep,variant):
    with socket.socket() as sock:
        sock.bind(('127.0.0.1',0))
        port=sock.getsockname()[1]
    direct=route=='direct'
    f=f"'{crb.as_posix()}'" if direct else f"c(Home=system.file('extdata/examples/example.crb',package='CerebroNexus'),Ren='{crb.as_posix()}')"
    cmd=f"library(CerebroNexus);print(find.package('CerebroNexus'));app=launchCerebro(mode='closed',crb_file_to_load={f});shiny::runApp(app,port={port},host='127.0.0.1',launch.browser=FALSE)"
    page=browser.new_page(viewport={'width':1580,'height':1000})
    page.set_default_timeout(30000)
    page.add_init_script(PROBE)
    log=out/f'{variant}-{route}-{rep}.log'
    with log.open('w') as stream:
        t=clock()
        proc=subprocess.Popen(['Rscript','--vanilla','-e',cmd],env={**os.environ,'R_LIBS':sys.argv[2] if variant=='candidate' else sys.argv[3]},stdout=stream,stderr=subprocess.STDOUT)
        try:
            while 'Listening on' not in log.read_text(errors='replace'):
                if proc.poll() is not None or clock()-t>60: raise RuntimeError(log)
                time.sleep(.025)
            listen=clock()
            navigate=time.time()*1000
            page.goto(f'http://127.0.0.1:{port}/?page=projection')
            cv=page.locator('#cv-cv-a')
            cv.wait_for()
            first=clock()
            page.wait_for_function('window.trace && trace.homeDone')
            home=page.evaluate('trace')
            first_interactive=listen-t+(home['homeDone']+home['epoch']-navigate)/1000
            row=dict(variant=variant,route=route,rep=rep,listen=listen-t,canvas=first-t,after_listen=first-listen)
            if not direct:
                page.locator('#crb_file_selector-selectized').fill('Ren')
                page.locator('.selectize-dropdown .option:visible').filter(has_text='Ren').first.wait_for()
                page.evaluate('trace.switchStart=performance.now()')
                switch=clock()
                page.keyboard.press('Enter')
            page.locator('#cv-description-a').filter(has_text='1462702 points').wait_for(state='attached')
            cv.wait_for()
            target=clock()
            row['target']=first-t if direct else target-switch
            if not direct:
                page.wait_for_function('trace.switchDone')
                switched=page.evaluate('trace')
                row['switch_interactive']=(switched['switchDone']-switched['switchStart'])/1000
                row['switch_n']=switched['switchN']
            else:
                row.update(switch_interactive='',switch_n='')
            row.update(first_interactive=first_interactive, home_n=home['homeN'])
            page.locator('a[data-value=coordinated_views]').click()
            page.wait_for_function('trace.linkDone')
            stamps=page.evaluate('trace')
            assert stamps['linkN']==8468
            row.update(link_rank=(stamps['rank']-stamps['click'])/1000,
                       link_interactive=(stamps['linkDone']-stamps['click'])/1000,
                       link_external=clock()-target, link_n=stamps['linkN'])
            export=clock()
            page.locator('#cv-config-open').click()
            with page.expect_download() as ev:
                page.locator('#cv-config-download').click()
            state=json.loads(Path(ev.value.path()).read_text())
            ids=sorted(state['selection']['cells'])
            assert len(set(ids))==len(ids)==stamps['linkN'] and ids
            (out/f'{variant}-{route}-{rep}.json').write_text(json.dumps(ids))
            row['export_s']=clock()-export
            row['through_export']=clock()-t
            if '--downstream' in sys.argv:
                page.keyboard.press('Escape')
                page.evaluate("""() => {
                    window.queries={};
                    $(document).on('shiny:message.probe', e=>{
                        const v=e.message.custom && e.message.custom.coordviews_geneval;
                        if(v && v.ok) requestAnimationFrame(()=>requestAnimationFrame(()=>{
                            window.queries[v.gene]={v:v.v, max:v.max, end:performance.now()};
                        }));
                    });
                    document.getElementById('cv-pick-color').selectize.setValue('__gene__');
                }""")
                for gene in ['CD3D','CD8A']:
                    picker=page.locator('#coordviews_gene-selectized')
                    picker.click()
                    page.keyboard.press('Backspace')
                    picker.fill(gene)
                    page.locator('.selectize-dropdown .option:visible[data-value="'+gene+'"]').first.wait_for()
                    t0=page.evaluate('performance.now()')
                    page.keyboard.press('Enter')
                    page.wait_for_function('g=>window.queries[g]!==undefined',arg=gene)
                    row['through_genes']=clock()-t
                    result=page.evaluate("""g=>{
                        const x=window.queries[g];let indices=[], counts=[];
                        for(let i=0;i<x.v.length;i++) if(x.v[i]){indices.push(i);counts.push(x.v[i]);}
                        return {n:x.v.length,indices,counts,max:x.max,end:x.end};
                    }""",gene)
                    row[gene+'_s']=(result.pop('end')-t0)/1000
                    assert result['n']==1462702 and result['indices']
                    (out/f'{variant}-{route}-{rep}-{gene}.gene').write_text(json.dumps(result))
            row['http_frames']=page.evaluate("performance.getEntriesByType('resource').filter(e=>e.name.includes('/dataobj/linked-supplement')).length")
            return row
        except:
            print(page.evaluate('window.trace'),page.locator('#cv-description-a').text_content()[:160],log,flush=True)
            raise
        finally:
            page.close()
            if proc.poll() is None: proc.terminate();proc.wait(timeout=10)
with sync_playwright() as pw, (out/'results.csv').open('w',newline='') as fp:
    browser=pw.chromium.launch(channel='chrome',headless=True)
    order=['direct','home']
    w=None
    for i in range(1,1+int(sys.argv[4])):
        for route in order:
            variants=['baseline','candidate']
            if i%2==0:variants.reverse()
            for variant in variants:
                row=run(browser,route,i,variant)
                if not w:
                    w=csv.DictWriter(fp,fieldnames=row.keys());w.writeheader()
                w.writerow(row);fp.flush();print(row,flush=True)
        order.reverse()
    browser.close()
    for route in order:
        records=list(out.glob(f'*-{route}-*.json'))
        assert len(records)==2*int(sys.argv[4]) and len({p.read_bytes() for p in records})==1
    assert len({p.read_bytes() for p in out.glob('*.json')})==1
    if '--downstream' in sys.argv:
        logs=list(out.glob("candidate*.log"))
        assert len(logs)==2*int(sys.argv[4])
        for log in logs:
            trace=log.read_text(errors="replace")
            assert trace.count("Viewer Pack launch index:")==1 and "Viewer loading full CRB" not in trace
        for gene in ['CD3D','CD8A']:
            outputs=list(out.glob('*-'+gene+'.gene'))
            assert len(outputs)==4*int(sys.argv[4]) and len({p.read_bytes() for p in outputs})==1
with (out/'results.csv').open() as fp:
    rows=list(csv.DictReader(fp))
with (out/'medians.csv').open('w',newline='') as fp:
    writer=csv.writer(fp)
    writer.writerow(['route','metric','baseline','candidate','paired_delta'])
    for route in order:
        assert len({t['home_n'] for t in rows if t['route']==route})==1
        if route=='home':
            assert {t['switch_n'] for t in rows if t['route']==route}=={t['home_n'] for t in rows if t['route']=='direct'}
        for key in (['switch_interactive'] if route=='home' else [])+['through_export','listen','canvas','first_interactive','target','link_rank','link_interactive','link_external','export_s']+(['CD3D_s','CD8A_s','through_genes'] if '--downstream' in sys.argv else []):
            a,b=[[float(t[key]) for t in rows if t['route']==route and t['variant']==v]
                 for v in ['baseline','candidate']]
            writer.writerow([route,key,statistics.median(a),statistics.median(b),
                             statistics.median(y-x for x,y in zip(a,b))])
