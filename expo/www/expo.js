(()=>{
const $=id=>document.getElementById(id), d=JSON.parse($('starData').textContent),c=$('sky'), ctx=c.getContext('2d'),t=d.t;
const bounds=[t[0],t[t.length-1]],zones={'Full sector':bounds,'First dip':[1327.26,1327.78],Ramp:[1339.62,1340.6],'Noisy patch':[1347,1349.6]};
let [a,b]=bounds,mode='sap',drag=null,scale,margin=72;
function paint(){
 const w=c.clientWidth,h=c.clientHeight;if(!w||!h)return;
 const k=window.devicePixelRatio||1;c.width=w*k;c.height=h*k;ctx.scale(k,k);
 const v=d[mode], ids=[];let lo=Infinity,hi=-Infinity;
 for(let i=0;i<t.length;i++)if(t[i]>=a&&t[i]<=b){ids.push(i);lo=Math.min(lo,v[i]);hi=Math.max(hi,v[i])}
 if(!ids.length){ctx.fillStyle='#fff';ctx.fillText('No observations in this gap',20,50);return}
 const pad=Math.max(.0002,(hi-lo)*.1);lo-=pad;hi+=pad;
 const X=x=>margin+(x-a)/(b-a)*(w-margin-20),Y=y=>16+(hi-y)/(hi-lo)*(h-80);
 scale=x=>a+(x-margin)/(w-margin-20)*(b-a);
 ctx.font='14px system-ui';ctx.fillStyle='#adc3dc';ctx.textAlign='right';
 for(let j=0;j<=4;j++){let v=lo+(hi-lo)*j/4;ctx.fillText(v.toFixed(4),margin-8,Y(v)+4);ctx.fillStyle='#263b52';ctx.fillRect(margin,Y(v),w-margin-20,1);ctx.fillStyle='#adc3dc'}
 ctx.textAlign='center';let ticks=Math.max(2,Math.floor((w-margin)/105));
 for(let j=0;j<=ticks;j++){let x=a+(b-a)*j/ticks;ctx.fillText(x.toFixed(b-a>3?1:2),X(x)- (j===ticks?12:0),h-40)}
 ctx.fillText('Time in days (BTJD)   •   Normalized flux',w/2,h-10);
 const masks=$('masks').checked;ctx.globalAlpha=ids.length>3000?.52:.85;
 for(let i of ids){ctx.fillStyle=masks&&d.mask[i]?'#ffc16c':mode==='sap'?'#5fe5da':'#bca4ff';ctx.beginPath();ctx.arc(X(t[i]),Y(v[i]),ids.length>3000?1.25:2.4,0,7);ctx.fill()}
 ctx.globalAlpha=1;
}
function zoom(l,r,name){
 a=l;b=r;$('zoneTitle').textContent=name==='Full sector'?'One star, eight transits':name;
 $('explain').textContent=({'Full sector':'Amber points mark known transits when the mask is on. The long gap separates two observing segments. Zoom to the first dip to see the star fade.','First dip':'A planet passing in front of its star blocks a small fraction of the light. The amber mask spans 4.5 hours around the predicted event.',Ramp:'The second segment begins with a rapid recovery. The measured ramp interval spans 0.65 days. Compare SAP with the corrected series.','Noisy patch':'The longest continuous stretch here lasts 2.967 hours. Only the 1.5-hour injections fit without crossing gaps.'})[name]||'Inspect this interval on both series. Empty space means no observations were recorded.';
 document.querySelectorAll('[data-zone]').forEach(q=>q.classList.toggle('chosen',q.dataset.zone===name));paint();
 $('readout').textContent=t.filter(x=>x>=a&&x<=b).length.toLocaleString()+' observations • Drag to zoom · Double-click to reset';
}
document.querySelectorAll('[data-zone]').forEach(q=>q.onclick=()=>zoom(...zones[q.dataset.zone],q.dataset.zone));
for(let id of ['sap','pdc'])$(id).onclick=()=>{mode=id;for(let s of ['sap','pdc'])$(s).classList.toggle('chosen',s===id);$('fluxdesc').textContent=id==='sap'?'SAP measures brightness through a fixed aperture. The curve is divided by its median.':'PDCSAP is the pipeline-corrected series. It is a comparison reference, not a known true brightness.';paint()};
$('masks').onchange=paint;c.onpointerdown=e=>{drag=e.offsetX;c.setPointerCapture(e.pointerId)};
c.onpointerup=e=>{if(drag!==null&&Math.abs(e.offsetX-drag)>10){let l=Math.max(a,scale(Math.min(e.offsetX,drag))),r=Math.min(b,scale(Math.max(e.offsetX,drag)));if(r-l>.01)zoom(l,r,'Selected interval')}drag=null};
c.ondblclick=()=>zoom(...bounds,'Full sector');new ResizeObserver(paint).observe(c);
const tabs=()=>Array.from(document.querySelectorAll('#page [data-value]'));
function go(offset){let links=tabs(),i=links.findIndex(l=>l.classList.contains('active')||l.parentElement.classList.contains('active'));if(links.length)links[(i+offset+links.length)%links.length].click()}
document.addEventListener('click',e=>{if(e.target.closest('#page [data-value]'))window.scrollTo(0,0)});
$('prevPage').onclick=()=>go(-1);$('nextPage').onclick=()=>go(1);
document.querySelector('[data-go]').onclick=()=>tabs().find(l=>l.dataset.value==='lab').click();
$('resetApp').onclick=()=>location.reload();$('fullscreen').onclick=()=>document.fullscreenElement?document.exitFullscreen():document.documentElement.requestFullscreen();
document.addEventListener('fullscreenchange',()=>$('fullscreen').textContent=document.fullscreenElement?'Exit full screen':'Full screen');
document.addEventListener('keydown',e=>{if(e.target===document.body||e.target===c){if(e.key==='ArrowRight')go(1);if(e.key==='ArrowLeft')go(-1)}});paint()
})();
