// Geometry is calculated in a fixed viewBox to keep chromosome hit targets aligned.
$(function () {
  Shiny.addCustomMessageHandler("circos", function (json) {
    const data = JSON.parse(json);
    const container = document.getElementById("circos");
    const detail = document.getElementById("detail");
    container.replaceChildren();
    const ns = "http://www.w3.org/2000/svg";
    function add(parent, tag, attrs, label) {
      const el = document.createElementNS(ns, tag);
      for (const [key, val] of Object.entries(attrs)) el.setAttribute(key, val);
      if (label) add(el, "title", {}).textContent = label;
      parent.appendChild(el);
      return el;
    }
    const svg = add(container, "svg", {viewBox:"-325 -325 650 650", "aria-label":"Genom haritası"});
    function select(text, id = "") {
      detail.textContent = text;
      Shiny.setInputValue("point", id);
    }
    select(data.points.length ? "Bir nokta veya çizgi seçin. Kromozomu büyütmek için dış halkaya tıklayın." :
      "Sonuç filtresine uygun nokta yok. Harita ayarlarını değiştirin.");
    const tau = 2 * Math.PI, gap = .014;
    const weights = data.sizes.map((v,i) => v * (data.names[i] === data.focus ? data.zoom : 1));
    const unit = (tau - gap * weights.length) / weights.reduce((a,b) => a+b);
    const angles = {};
    let start = -Math.PI/2;
    const xy = (r,a) => [r*Math.cos(a), r*Math.sin(a)];
    function arc(r,a,b,color,width,label) {
      return add(svg,"path",{d:`M${xy(r,a)} A${r},${r} 0 ${b-a>Math.PI?1:0} 1 ${xy(r,b)}`,
        fill:"none", stroke:color, "stroke-width":width},label);
    }
    const colors = ["#087f83","#5165bf","#e59942","#269ca9","#946bc0","#df6960"];
    data.names.forEach((name,i) => {
      const a = start, b = a + weights[i]*unit;
      angles[name] = pos => a+(b-a)*pos/data.sizes[i];
      const [x,y] = xy(303,(a+b)/2);
      add(svg,"text",{x,y,"text-anchor":"middle",dy:5,fill:"#1e3450","font-size":14}).textContent = name;
      const band = arc(278,a,b,colors[i%6],20,"Kromozom "+name);
      band.onclick = () => Shiny.setInputValue("focusClick",name === data.focus ? "*" : name,{priority:"event"});
      arc(246,a,b,"#eef3f8",32);
      arc(169,a,b,"#dce4ee",1);
      start = b + gap;
    });
    const visible = key => data.layers && data.layers.includes(key);
    if(document.getElementById("saveSvg")) document.getElementById("saveSvg").onclick = () => {
      const file = new Blob([new XMLSerializer().serializeToString(svg)],{type:"image/svg+xml"});
      const link = document.createElement("a");
      link.href = URL.createObjectURL(file);
      link.download = "PACA-AU-" + document.getElementById("mapTitle").textContent.split(" ")[0] + ".svg";
      link.click();
      setTimeout(() => URL.revokeObjectURL(link.href), 1000);
    };
    if (visible("cn")) for (const s of data.segments) {
      const a = angles[s.chr](s.start), b = angles[s.chr](s.end);
      const text = s.chr+":"+s.start+"–"+s.end+" · Kopya sayısı "+s.copies;
      arc(233+3.4*s.copies,a,Math.max(a+.001,b),"#43749c",3,text).onclick = () => select(text);
    }
    if (visible("sv")) for (const l of data.links) {
      const text = l.a+":"+l.x+" ↔ "+l.b+":"+l.y+" · "+l.label;
      const active = data.focus==="*" || [l.a,l.b].includes(data.focus);
      const line = add(svg,"path",{d:`M${xy(168,angles[l.a](l.x))} Q0,0 ${xy(168,angles[l.b](l.y))}`,
        stroke:l.a===l.b?"#d27747":"#5869bc",fill:"none","stroke-width":1.8,opacity:active ? .72 : .08},text);
      line.onclick = () => select(text);
    }
    if (visible("snv")) for (const p of data.points) {
      const [cx,cy] = xy(175+Math.min(47,p.tx ? p.tx.split(",").length*4 : 0),angles[p.chr](p.pos));
      const label = p.symbol+" · "+p.chr+":"+p.pos+" · "+p.ref+" → "+p.alt;
      const point = add(svg,"circle",{cx,cy,r:p.hit?5:2.8,
        fill:p.hit?"#dc4962":"#07898d",stroke:"white","stroke-width":.5},label);
      point.onclick = () => select([label,p.id,p.gene,p.effects,p.tx,p.hit?"ClinVar eşleşmesi":""].filter(Boolean).join("\n"),p.id);
    }
  });
});

$(document).on("keydown", ".entryForm input", function(event) {
  if (event.key === "Enter") {
    event.preventDefault();
    $(this).trigger("change");
    $("#enter").click();
  }
});

// Flush pending text edits before Shiny processes a fast login click.
document.addEventListener("click", function(event) {
  if (!event.target.closest("#enter")) return;
  for (const id of ["username","pass","confirm"]) {
    const input = document.getElementById(id);
    if (input) Shiny.setInputValue(id, input.value, {priority:"event"});
  }
}, true);


$(function(){
  Shiny.addCustomMessageHandler("noteFocus",()=>document.getElementById("noteTitle")?.focus());
  let last = 0;
  function presence() {
    if (!document.querySelector(".account") || Date.now()-last<20000) return;
    last = Date.now();
    Shiny.setInputValue("presence",last,{priority:"event"});
  }
  ["pointerdown","keydown","wheel"].forEach(event=>document.addEventListener(event,presence,{passive:true}));
  document.addEventListener("click",function(e){
    if (!e.target.closest(".prefs .action-button")) return;
    for (const field of document.querySelectorAll(".prefs input[type=password],.prefs input[type=text],.prefs textarea")) {
      if(field.id) Shiny.setInputValue(field.id,field.value,{priority:"event"});
    }
  },true);
});
