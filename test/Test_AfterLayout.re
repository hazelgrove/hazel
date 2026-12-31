open Alcotest;
open Util;
open FakePage;

/* Drive the real observer and clients against the same page as the menu
   tests. A pass can have both a resize report and requests from render. */
let ordering = () => {
  let events = ref([]);
  let record = event => events := [event, ...events^];
  let read = name => {
    record("read " ++ name);
    () => record("write " ++ name);
  };
  let first = AfterLayout.watcher(Compensate, _ => read("first"));
  let second = AfterLayout.watcher(Place, _ => read("second"));
  let el = Js.Unsafe.obj([||]);
  let resized = [Js.Unsafe.inject(el)];
  AfterLayout.watch(first, el);
  AfterLayout.watch(first, el);
  AfterLayout.watch(second, el);
  AfterLayout.schedule(() => read("paint"));
  AfterLayout.scroll(() => record("scroll"), ());
  AfterLayout.prepare(Place, () => read("place"), ());
  let request = AfterLayout.once(() => read("last"));
  request();
  request();
  check(list(string), "nothing runs at schedule", [], events^);
  layout(~resized, ());
  check(
    list(string),
    "one pass",
    [
      "read second",
      "read place",
      "write second",
      "write place",
      "read first",
      "write first",
      "scroll",
      "read paint",
      "read last",
      "write paint",
      "write last",
    ],
    List.rev(events^),
  );
  events := [];
  AfterLayout.unwatch(first, el);
  request();
  layout(~resized, ());
  check(
    list(string),
    "one watcher survives and read can be queued again",
    ["read second", "write second", "read last", "write last"],
    List.rev(events^),
  );
  events := [];
  AfterLayout.unwatch(second, el);
  layout(~resized, ());
  check(list(string), "no deliveries left", [], events^);
};

/* Two clients see one box. Each later batch sees the position that
   the previous batch left, through the scroll and into the next pass. */
let fresh_bounds = () => {
  let el =
    Js.Unsafe.eval_string(
      {|({x:1,reads:0,getBoundingClientRect(){
        ++this.reads;return {left:this.x}
      }})|},
    );
  let observed = ref([]);
  let see = () => {
    let r = AfterLayout.bounds(el);
    observed := [Js.Unsafe.get(r, "left"), ...observed^];
  };
  let read = () => {
    see();
    () => ();
  };
  let move = x => Js.Unsafe.set(el, "x", x);
  let phase = (kind, x) => {
    AfterLayout.prepare(
      kind,
      () => {
        see();
        () => move(x);
      },
      (),
    );
    AfterLayout.prepare(kind, read, ());
  };
  phase(Place, 2);
  phase(Compensate, 3);
  AfterLayout.scroll(
    () => {
      see();
      move(4);
    },
    (),
  );
  AfterLayout.schedule(read);
  layout();
  move(5);
  AfterLayout.schedule(read);
  layout();
  check(
    list(float(0.)),
    "fresh after writes",
    [5., 4., 3., 2., 2., 1., 1.],
    observed^,
  );
  check(
    int,
    "once in each batch and once in the scroll",
    5,
    Js.Unsafe.get(el, "reads"),
  );
};

/* Constant-size elements report once per observation, independently of the root. */
let initial_reports = () => {
  let el = Js.Unsafe.eval_string("({constantSize:true})");
  let resized = [Js.Unsafe.inject(el)];
  let calls = ref(0);
  let watcher =
    AfterLayout.watcher(
      Place,
      els => {
        calls := calls^ + List.length(els);
        () => ();
      },
    );
  let frame = () => {
    AfterLayout.schedule(((), ()) => ());
    layout(~resized, ());
  };
  AfterLayout.watch(watcher, el);
  frame();
  check(int, "first report", 1, calls^);
  AfterLayout.watch(watcher, el);
  frame();
  check(int, "same observation", 1, calls^);
  AfterLayout.unwatch(watcher, el);
  AfterLayout.watch(watcher, el);
  frame();
  AfterLayout.unwatch(watcher, el);
  check(int, "fresh observation", 2, calls^);
};

/* One client's exception must not cost the others their turn, in this
   frame or in the next. */
let failures = () => {
  let events = ref([]);
  let record = event => events := [event, ...events^];
  let round = name => {
    AfterLayout.prepare(Place, () => failwith("placement read"), ());
    AfterLayout.prepare(Place, ((), ()) => failwith("placement write"), ());
    AfterLayout.schedule(() => failwith("final read"));
    AfterLayout.schedule(((), ()) => failwith("final write"));
    AfterLayout.scroll(() => failwith("bad scroll"), ());
    AfterLayout.scroll(() => record("scroll"), ());
    AfterLayout.schedule(() => {
      record("read");
      () => record("write");
    });
    layout(
      ~errors=[
        "placement read",
        "placement write",
        "bad scroll",
        "final read",
        "final write",
      ],
      (),
    );
    check(
      list(string),
      name,
      ["scroll", "read", "write"],
      List.rev(events^),
    );
    events := [];
  };
  round("the others still run");
  round("and so does the next frame");
};

let collection: Js.Unsafe.any =
  Js.Unsafe.eval_string("els => ({length:els.length, item:i=>els[i]})");

let with_elements = (elements, f) =>
  with_props(
    document(),
    [
      (
        "getElementsByClassName",
        Js.Unsafe.inject(
          Js.wrap_callback(cls => {
            let els = elements(Js.to_string(cls));
            Js.Unsafe.fun_call(
              collection,
              [|Js.Unsafe.inject(Js.array(Array.of_list(els)))|],
            );
          }),
        ),
      ),
    ],
    f,
  );

let make_box: Js.Unsafe.any =
  Js.Unsafe.eval_string(
    {|((right, bottom) => {
      const box = {present:true, clientWidth:640, log:'', props:{}};
      const element = (name,rect) => ({reads:0,getBoundingClientRect() {
        ++this.reads; box.log += name; return rect
      }});
      const editor=element("E",{left:20,top:10,right:500});
      const offside=element('O',{right,bottom});
      const content=element("C",{right:650,bottom:65});
      const stripe=element('S',{left:30,right:500,bottom:80});
      box.style={
        getPropertyValue: k => box.props[k] || '',
        setProperty(k,v) {box.log+='W'; box.props[k]=v}
      };
      box.getElementsByClassName = () => ({length:box.present?1:0});
      box.code = element('L',{left:75});
      const layer = element('L',{left:75});
      const value = element('V',{width:640, right:1020});
      box.querySelector = s => {
        if(s===":scope > .code-editor") return editor;
        if(s.endsWith(".refractors")) return layer;
        if(s.endsWith(".code-container")) return box.code;
        return box.value && s.includes(".program-value") ? value : null;
      };
      box.querySelectorAll = s => {
        const el = s==='.offside-wrapper'?offside:s==='.below-wrapper:not(.program-value)'?stripe:null;
        if (box.live && s.includes("> .live-offside > *"))
          return {length:1,item:()=>content};
        return {length:box.present && el?1:0, item:()=>el};
      };
      return box;
    })|},
  );

let box_size = () => {
  let box = (r, b) =>
    Js.Unsafe.fun_call(
      make_box,
      [|Js.Unsafe.inject(r), Js.Unsafe.inject(b)|],
    );
  let box_queries = ref(0);
  let a = box(400, 110);
  let b = box(840, 60);
  let trace = box => Js.to_string(Js.Unsafe.get(box, "log"));
  let prop = (box, name) =>
    Js.to_string(
      Js.Unsafe.get(
        Js.Unsafe.get(box, "props"),
        Js.string("--code-box-" ++ name),
      ),
    );
  with_elements(
    cls =>
      switch (cls) {
      | "code-scroll" =>
        incr(box_queries);
        [a, b];
      | "offside-wrapper"
      | "below-wrapper" =>
        Js.to_bool(Js.Unsafe.get(b, "present")) ? [b] : []
      | _ => []
      },
    () => {
      Web.ProbeStagger.update(~font_metrics=Web.FontMetrics.init);
      check(string, "no synchronous layout", "", trace(a) ++ trace(b));
      layout();
      check(
        string,
        "values wrap at the visible pane",
        "640.00px",
        Js.to_string(
          Js.Unsafe.get(
            Js.Unsafe.get(b, "props"),
            Js.string("--drawer-width"),
          ),
        ),
      );
      check(
        string,
        "width in first box",
        "380.00px",
        prop(a, "displays-width"),
      );
      check(
        string,
        "height in first box",
        "100.00px",
        prop(a, "displays-height"),
      );
      check(
        string,
        "width in second box",
        "820.00px",
        prop(b, "displays-width"),
      );
      check(
        string,
        "stripe owns bottom",
        "70.00px",
        prop(b, "displays-height"),
      );
      /* E is the editor, L the left edge of the code, O the display
         and S its stripe. Chromium checks the stripe against its editor. */
      let once = box => {
        let reads =
          List.take_while(String.to_list(trace(box)), ~f=c =>
            !Char.equal(c, 'W')
          );
        check(
          string,
          "one read per element before writing",
          "ELOS",
          String.of_char_list(List.sort(reads, ~compare=Char.compare)),
        );
        check(
          bool,
          "all reads precede writes",
          true,
          List.for_all(
            List.drop(String.to_list(trace(box)), List.length(reads)),
            ~f=Char.equal('W'),
          ),
        );
      };
      once(a);
      once(b);
      Js.Unsafe.set(a, "live", Js._true);
      Web.ProbeStagger.update(~font_metrics=Web.FontMetrics.init);
      layout();
      check(
        string,
        "live drawer content extends past the stripe",
        "630.00px",
        prop(a, "displays-width"),
      );
      Js.Unsafe.set(a, "live", Js._false);
      /* A sticky value moves across the code as the box scrolls. Reserve
         its width from the first column, independent of its current x. */
      Js.Unsafe.set(a, "value", Js._true);
      /* The viewport needs the position after placement and scrolling.
         Sizing the drawer must not read that same container a second time. */
      let code = Js.Unsafe.get(a, "code");
      let reads = Js.Unsafe.get(code, "reads");
      Web.ProbeStagger.update(~font_metrics=Web.FontMetrics.init);
      AfterLayout.schedule(() => {
        ignore(AfterLayout.bounds(code));
        () => ();
      });
      layout();
      check(
        int,
        "one code rectangle including the viewport",
        reads + 1,
        Js.Unsafe.get(code, "reads"),
      );
      check(
        string,
        "first column beside the gutter",
        "55.00px",
        prop(a, "origin"),
      );
      check(
        string,
        "640 pixels from the first column",
        "695.00px",
        prop(a, "displays-width"),
      );
      Js.Unsafe.set(a, "value", Js._false);
      Js.Unsafe.set(a, "present", Js._false);
      Js.Unsafe.set(b, "log", Js.string(""));
      Web.ProbeStagger.update(~font_metrics=Web.FontMetrics.init);
      layout();
      check(
        string,
        "removed display releases width",
        "0.00px",
        prop(a, "displays-width"),
      );
      check(
        string,
        "removed display releases height",
        "0.00px",
        prop(a, "displays-height"),
      );
      check(
        bool,
        "unchanged sibling left alone",
        false,
        String.contains(trace(b), 'W'),
      );
      /* An equivalent CSS spelling of zero still leaves no room to
         reclaim, even while a sibling keeps the page pass active. */
      Js.Unsafe.set(
        Js.Unsafe.get(a, "props"),
        "--code-box-displays-width",
        Js.string("0px"),
      );
      Js.Unsafe.set(a, "log", Js.string(""));
      Web.ProbeStagger.update(~font_metrics=Web.FontMetrics.init);
      layout();
      check(string, "skip the empty box at zero width", "", trace(a));
      Js.Unsafe.set(b, "present", Js._false);
      Web.ProbeStagger.update(~font_metrics=Web.FontMetrics.init);
      layout();
      check(
        string,
        "last display leaves",
        "0.00px",
        prop(b, "displays-width"),
      );
      box_queries := 0;
      Web.ProbeStagger.update(~font_metrics=Web.FontMetrics.init);
      layout();
      check(int, "idle page skips the boxes", 0, box_queries^);
    },
  );
};

/* Reading a size, offset or scroll position can force layout just
   like a rectangle. Count the same getters as layout_browser.js. */
let counted: Js.Unsafe.any =
  Js.Unsafe.eval_string(
    {|el => {
      for (const key of ["clientHeight", "clientWidth", "clientLeft", "clientTop",
        "scrollHeight", "scrollWidth", "scrollLeft", "scrollTop",
        "offsetHeight", "offsetWidth", "offsetLeft", "offsetTop", "offsetParent"]) {
        Object.defineProperty(el, key, {get() {
          const rect = this.getBoundingClientRect();
          if (key === "offsetParent") return null;
          if (key.endsWith("Width")) return rect.width ?? 0;
          if (key.endsWith("Height")) return rect.height ?? 0;
          return 0;
        }});
      }
      return el;
    }|},
  );

let make_container: Js.Unsafe.any =
  Js.Unsafe.eval_string(
    {|(count => {
      const display = count({isConnected:true, reads:0, style:{}, height:20,
        getAttribute: key => ({"data-row":"0","data-ocol":"2"})[key] ?? null,
        getBoundingClientRect() {++this.reads;return {width:this.height?40:0,height:this.height}}});
      return {display, ends:'5,16', isConnected:true, getAttribute() {return this.ends},
        getElementsByClassName: () => ({length:display.isConnected?1:0, item:()=>display})};
    })|},
  );

let update_probes = () =>
  Web.ProbeStagger.update(
    ~font_metrics=
      Web.FontMetrics.{
        row_height: 20.,
        col_width: 10.,
      },
  );

/* Removing the last display queues a final pass to release its width.
   Run it on this page before handing the document to another test. */
let release_probes = () => {
  update_probes();
  layout();
};

let probes = () => {
  let container = Js.Unsafe.fun_call(make_container, [|counted|]);
  let current = ref(container);
  let el = Js.Unsafe.get(container, "display");
  let resized = [el];
  let observers = Js.Unsafe.eval_string("el => el.observers?.size ?? 0");
  let count = el => Js.Unsafe.fun_call(observers, [|Js.Unsafe.inject(el)|]);
  let reads = () => Js.Unsafe.get(el, "reads");
  let left = () =>
    Js.to_string(Js.Unsafe.get(Js.Unsafe.get(el, "style"), "left"));
  with_elements(
    cls =>
      switch (cls) {
      | "code-container" => [current^]
      | "offside-wrapper" =>
        let live = Js.Unsafe.get(current^, "display");
        Js.to_bool(Js.Unsafe.get(live, "isConnected")) ? [live] : [];
      | _ => []
      },
    () => {
      update_probes();
      check(int, "subscribed before layout", 1, count(el));
      check(int, "no layout yet", 0, reads());
      /* A hidden tab may render and remove a display without laying it out. */
      Js.Unsafe.set(el, "isConnected", Js._false);
      current := Js.Unsafe.fun_call(make_container, [|counted|]);
      let replacement = Js.Unsafe.get(current^, "display");
      layout();
      check(int, "detached before first pass", 0, count(el));
      check(int, "never measured dead node", 0, reads());
      update_probes();
      layout(~resized=[replacement], ());
      check(
        int,
        "the replacement gets its own observer",
        1,
        count(replacement),
      );
      Js.Unsafe.set(replacement, "isConnected", Js._false);
      current := container;
      Js.Unsafe.set(el, "isConnected", Js._true);
      update_probes();
      layout(~resized, ());
      check(int, "scheduled and observed once", 1, reads());
      check(string, "one row", "70.0px", left());
      Web.ProbeStagger.update(
        ~font_metrics=
          Web.FontMetrics.{
            row_height: 25.,
            col_width: 12.,
          },
      );
      layout();
      check(string, "same box, wider columns", "84.0px", left());
      update_probes();
      layout();
      check(int, "cached", 1, reads());
      Js.Unsafe.set(el, "height", 40);
      layout(~resized, ());
      check(int, "resize reported", 2, reads());
      check(string, "clears longer second row", "180.0px", left());
      Js.Unsafe.set(container, "ends", Js.string("15,3"));
      update_probes();
      layout();
      check(string, "changed code", "170.0px", left());
      check(int, "line edit reuses size", 2, reads());
      Js.Unsafe.set(el, "isConnected", Js._false);
      update_probes();
      check(int, "release on removal", 0, count(el));
      Js.Unsafe.set(el, "isConnected", Js._true);
      Js.Unsafe.set(el, "height", 0);
      update_probes();
      layout();
      check(
        int,
        "no initial notification for a zero-sized display",
        3,
        reads(),
      );
      let last = left();
      Js.Unsafe.set(container, "ends", Js.string("5,16"));
      Js.Unsafe.set(el, "height", 40);
      update_probes();
      let pending = left();
      layout(~resized, ());
      check(string, "no placement using the hidden size", last, pending);
      check(int, "first visible frame measures the display", 4, reads());
      check(
        string,
        "first visible frame clears the long line",
        "180.0px",
        left(),
      );
      Js.Unsafe.set(el, "isConnected", Js._false);
      release_probes();
      check(int, "visible subscription released", 0, count(el));
    },
  );
};
/* Multiple displays start at the same minimum column, one per line.
   A two-row display blocks that column on the next line. Later lines
   reclaim it. The order in the DOM need not be the order of the lines. */
let overlapping = () => {
  let grid =
    Js.Unsafe.eval_string(
      {|(() => {
      const displays = [2,1,0].map(row => ({
        isConnected:true, height:row===0?40:20, style:{},
        getAttribute:k => k==='data-row'?String(row):'0',
        getBoundingClientRect() {return {width:40,height:this.height}}
      }));
      return {displays, ends:'5,5,5', getAttribute(){return this.ends},
        getElementsByClassName:()=>({length:displays.length, item:i=>displays[i]})};
    })|},
    );
  let container = Js.Unsafe.fun_call(grid, [||]);
  let els =
    Js.to_array(Js.Unsafe.get(container, "displays")) |> Array.to_list;
  let positions = () =>
    List.map(els, ~f=el =>
      Js.to_string(Js.Unsafe.get(Js.Unsafe.get(el, "style"), "left"))
    );
  let live = ref(true);
  with_elements(
    cls =>
      if (live^) {
        switch (cls) {
        | "code-container" => [container]
        | "offside-wrapper" => els
        | _ => []
        };
      } else {
        [];
      },
    () => {
      update_probes();
      layout(~resized=els, ());
      check(
        list(string),
        "the lower row yields and the next reclaims",
        ["90.0px", "150.0px", "90.0px"],
        positions(),
      );
      let top = List.last_exn(els);
      Js.Unsafe.set(top, "height", 60);
      layout(~resized=[top], ());
      check(
        list(string),
        "a taller display moves both lower ones",
        ["150.0px", "150.0px", "90.0px"],
        positions(),
      );
      /* Allow up to a fifth of a row for the edge of a card. Exactly
         four pixels in a twenty-pixel row still belongs to the row above. */
      let boundary = (h, expected) => {
        Js.Unsafe.set(top, "height", h);
        layout(~resized=[top], ());
        check(
          list(string),
          Printf.sprintf("top display at %.2fpx", h),
          expected,
          positions(),
        );
      };
      let two = ["90.0px", "150.0px", "90.0px"];
      let three = ["150.0px", "150.0px", "90.0px"];
      boundary(43.99, two);
      boundary(44., two);
      boundary(44.01, three);
      boundary(24., ["90.0px", "90.0px", "90.0px"]);
      boundary(24.01, two);
      /* The top display clears a long line. There is room on the
         shorter second line to its left. */
      Js.Unsafe.set(container, "ends", Js.string("30,5,5"));
      update_probes();
      layout();
      check(
        list(string),
        "use the gap before the upper display",
        ["90.0px", "90.0px", "340.0px"],
        positions(),
      );
      live := false;
      List.iter(els, ~f=el => Js.Unsafe.set(el, "isConnected", Js._false));
      release_probes();
    },
  );
};

/* Step from a small sample to one tall enough to meet the long line
   below it. The same render opens a drawer above and grows the focus bar.
   Drive the hook Main calls, including the real placement, follow and
   floating menu. Check the first paint in each direction. */
let sample_step = (~remount=false, ()) => {
  let page =
    Js.Unsafe.fun_call(
      make_menu_page,
      Array.map([|0, 0, 40, 20, 800|], ~f=Js.Unsafe.inject),
    );
  let c = Js.Unsafe.fun_call(make_container, [|counted|]);
  let setup =
    Js.Unsafe.eval_string(
      {|((p,c,count) => {
        const {main,menu,data} = p, sample=menu.parentNode, box=sample.parentNode;
        const bar = count({height:0, reads:0,
          getBoundingClientRect(){this.reads++;return {width:830,height:this.height}}});
        const code = {isConnected:true, shift:0, reads:0,
          getBoundingClientRect(){this.reads++;return {top:200+bar.height+this.shift-main.scrollTop}}};
        const caret = {closest:()=>code};
        const top = () => 200+bar.height+code.shift-main.scrollTop;
        main.getBoundingClientRect=()=>({left:0,right:1000,top:bar.height,bottom:800});
        main.scrollTop=100;
        main.addEventListener=()=>{};
        box.set.add("code-scroll");
        box.scrollTop=0;
        box.clientHeight=80;
        box.scrollHeight=120;
        // Shrinking the reserved width can clamp scrollLeft. Give the
        // short sample enough space to its left to expose a late clamp.
        const props={}, display=c.display;
        let scroll=0;
        // A sample sits inside its staggered display. The menu follows
        // the sample after placement. This ancestor clips neither axis.
        Object.setPrototypeOf(display, HTMLElement.prototype);
        Object.assign(display, {parentNode:box,overflow:"visible",
          classList:{contains:name=>name==="offside-wrapper"}});
        sample.parentNode=display;
        display.style.left="0px";
        const x=()=>20+parseFloat(display.style.left);
        const clamp=v=>Math.max(0, Math.min(v,
          Math.max(x()+40, (parseFloat(props["--code-box-displays-width"])||0)+16)-1000));
        Object.defineProperty(box,"scrollLeft", {
          get(){return scroll=clamp(scroll)},set(v){scroll=clamp(v)}});
        box.style={getPropertyValue:k=>props[k]||"",setProperty(k,v){props[k]=v}};
        const editor={getBoundingClientRect:()=>({left:-box.scrollLeft,top:0})};
        box.querySelector=s=>s===":scope > .code-editor"?editor:null;
        box.querySelectorAll=s=>({length:s===".offside-wrapper"?1:0,item:()=>display});
        box.getElementsByClassName=c.getElementsByClassName;
        c.ends="13,120";
        delete data.flip;
        display.getBoundingClientRect=sample.getBoundingClientRect=function(){
          if(this===display) this.reads++;
          const left=x()-box.scrollLeft;
          return {left,right:left+40,top:top(),bottom:top()+display.height,
                  width:40,height:display.height}
        };
        const ids={"sample-focus-bar":bar,main,caret};
        return {code,bar,box,sample,
          find:id=>ids[id]||null,
          query:s=>s.includes('indicated-sample')?sample:null,
          reserved:()=>parseFloat(props["--code-box-displays-width"]),
          required:()=>x()+40,
          bounds:()=>{const r=sample.getBoundingClientRect();
            return r.left>=0 && r.right<=1000 &&
              menu.style.visibility==='visible' &&
              parseFloat(menu.style.left)===r.left+3 && parseFloat(menu.style.top)===r.bottom}}
      })|},
    );
  let fixture = Js.Unsafe.fun_call(setup, [|page, c, counted|]);
  let prop = name => Js.Unsafe.get(fixture, name);
  let display = Js.Unsafe.get(c, "display");
  let main = Js.Unsafe.get(page, "main");
  let editor =
    Haz3lcore.Editor.Model.mk(
      ~root=Exp,
      Haz3lcore.Parser.to_zipper(~root=Exp, "1") |> Option.value_exn,
    );
  let editor_key = "stepping";
  let after = cells =>
    Web.EditorLayout.after_display(
      ~font_metrics=
        Web.FontMetrics.{
          row_height: 20.,
          col_width: 10.,
        },
      ~editor_key,
      ~editor,
      ~cells,
      ~reveal=None,
      ~restore=None,
      ~animate=false,
      ~follow_rows=((), ()) =>
      ()
    );
  let step = (cells, height, shift, bar) => {
    Web.RefractorShift.before_render(
      ~editor_key,
      ~own=editor.syntax.refractor_rows,
      ~cells,
    );
    let reads: int = Js.Unsafe.get(prop("code"), "reads");
    let bar_reads: int = Js.Unsafe.get(prop("bar"), "reads");
    let display_reads: int = Js.Unsafe.get(display, "reads");
    let left: float = Js.Unsafe.get(prop("box"), "scrollLeft");
    Js.Unsafe.set(display, "height", height);
    Js.Unsafe.set(prop("code"), "shift", shift);
    Js.Unsafe.set(prop("bar"), "height", bar);
    SampleAnchor.capture();
    after(cells);
    check(
      int,
      "drawer waits for layout",
      reads,
      Js.Unsafe.get(prop("code"), "reads"),
    );
    check(
      int,
      "bar waits for layout",
      bar_reads,
      Js.Unsafe.get(prop("bar"), "reads"),
    );
    check(
      float(0.),
      "no immediate follow",
      left,
      Js.Unsafe.get(prop("box"), "scrollLeft"),
    );
    layout(~resized=[display, prop("bar")], ());
    check(
      int,
      "placement and scroll width share the display bounds",
      display_reads + 1,
      Js.Unsafe.get(display, "reads"),
    );
    check(
      int,
      "bar measured once",
      bar_reads + 1,
      Js.Unsafe.get(prop("bar"), "reads"),
    );
    check(
      int,
      "drawer and bar both compensated",
      100 + shift + bar,
      Js.Unsafe.get(main, "scrollTop"),
    );
    check(
      bool,
      "sample and menu together in view at first paint",
      true,
      Js.to_bool(Js.Unsafe.fun_call(prop("bounds"), [||])),
    );
    check(
      float(0.01),
      "reserved width reaches the placed display and shrinks with it",
      Js.Unsafe.fun_call(prop("required"), [||]),
      Js.Unsafe.fun_call(prop("reserved"), [||]),
    );
  };
  with_props(
    document(),
    [
      ("activeElement", Js.Unsafe.inject(Js.null)),
      ("getElementById", prop("find")),
      ("querySelector", prop("query")),
    ],
    () =>
    with_props(
      window,
      [
        (
          "getComputedStyle",
          Js.Unsafe.eval_string(
            "e=>({overflowX:e.overflow,overflowY:e.overflow})",
          ),
        ),
      ],
      () =>
      with_elements(
        fun
        | "code-container" => [c]
        | "offside-wrapper" => [display]
        | "floating-fixed" => [Js.Unsafe.get(page, "menu")]
        | "code-scroll" => [prop("box")]
        | _ => [],
        () => {
          after([]);
          check(
            int,
            "no initial bar read before layout",
            0,
            Js.Unsafe.get(prop("bar"), "reads"),
          );
          layout(~resized=[display, prop("bar")], ());
          /* The first render removes the last display and queues a
             release of its width. Another render brings the display
             back, now spanning the long line, before either paints. */
          if (remount) {
            Js.Unsafe.set(display, "isConnected", Js._false);
            with_elements(_ => [], () => after([]));
            Js.Unsafe.set(display, "isConnected", Js._true);
          };
          let drawer = prop("box");
          JsUtil.sync_at_bottom_class(
            Js.Unsafe.coerce(Js.Unsafe.obj([|("currentTarget", drawer)|])),
          );
          AfterLayout.scroll(
            () => Js.Unsafe.set(drawer, "scrollTop", 40),
            (),
          );
          step([Haz3lcore.Id.Map.empty], 40, 35, 12);
          let cls = Js.Unsafe.get(drawer, "classList");
          check(
            bool,
            "fade follows the scroll",
            true,
            Js.to_bool(
              Js.Unsafe.meth_call(
                cls,
                "contains",
                [|Js.Unsafe.inject(Js.string("at-bottom"))|],
              ),
            ),
          );
          step([], 20, 0, 0);
        },
      )
    )
  );
  Js.Unsafe.set(display, "isConnected", Js._false);
  JsUtil.setup_focus_bar_scroll_compensation();
  release_probes();
};

/* Heights known to occupy n rows, including both sides of the edge
   allowance. A frame resizes an existing box, even after hiding it. */
let display_size = (el, first, targeted, h, width) => {
  let was =
    if (first) {
      (-1);
    } else {
      Js.Unsafe.get(el, "w");
    };
  let rows = targeted && h == 0 && was == 0 ? 1 : h;
  let width = rows == 0 ? 0 : width + 1;
  let width = targeted && width == was ? width + 1 : width;
  let height =
    rows == 0
      ? 0.
      : float_of_int(20 * rows)
        +. [|(-15.99), (-8.5), 0., 3.99, 4.|][width mod 5];
  (rows, width, height);
};

/* A mounted grid and a new grid receive the same boxes and line ends.
   The page supplies raw sizes. Only the mounted grid can reuse old ones. */
module Display = {
  let histories =
    QCheck.(
      pair(
        list_size(
          Gen.int_range(2, 7),
          quad(int_bound(4), int_bound(18), int_bound(95), int_bound(3)),
        ),
        list_size(
          Gen.int_range(2, 8),
          quad(
            int_bound(6),
            int_bound(3),
            int_bound(120),
            list_size(Gen.return(8), int_bound(60)),
          ),
        ),
      )
    )
    /* list_size alone shrinks down to []. Keep a choice of displays,
       a later frame and all eight line ends in a counterexample. */
    |> QCheck.add_shrink_invariant(((displays, frames)) =>
         List.length(displays) >= 2
         && List.length(frames) >= 2
         && List.for_all(frames, ~f=((_, _, _, ends)) =>
              List.length(ends) == 8
            )
       );

  let grid: Js.Unsafe.any =
    Js.Unsafe.eval_string(
      {|((n,count) => {
        const els = Array.from({length:n}, () => count({
          isConnected:true, style:{}, reads:0,
          getAttribute(k) {return String(k==='data-row'?this.row:this.origin)},
          getBoundingClientRect() {++this.reads;return {width:this.w,height:this.h}}
        }));
        return {els, getAttribute(){return this.ends},
          getElementsByClassName:()=>({length:els.length,item:i=>els[i]})};
      })|},
    );
  let elements = c => Js.to_array(Js.Unsafe.get(c, "els")) |> Array.to_list;
  let disconnect = c =>
    List.iter(elements(c), ~f=e =>
      Js.Unsafe.set(e, "isConnected", Js._false)
    );

  /* Read each new or resized display once. Reuse all other sizes.
     Mounted and fresh displays must finish at the same position. */
  let placed = (a, b, expected, row, origin, rows, width, ()) => {
    let left = el =>
      Js.to_string(Js.Unsafe.get(Js.Unsafe.get(el, "style"), "left"));
    let reads = el => Js.Unsafe.get(el, "reads");
    if (reads(a) != expected || reads(b) != 1) {
      QCheck.Test.fail_reportf(
        "row %d expected %d mounted reads and 1 fresh, got %d and %d",
        row,
        expected,
        reads(a),
        reads(b),
      );
    };
    let px = left(a);
    if (!String.equal(px, left(b))) {
      QCheck.Test.fail_reportf(
        "row %d moved to %s, a new display to %s",
        row,
        px,
        left(b),
      );
    };
    let offset =
      String.chop_suffix_exn(px, ~suffix="px")
      |> Float.of_string
      |> int_of_float;
    let x = origin * 10 + offset;
    (row, row + max(1, rows), x, x + width);
  };

  /* The observer need not issue a first report for a 0 by 0 display. */
  let pair = (~first, ~target, ~reports, a, b, (row, origin, w, h)) => {
    let (origin, h, w) =
      switch (target) {
      | Some((h, w)) => (0, h, w)
      | None => (origin, h, w)
      };
    let (rows, width, height) =
      display_size(a, first, Option.is_some(target), h, w);
    let changed =
      first
      || !Float.equal(Js.Unsafe.get(a, "h"), height)
      || !Int.equal(Js.Unsafe.get(a, "w"), width);
    if (Option.is_some(target) && !changed) {
      QCheck.Test.fail_report("no resize in this frame");
    };
    if (changed && (rows > 0 || !first)) {
      reports := [a, ...reports^];
    };
    if (rows > 0) {
      reports := [b, ...reports^];
    };
    List.iter(
      [a, b],
      ~f=el => {
        Js.Unsafe.set(el, "row", row);
        Js.Unsafe.set(el, "origin", origin);
        Js.Unsafe.set(el, "w", width);
        Js.Unsafe.set(el, "h", height);
      },
    );
    let expected = Js.Unsafe.get(a, "reads") + (changed ? 1 : 0);
    placed(a, b, expected, row, origin, rows, width);
  };

  /* Check the resulting rectangles against the page, independently
     of the placement algorithm, including errors shared by both grids. */
  let rec clear = (ends, boxes) =>
    switch (boxes) {
    | [] => true
    | [(row, stop, x, right), ...others] =>
      List.for_all(List.take(List.drop(ends, row), stop - row), ~f=last =>
        x > 10 * last
      )
      && List.for_all(others, ~f=((row2, stop2, x2, right2)) =>
           stop <= row2 || stop2 <= row || right <= x2 || right2 <= x
         )
      && clear(ends, others)
    };

  let frame = (containers, displays, ~first, (choice, height, width, ends)) => {
    let rows = String.concat(~sep=",", List.map(ends, ~f=string_of_int));
    let (mounted, fresh) = containers;
    List.iter([mounted, fresh], ~f=c =>
      Js.Unsafe.set(c, "ends", Js.string(rows))
    );
    let kept = elements(mounted);
    let twins = elements(fresh);
    let changed = choice mod List.length(kept);
    let reports = ref([]);
    let boxes =
      List.mapi(
        displays,
        ~f=(i, d) => {
          let target = i == changed ? Some((height, width)) : None;
          pair(
            ~first,
            ~target,
            ~reports,
            List.nth_exn(kept, i),
            List.nth_exn(twins, i),
            d,
          );
        },
      );
    update_probes();
    layout(~resized=reports^, ());
    clear(ends, List.map(boxes, ~f=f => f()))
    || QCheck.Test.fail_report("a display overlaps code or another display");
  };

  let history = ((displays, frames)) => {
    let create = () =>
      Js.Unsafe.fun_call(
        grid,
        [|Js.Unsafe.inject(List.length(displays)), counted|],
      );
    let mounted = create();
    let containers = ref([]);
    let run = (i, change) => {
      let fresh = create();
      containers := [mounted, fresh];
      let ok = frame((mounted, fresh), displays, ~first=i == 0, change);
      disconnect(fresh);
      ok;
    };
    with_elements(
      cls =>
        switch (cls) {
        | "code-container" => containers^
        | "offside-wrapper" => List.concat_map(containers^, ~f=elements)
        | _ => []
        },
      () =>
        Exn.protect(
          ~f=() => List.for_alli(frames, ~f=run),
          ~finally=
            () => {
              List.iter(containers^, ~f=disconnect);
              containers := [];
              release_probes();
            },
        ),
    );
  };
};

/* After every change the mounted displays match a fresh layout, clear
   the code and each other, and read exactly the newly sized boxes.
   The breadcrumb width is outside this law. SampleFocusBar.view
   reads it during render to choose the calls to show. */
let display_law =
  QuickAndSlow.law(
    ~quick=12,
    ~count=300,
    "cached and new displays clear the code and one another",
    Display.histories,
    Display.history,
  );

/* The browser lays out the font specimen independently of the last render. */
let drawer_layout = (el, pitch) => {
  let specimen =
    Js.Unsafe.eval_string(
      {|({getBoundingClientRect(){return {left:0,top:0,right:10,bottom:this.pitch}}})|},
    );
  Js.Unsafe.set(specimen, "pitch", pitch);
  let lookup = id =>
    String.equal(Js.to_string(id), "font-specimen")
      ? Js.Unsafe.inject(specimen) : Js.Unsafe.inject(Js.null);
  with_props(
    document(),
    [("getElementById", Js.Unsafe.inject(Js.wrap_callback(lookup)))],
    () =>
    layout(~resized=[Js.Unsafe.inject(el)], ())
  );
};

let drawer = () => {
  let el =
    Js.Unsafe.eval_string(
      {|({isConnected:true,height:50,reads:0,getBoundingClientRect(){++this.reads;return {height:this.height}}})|},
    );
  let writes = ref([]);
  Web.Drawer.watch(
    ~height=25.,
    ~owner=ProofDrawer(Id.mk(), Id.mk()),
    ~report=
      (_, n) => {
        writes := [n, ...writes^];
        Ui_effect.Ignore;
      },
    el,
  );
  let resize = n => {
    Js.Unsafe.set(el, "height", n);
    AfterLayout.prepare(
      Place,
      () => {
        let prior = writes^;
        /* Reserving room for this drawer uses the same rectangle. */
        let box = AfterLayout.bounds(el);
        check(float(0.), "box height", n, Js.Unsafe.get(box, "height"));
        () =>
          check(
            int,
            "read before write",
            1,
            List.length(writes^) - List.length(prior),
          );
      },
      (),
    );
    drawer_layout(el, 25.);
  };
  resize(50.);
  resize(51.);
  /* Two exact rows can measure a little above two at fractional zoom. */
  resize(50.000001);
  resize(93.);
  resize(25.);
  Web.Drawer.unwatch(el);
  drawer_layout(el, 25.);
  check(list(int), "grow, shrink and detach", [1, 4, 2, 3, 2], writes^);
  check(int, "one read per live drawer size", 5, Js.Unsafe.get(el, "reads"));
};

/* Switching samples in one box must measure the new owner even at the same size. */
let change_owner = () => {
  let el =
    Js.Unsafe.eval_string(
      {|({isConnected:true,constantSize:true,getBoundingClientRect(){return {height:75}}})|},
    );
  let instances = [|Id.mk(), Id.mk()|];
  let writes = ref([]);
  let show = opened => {
    let owner = Haz3lcore.CachedSyntax.StepDrawer(instances[opened - 1]);
    Web.Drawer.watch(
      ~owner,
      ~height=25.,
      ~report=
        (key, n) => {
          check(
            bool,
            "correct sample",
            true,
            Haz3lcore.CachedSyntax.equal_owner(key, owner),
          );
          writes := [(opened, n), ...writes^];
          Ui_effect.Ignore;
        },
      el,
    );
    drawer_layout(el, 25.);
  };
  show(1);
  show(1);
  show(2);
  Web.Drawer.unwatch(el);
  check(
    list(pair(int, int)),
    "one height per call",
    [(2, 3), (1, 3)],
    writes^,
  );
};

/* Two font changes, a resize and a detach before paint leave only live measurements. */
let change_height = () => {
  let el =
    Js.Unsafe.eval_string(
      {|({isConnected:true,height:75,getBoundingClientRect(){return {height:this.height}}})|},
    );
  let owner = Haz3lcore.CachedSyntax.ProofDrawer(Id.mk(), Id.mk());
  let writes = ref([]);
  let watch = height =>
    Web.Drawer.watch(
      ~owner,
      ~height,
      ~report=
        (_, n) => {
          writes := [n, ...writes^];
          Ui_effect.Ignore;
        },
      el,
    );
  watch(25.);
  drawer_layout(el, 25.);
  /* The specimen can change while this drawer still has the previous
     render's pitch. Both heights must come from the same layout. */
  Js.Unsafe.set(el, "height", 100);
  drawer_layout(el, 50.);
  Js.Unsafe.set(el, "height", 75);
  watch(20.);
  watch(15.);
  drawer_layout(el, 15.);
  watch(30.);
  Web.Drawer.unwatch(el);
  drawer_layout(el, 15.);
  check(list(int), "one height per frame", [5, 2, 3], writes^);
};

/* When zoom returns to a previous resolution its old query matches
   again. Only the query for the resolution we are leaving is needed. */
let zoom = () => {
  let media =
    Js.Unsafe.eval_string(
      {|(() => {
        const queries = [];
        return {
          match(q) {
            const target = new EventTarget();
            queries.push(target);
            return target;
          },
          change() {
            for (const q of queries.slice()) q.dispatchEvent(new Event("change"));
            return queries.length;
          }
        };
      })()|},
    );
  let fired = ref(0);
  with_props(
    window,
    [
      ("matchMedia", Js.Unsafe.get(media, "match")),
      ("devicePixelRatio", Js.Unsafe.inject(1.)),
    ],
    () => {
      let specimen = Js.Unsafe.obj([||]);
      let change = () => Js.Unsafe.meth_call(media, "change", [||]);
      JsUtil.watch_font(
        Js.Unsafe.coerce(specimen),
        () => {
          incr(fired);
          () => ();
        },
      );
      let report = () => layout(~resized=[specimen], ());
      report();
      check(int, "initial font", 1, fired^);
      Js.Unsafe.set(window, "devicePixelRatio", 1.25);
      report();
      check(int, "one live zoom listener", 2, change());
      layout();
      check(int, "the earlier size report saw the zoom", 2, fired^);
      Js.Unsafe.set(window, "devicePixelRatio", 1.);
      check(int, "return to an earlier zoom", 3, change());
      report();
      check(int, "both signals in one pass", 3, fired^);
      Js.Unsafe.set(window, "devicePixelRatio", 1.25);
      check(int, "a new listener only once", 4, change());
      layout();
      check(int, "zoom alone", 4, fired^);
      report();
      check(int, "a new font at the same zoom", 5, fired^);
    },
  );
};

let tests = (
  "AfterLayout",
  [
    test_case(
      "place, scroll, then read and write the final positions",
      `Quick,
      ordering,
    ),
    test_case("first reports are per element", `Quick, initial_reports),
    test_case("an exception stays with its client", `Quick, failures),
    test_case("drawer height follows resize", `Quick, drawer),
    test_case("a new call needs its own measurement", `Quick, change_owner),
    test_case("font changes and resize measure once", `Quick, change_height),
    test_case("code boxes own their measurements", `Quick, box_size),
    test_case("follow the placed sample before painting its menu", `Quick, () =>
      sample_step()
    ),
    test_case(
      "reserve the final width after removal and return before paint",
      `Quick,
      () =>
      sample_step(~remount=true, ())
    ),
    test_case("overlapping probes", `Quick, overlapping),
    test_case(
      "a display from first observation through removal",
      `Quick,
      probes,
    ),
  ]
  @ display_law
  @ [
    test_case("bounds shared until the next write", `Quick, fresh_bounds),
    test_case("returning to the previous zoom", `Quick, zoom),
  ],
);
