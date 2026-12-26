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
  let first = AfterLayout.watcher(_ => read("first"));
  let second = AfterLayout.watcher(_ => read("second"));
  let el = Js.Unsafe.obj([||]);
  let resized = [Js.Unsafe.inject(el)];
  AfterLayout.watch(first, el);
  AfterLayout.watch(first, el);
  AfterLayout.watch(second, el);
  AfterLayout.schedule(() => read("paint"));
  let request = AfterLayout.once(() => read("last"));
  request();
  request();
  check(list(string), "nothing runs at schedule", [], events^);
  layout(~resized, ());
  check(
    list(string),
    "one pass",
    [
      "read first",
      "read second",
      "read paint",
      "read last",
      "write first",
      "write second",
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
    ["read second", "read last", "write second", "write last"],
    List.rev(events^),
  );
  events := [];
  AfterLayout.unwatch(second, el);
  layout(~resized, ());
  check(list(string), "no deliveries left", [], events^);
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
      const box = {clientWidth: 640, present:true, log:'', props:{}};
      const element = rect => ({getBoundingClientRect() {box.log+='R'; return rect}});
      const editor=element({left:20,top:10,right:500});
      const offside=element({right,bottom});
      const stripe=element({left:30,right:500,bottom:80});
      box.style={
        getPropertyValue: k => box.props[k] || '',
        setProperty(k,v) {box.log+='W'; box.props[k]=v}
      };
      box.getElementsByClassName = () => ({length:box.present?1:0});
      box.querySelector = s => s.includes('code-editor')? editor : (box.present?stripe:null);
      box.querySelectorAll = s => {
        const el = s==='.offside-wrapper'?offside:s==='.below-wrapper'?stripe:null;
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
      Web.ScrollWidth.fit_code_boxes();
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
      check(
        string,
        "stripe fills editor",
        "470.00px",
        prop(b, "stripe-width"),
      );
      check(
        bool,
        "no stripe read after a write",
        false,
        String.is_substring(trace(a), ~substring="WR"),
      );
      Js.Unsafe.set(a, "present", Js._false);
      Js.Unsafe.set(b, "log", Js.string(""));
      Web.ScrollWidth.fit_code_boxes();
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
      Web.ScrollWidth.fit_code_boxes();
      layout();
      check(string, "skip the empty box at zero width", "", trace(a));
      Js.Unsafe.set(b, "present", Js._false);
      Web.ScrollWidth.fit_code_boxes();
      layout();
      check(
        string,
        "last display leaves",
        "0.00px",
        prop(b, "displays-width"),
      );
      box_queries := 0;
      Web.ScrollWidth.fit_code_boxes();
      layout();
      check(int, "idle page skips the boxes", 0, box_queries^);
    },
  );
};

let make_container: Js.Unsafe.any =
  Js.Unsafe.eval_string(
    {|(() => {
      const display = {isConnected:true, reads:0, style:{}, height:20,
        getAttribute: key => ({"data-row":"0","data-ocol":"2"})[key] ?? null,
        getBoundingClientRect() {++this.reads;return {width:this.height?40:0,height:this.height}}};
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

let probes = () => {
  let container = Js.Unsafe.fun_call(make_container, [||]);
  let el = Js.Unsafe.get(container, "display");
  let resized = [el];
  let count = () => Js.Unsafe.get(Js.Unsafe.get(el, "observers"), "size");
  let reads = () => Js.Unsafe.get(el, "reads");
  let left = () =>
    Js.to_string(Js.Unsafe.get(Js.Unsafe.get(el, "style"), "left"));
  with_elements(
    cls =>
      switch (cls) {
      | "code-container" => [container]
      | "offside-wrapper" when Js.to_bool(Js.Unsafe.get(el, "isConnected")) => [
          el,
        ]
      | _ => []
      },
    () => {
      update_probes();
      check(int, "subscribed before layout", 1, count());
      check(int, "no layout yet", 0, reads());
      /* A hidden tab may render and remove a display without laying it out. */
      Js.Unsafe.set(el, "isConnected", Js._false);
      layout();
      check(int, "detached before first pass", 0, count());
      check(int, "never measured dead node", 0, reads());
      Js.Unsafe.set(el, "isConnected", Js._true);
      update_probes();
      layout(~resized, ());
      check(int, "scheduled and observed once", 1, reads());
      check(string, "one row", "70.0px", left());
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
      check(int, "release on removal", 0, count());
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
      Js.Unsafe.set(el, "isConnected", Js._false);
      update_probes();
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
      return {displays, getAttribute:()=> '5,5,5',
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
      live := false;
      List.iter(els, ~f=el => Js.Unsafe.set(el, "isConnected", Js._false));
      update_probes();
    },
  );
};

/* Keep one probe mounted while the code and its height change.
   Compare it on every frame to a second, newly mounted copy. A frame
   that only changes the code must not remeasure the first probe. */
let display_law =
  QuickAndSlow.law(
    ~quick=12,
    ~count=300,
    "the cached probe lands where a new one does",
    QCheck.(
      list_size(
        Gen.int_range(2, 12),
        triple(int_bound(2), int_bound(60), int_bound(60)),
      )
    ),
    frames => {
      let create = () => Js.Unsafe.fun_call(make_container, [||]);
      let display = container => Js.Unsafe.get(container, "display");
      let left = el =>
        Js.to_string(Js.Unsafe.get(Js.Unsafe.get(el, "style"), "left"));
      let remove = el => Js.Unsafe.set(el, "isConnected", Js._false);
      let mounted = create();
      let kept = display(mounted);
      let previous = ref(None);
      let containers = ref([]);
      with_elements(
        cls =>
          switch (cls) {
          | "code-container" => containers^
          | "offside-wrapper" => List.map(containers^, ~f=display)
          | _ => []
          },
        () => {
          let ok =
            List.for_all(
              frames,
              ~f=((rows, a, b)) => {
                let next = create();
                let fresh = display(next);
                containers := [mounted, next];
                List.iter(
                  containers^,
                  ~f=c => {
                    Js.Unsafe.set(
                      c,
                      "ends",
                      Js.string(sprintf("%d,%d", a, b)),
                    );
                    Js.Unsafe.set(display(c), "height", rows * 20);
                  },
                );
                let changed =
                  !Option.equal(Int.equal, previous^, Some(rows));
                let reports =
                  changed && (rows > 0 || Option.is_some(previous^));
                previous := Some(rows);
                let reads: int = Js.Unsafe.get(kept, "reads");
                update_probes();
                let resized = rows == 0 ? [] : [fresh];
                layout(~resized=reports ? [kept, ...resized] : resized, ());
                remove(fresh);
                String.equal(left(kept), left(fresh))
                && Int.equal(
                     Js.Unsafe.get(kept, "reads"),
                     reads + (changed ? 1 : 0),
                   );
              },
            );
          remove(kept);
          containers := [];
          update_probes();
          ok;
        },
      );
    },
  );

let drawer = () => {
  let el =
    Js.Unsafe.eval_string(
      {|({isConnected:true,height:50,getBoundingClientRect(){return {height:this.height}}})|},
    );
  let writes = ref([]);
  PhysMemo.set(
    Web.Drawer.inputs,
    el,
    Web.Drawer.Input.{
      height: 25.,
      report: n => {
        writes := [n, ...writes^];
        Ui_effect.Ignore;
      },
    },
  );
  let resize = n => {
    Js.Unsafe.set(el, "height", n);
    AfterLayout.schedule(() => {
      let prior = writes^;
      () =>
        check(
          int,
          "read before write",
          1,
          List.length(writes^) - List.length(prior),
        );
    });
    layout(~resized=[Js.Unsafe.inject(el)], ());
  };
  AfterLayout.watch(Web.Drawer.watcher, el);
  resize(50);
  resize(93);
  resize(25);
  AfterLayout.unwatch(Web.Drawer.watcher, el);
  layout(~resized=[Js.Unsafe.inject(el)], ());
  check(list(int), "grow, shrink and detach", [1, 4, 2], writes^);
};

let tests = (
  "AfterLayout",
  [
    test_case(
      "watchers and queued reads precede all writes",
      `Quick,
      ordering,
    ),
    test_case("drawer height follows resize", `Quick, drawer),
    test_case("code boxes own their measurements", `Quick, box_size),
    test_case("overlapping probes", `Quick, overlapping),
    test_case(
      "a display from first observation through removal",
      `Quick,
      probes,
    ),
  ]
  @ display_law,
);
