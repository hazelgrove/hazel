import {
  MeshBasicMaterial, DirectionalLight, DoubleSide, HemisphereLight, Group,
  LineBasicMaterial, LineLoop, Mesh, MeshStandardMaterial, PerspectiveCamera,
  Scene, BufferGeometry, WebGLRenderer
} from "three";
import { OrbitControls } from "three/addons/controls/OrbitControls.js";
import { draw as geometry, list, overlayGeometry } from "./plant.mjs";
import { rayAt, subscribe } from "./pick.mjs";

// The scene owns each material once. Repainting a group releases only its geometry.
function clear(group) {
  for (const child of group.children) {
    if (child.isGroup) clear(child);
    if (group.isScene) child.material?.dispose();
    child.geometry?.dispose();
  }
  group.clear();
}

export function mount(root, emit, bindSvg) {
  let events;
  const canvas = root.querySelector("canvas");
  let renderer;
  const scene = new Scene();
  const camera = new PerspectiveCamera();
  const controls = new OrbitControls(camera, canvas);
  const layer = role => scene.children.find(g => g.isGroup && g.name === role.c);
  let model, request, pose, frame, previous, visible, animate;
  const ask = (name, input) => request(name, input);
  const panel = root.querySelector("section");
  const render = bindSvg(panel.querySelector("svg"));
  const motion = matchMedia("(prefers-reduced-motion: reduce)");
  const targetAt = ({x,y}) => {
    const rect = canvas.getBoundingClientRect();
    camera.updateMatrixWorld();
    return rayAt(camera, model, x-rect.left, y-rect.top, rect.width, rect.height);
  };

  // Never share geometry between the drawing and a removable overlay.
  function paint({overlay, markers}) {
    const group = layer(overlay);
    if (!group) throw Error("Unknown layer");
    clear(group);
    for (const {form, order} of list(markers, 128)) {
      if (!Number.isInteger(order)) throw Error("Invalid render order");
      const {geometry, position, scale} = overlayGeometry(form);
      const mesh = new Mesh(geometry, group.material);
      mesh.position.copy(position);
      mesh.scale.setScalar(scale);
      mesh.renderOrder = order;
      group.add(mesh);
    }
  }
  const owner = root.parentElement;
  const lifetime = new AbortController();
  owner.addEventListener("click", event => {
    if (!request || !event.isTrusted || !event.target.closest(".tree-fs") || !navigator.userActivation.isActive) return;
    const active = document.fullscreenElement;
    if (active && active !== owner) return;
    const expand = ask("Fullscreen", active === owner);
    if (expand === !active)
      (expand ? owner.requestFullscreen() : document.exitFullscreen()).catch(console.warn);
  }, {capture:true, signal:lifetime.signal});
  function configure(respond) {
    request = (c, v) => respond({c, v}).v;
    const source = ask("Build");
    if (source.protocol !== 9) throw Error("Incompatible Tree slide");
    const {alpha, antialias, density} = source.display;
    renderer ??= new WebGLRenderer({canvas, alpha:!!alpha, antialias:!!antialias});
    renderer.setPixelRatio(Math.max(0.5, Math.min(devicePixelRatio, Number.isFinite(density) ? density : 1, 2)));
    const {studio:{surface, outline, layers, lights}, subscriptions} = ask("Appearance");
    events?.abort();
    events = new AbortController();
    subscribe(root, subscriptions, targetAt, ask, events.signal);
    for (const name of ["pointerdown","mousedown","wheel","contextmenu"])
      canvas.addEventListener(name, e => e.stopPropagation(), {signal:events.signal});
    const {body,ring} = geometry(source, ask);
    ask("Camera", {before:pose ? {h:pose,t:null} : null, after:source.camera});
    pose = source.camera;
    clear(scene);
    model = new Mesh(body, new MeshStandardMaterial({side:DoubleSide,
      vertexColors:surface.vertex_colors, roughness:surface.roughness}));
    scene.add(model, new LineLoop(new BufferGeometry().setFromPoints(ring),
      new LineBasicMaterial({color:outline.color, transparent:outline.transparent, opacity:outline.opacity})));
    for (const {role,brush} of list(layers, 8)) {
      if (layer(role)) throw Error("Duplicate layer");
      const group = new Group();
      group.name = role.c;
      group.material = new MeshBasicMaterial({side:DoubleSide, color:brush.color,
        depthTest:brush.depth_test, depthWrite:brush.depth_write});
      scene.add(group);
    }
    for (const {c,v} of list(lights, 16)) {
      const light = c === "Directional" ? new DirectionalLight(v.color,v.power)
        : new HemisphereLight(v.sky,v.earth,v.power);
      if (v.position) light.position.copy(v.position);
      scene.add(light);
    }
    animate = undefined;
    resizeCanvas();
  }

  // Both panes share one visible animation clock.
  function requestDraw() {
    if (request && visible && !frame) frame = requestAnimationFrame(draw);
  }
  function draw(now) {
    const tick = ask("Tick", {elapsed_ms:now-(previous ?? now), spinning:controls.autoRotate});
    previous = now;
    controls.update(tick.seconds);
    if (tick.pointer) ask("Input", {c:"Pick", v:targetAt(tick.pointer.h)});
    if (animate) animate = ask("Animate", {now, reduced:motion.matches}).again;
    renderer.render(scene,camera);
    frame = undefined;
    if (tick.again || animate) requestDraw();
  }
  controls.addEventListener("change", requestDraw);
  function resizeCanvas() {
    const {clientWidth:width, clientHeight:height} = canvas;
    if (!request || !width || !height) return;
    ask("Resize", {width,height});
    renderer.setSize(width,height,false);
    requestDraw();
  }
  const resize = new ResizeObserver(resizeCanvas);
  const observer = new IntersectionObserver(([entry]) => {
    visible = entry.isIntersecting;
    previous = undefined;
    requestDraw();
  });
  resize.observe(root);
  observer.observe(root);

  const effects = {
    select({id}) { emit(id); },
    visibility: v => { layer(v.role).visible = v.visible; },
    paint, requestDraw
  };
  const positive = x => Number.isFinite(x) && x > 0;
  const speed = x => Number.isFinite(x) && Math.abs(x) <= 100;
  const coordinate = x => Number.isFinite(x) && Math.abs(x) <= 10000;
  const boolean = x => typeof x === "boolean";
  const vector = target => ({target, methods:{set:[coordinate,coordinate,coordinate]}});
  // Only explicitly granted settings and methods are reachable from the slide.
  const bindings = {
    Diagram:{target:{render}, methods:{render:[frame => frame?.c === "Node"]}},
    Eye:vector(camera.position), Target:vector(controls.target),
    Camera:{target:camera, methods:{updateProjectionMatrix:[]},
      fields:{aspect:positive, fov:x=>positive(x) && x<180, near:positive, far:positive},
      valid:patch=>(patch.far ?? camera.far) > (patch.near ?? camera.near)},
    Orbit:{target:controls, methods:{update:[], saveState:[], reset:[]},
      fields:{rotateSpeed:speed, zoomSpeed:speed, panSpeed:speed, minDistance:positive,
        maxDistance:positive, autoRotate:boolean, autoRotateSpeed:speed},
      valid:patch=>(patch.maxDistance ?? controls.maxDistance) >= (patch.minDistance ?? controls.minDistance)}
  };
  return {
    bindings: () => bindings, configure,
    deliver(batch) {
      for (const v of batch) {
        if (typeof v === "function") v();
        else effects[v.method](v);
      }
      requestDraw();
    },
    update(after) {
      const plans = ask("Sync", after);
      if (plans) {
        panel.querySelector("b").textContent = plans.h.heading;
        panel.querySelector("header span").textContent = plans.h.spec.caption;
        const reduced = motion.matches;
        ask("Align", {after:plans.h, reduced});
        animate = ask("Animate", {now:performance.now(), reduced}).again;
      }
      previous = undefined;
      requestDraw();
    },
    destroy() {
      lifetime.abort();
      visible = false;
      cancelAnimationFrame(frame);
      resize.disconnect();
      observer.disconnect();
      events?.abort();
      controls.dispose();
      clear(scene);
      renderer?.dispose();
    }
  };
}
