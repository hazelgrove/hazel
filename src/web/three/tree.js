import {
  MeshBasicMaterial, DirectionalLight, DoubleSide, HemisphereLight, Group,
  LineBasicMaterial, LineLoop, Mesh, MeshStandardMaterial, PerspectiveCamera,
  Scene, BufferGeometry, WebGLRenderer
} from "three";
import { OrbitControls } from "three/addons/controls/OrbitControls.js";
import { draw as geometry, list, overlayGeometry } from "./plant.mjs";
import { rayAt, onPick } from "./pick.mjs";
import { diagram, navigation } from "./diagram.mjs";

// A layer owns its geometries. Materials belong to the viewer and survive edits.
function clear(group) {
  for (const child of group.children) child.geometry?.dispose();
  group.clear();
}

export function mount(root, source) {
  const events = new AbortController();
  const {signal} = events;
  const canvas = root.querySelector("canvas");
  const {alpha, antialias, density} = source.display;
  const renderer = new WebGLRenderer({canvas, alpha:!!alpha, antialias:!!antialias});
  renderer.setPixelRatio(Math.max(0.5, Math.min(devicePixelRatio, Number.isFinite(density) ? density : 1, 2)));
  const scene = new Scene();
  const camera = new PerspectiveCamera();
  const controls = new OrbitControls(camera, canvas);
  const lights = new Group(), model = new Group();
  const layers = new Map();
  const materials = new Map();
  scene.add(lights, model);

  let request, pose, frame, previous, visible, animate;
  const ask = (name, input) => request(name, input);
  const show = diagram(root, ask);
  const keys = navigation(root, ask, signal);
  const targetAt = ({x,y}) => {
    const rect = canvas.getBoundingClientRect();
    camera.updateMatrixWorld();
    return rayAt(camera, model.children[0], x-rect.left, y-rect.top, rect.width, rect.height);
  };
  onPick(canvas, signal, targetAt, ask);
  for (const name of ["pointerdown","mousedown","wheel","contextmenu"])
    canvas.addEventListener(name, e => e.stopPropagation(), {signal});

  // Never share geometry between the drawing and a removable overlay.
  function paint({overlay, markers}) {
    if (!layers.has(overlay.c)) throw Error("Unknown overlay");
    const group = layers.get(overlay.c);
    clear(group);
    for (const {form, paint, layer} of list(markers, 128)) {
      if (!materials.has(paint.c) || !Number.isInteger(layer)) throw Error("Invalid mesh style");
      const {geometry, position, scale} = overlayGeometry(form);
      const mesh = new Mesh(geometry, materials.get(paint.c));
      mesh.position.copy(position);
      mesh.scale.setScalar(scale);
      mesh.renderOrder = layer;
      group.add(mesh);
    }
  }
  const bark = new MeshStandardMaterial({vertexColors:true, side:DoubleSide});
  const line = new LineBasicMaterial({transparent:true});
  function configure(callback, source) {
    request = callback;
    const studio = ask("Appearance");
    const {body,ring} = geometry(source, ask);
    ask("Camera", {before:pose ? {h:pose,t:null} : null, after:source.camera});
    pose = source.camera;
    for (const group of layers.values()) clear(group);
    layers.clear();
    scene.clear();
    clear(model);
    lights.clear();
    scene.add(lights, model);
    for (const role of list(studio.layers, 8)) {
      const group = new Group();
      layers.set(role.c, group);
      scene.add(group);
    }
    for (const {c,v} of list(studio.lights, 16)) {
      const light = c === "Directional" ? new DirectionalLight(v.color,v.power)
        : new HemisphereLight(v.sky,v.earth,v.power);
      if (v.position) light.position.copy(v.position);
      lights.add(light);
    }
    for (const paint of materials.values()) paint.dispose();
    materials.clear();
    for (const {role,brush} of list(studio.palette, 32))
      materials.set(role.c, new MeshBasicMaterial({side:DoubleSide,
        color:brush.color, depthTest:brush.depth_test, depthWrite:brush.depth_write}));
    bark.roughness = studio.roughness;
    line.setValues({color:studio.ring, opacity:studio.opacity});
    model.add(new Mesh(body,bark), new LineLoop(new BufferGeometry().setFromPoints(ring), line));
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
    if (animate && !animate(now)) animate = undefined;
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
    select({id}) {
      const field = root.parentElement.querySelector(".tree-focus");
      field.value = id;
      field.dispatchEvent(new Event("input", {bubbles:true}));
    },
    visibility: v => { materials.get(v.role.c).visible = v.visible; },
    paint, requestDraw,
    resetCamera: () => controls.reset(),
    setPerspective({aspect,degrees,near,far}) {
      Object.assign(camera,{aspect,fov:degrees,near,far});
      camera.updateProjectionMatrix();
    },
    setControls(v) {
      Object.assign(controls, {rotateSpeed:v.rotate, zoomSpeed:v.zoom, panSpeed:v.pan,
        minDistance:v.closest, maxDistance:v.farthest});
      keys.configure(v.focus);
    },
    setOrbit: v => Object.assign(controls,{autoRotate:v.enabled, autoRotateSpeed:v.speed}),
    setCamera({eye,target}) {
      camera.position.copy(eye);
      controls.target.copy(target);
      controls.update();
      controls.saveState();
    }
  };
  return {
    configure,
    surfaceEffects(batch) {
      for (const v of batch) effects[v.method](v);
      requestDraw();
    },
    update(after) {
      const plans = ask("Sync", after);
      if (plans) animate = show(plans.h);
      previous = undefined;
      requestDraw();
    },
    dispose() {
      visible = false;
      cancelAnimationFrame(frame);
      resize.disconnect();
      observer.disconnect();
      events.abort();
      controls.dispose();
      clear(model);
      for (const group of layers.values()) clear(group);
      for (const material of [bark, line, ...materials.values()]) material.dispose();
      renderer.dispose();
    }
  };
}
