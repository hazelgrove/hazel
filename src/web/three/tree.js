import {
  MeshBasicMaterial, DirectionalLight, DoubleSide, HemisphereLight,
  LineBasicMaterial, LineLoop, Mesh, MeshStandardMaterial, PerspectiveCamera,
  Scene, BufferGeometry, WebGLRenderer
} from "three";
import { OrbitControls } from "three/addons/controls/OrbitControls.js";
import { draw as geometry, list, overlayGeometry } from "./plant.mjs";

import { rayAt, onPick } from "./pick.mjs";
import { diagram, navigation } from "./diagram.mjs";

export function mount(root) {
  const events = new AbortController();
  const { signal } = events;
  const canvas = root.querySelector("canvas");
  const renderer = new WebGLRenderer({canvas, alpha:true, antialias:true});
  renderer.setPixelRatio(Math.min(window.devicePixelRatio, 2));
  canvas.setAttribute("aria-label", canvas.title);
  const scene = new Scene();
  const camera = new PerspectiveCamera();

  const controls = new OrbitControls(camera, canvas);

  let configured = false;
  controls.update();
  controls.saveState();
  // Let OrbitControls handle input before it reaches Hazel's editor.
  for (const event of ["pointerdown", "mousedown", "wheel", "contextmenu"]) {
    canvas.addEventListener(event, e => e.stopPropagation(), {signal});
  }

  function select(id) {
    const field = root.parentElement.querySelector(".tree-focus");
    field.value = id;
    field.dispatchEvent(new Event("input", { bubbles: true }));
  }
  let request;
  const ask = (name, input) => request(name, input);
  const input = (name, event) => drawing && ask(name, event);
  const showDiagram = diagram(root, ask, signal);
  const keys = navigation(root, input, signal);
  const targetAt = ({x,y}) => {
    if (!drawing) return;
    const rect = canvas.getBoundingClientRect();
    camera.updateMatrixWorld();
    return rayAt(camera, drawing, x - rect.left, y - rect.top, rect.width, rect.height);
  };
  onPick(canvas, signal, targetAt, input);
  const materials = new Map();
  const overlays = new Map();
  const prior = value => value ? {h:value, t:null} : null;
  let drawing;
  function removeMeshes(list) {
    for (const marker of list) {
      scene.remove(marker);
      marker.geometry.dispose();
    }
    list.length = 0;
  }
  function paintOverlay({overlay, markers}) {
    const group = overlays.get(overlay.c) ?? [];
    removeMeshes(group);
    overlays.set(overlay.c, group);
    for (const {form, paint, layer} of list(markers, 128)) {
      if (!materials.has(paint.c) || !Number.isInteger(layer)) throw new Error("Invalid mesh style");
      const {geometry, position, scale} = overlayGeometry(form);
      const mesh = new Mesh(geometry, materials.get(paint.c));
      mesh.position.copy(position);
      mesh.scale.setScalar(scale);
      mesh.renderOrder = layer;
      group.push(mesh);
      scene.add(mesh);
    }
  }
  const material = new MeshStandardMaterial({ vertexColors: true, side: DoubleSide });

  const lights = [];
  function illuminate(studio) {
    for (const light of lights) scene.remove(light);
    lights.length = 0;
    for (let p = studio.lights; p; p = p.t) {
      const {c,v} = p.h;
      const light = c === "Directional" ? new DirectionalLight(v.color,v.power)
        : new HemisphereLight(v.sky,v.earth,v.power);
      if (v.position) light.position.copy(v.position);
      scene.add(light);
      lights.push(light);
    }
    for (let p = studio.palette; p; p = p.t) {
      const {role, brush} = p.h;
      const paint = materials.get(role.c) ?? new MeshBasicMaterial({side:DoubleSide});
      paint.setValues({color:brush.color, depthTest:brush.depth_test, depthWrite:brush.depth_write});
      materials.set(role.c, paint);
    }
  }
  const ring = new LineLoop(new BufferGeometry(),
    new LineBasicMaterial({ transparent: true }));
  scene.add(ring);

  function clearDrawing() {
    for (const group of overlays.values()) removeMeshes(group);
    if (drawing) removeMeshes(drawing.meshes);
  }
  function redraw(source) {
    const {body, ring:boundary} = geometry(source, request);
    const pose = source.camera;
    ask("Camera", {before:prior(drawing?.pose), after:pose});
    clearDrawing();
    drawing = {pose, meshes:[new Mesh(body, material)]};
    scene.add(...drawing.meshes);
    ring.geometry.dispose();
    ring.geometry = new BufferGeometry().setFromPoints(boundary);
  }

  let frame, previous;
  let visible = false;
  function requestDraw() {
    if (request && visible && !frame) frame = requestAnimationFrame(draw);
  }
  function draw(now) {
    const tick = ask("Tick", {elapsed_ms:now - (previous ?? now), spinning:controls.autoRotate});
    previous = now;
    controls.update(tick.seconds);
    const sample = tick.pointer?.h;
    if (sample && drawing) ask("Input", {c:"Pick", v:targetAt(sample)});
    renderer.render(scene, camera);
    frame = undefined;
    if (tick.again) requestDraw();
  }
  controls.addEventListener("change", requestDraw);
  function resizeCanvas() {
    const { clientWidth: w, clientHeight: h } = canvas;
    if (!configured || !w || !h) return;
    ask("Resize", {width:w, height:h});
    renderer.setSize(w, h, false);
    requestDraw();
  }
  const resize = new ResizeObserver(resizeCanvas);
  resize.observe(root);
  const observer = new IntersectionObserver(([entry]) => {
    visible = entry.isIntersecting;
    previous = undefined;
    requestDraw();
  });
  observer.observe(root);
  return {
    surfaceEffects(batch) {
      for (const v of batch) {
        switch (v.method) {
          case "select": select(v.id); break;
          case "requestDraw": break;
          case "visibility": materials.get(v.role.c).visible = v.visible; break;
          case "paint": paintOverlay(v); break;
          case "setPerspective":
            camera.aspect = v.aspect;
            camera.fov = v.degrees;
            camera.near = v.near;
            camera.far = v.far;
            camera.updateProjectionMatrix();
            break;
          case "setControls":
            controls.rotateSpeed = v.rotate;
            controls.zoomSpeed = v.zoom;
            controls.panSpeed = v.pan;
            controls.minDistance = v.closest;
            controls.maxDistance = v.farthest;
            keys.configure(v.focus);
            break;
          case "resetCamera": controls.reset(); break;
          case "setOrbit":
            controls.autoRotate = v.enabled;
            controls.autoRotateSpeed = v.speed;
            break;
          case "setCamera":
            camera.position.copy(v.eye);
            controls.target.copy(v.target);
            controls.update();
            controls.saveState();
            break;
        }
      }
      requestDraw();
    },
    configure(callback, source) {
      request = callback;
      const studio = request("Appearance");
      illuminate(studio);
      material.roughness = studio.roughness;
      ring.material.color.set(studio.ring);
      ring.material.opacity = studio.opacity;
      configured = true;
      resizeCanvas();
      redraw(source);
    },
    update(after) {
      if (!drawing) return;
      const plans = ask("Sync", after);
      if (plans) showDiagram(plans.h);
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
      clearDrawing();
      for (const paint of materials.values()) paint.dispose();
      material.dispose();
      ring.geometry.dispose();
      ring.material.dispose();
      renderer.dispose();
    }
  };
}
