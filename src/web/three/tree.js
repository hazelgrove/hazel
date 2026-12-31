import {
  CatmullRomCurve3, TubeGeometry, SphereGeometry, MeshBasicMaterial, DirectionalLight, DoubleSide, HemisphereLight,
  LineBasicMaterial, LineLoop, Mesh, MeshStandardMaterial, PerspectiveCamera,
  Scene, Vector3, BufferGeometry, WebGLRenderer
} from "three";
import { OrbitControls } from "three/addons/controls/OrbitControls.js";
import { draw as geometry } from "./plant.mjs";

import { pick, onPick } from "./pick.mjs";
import { diagram, navigation } from "./diagram.mjs";

export function mount(root) {
  const renderer = new WebGLRenderer({ alpha: true, antialias: true });
  renderer.setPixelRatio(Math.min(window.devicePixelRatio, 2));
  const canvas = renderer.domElement;
  canvas.style.cssText = "width:50%;height:100%;display:block;cursor:grab";
  root.append(canvas);
  const scene = new Scene();
  const camera = new PerspectiveCamera(34, 1, 0.1, 90);

  const controls = new OrbitControls(camera, canvas);

  let studio;
  controls.update();
  controls.saveState();
  // Let OrbitControls handle input before it reaches Hazel's editor.
  for (const event of ["pointerdown", "mousedown", "wheel", "contextmenu"]) {
    canvas.addEventListener(event, e => e.stopPropagation());
  }

  function select(id) {
    if (!id || root.host.dataset.focus === id) return;
    const field = root.host.parentElement.querySelector(".tree-focus");
    field.value = id;
    field.dispatchEvent(new Event("input", { bubbles: true }));
  }
  let request;
  const ask = (name, input) => request(name, input);
  const showDiagram = diagram(root, select, preview, ask);
  const stopNavigation = navigation(root, select, ask);
  const targetAt = (...coords) => drawing && pick(camera, drawing.meshes, drawing.graph, ask, studio.tolerance, ...coords);
  onPick(canvas, targetAt, select);
  const ink = new MeshBasicMaterial({ depthTest: false, depthWrite: false, side: DoubleSide });
  const trail = new MeshBasicMaterial({ depthTest: false, depthWrite: false, side: DoubleSide });
  const purple = new MeshBasicMaterial({ depthTest: false, depthWrite: false, side: DoubleSide });
  const markers = [], previews = [];
  let selected, levels, drawing, hovered, pointer;
  function clearMarkers(list = markers) {
    for (const marker of list) {
      scene.remove(marker);
      marker.geometry.dispose();
    }
    list.length = 0;
  }
  function markPath(target, preview) {
    const path = item => {
      if (!item) return null;
      const geometry = {c:item.surface ? "LeafMesh" : item.points ? "BranchLine" : "NodePoint"};
      return {h:{id:item.id, geometry}, t:path(item.towardBase)};
    };
    const materials = {Cursor:ink, Hover:purple, Trail:trail};
    for (let p = ask("HighlightPath", {preview, path:path(target)}); p; p = p.t) {
      const {id, shape, layer, paint} = p.h;
      mark(drawing.graph.get(id), materials[paint.c], shape, layer);
    }
  }
  function mark(object, paint, spec, layer) {
    let shape;
    if (spec.c === "Surface") {
      // Reuse the blade's triangles at their original world coordinates.
      const {start, count} = object.surface;
      const source = drawing.caps;
      const positions = source.getAttribute("position");
      const vertices = [];
      for (let i = start; i < start + count; ++i) {
        vertices.push(new Vector3().fromBufferAttribute(positions, source.index.getX(i)));
      }
      shape = new BufferGeometry().setFromPoints(vertices);
    } else shape = spec.c === "Tube"
      ? new TubeGeometry(new CatmullRomCurve3(object.points), 32, spec.v, 8, false)
      : new SphereGeometry(spec.v, 16, 12);
    const mesh = new Mesh(shape, paint);
    if (object.point && !object.surface) mesh.position.copy(object.point);
    mesh.renderOrder = layer;
    (paint === purple ? previews : markers).push(mesh);
    scene.add(mesh);
  }
  function preview(id) {
    const target = drawing?.graph.get(id);
    if (target === hovered) return;
    hovered = target;
    clearMarkers(previews);
    if (target) markPath(target, true);
    requestDraw();
  }
  function leave() {
    pointer = null;
    preview();
  }
  for (const event of ["pointerleave", "pointerdown", "pointercancel"]) canvas.addEventListener(event, leave);
  canvas.addEventListener("pointermove", e => {
    if (e.buttons || e.pointerType === "touch") return;
    pointer = e;
    requestDraw();
  });
  function focusOn(id, up, down) {
    if (!drawing) return;
    const focus = drawing.graph.get(id) ?? drawing.origin;
    const extent = [up, down];
    if (selected === focus && levels === extent.join()) return;
    showDiagram(focus, ...extent);
    levels = extent.join();
    if (focus === selected) return;
    selected = focus;
    clearMarkers();
    markPath(focus, false);
  }
  const material = new MeshStandardMaterial({ vertexColors: true, side: DoubleSide });

  const sun = new DirectionalLight(), rim = new DirectionalLight(), ambient = new HemisphereLight();
  scene.add(sun, rim, ambient);
  function illuminate(light, spec) {
    light.color.set(spec.color);
    light.intensity = spec.power;
    light.position.copy(spec.position);
  }
  const ring = new LineLoop(new BufferGeometry(),
    new LineBasicMaterial({ transparent: true }));
  scene.add(ring);

  const label = document.createElement("span");
  label.style.cssText = "position:absolute;bottom:12px;left:16px;font:12px system-ui;color:var(--tree-muted);pointer-events:none";
  function clearDrawing() {
    leave();
    for (const mesh of drawing?.meshes ?? []) {
      scene.remove(mesh);
      mesh.geometry.dispose();
    }
  }
  function redraw(source) {
    try {
      const {graph, origin, connections, caps, camera:pose, ring:boundary} = geometry(source, request);
      if (!drawing || pose.some((v, i) => v !== drawing.pose[i])) {
        camera.position.set(...pose.slice(0, 3));
        controls.target.set(0, pose[3], 0);
        controls.update();
        controls.saveState();
      }
      clearDrawing();
      drawing = { graph, origin, pose, caps, meshes: [new Mesh(connections, material), new Mesh(caps, material)] };
      scene.add(...drawing.meshes);
      ring.geometry.dispose();
      ring.geometry = new BufferGeometry().setFromPoints(boundary);
      canvas.setAttribute("aria-label", source.description);
      label.textContent = source.label;
      hint.textContent = source.guide;
    } catch (error) {
      console.error(error);
      label.textContent = "Invalid scene";
    }
  }
  const hint = document.createElement("span");
  hint.style.cssText = label.style.cssText + ";left:auto;right:calc(50% + 16px)";
  root.append(hint);
  root.append(label);

  let frame, previous, home;
  let visible = false;
  function requestDraw() {
    if (visible && !frame) frame = requestAnimationFrame(draw);
  }
  function draw(now) {
    const dt = Math.min(0.5, (now - (previous ?? now)) / 1000);
    previous = now;
    controls.update(dt);
    if (pointer && drawing) {
      const rect = canvas.getBoundingClientRect();
      camera.updateMatrixWorld();
      preview(targetAt(
        pointer.clientX - rect.left, pointer.clientY - rect.top, rect.width, rect.height));
    }
    renderer.render(scene, camera);
    frame = undefined;
    if (controls.autoRotate) requestDraw();
  }
  controls.addEventListener("change", requestDraw);
  function resizeCanvas() {
    const { clientWidth: w, clientHeight: h } = canvas;
    if (!studio || !w || !h) return;
    camera.aspect = w / h;
    camera.fov = 2 * Math.atan(Math.max(studio.vertical, studio.horizontal / camera.aspect)) * 180 / Math.PI;
    camera.updateProjectionMatrix();
    renderer.setSize(w, h, false);
    requestDraw();
  }
  const resize = new ResizeObserver(resizeCanvas);
  resize.observe(root.host);
  const observer = new IntersectionObserver(([entry]) => {
    visible = entry.isIntersecting;
    previous = undefined;
    requestDraw();
  });
  observer.observe(root.host);
  return {
    configure(callback) {
      request = callback;
      const palette = request("Appearance");
      studio = palette.studio;
      illuminate(sun, studio.sun);
      illuminate(rim, studio.rim);
      ambient.color.set(studio.sky);
      ambient.groundColor.set(studio.earth);
      ambient.intensity = studio.ambient;
      material.roughness = studio.roughness;
      ring.material.color.set(studio.ring);
      ring.material.opacity = studio.opacity;
      controls.minDistance = studio.closest;
      controls.maxDistance = studio.farthest;
      resizeCanvas();
      ink.color.set(palette.cursor);
      trail.color.set(palette.path);
      purple.color.set(palette.hover);
      levels = undefined;
      redraw(request("Build"));
    },
    update(rpm, reset, focus, up, down, trace) {
      focusOn(focus, up, down);
      trail.visible = trace;
      if (home !== undefined && reset !== home) controls.reset();
      home = reset;
      controls.autoRotate = rpm > 0;
      controls.autoRotateSpeed = rpm;
      previous = undefined;
      requestDraw();
    },
    dispose() {
      visible = false;
      cancelAnimationFrame(frame);
      resize.disconnect();
      observer.disconnect();
      stopNavigation();
      controls.dispose();
      clearDrawing();
      clearMarkers();
      purple.dispose();
      trail.dispose();
      ink.dispose();
      material.dispose();
      ring.geometry.dispose();
      ring.material.dispose();
      renderer.dispose();
    }
  };
}
