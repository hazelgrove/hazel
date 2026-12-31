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
  canvas.setAttribute("aria-label", "Tree with exposed roots. Click to select. Drag to orbit, scroll to zoom, right-drag to pan.");
  root.append(canvas);
  const scene = new Scene();
  const camera = new PerspectiveCamera(34, 1, 0.1, 90);

  const controls = new OrbitControls(camera, canvas);

  controls.minDistance = 2;
  controls.maxDistance = 36;
  controls.update();
  controls.saveState();
  // Let OrbitControls handle input before it reaches Hazel's editor.
  for (const event of ["pointerdown", "mousedown", "wheel", "contextmenu"]) {
    canvas.addEventListener(event, e => e.stopPropagation());
  }

  function select(id) {
    if (!id || selected?.id === id) return;
    const field = root.host.parentElement.querySelector(".tree-focus");
    field.value = id;
    field.dispatchEvent(new Event("input", { bubbles: true }));
  }
  let request;
  const ask = (name, input) => request(name, input);
  const showDiagram = diagram(root, select, preview, ask);
  const stopNavigation = navigation(root, select, ask);
  const targetAt = (...coords) => drawing && pick(camera, drawing.meshes, drawing.graph, ask, ...coords);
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
  function mark(object, paint, current = false) {
    let shape;
    if (object.surface) {
      // Reuse the blade's triangles at their original world coordinates.
      const {start, count} = object.surface;
      const source = drawing.foliage;
      const positions = source.getAttribute("position");
      const vertices = [];
      for (let i = start; i < start + count; ++i) {
        vertices.push(new Vector3().fromBufferAttribute(positions, source.index.getX(i)));
      }
      shape = new BufferGeometry().setFromPoints(vertices);
    } else shape = object.points
      ? new TubeGeometry(new CatmullRomCurve3(object.points), 32, current ? 0.066 : 0.038, 8, false)
      : new SphereGeometry(current ? 0.135 : 0.078, 16, 12);
    const mesh = new Mesh(shape, paint);
    if (object.point && !object.surface) mesh.position.copy(object.point);
    mesh.renderOrder = paint === ink ? 14 : (paint === purple ? 12 : 10) + Number(!!object.point);
    (paint === purple ? previews : markers).push(mesh);
    scene.add(mesh);
  }
  function preview(id) {
    const target = drawing?.graph.get(id);
    if (target === hovered) return;
    hovered = target;
    clearMarkers(previews);
    for (let item = target; item; item = item.towardBase) mark(item, purple, item === target);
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
    const focus = drawing.graph.get(id) ?? drawing.graph.get("base");
    const level = n => Number.isInteger(n) ? Math.max(1, Math.min(4, n)) : 2;
    const extent = [level(up), level(down)];
    if (selected === focus && levels === extent.join()) return;
    showDiagram(focus, ...extent);
    levels = extent.join();
    if (focus === selected) return;
    selected = focus;
    clearMarkers();
    mark(focus, ink, true);
    for (let item = focus.towardBase; item; item = item.towardBase) mark(item, trail);
  }
  const material = new MeshStandardMaterial({ vertexColors: true, side: DoubleSide, roughness: 0.9 });

  const sun = new DirectionalLight(0xfff1cb, 2.25);
  sun.position.set(-5, 9, 4);
  const rim = new DirectionalLight(0xffdb99, 1.5);
  rim.position.set(4, 3, -4);
  scene.add(sun, rim, new HemisphereLight(0xfffced, 0xe2d4c1, 1.55));

  const circle = Array.from({ length: 128 }, (_, i) => {
    const a = i * Math.PI / 64;
    return new Vector3(Math.cos(a), 0, Math.sin(a));
  });
  const ring = new LineLoop(new BufferGeometry().setFromPoints(circle),
    new LineBasicMaterial({ color: 0x7c8c78, transparent: true, opacity: 0.52 }));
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
    if (!source || source === drawing?.source) return;
    try {
      const { graph, wood, foliage, leaves, tips, camera: pose, ring: radius } = geometry(source);
      if (!drawing || pose.some((v, i) => v !== drawing.pose[i])) {
        camera.position.set(...pose.slice(0, 3));
        controls.target.set(0, pose[3], 0);
        controls.update();
        controls.saveState();
      }
      clearDrawing();
      drawing = { graph, source, pose, foliage, meshes: [new Mesh(wood, material), new Mesh(foliage, material)] };
      scene.add(...drawing.meshes);
      ring.scale.setScalar(radius);
      label.textContent = leaves + " leaves · " + tips + " root tips";
    } catch {
      label.textContent = "Invalid scene";
      if (drawing) drawing.source = null;
    }
  }
  const hint = document.createElement("span");
  hint.style.cssText = label.style.cssText + ";left:auto;right:calc(50% + 16px)";
  hint.textContent = "Click to pick · Drag to orbit";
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
  const resize = new ResizeObserver(() => {
    const { clientWidth: w, clientHeight: h } = canvas;
    if (!w || !h) return;
    camera.aspect = w / h;
    camera.fov = 2 * Math.atan(Math.max(0.31, 0.23 / camera.aspect)) * 180 / Math.PI;
    camera.updateProjectionMatrix();
    renderer.setSize(w, h, false);
    requestDraw();
  });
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
