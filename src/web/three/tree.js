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
  const camera = new PerspectiveCamera();

  const controls = new OrbitControls(camera, canvas);

  let studio;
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
  const stopNavigation = navigation(root, select, ask, () => selected && {id:selected.id, lookup:drawing.lookup});
  const targetAt = e => {
    const rect = canvas.getBoundingClientRect();
    camera.updateMatrixWorld();
    return drawing && pick(camera, drawing.meshes, drawing.graph, ask, studio.tolerance,
      e.clientX - rect.left, e.clientY - rect.top, rect.width, rect.height);
  };
  onPick(canvas, targetAt, select, ask, e => {
    pointer = e;
    if (!pointer) preview();
    else requestDraw();
  });
  const materials = new Map();
  const markers = [], previews = [];
  let selected, snapshot, drawing, hovered, pointer;
  function clearMarkers(list = markers) {
    for (const marker of list) {
      scene.remove(marker);
      marker.geometry.dispose();
    }
    list.length = 0;
  }
  function markPath(target, preview) {
    for (let p = ask("HighlightPath", {lookup:drawing.lookup, id:target.id, preview}); p; p = p.t) {
      const {id, shape, layer, paint} = p.h;
      mark(drawing.graph.get(id), materials.get(paint.c), shape, layer, preview ? previews : markers);
    }
  }
  function mark(object, paint, spec, layer, group) {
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
      ? new TubeGeometry(new CatmullRomCurve3(object.points), spec.v.segments, spec.v.radius, spec.v.sides, false)
      : new SphereGeometry(spec.v.radius, spec.v.slices, spec.v.stacks);
    const mesh = new Mesh(shape, paint);
    if (object.point && !object.surface) mesh.position.copy(object.point);
    mesh.renderOrder = layer;
    group.push(mesh);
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
      const {role,color} = p.h;
      if (!materials.has(role.c)) materials.set(role.c,
        new MeshBasicMaterial({depthTest:false, depthWrite:false, side:DoubleSide}));
      materials.get(role.c).color.set(color);
    }
  }
  const ring = new LineLoop(new BufferGeometry(),
    new LineBasicMaterial({ transparent: true }));
  scene.add(ring);

  const label = document.createElement("span");
  label.style.cssText = "position:absolute;bottom:12px;left:16px;font:12px system-ui;color:var(--tree-muted);pointer-events:none";
  function clearDrawing() {
    pointer = null;
    preview();
    for (const mesh of drawing?.meshes ?? []) {
      scene.remove(mesh);
      mesh.geometry.dispose();
    }
  }
  function redraw(source) {
    try {
      const {graph, lookup, origin, connections, caps, camera:pose, ring:boundary} = geometry(source, request);
      if (!drawing || pose.some((v, i) => v !== drawing.pose[i])) {
        camera.position.set(...pose.slice(0, 3));
        controls.target.set(0, pose[3], 0);
        controls.update();
        controls.saveState();
      }
      clearDrawing();
      drawing = { graph, lookup, origin, pose, caps, meshes: [new Mesh(connections, material), new Mesh(caps, material)] };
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

  let frame, previous;
  let visible = false;
  function requestDraw() {
    if (visible && !frame) frame = requestAnimationFrame(draw);
  }
  function draw(now) {
    const tick = ask("Tick", {elapsed_ms:now - (previous ?? now), spinning:controls.autoRotate});
    previous = now;
    controls.update(tick.seconds);
    if (pointer && drawing) preview(targetAt(pointer));
    renderer.render(scene, camera);
    frame = undefined;
    if (tick.again) requestDraw();
  }
  controls.addEventListener("change", requestDraw);
  function resizeCanvas() {
    const { clientWidth: w, clientHeight: h } = canvas;
    if (!studio || !w || !h) return;
    const lens = ask("Resize", {width:w, height:h});
    camera.aspect = lens.aspect;
    camera.fov = lens.degrees;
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
      studio = request("Appearance");
      illuminate(studio);
      camera.near = studio.near;
      camera.far = studio.far;
      material.roughness = studio.roughness;
      ring.material.color.set(studio.ring);
      ring.material.opacity = studio.opacity;
      controls.minDistance = studio.closest;
      controls.maxDistance = studio.farthest;
      resizeCanvas();
      snapshot = undefined;
      redraw(request("Build"));
    },
    update(after) {
      if (!drawing) return;
      const before = snapshot ? {h:snapshot,t:null} : null;
      const focus = drawing.graph.get(after.focus) ?? drawing.origin;
      for (let p = ask("Sync", {before, after}); p; p = p.t) {
        const {c,v} = p.h;
        switch (c) {
          case "RedrawMap":
            showDiagram({lookup:drawing.lookup, id:focus.id, up:after.up, down:after.down});
            break;
          case "RedrawSelection":
            selected = focus;
            clearMarkers();
            markPath(focus, false);
            break;
          case "Restore": controls.reset(); break;
          case "ShowPath": materials.get("Trail").visible = v; break;
          case "Spin": controls.autoRotate = v.enabled; controls.autoRotateSpeed = v.speed; break;
        }
      }
      snapshot = after;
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
      for (const paint of materials.values()) paint.dispose();
      material.dispose();
      ring.geometry.dispose();
      ring.material.dispose();
      renderer.dispose();
    }
  };
}
