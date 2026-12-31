import {
  CatmullRomCurve3, TubeGeometry, SphereGeometry, MeshBasicMaterial, DirectionalLight, DoubleSide, HemisphereLight,
  LineBasicMaterial, LineLoop, Mesh, MeshStandardMaterial, PerspectiveCamera,
  Scene, BufferAttribute, BufferGeometry, WebGLRenderer
} from "three";
import { OrbitControls } from "three/addons/controls/OrbitControls.js";
import { draw as geometry, validMarker } from "./plant.mjs";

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
    if (!id || selected === id) return;
    const field = root.parentElement.querySelector(".tree-focus");
    field.value = id;
    field.dispatchEvent(new Event("input", { bubbles: true }));
  }
  let request;
  const ask = (name, input) => request(name, input);
  const showDiagram = diagram(root, select, preview, ask, signal);
  const keys = navigation(root, select, ask, () => selected && {id:selected, lookup:drawing.lookup});
  const targetAt = e => {
    const rect = canvas.getBoundingClientRect();
    camera.updateMatrixWorld();
    return rayAt(camera, drawing,
      e.clientX - rect.left, e.clientY - rect.top, rect.width, rect.height);
  };
  onPick(canvas, signal, targetAt, select, ask, () => !!drawing, e => {
    pointer = e;
    if (!pointer) preview();
    else requestDraw();
  });
  const materials = new Map();
  const overlays = new Map();
  const prior = value => value ? {h:value, t:null} : null;
  let selected, snapshot, drawing, hovered, pointer;
  function clearMarkers(list) {
    for (const marker of list) {
      scene.remove(marker);
      marker.geometry.dispose();
    }
    list.length = 0;
  }
  function paintOverlay({overlay, markers}) {
    const group = overlays.get(overlay.c) ?? [];
    clearMarkers(group);
    overlays.set(overlay.c, group);
    for (let p = markers; p; p = p.t) {
      const {id, shape, layer, paint} = p.h;
      mark(drawing.graph.get(id), materials.get(paint.c), shape, layer, group);
    }
  }
  function mark(object, paint, spec, layer, group) {
    if (!validMarker(spec)) return;
    let shape;
    if (spec.c === "Surface") {
      // Copy just this range. Disposing a marker must never free a shared GPU buffer.
      const {start, count} = object.surface;
      const indices = drawing.caps.index.array.subarray(start, start + count);
      const positions = drawing.caps.getAttribute("position");
      const vertices = new BufferAttribute(new Float32Array(3 * count), 3);
      indices.forEach((i, j) => vertices.copyAt(j, positions, i));
      shape = new BufferGeometry().setAttribute("position", vertices);
    } else shape = spec.c === "Tube"
      ? new TubeGeometry(new CatmullRomCurve3(object.points), spec.v.segments, spec.v.radius, spec.v.sides, false)
      : new SphereGeometry(spec.v.radius, spec.v.slices, spec.v.stacks);
    const mesh = new Mesh(shape, paint);
    if (spec.c === "Ball") mesh.position.copy(object.point);
    mesh.renderOrder = layer;
    group.push(mesh);
    scene.add(mesh);
  }
  function preview(id) {
    if (!drawing || id === hovered) return;
    hovered = id;
    apply(ask("Hovered", {lookup:drawing.lookup, id:id ?? ""}));
    requestDraw();
  }
  function apply(commands) {
    for (let p = commands; p; p = p.t) {
      const {c,v} = p.h;
      switch (c) {
        case "RedrawMap": showDiagram(v); break;
        case "SelectId": selected = v; break;
        case "Paint": paintOverlay(v); break;
        case "Visibility": materials.get(v.role.c).visible = v.visible; break;
      }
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
    pointer = null;
    preview();
    for (const mesh of drawing?.meshes ?? []) {
      scene.remove(mesh);
      mesh.geometry.dispose();
    }
  }
  function redraw(source) {
    const {graph, lookup, origin, connections, caps, ring:boundary} = geometry(source, request);
    const pose = source.camera;
    ask("Camera", {before:prior(drawing?.pose), after:pose});
    clearDrawing();
    const nodes = [...graph.values()].filter(item => item.point);
    drawing = { graph, nodes, lookup, origin, pose, caps, meshes: [new Mesh(connections, material), new Mesh(caps, material)] };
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
    if (pointer && drawing) preview(ask("Pick", targetAt(pointer)));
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
    cameraEffects(batch) {
      for (const v of batch) {
        switch (v.method) {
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
      snapshot = undefined;
      redraw(source);
    },
    update(after) {
      if (!drawing) return;
      apply(ask("Sync", {before:prior(snapshot), after, lookup:drawing.lookup,
        present:drawing.graph.has(after.focus), origin:drawing.origin.id}));
      snapshot = after;
      previous = undefined;
      requestDraw();
    },
    dispose() {
      visible = false;
      cancelAnimationFrame(frame);
      resize.disconnect();
      observer.disconnect();
      events.abort();
      keys.dispose();
      controls.dispose();
      clearDrawing();
      for (const group of overlays.values()) clearMarkers(group);
      for (const paint of materials.values()) paint.dispose();
      material.dispose();
      ring.geometry.dispose();
      ring.material.dispose();
      renderer.dispose();
    }
  };
}
