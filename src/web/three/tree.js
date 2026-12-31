import {
  DirectionalLight, DoubleSide, HemisphereLight,
  LineBasicMaterial, LineLoop, Mesh, MeshStandardMaterial, PerspectiveCamera,
  Scene, Vector3, BufferGeometry, WebGLRenderer
} from "three";
import { OrbitControls } from "three/addons/controls/OrbitControls.js";
import { draw as geometry } from "./plant.mjs";

export function mount(root) {
  const renderer = new WebGLRenderer({ alpha: true, antialias: true });
  renderer.setPixelRatio(Math.min(window.devicePixelRatio, 2));
  const canvas = renderer.domElement;
  canvas.style.cssText = "width:100%;height:100%;display:block;cursor:grab";
  canvas.setAttribute("aria-label", "Tree with exposed roots. Drag to orbit, scroll to zoom, right-drag to pan.");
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

  let drawing;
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
  label.style.cssText = "position:absolute;bottom:12px;left:16px;font:12px system-ui;color:#425747;pointer-events:none";
  function clearDrawing() {
    for (const mesh of drawing?.meshes ?? []) {
      scene.remove(mesh);
      mesh.geometry.dispose();
    }
  }
  function redraw(source) {
    if (!source || source === drawing?.source) return;
    try {
      const { wood, foliage, leaves, tips, camera: pose, ring: radius } = geometry(source);
      if (!drawing || pose.some((v, i) => v !== drawing.pose[i])) {
        camera.position.set(...pose.slice(0, 3));
        controls.target.set(0, pose[3], 0);
        controls.update();
        controls.saveState();
      }
      clearDrawing();
      drawing = { source, pose, meshes: [new Mesh(wood, material), new Mesh(foliage, material)] };
      scene.add(...drawing.meshes);
      ring.scale.setScalar(radius);
      label.textContent = leaves + " leaves · " + tips + " root tips";
    } catch {
      label.textContent = "Invalid scene";
      if (drawing) drawing.source = null;
    }
  }
  const hint = document.createElement("span");
  hint.style.cssText = label.style.cssText + ";left:auto;right:16px";
  hint.textContent = "Drag to orbit · Scroll to zoom";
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
    update(rpm, reset, source) {
      redraw(source);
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
      controls.dispose();
      clearDrawing();
      material.dispose();
      ring.geometry.dispose();
      ring.material.dispose();
      renderer.dispose();
    }
  };
}
