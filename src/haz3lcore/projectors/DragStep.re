open Util;

let current: ref(option(Id.t)) = ref(None);

let within = (drag: Id.t, f: unit => 'a): 'a => {
  current := Some(drag);
  Exn.protect(~f, ~finally=() => current := None);
};
