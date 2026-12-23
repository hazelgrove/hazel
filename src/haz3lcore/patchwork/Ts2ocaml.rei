type intf(-'tags) = pri Ojs.t;
let intf_to_js: ('tags => Ojs.t, intf('tags)) => Ojs.t;
let intf_of_js: (Ojs.t => 'tags, Ojs.t) => intf('tags);
module Dom: {};
