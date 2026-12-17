/* (^ticket(994)) a slide a link asks to open as shipped (?fresh with ?slide, set by DeepLink, read by ScratchPersist): its
   saved copy is passed over, so a slide whose text changed in a new build shows the new text, and the next save replaces
   the old copy. Its own module, as both of those depend on modules that depend on the other. */
let fresh: ref(string => bool) = ref(_ => false);
