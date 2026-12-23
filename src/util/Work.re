let steps = ref(0);
let step = (n: int): unit => steps := steps^ + n;
