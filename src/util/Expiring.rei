/* a memo table that forgets: [tick] starts a pass, and every [every]
   passes it drops the entries no lookup reached in the last [ttl] */
type t('k, 'v);
let mk: (~size: int, ~every: int, ~ttl: int) => t('k, 'v);
let tick: t('k, 'v) => unit;
/* a lookup reaches the entry even if the caller then replaces it */
let find_opt: (t('k, 'v), 'k) => option('v);
let replace: (t('k, 'v), 'k, 'v) => unit;
