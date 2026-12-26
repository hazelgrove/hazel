(** Adapton for OCaml: named cells and thunks over OCaml data in a demanded computation graph, repaired after an edit
    by change propagation. One of three implementations of Adapton held to one standard, with Fumola and adapton-rs
    (Adapton/adapton-consensus).

    [open Adapton] brings the engine's operations ([cell], [get], [put], [thunk], [force], [memo], [within_space],
    [scratch], [reset], [set_mode], [history], ...) and its modules: [Symbol], the names; [History], the log history
    mode keeps; [List], lists of named cells; [Level_tree], level trees and the chunked, demand-driven merge sort; [Proj], projections, the part of a value a
    [get_at] or [force_at] edge depends on; [Hash_trie], maps from symbols whose lookups are incremental; [Loop], loops as level trees of thunks, passing a
    value from step to step by destination;
    [Random], Fumola's random input; [Counters]. *)

module Symbol = Symbol
module Siphash = Siphash
module History = History
module Counters = Counters
module Random = Random
module List = List
module Level_tree = Level_tree
module List_tree = List_tree
module Proj = Proj
module Hash_trie = Hash_trie
module Loop = Loop
include Engine
