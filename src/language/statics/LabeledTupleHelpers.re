/* What statics records where it infers labels */

let derive_label_inference_info = (~matched, original_labels, new_labels) => {
  let original = String.Set.of_list(List.filter_opt(original_labels));
  let introduced_labels =
    List.filter(~f=l => !Set.mem(original, l), List.filter_opt(new_labels));
  let introduced = String.Set.of_list(introduced_labels);
  let reordered =
    !
      List.equal(
        (a, b) => {
          switch (a, b) {
          | (Some(a), Some(b)) => String.equal(a, b)
          | (Some(a), None) => Set.mem(introduced, a)
          | (None, Some(_)) => false
          | (None, None) => true
          }
        },
        new_labels,
        original_labels,
      );
  Info.MultiLabelInference({
    reordered,
    introduced_labels,
    matched,
  });
};
