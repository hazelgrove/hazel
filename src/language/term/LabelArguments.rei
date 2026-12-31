open Grammar;
let takes_labels: exp_t('a) => bool;
let label_arguments: (~record: label_t('a) => unit=?, exp_t('a), exp_t('a)) => exp_t('a);
let argument_label: exp_t('a) => option(label_t('a));
