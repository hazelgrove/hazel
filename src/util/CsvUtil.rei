type csv_data =
  | WithHeaders(list(list((string, string))))
  | WithoutHeaders(list(list(string)));
let parse_csv_with_headers: string => list(list((string, string)));
let parse_csv_without_headers: string => list(list(string));
