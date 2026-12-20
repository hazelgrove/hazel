/* CSV parsing. Blank rows are dropped, and malformed quoting is repaired
   rather than rejected. */

type csv_data =
  | WithHeaders(list(list((string, string))))
  | WithoutHeaders(list(list(string)));

/* Each row as (header, cell) pairs, the first row giving the headers. */
let parse_csv_with_headers: string => list(list((string, string)));
let parse_csv_without_headers: string => list(list(string));
