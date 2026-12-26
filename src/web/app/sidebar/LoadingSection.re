open Virtual_dom.Vdom;

/* The "Loading" debug sidebar section: the phases of this page's load and their
   times, down to the editor's first frame, with what was downloaded. Read from
   the list index.html keeps (LoadTimeline); unlike the other sections' metrics
   it is recorded whether or not the panel is open. Implements DebugSection.S. */

let title = "Loading";

type row = {
  label: string,
  time: Core.Time_ns.Span.t,
  is_total: bool,
};

let columns: list(PerfFormat.column(row)) = [
  {
    label: "phase",
    tooltip: "A step of the page's load, with how much was transferred while downloading.",
    cell: r => PerfFormat.name_cell(r.label),
  },
  {
    label: "time",
    tooltip: "How long the step took; the total runs from navigation to the editor's first frame.",
    cell: r =>
      r.is_total
        ? PerfFormat.total_cell(Some(r.time))
        : PerfFormat.heat_cell(Some(r.time)),
  },
];

let rows = ({ steps, total }: LoadTimeline.finished): list(row) =>
  List.map(
    ~f=
      ({ name, time, size }: LoadTimeline.step) =>
        {
          label:
            Option.fold(size, ~init=name, ~f=(n, size) => n ++ " " ++ size),
          time,
          is_total: false,
        },
    steps,
  )
  @ [
    {
      label: "total, first frame",
      time: total,
      is_total: true,
    },
  ];

let view = (~globals as _: Globals.t): list(Node.t) =>
  PerfFormat.view(
    ~columns,
    ~empty="No load times recorded.",
    LoadTimeline.finished()
    |> Option.value_map(~default=[], ~f=load =>
         List.map(~f=r => PerfFormat.Row(r), rows(load))
       ),
  );
