(* ::Package:: *)

(* Article 1 - Figure 2: Ageing rate and events per second lived.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script generated from original LaTeX/TikZ.
   Open in Mathematica and evaluate, or use Get["Article_1_Figure_2_Mathematica.wl"].
   Evaluating returns the editable Graphics object. To export, see last line.
   No external data or packages required. *)

figure2 = Module[
  {width=328.701,height=149.063,origin={14.541,16.155000},scale={53.85875,22.67753},
   pt,line,italic,label,head,arrow,primitives,ageing,events,ageingPoints,eventsPoints,k},

  (* All graphics coordinates are in PDF points. The origin and scale
     are taken from the original TikZ source and its reference PDF. *)
  pt[{x_, y_}] := origin + scale*{x,y};
  line[points_] := Line[pt /@ points];
  italic[s_] := Style[s, FontSlant -> "Italic"];
  label[s_, {x_, y_}, col_:Black] :=
    Text[Style[s, FontFamily -> "Latin Modern Roman", FontSize -> 10.9091,
      FontColor -> col], {x, height-y+3.1}, {-1,0}];
  (* Exact TikZ stealth-style arrowheads, in physical points. *)
  head[tip_, direction_] := Module[{u=Normalize[direction], n},
    n={-u[[2]],u[[1]]};
    Polygon[{tip,tip-3.18803*u+1.59401*n,
      tip-1.99252*u,tip-3.18803*u-1.59401*n}]];
  arrow[p_, q_, double_:False] := Module[{a=pt[p],z=pt[q],u},
    u=Normalize[z-a];
    {AbsoluteThickness[0.3985],
      Line[{If[double,a+1.99252*u,a],z-1.99252*u}],
      EdgeForm[None],head[z,u],If[double,head[a,-u],Nothing]}];

  (* beta=v/c. The branches follow the article's postulated model.
     Below c: A=Sqrt[1-beta^2], E=beta/Sqrt[1-beta^2].
     Beyond c: A=1 and E=beta.
     Do not connect the discontinuous branches at beta=1. *)
  ageing[beta_] := Piecewise[{{Sqrt[1-beta^2],0<=beta<1},{1,beta>1}},Indeterminate];
  events[beta_] := Piecewise[{{beta/Sqrt[1-beta^2],0<=beta<1},{beta,beta>1}},Indeterminate];
  (* Original TikZ parametric sampling: 120 points, theta in degrees.
     The event branch is intentionally cut off at 78.7 degrees. *)
  ageingPoints=({Sin[#],Cos[#]}& /@ Subdivide[0,Pi/2,119]);
  eventsPoints=({Sin[#],Tan[#]}& /@ Subdivide[0,78.7 Degree,119]);
  primitives={
    {Black,arrow[{0,0},{5.4,0}],arrow[{0,0},{0,5.4}]},
    {Black,AbsoluteThickness[.3985],
      Table[line[{{k,.08},{k,-.08}}],{k,1,5}],
      Table[line[{{.03,k},{-.03,k}}],{k,1,5}]},
    {Black,AbsoluteThickness[.3985],AbsoluteDashing[{2.98883,2.98883}],line[{{1,0},{1,5.2}}]},
    {Blue,AbsoluteThickness[1.19553],line[ageingPoints],line[{{1,1},{5,1}}]},
    {Black,AbsoluteThickness[.79701],line[eventsPoints],line[{{1,1},{5,5}}]},
    label[italic["v/c"],{309.210,135.635}],
    Table[label[ToString[k],{65.672+(k-1)*53.858,145.427}],{k,1,5}],
    Table[label[ToString[k],{3.636,113.666-(k-1)*22.6775}],{k,1,5}],
    label["switch",{53.369,11.151}],
    label["ageing",{288.065,112.605},Blue],
    label["events",{287.866,22.957}]
  };

  Graphics[primitives,
    PlotRange -> {{0,width},{0,height}},
    PlotRangePadding -> None, ImagePadding -> 0,
    PlotRangeClipping -> False, ImageSize -> {width,height},
    AspectRatio -> height/width, Background -> White]
];

(* Optional vector PDF export (uncomment or evaluate separately):
Export["Article_1_Figure_2_Mathematica.pdf", figure2, "PDF"];
*)
figure2
