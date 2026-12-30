(* ::Package:: *)
(* Article 1 - Figure 3: Cone of possible actions.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script generated from original LaTeX/TikZ.
   Open in Mathematica and evaluate, or use Get["Article_1_Figure_3_Mathematica.wl"].
   Evaluating returns the editable Graphics object. To export, see last line.
   No external data or packages required. *)

figure3 = Module[
  {width=331.114,height=115.575,origin={151.002,14.926000},scale={26.92935,26.92935},
   pt,line,italic,label,head,arrow,primitives,slice,edge,cone,sides},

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


  (* r = +/- chi c a, with chi=v/c beyond c.
     y=c a is the vertical coordinate. The highlighted slice is y=1.5. *)
  slice=1.5;
  edge[chi_,y_,s_] := {s*chi*y,y};
  cone[chi_,y_] := { {0,0},edge[chi,y,-1],edge[chi,y,1] };
  sides[chi_,y_] := Table[line[{{0,0},edge[chi,y,s]}],{s,{-1,1}}];
  primitives={
    {RGBColor[.92,.92,1],EdgeForm[None],Polygon[pt /@ cone[3,slice]]},
    {RGBColor[.82,.82,1],EdgeForm[None],Polygon[pt /@ cone[2,slice]]},
    {Black,arrow[{0,0},{0,3.4}],arrow[{-5.6,0},{5.9,0}]},
    {Black,AbsoluteThickness[.3985],AbsoluteDashing[{2.98883,2.98883}],sides[1,2.7]},
    {Blue,AbsoluteThickness[.79701],sides[2,2.3]},
    {Blue,AbsoluteThickness[1.19553],sides[3,1.8]},
    {Black,arrow[edge[3,slice,-1],edge[3,slice,1],True]},
    {White,EdgeForm[None],Rectangle[pt[{0,slice}]-{13.7875,5.99},pt[{0,slice}]+{13.7875,5.99}]},
    {Black,EdgeForm[None],Disk[pt[{0,0}],1.41968]},
    label[Row[{italic["c a"]," (age)"}],{154.837,11.818}],
    label[italic["r"],{313.718,102.998}],
    label[Row[{italic["\[Chi]"]," = 1"}],{227.545,30.315}],
    label[Row[{italic["\[Chi]"]," = 2"}],{278.910,41.087},Blue],
    label[Row[{"2",italic["c \[Chi]a"]}],{138.709,62.630}],
    label[Row[{italic["\[Chi]"]," = 3"}],{300.652,54.551},Blue],
    label[italic["O"],{146.690,111.939}]
  };

  Graphics[primitives,
    PlotRange -> {{0,width},{0,height}},
    PlotRangePadding -> None, ImagePadding -> 0,
    PlotRangeClipping -> False, ImageSize -> {width,height},
    AspectRatio -> height/width, Background -> White]
];

(* Optional vector PDF export (uncomment or evaluate separately):
Export["Article_1_Figure_3_Mathematica.pdf", figure3, "PDF"];
*)
figure3
