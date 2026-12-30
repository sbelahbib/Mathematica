(* ::Package:: *)
(* Article 1 - Figure 1: Worldline exchange across the light line.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script generated from original LaTeX/TikZ.
   Open in Mathematica and evaluate, or use Get["Article_1_Figure_1_Mathematica.wl"].
   Evaluating returns the editable Graphics object. To export, see last line.
   No external data or packages required. *)

figure1 = Module[
  {width=241.519,height=144.43,origin={43.856,7.045000},scale={28.34681,28.34681},
   pt,line,italic,label,head,arrow,primitives,beta,zeta,worldline,dualWorldline},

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


  (* v/c = 2, zeta/c = 1/(v/c) = 1/2.
     In the chosen coordinates ct = r/(v/c), c tau = rho/(zeta/c). *)
  beta=2; zeta=1/beta;
  worldline[x_] := x/beta;
  dualWorldline[x_] := x/zeta;
  primitives={
    {RGBColor[.92,.92,1], EdgeForm[None], Polygon[pt /@ {{0,0},{0,4},{4,4}}]},
    {Black,arrow[{0,0},{5.2,0}],arrow[{0,0},{0,4.6}]},
    {Black,AbsoluteThickness[.3985],AbsoluteDashing[{2.98883,2.98883}],line[{{0,0},{4,4}}]},
    {Black,AbsoluteThickness[1.19553],line[{{0,0},{4,worldline[4]}}]},
    {Blue,AbsoluteThickness[1.19553],line[{{0,0},{2,dualWorldline[2]}}]},
    label[Row[{italic["r"]," or ",italic["\[Rho]"]}],{195.093,138.673}],
    label[Row[{italic["ct"]," or ",italic["c\[Tau]"]}],{3.636,10.346}],
    label[Row[{italic["v"]," = ",italic["\[Zeta]"]," = ",italic["c"]}],{161.077,26.726}],
    label[Row[{italic["v"]," = 2",italic["c"],", in (",italic["r, ct"],")"}],{161.476,83.419}],
    label[Row[{italic["\[Zeta]"]," = ",italic["c"],"/2, in (",italic["\[Rho], c\[Tau]"],")"}],{58.126,17.038},Blue]
  };

  Graphics[primitives,
    PlotRange -> {{0,width},{0,height}},
    PlotRangePadding -> None, ImagePadding -> 0,
    PlotRangeClipping -> False, ImageSize -> {width,height},
    AspectRatio -> height/width, Background -> White]
];

(* Optional vector PDF export (uncomment or evaluate separately):
Export["Article_1_Figure_1_Mathematica.pdf", figure1, "PDF"];
*)
figure1
