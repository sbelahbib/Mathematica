(* ::Package:: *)
(* Article 1 - Figure 4: Light rays around the switch event.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script generated from original LaTeX/TikZ.
   Open in Mathematica and evaluate, or use Get["Article_1_Figure_4_Mathematica.wl"].
   Evaluating returns the editable Graphics object. To export, see last line.
   No external data or packages required. *)

figure4 = Module[
  {width=345.671,height=82.603,origin={49.522,20.750000},scale={41.10276,41.10276},
   pt,line,italic,label,head,arrow,primitives,impact,phi,ray,ray1,ray2},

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


  (* The article's ray equation: phi = +/- Sqrt[2] c/v ArcSinh[b/r].
     The original TikZ uses the positive azimuthal orientation.
     b=1 sets the dimensionless length unit. *)
  impact=1;
  phi[r_,beta_] := Sqrt[2]/beta*ArcSinh[impact/r];
  ray[r_,beta_] := r*{Cos[phi[r,beta]],Sin[phi[r,beta]]};
  (* Identical sampling and radial domains to the original TikZ. *)
  ray1=ray[#,Sqrt[2]]& /@ Subdivide[.08,5.9,299];
  ray2=ray[#,2 Sqrt[2]]& /@ Subdivide[.03,5.9,299];
  primitives={
    {GrayLevel[.7],AbsoluteThickness[.3985],line[{{-1.2,0},{6,0}}],line[{{0,-.5},{0,1.5}}]},
    {Black,AbsoluteThickness[.79701],line[ray1]},
    {Blue,AbsoluteThickness[1.19553],line[ray2]},
    {Black,EdgeForm[None],Disk[pt[{0,0}],2.02242],arrow[{-.45,0},{-.45,impact},True]},
    label[Row[{italic["v"]," = ",TraditionalForm[Sqrt[2]]," ",italic["c"]}],{292.483,25.272}],
    label[Row[{italic["v"]," = 2",TraditionalForm[Sqrt[2]]," ",italic["c"]}],{295.271,45.550},Blue],
    label[italic["O"],{37.062,73.142}],
    label[italic["b"],{22.509,45.089}]
  };

  Graphics[primitives,
    PlotRange -> {{0,width},{0,height}},
    PlotRangePadding -> None, ImagePadding -> 0,
    PlotRangeClipping -> False, ImageSize -> {width,height},
    AspectRatio -> height/width, Background -> White]
];

(* Optional vector PDF export (uncomment or evaluate separately):
Export["Article_1_Figure_4_Mathematica.pdf", figure4, "PDF"];
*)
figure4
