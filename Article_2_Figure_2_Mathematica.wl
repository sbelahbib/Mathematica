(* ::Package:: *)
(* Article 2 - Figure 2: Light cones at four exchange angles.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script based on the article equations
   and the original figure PDF geometry.
   Open in Mathematica and evaluate, or use Get["Article_2_Figure_2_Mathematica.wl"].
   Evaluating returns an editable Graphics object. No packages needed. *)

article2Figure2=Module[
  {width=416.963,height=101.57,xy,ln,it,txt,stealth,primitives,beta,kappa,angles,origins,radius,nullPlus,nullMinus,point,panel,i,a,o,p1,p2,gray},

  (* PDF coordinates in points: x right, y down in the reference. *)
  xy[{x_,y_}] := {x,height-y};
  ln[points_] := Line[xy /@ points];
  it[s_] := Style[s, Italic];
  txt[s_,{x_,y_},color_:Black,size_:10.9091] :=
    Text[Style[s, FontFamily->"Latin Modern Roman",FontSize->size,
      FontColor->color],xy[{x,y-3.1}],{-1,0}];
  stealth[start_,end_] := Module[{a=xy[start],z=xy[end],u,n},
    u=Normalize[z-a];n={-u[[2]],u[[1]]};
    {AbsoluteThickness[.3985],Line[{a,z-1.99252*u}],EdgeForm[None],
     Polygon[{z,z-3.18803*u+1.59401*n,z-1.99252*u,z-3.18803*u-1.59401*n}]}];


  (* beta=v/c=2, kappa=Sqrt[2]/beta.
     Null slopes dr/(c dt) from the article, written as homogeneous
     vectors {dr,c dt} to avoid singular slopes. *)
  beta=2;kappa=Sqrt[2]/beta;
  nullPlus[a_] := {Cos[a]+Sin[a],Cos[a]-kappa*Sin[a]};
  nullMinus[a_] := {-Cos[a]+Sin[a],Cos[a]+kappa*Sin[a]};
  angles={0,30,60,90} Degree;
  origins={32.939,143.067,253.195,363.323};
  radius=40.193;gray=GrayLevel[.5];
  point[o_,v_] := {o+v[[1]],54.322-v[[2]]};
  panel[i_] := Module[{a=angles[[i]],o=origins[[i]],p1,p2},
    p1=point[o,radius Normalize[nullPlus[a]]];
    p2=point[o,radius Normalize[nullMinus[a]]];
    {
      {RGBColor[.86,.86,1],EdgeForm[None],Polygon[xy /@ {{o,54.322},p1,p2}]},
      {Blue,AbsoluteThickness[.79701],ln[{{o,54.322},p1}],ln[{{o,54.322},p2}]},
      {gray,stealth[{o-32.74,54.322},{o+47.62,54.322}],
        stealth[{o,81.11},{o,6.70}]},
      {Red,AbsoluteThickness[.79701],AbsoluteDashing[{2.98883,2.98883}],
        ln[{{o,54.322},point[o,radius Normalize[{beta,1}]]}]},
      txt[it["r"],{o+45.24,62.45},gray,9.9626],
      txt[it["ct"],{o-11.75,9.76},gray,9.9626],
      txt[Row[{it["\[Alpha]"]," = ",Round[a/Degree],"\[Degree]"}],
        {o-If[i==1,8.68,11.17],97.93},Black,9.9626]
    }];
  primitives=Table[panel[i],{i,1,4}];

  Graphics[primitives,PlotRange->{{0,width},{0,height}},
   PlotRangePadding->None,ImagePadding->0,PlotRangeClipping->False,
   ImageSize->{width,height},AspectRatio->height/width,Background->White]
];

(* Optional vector PDF export:
Export["Article_2_Figure_2_Mathematica.pdf",article2Figure2,"PDF"];
*)
article2Figure2
