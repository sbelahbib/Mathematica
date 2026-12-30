(* ::Package:: *)
(* Article 3 - Figure 1: State of the medium versus speed.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script based on the article equations
   and original figure PDF geometry.
   Open in Mathematica and evaluate, or use Get["Article_3_Figure_1_Mathematica.wl"].
   Evaluating returns an editable Graphics object. No packages needed. *)

article3Figure1=Module[
  {width=453.543,height=355.193,xy,ln,it,font,txt,vert,stealth,axes,ticks,primitives,compression,coupling,entrainment,relativeSpeed,gravity,gasCompression,gasEntrainment,gasMach,panels,makePanel,k,p,x0,y0,sy,xt,yt,title,yl,upper,lower,reference,top,vals,primitivesLocal},

  (* Coordinate conversion: original PDF points, with y measured down. *)
  xy[{x_,y_}] := {x,height-y};
  ln[points_] := Line[xy /@ points];
  it[s_] := Style[s, Italic];
  font[s_,size_:10.9091,col_:Black] :=
    Style[s,FontFamily->"Latin Modern Roman",FontSize->size,FontColor->col];
  txt[s_,p_,size_:10.9091] := Text[font[s,size],xy[p]];
  vert[s_,p_] := Text[Rotate[font[s],Pi/2],xy[p]];
  stealth[start_,end_] := Module[{a=xy[start],z=xy[end],u,n},
    u=Normalize[z-a];n={-u[[2]],u[[1]]};
    {AbsoluteThickness[.3985],Line[{a,z-1.99252*u}],EdgeForm[None],
     Polygon[{z,z-3.18803*u+1.59401*n,z-1.99252*u,z-3.18803*u-1.59401*n}]}];
  (* Axes and labels, matching the original tick positions and layout. *)
  axes[x0_,bottom_,right_,top_,xt_,yt_,xl_,yl_] := {
    {GrayLevel[.5],AbsoluteThickness[.19925],
     Table[ln[{{t[[1]],bottom-2.125},{t[[1]],bottom+2.125}}],{t,xt}],
     Table[ln[{{x0-2.125,t[[1]]},{x0+2.125,t[[1]]}}],{t,yt}]},
    {Black,stealth[{x0,bottom},{right,bottom}],stealth[{x0,bottom},{x0,top}]},
    Table[txt[t[[2]],{t[[1]],bottom+9.73}],{t,xt}],
    Table[Text[font[t[[2]]],xy[{x0-5.8,t[[1]]}],{1,0}],{t,yt}],
    txt[xl,{(x0+right)/2,bottom+25.35}],yl};
  ticks[values_,position_] := ({position[#],ToString[#]}& /@ values);


  (* chi=v/c; formulas of the article (dens, F, mass conservation).
     Ordinary monatomic gas: Rankine-Hugoniot shock, gamma=5/3. *)
  compression[b_] := (b^2+4 Sqrt[2] b+4)/(2 (Sqrt[2] b+1));
  coupling[b_] := (Sqrt[2] b^3+4 b^2+8 Sqrt[2] b+8)/(4 (Sqrt[2] b+1));
  entrainment[b_] := 1-1/compression[b];
  relativeSpeed[b_] := b/coupling[b]; (* (v-w)/cs, since F=rho/rho0 cs/c *)
  gravity[b_] := 1/coupling[b];
  gasCompression[b_] := 4 b^2/(b^2+3);
  gasEntrainment[b_] := 1-1/gasCompression[b];
  gasMach[b_] := Sqrt[(b^2+3)/(5 b^2-1)];
  (* Each panel uses the original PDF's scale and 80 samples per branch.
     No vertical lines are inserted at the first-order transition. *)
  panels={
    {33.432,138.266,18.984,24.36,{0,2,4,6},"(a) Compression",
     Row[{it["\[CurlyRho]/"],Subscript[it["\[CurlyRho]"],0]}],compression,Function[b,1],gasCompression,11.82},
    {273.852,138.266,113.906,24.36,{0,.2,.4,.6,.8,1},"(b) Part carried by the medium",
     it["w/v"],entrainment,Function[b,0],gasEntrainment,11.82},
    {41.917,320.346,108.484,206.44,{0,.5,1},"(c) Speed relative to local waves",
     Row[{it["(v - w)/"],Subscript[it["c"],it["s"]]}],relativeSpeed,Function[b,b],gasMach,193.9},
    {273.852,320.346,103.554,206.44,{0,.5,1},"(d) Gravitation",
     Row[{Subscript[it["G"],"eff"],"/",Subscript[it["G"],0]}],gravity,Function[b,1],Function[b,1],193.9}
  };
  makePanel[k_] := Module[{p=panels[[k]],x0,y0,sy,top,vals,title,yl,upper,lower,reference,xt,yt,map},
    {x0,y0,sy,top,vals,title,yl,upper,lower,reference}=Take[p,10];
    map[b_,value_] := {x0+17.06025 b,y0-sy value};
    xt=ticks[Range[0,10,2],Function[b,x0+17.06025 b]];
    yt=Table[{y0-sy j,Which[j==0,"0",j==1,"1",IntegerQ[j],ToString[j],True,ToString[NumberForm[j,{2,1}]]]}, {j,vals}];
    {
      axes[x0,y0,x0+170.6025,top,xt,yt,it["v/c"],
        vert[yl,{If[k==1||k==3,8.5,240.4],(y0+top)/2}]],
      txt[title,{x0+85.30125,p[[11]]-3.1}],
      {Red,AbsoluteThickness[1.19553],ln[map[#,upper[#]]& /@ Subdivide[1,10,79]],
        ln[map[#,lower[#]]& /@ Subdivide[0,1,79]]},
      {Blue,AbsoluteThickness[.79701],AbsoluteDashing[{2.98883,2.98883}],
        ln[map[#,reference[#]]& /@ Subdivide[1,10,79]]}
    }];
  primitives=Table[makePanel[k],{k,1,4}];

  Graphics[primitives,PlotRange->{{0,width},{0,height}},
    PlotRangePadding->None,ImagePadding->0,PlotRangeClipping->False,
    ImageSize->{width,height},AspectRatio->height/width,Background->White]
];

(* Optional vector PDF export:
Export["Article_3_Figure_1_Mathematica.pdf",article3Figure1,"PDF"];
*)
article3Figure1
