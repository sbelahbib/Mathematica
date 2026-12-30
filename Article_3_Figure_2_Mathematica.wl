(* ::Package:: *)
(* Article 3 - Figure 2: Speed of light across the front.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script based on the article equations
   and original figure PDF geometry.
   Open in Mathematica and evaluate, or use Get["Article_3_Figure_2_Mathematica.wl"].
   Evaluating returns an editable Graphics object. No packages needed. *)

article3Figure2=Module[
  {width=316.399,height=166.868,xy,ln,it,font,txt,vert,stealth,axes,ticks,primitives,beta,kappa,alpha1,alphaMax,exactAngle,profile,vPlus,vMinus,x0,y0,sx,sy,pt,values,xt,yt},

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


  beta=5;kappa=Sqrt[2]/beta;
  alpha1=ArcTan[beta^2/(2(beta+Sqrt[2]))];
  (* The PDF uses the rounded 62.8 degree equal-age angle and a
     hyperbolic-tangent front. Set True for the exact analytic angle. *)
  exactAngle=False;
  alphaMax=If[exactAngle,alpha1,62.8 Degree];
  profile[x_] := alphaMax (1-Tanh[2 x])/2;
  vPlus[x_] := (Cos[profile[x]]+Sin[profile[x]])/(Cos[profile[x]]-kappa Sin[profile[x]]);
  vMinus[x_] := -(Cos[profile[x]]-Sin[profile[x]])/(Cos[profile[x]]+kappa Sin[profile[x]]);
  x0=174.0068;y0=107.30936;sx=87.8593;sy=14.876657;
  pt[x_,vel_] := {x0+sx x,y0-sy vel};
  values=Subdivide[-1.6,1.6,119];
  xt=MapThread[{x0+sx #1,#2}&,{Range[-3,3]/2,{"-1.5","-1","-0.5","0","0.5","1","1.5"}}];
  yt=ticks[Range[0,6,2],Function[z,y0-sy z]];
  primitives={
    axes[33.432,131.114,314.584,.199,xt,yt,
      "position across the front (traveller on the left)",vert[Row[{"speed of light",it["/c"]}],{8.5,65.6}]],
    {Red,AbsoluteThickness[1.19553],ln[pt[#,vPlus[#]]& /@ values]},
    {Blue,AbsoluteThickness[1.19553],ln[pt[#,vMinus[#]]& /@ values]},
    {Black,AbsoluteThickness[.3985],AbsoluteDashing[{2.98883,2.98883}],ln[{pt[-1.6,beta],pt[1.6,beta]}]},
    {GrayLevel[.5],AbsoluteThickness[.3985],ln[{pt[-1.6,0],pt[1.6,0]}]},
    txt[Row[{it["v"]," = 5",it["c"]}],{297,26},9.9626]
  };

  Graphics[primitives,PlotRange->{{0,width},{0,height}},
    PlotRangePadding->None,ImagePadding->0,PlotRangeClipping->False,
    ImageSize->{width,height},AspectRatio->height/width,Background->White]
];

(* Optional vector PDF export:
Export["Article_3_Figure_2_Mathematica.pdf",article3Figure2,"PDF"];
*)
article3Figure2
