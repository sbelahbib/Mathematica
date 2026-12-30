(* ::Package:: *)
(* Article 2 - Figure 4: Landau potential at four velocities.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script based on the article equations
   and the original figure PDF geometry.
   Open in Mathematica and evaluate, or use Get["Article_2_Figure_4_Mathematica.wl"].
   Evaluating returns an editable Graphics object. No packages needed. *)

article2Figure4=Module[
  {width=365.861,height=171.629,xy,ln,it,txt,stealth,primitives,alphaC,alpha1,eta,g,speeds,colors,scaleX,scaleY,origin,axisY,xEnd,plotPoint,clipSegment,segments,curves,b,k,labels,ticks},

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


  (* Landau potential in dimensionless units:
     x=alpha/alpha_C, G/(G0 alpha_C^6)=x^2[(x^2-1)^2-eta/alpha_C^4]. *)
  alphaC=ArcTan[(Sqrt[2]-1)/2];
  alpha1[b_] := ArcTan[b^2/(2(b+Sqrt[2]))];
  eta[b_] := (alpha1[b]^2-alphaC^2)*(3alpha1[b]^2-alphaC^2);
  g[x_,b_] := x^2*((x^2-1)^2-eta[b]/alphaC^4);
  speeds={.88,1,1.05,1.10};
  colors={GrayLevel[.5],Black,Blue,Red};
  scaleX=178.034;scaleY=80.33863;origin=33.164;axisY=60.454536;xEnd=1.42;
  plotPoint[x_,b_] := {origin+scaleX*x,axisY-scaleY*g[x,b]};
  (* Clip each sampled line segment at the original plot's top and bottom,
     preserving the exact 120-sample curves instead of resampling Plot. *)
  clipSegment[{p_,q_}] := Module[{dy=q[[2]]-p[[2]],tmin,tmax,t0,t1},
    If[Abs[dy]<10^-12,
      If[0<=p[[2]]<=136.782,ln[{p,q}],Nothing],
      t0=(.199-p[[2]])/dy;t1=(136.782-p[[2]])/dy;
      tmin=Max[0,Min[t0,t1]];tmax=Min[1,Max[t0,t1]];
      If[tmin<=tmax,ln[{p+tmin*(q-p),p+tmax*(q-p)}],Nothing]]];
  segments[b_] := Partition[plotPoint[#,b]& /@ Subdivide[0,xEnd,119],2,1];
  curves=Table[{colors[[k]],AbsoluteThickness[.79701],clipSegment /@ segments[speeds[[k]]]},{k,1,4}];
  ticks=Range[0,7]/5;
  labels={"0","0.2","0.4","0.6","0.8","1","1.2","1.4"};
  primitives={
    {GrayLevel[.5],AbsoluteThickness[.19925],
      Table[ln[{{origin+scaleX*x,134.657},{origin+scaleX*x,138.909}}],{x,ticks}]},
    {Black,stealth[{origin,136.782},{285.972,136.782}],
      stealth[{origin,136.782},{origin,.199}]},
    {GrayLevel[.5],AbsoluteThickness[.3985],AbsoluteDashing[{2.98883,2.98883}],
      ln[{{origin,axisY},{285.972,axisY}}]},
    {GrayLevel[.5],AbsoluteThickness[.19925],ln[{{31.038,axisY},{35.290,axisY}}]},
    curves,
    Table[Text[Style[labels[[k]],FontFamily->"Latin Modern Roman",FontSize->10.9091],
      xy[{origin+scaleX*ticks[[k]],146.51}]],{k,1,8}],
    txt["0",{21.75,63.89}],
    txt[Row[{it["\[Alpha]/"],Subscript[it["\[Alpha]"],it["c"]]}],{147.76,165.27}],
    Text[Rotate[Style["\[ScriptCapitalG]",FontSize->13],Pi/2],xy[{7.7,68.6}]],
    {White,EdgeForm[None],Rectangle[xy[{293.76,52.17}],xy[{365.861,.4}]]},
    Table[{colors[[k]],AbsoluteThickness[.79701],
      ln[{{297.14,{8.64,20.04,31.45,43.94}[[k]]},{314.15,{8.64,20.04,31.45,43.94}[[k]]}}]},{k,1,4}],
    txt[Row[{it["v"]," = 0.88",it["c"]}],{316.54,11.25}],
    txt[Row[{it["v"]," = ",it["c"]}],{326.24,21.57}],
    txt[Row[{it["v"]," = 1.05",it["c"]}],{316.54,34.06}],
    txt[Row[{it["v"]," = 1.10",it["c"]}],{316.54,46.55}]
  };

  Graphics[primitives,PlotRange->{{0,width},{0,height}},
   PlotRangePadding->None,ImagePadding->0,PlotRangeClipping->False,
   ImageSize->{width,height},AspectRatio->height/width,Background->White]
];

(* Optional vector PDF export:
Export["Article_2_Figure_4_Mathematica.pdf",article2Figure4,"PDF"];
*)
article2Figure4
