(* ::Package:: *)
(* Article 3 - Figure 3: Luminous trail as seen by a distant observer.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script based on the article equations
   and original figure PDF geometry.
   Open in Mathematica and evaluate, or use Get["Article_3_Figure_3_Mathematica.wl"].
   Evaluating returns an editable Graphics object. No packages needed. *)

article3Figure3=Module[
  {width=306.769,height=168.065,xy,ln,it,font,txt,vert,stealth,axes,ticks,primitives,beta,returnTime,arrival,departure,firstX,x0,y0,sx,sy,pt,values,xt,yt},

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


  (* Article equation trail, in units x/b and ct/b; v=2c.
     The return time is 2 b/c. *)
  beta=2;returnTime=2;
  arrival[x_] := x/beta+Sqrt[x^2+1];
  departure[x_] := arrival[x]+returnTime;
  firstX=-1/Sqrt[beta^2-1];
  x0=193.615;y0=132.306;sx=26.6972;sy=15.655;
  pt[x_,t_] := {x0+sx x,y0-sy t};
  values=Subdivide[-6,4,99];
  xt=ticks[Range[-6,4],Function[z,x0+sx z]];
  yt=ticks[Range[0,8,2],Function[z,y0-sy z]];
  primitives={
    axes[33.432,132.306,300.409,7.071,xt,yt,
      Row[{"position along the path, ",it["x/b"]}],vert[Row[{"time of arrival, ",it["ct/b"]}],{8.5,69.7}]],
    {Blue,AbsoluteThickness[1.19553],ln[pt[#,arrival[#]]& /@ values]},
    {Red,AbsoluteThickness[1.19553],AbsoluteDashing[{2.98883,2.98883}],ln[pt[#,departure[#]]& /@ values]},
    {Black,EdgeForm[None],Disk[xy[pt[firstX,arrival[firstX]]],1.99252]},
    txt["first light",{205.0,126.6},9.9626]
  };

  Graphics[primitives,PlotRange->{{0,width},{0,height}},
    PlotRangePadding->None,ImagePadding->0,PlotRangeClipping->False,
    ImageSize->{width,height},AspectRatio->height/width,Background->White]
];

(* Optional vector PDF export:
Export["Article_3_Figure_3_Mathematica.pdf",article3Figure3,"PDF"];
*)
article3Figure3
