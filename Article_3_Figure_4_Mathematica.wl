(* ::Package:: *)
(* Article 3 - Figure 4: Gravitational-wave echoes for a thin plane wall.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script based on the article equations
   and original figure PDF geometry.
   Open in Mathematica and evaluate, or use Get["Article_3_Figure_4_Mathematica.wl"].
   Evaluating returns an editable Graphics object. No packages needed. *)

article3Figure4=Module[
  {width=356.559,height=148.955,xy,ln,it,font,txt,vert,stealth,axes,ticks,primitives,coupling,reflection,amplitude,echoTime,shift,echoCount,pt,x0,y0,sx,sy,xt,yt,series,n},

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

  coupling[b_] := (Sqrt[2] b^3+4 b^2+8 Sqrt[2] b+8)/(4 (Sqrt[2] b+1));
  (* Exact reflection coefficient from eq. R; echoes separated by 2L/c.
     Plot time is in units L/c; the second series is offset by .45. *)
  reflection[b_] := (coupling[b]-1)/(coupling[b]+1);
  amplitude[n_,b_] := reflection[b]^n;
  echoTime[n_] := 2 n;
  shift=.45;echoCount=16;
  x0=48.98714;y0=114.108;sx=8.34315;sy=101.7058;
  pt[t_,a_] := {x0+sx t,y0-sy a};
  xt=ticks[Range[0,30,5],Function[z,x0+sx z]];
  yt={{y0,"0"},{y0-sy/2,"0.5"},{y0-sy,"1"}};
  series[b_,offset_,col_] := {
    {col,AbsoluteThickness[.79701],Table[ln[{pt[echoTime[n]+offset,0],pt[echoTime[n]+offset,amplitude[n,b]]}],{n,0,echoCount-1}]},
    {col,EdgeForm[None],Table[Disk[xy[pt[echoTime[n]+offset,amplitude[n,b]]],1.2952],{n,0,echoCount-1}]}};
  primitives={
    axes[40.644,114.108,307.625,.199,xt,yt,
      Row[{"time, in units of ",it["L/c"]}],vert["relative amplitude",{7.8,57.154}]],
    series[10,0,Red],series[2,shift,Blue],
    {Red,EdgeForm[None],Disk[xy[{325.052,8.636}],1.2952]},
    {Blue,EdgeForm[None],Disk[xy[{325.052,21.127}],1.2952]},
    txt[Row[{"10",it["c"]}],{343.6,8.5}],
    txt[Row[{"2",it["c"]}],{343.6,20.99}]
  };

  Graphics[primitives,PlotRange->{{0,width},{0,height}},
    PlotRangePadding->None,ImagePadding->0,PlotRangeClipping->False,
    ImageSize->{width,height},AspectRatio->height/width,Background->White]
];

(* Optional vector PDF export:
Export["Article_3_Figure_4_Mathematica.pdf",article3Figure4,"PDF"];
*)
article3Figure4
