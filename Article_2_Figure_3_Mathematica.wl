(* ::Package:: *)
(* Article 2 - Figure 3: Spatial profile of the superluminal wake.
   Dr. Said Belahbib.
   Self-contained Wolfram Language script based on the article equations
   and the original figure PDF geometry.
   Open in Mathematica and evaluate, or use Get["Article_2_Figure_3_Mathematica.wl"].
   Evaluating returns an editable Graphics object. No packages needed. *)

article2Figure3=Module[
  {width=383.504,height=184.724,xy,ln,it,txt,stealth,primitives,beta,psi,alphaMax,useSmoothedProfile,sigma,profile,xs,ys,meshPoints,meshColors,triangles,idx,colour,plotPoint,barPoint,barPoints,barTriangles,barColors,barN,i,j,alpha},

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


  (* Dimensionless coordinates x=-xi/L (positive along motion),
     y=s/L signed across the path. Original: L=1 and v=2c. *)
  beta=2;psi=ArcSin[1/beta];alphaMax=90;
  (* The PDF mesh is reproduced by sigma(z)=Max[0,z-2].
     Appendix equation uses the smooth softplus sigma instead.
     Change to True to plot that published analytic profile. *)
  useSmoothedProfile=False;
  sigma[z_?NumericQ] := If[useSmoothedProfile,
    Log[1+Exp[4(z-2)]]/4, Max[0,z-2]];
  profile[x_?NumericQ,y_?NumericQ] := Module[{s,q,p},
    s=Sqrt[y^2+.01];q=-x-s Cot[psi];p=-x+s Cot[psi];
    alphaMax*(1+Tanh[4(q-.5)])/(2 Sqrt[(1+sigma[q]) (1+sigma[p])])];
  (* Exact PDF colour stops: white -> pale blue -> blue -> dark blue. *)
  colour[z_?NumericQ] := Blend[{White,RGBColor[.75,.75,1],
     RGBColor[.45,.45,1],RGBColor[0,0,.85]},Clip[z,{0,1}]];
  plotPoint[x_,y_] := xy[{.199+(x+15)*323.6726/17,92.368-y*170.59659/10}];
  (* Original PDF uses a 70 by 61 lattice with interpolated shading. *)
  xs=N[Subdivide[-15,2,69]];ys=N[Subdivide[-5,5,60]];
  meshPoints=Flatten[Table[plotPoint[x,y],{y,ys},{x,xs}],1];
  meshColors=Flatten[Table[colour[profile[x,y]/alphaMax],{y,ys},{x,xs}],1];
  idx[i_,j_] := (j-1)*Length[xs]+i;
  triangles=Flatten[Table[
    {{idx[i,j],idx[i+1,j],idx[i,j+1]},
     {idx[i+1,j],idx[i+1,j+1],idx[i,j+1]}},
    {j,1,Length[ys]-1},{i,1,Length[xs]-1}],2];
  (* The color bar is a separate vector mesh, with identical range 0-90 degrees. *)
  barN=90;
  barPoint[x_,a_] := xy[{x,177.655-a*170.58443/90}];
  barPoints=Flatten[Table[{barPoint[332.571,a],barPoint[346.744,a]},{a,0,barN}],1];
  barTriangles=Flatten[Table[{{2i+1,2i+2,2i+3},{2i+2,2i+4,2i+3}},{i,0,barN-1}],1];
  barColors=Flatten[Table[{colour[N[a/90]],colour[N[a/90]]},{a,0,barN}],1];
  primitives={
    {EdgeForm[None],GraphicsComplex[meshPoints,Polygon[triangles],VertexColors->meshColors]},
    {Black,AbsoluteThickness[.3985],AbsoluteDashing[{2.98883,2.98883}],
      Line[{plotPoint[0,0],plotPoint[-5 Cot[psi],5]}],
      Line[{plotPoint[0,0],plotPoint[-5 Cot[psi],-5]}]},
    {Red,EdgeForm[None],Disk[plotPoint[-1,0],2.1918]},
    txt["traveller",{266.777,109.689},Red],
    {Black,AbsoluteThickness[.79701],ln[{{289.60,92.368},{319.36,92.368}}],
      AbsoluteThickness[.6376],ln[{{317.8,90.29},{319.74,92.368},{317.8,94.44}}]},
    txt[it["v"],{301.989,88.334}],
    {Black,AbsoluteThickness[.3985],FaceForm[None],
      ln[{{.199,177.666},{323.872,177.666},{323.872,7.069},{.199,7.069},{.199,177.666}}]},
    {EdgeForm[None],GraphicsComplex[barPoints,Polygon[barTriangles],VertexColors->barColors]},
    {Black,AbsoluteThickness[.3985],ln[{{332.571,7.071},{346.744,7.071},{346.744,177.655},{332.571,177.655},{332.571,7.071}}]},
    {GrayLevel[.5],AbsoluteThickness[.19925],
      Table[Line[{barPoint[332.571,a],barPoint[336.823,a]}],{a,0,90,30}],
      Table[Line[{barPoint[346.744,a],barPoint[342.492,a]}],{a,0,90,30}]},
    Table[txt[ToString[a],{350.579,181.09-a*56.86147/30}],{a,0,90,30}],
    Text[Rotate[Style[Row[{it["\[Alpha]"]," (\[Degree])"}],
       FontFamily->"Latin Modern Roman",FontSize->10.9091],Pi/2],xy[{374.3,92.36}]]
  };

  Graphics[primitives,PlotRange->{{0,width},{0,height}},
   PlotRangePadding->None,ImagePadding->0,PlotRangeClipping->False,
   ImageSize->{width,height},AspectRatio->height/width,Background->White]
];

(* Optional vector PDF export:
Export["Article_2_Figure_3_Mathematica.pdf",article2Figure3,"PDF"];
*)
article2Figure3
