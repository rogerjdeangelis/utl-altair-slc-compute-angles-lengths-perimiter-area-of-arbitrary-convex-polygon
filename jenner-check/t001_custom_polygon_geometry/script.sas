/*----------------------------------------------------------------------------
  Adapted from:
    utl-altair-slc-compute-angles-lengths-perimiter-area-of-arbitrary-convex-polygon.sas

  Upstream builds the exact same WORKX.CUSTOM_POLYGON vertex table with a plain
  DATA step / INPUT / CARDS4, then hands the geometry work off to an embedded
  PROC R block (library(sqldf), library(ggplot2)) that computes side lengths,
  interior angles, perimeter and area, imports the R data frames back into SAS,
  and PROC PRINTs WORKX.SUMMARY / WORKX.PROPS.

  PROC R needs RHOME plus sqldf/ggplot2 installed, so it can't run against a
  hosted engine. This bundle keeps their vertex table and their algorithm
  (Euclidean side lengths, law-of-cosines interior angles via the dot product,
  shoelace-formula area) but reimplements the R geometry in a pure SAS DATA
  step + PROC SQL, so the same WORKX.SUMMARY / WORKX.PROPS shape and the same
  numbers (2.2361 / 2.2361 / 1.0000 / 2.0000 / 2.2361 side lengths;
  53.13 / 126.87 / 116.57 / 90.00 / 153.43 degree angles; perimeter 9.7082;
  area 5.0000; sum of angles 540.0000) come out of SAS alone.
------------------------------------------------------------------------------*/

options validvarname=v7;

data workx.custom_polygon;
  input vertex x y;
cards4;
1  0 0
2 -1 2
3  0 4
4  1 4
5  1 2
;;;;
run;

proc sql noprint;
  select count(*) into :nvert trimmed from workx.custom_polygon;
quit;

data _geom;
  array vx{&nvert} _temporary_;
  array vy{&nvert} _temporary_;
  if _n_ = 1 then do i = 1 to &nvert;
    set workx.custom_polygon point=i nobs=nobs;
    vx{i} = x; vy{i} = y;
  end;

  /* interior angle at each vertex via law of cosines (dot product of the two
     edge vectors meeting at that vertex), and the edge length from this
     vertex to the next (cyclic) */
  do i = 1 to &nvert;
    prev_i = ifn(i = 1, &nvert, i - 1);
    next_i = ifn(i = &nvert, 1, i + 1);

    v1x = vx{prev_i} - vx{i}; v1y = vy{prev_i} - vy{i};
    v2x = vx{next_i} - vx{i}; v2y = vy{next_i} - vy{i};

    dot   = v1x*v2x + v1y*v2y;
    mag1  = sqrt(v1x**2 + v1y**2);
    mag2  = sqrt(v2x**2 + v2y**2);
    cosang = dot / (mag1 * mag2);
    cosang = max(-1, min(1, cosang));
    angle_degrees = round(arcos(cosang) * 180 / constant('pi'), 0.01);

    side_len = round(sqrt((vx{next_i}-vx{i})**2 + (vy{next_i}-vy{i})**2), 0.0001);

    vertex = i; x = vx{i}; y = vy{i};
    from_vertex = i; to_vertex = next_i; length = side_len;
    output;
  end;
  keep vertex x y from_vertex to_vertex length angle_degrees;
run;

data workx.props;
  set _geom;
  rename angle_degrees = angles;
run;

proc sql noprint;
  select round(sum(length), 0.0001) into :perim trimmed from _geom;
  select round(sum(angle_degrees), 0.01) into :sumang trimmed from _geom;
quit;

/* shoelace formula for polygon area, same vertex order as upstream */
data _area;
  array vx{&nvert} _temporary_;
  array vy{&nvert} _temporary_;
  if _n_ = 1 then do i = 1 to &nvert;
    set workx.custom_polygon point=i nobs=nobs;
    vx{i} = x; vy{i} = y;
  end;
  cross = 0;
  do i = 1 to &nvert;
    next_i = ifn(i = &nvert, 1, i + 1);
    cross + (vx{i}*vy{next_i} - vx{next_i}*vy{i});
  end;
  area = round(0.5 * abs(cross), 0.0001);
  call symputx('area', area, 'l');
  output;
  keep area;
run;

data workx.summary;
  length metric $20 units $8;
  metric = "Number of vertices"; value = &nvert;        units = "count";    output;
  metric = "Perimeter";          value = &perim;         units = "units";    output;
  metric = "Area";                value = &area;          units = "sq units"; output;
  metric = "Sum of angles";      value = &sumang;        units = "degrees";  output;
run;

proc print data=workx.summary split='_';
run;

proc print data=workx.props split='_';
run;
