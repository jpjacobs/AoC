NB. AoC, 2026
{{
if. -. fexist '~addons/general/jaoc' do.
  install'github:jpjacobs/general_jaoc'
  echo 'installed general/jaoc; go set up COOKIE.txt'
end.
}}''
load'general/jaoc'
1!:44 jpath '~AoC/' NB. Set ~AoC in ~config/folders.cfg
'data26/'setup_aoc_ 2026 NB. Setup this year
NB. Notes:
NB.  - This file uses jaoc for download/upload/day organisation
NB.  - Each part of each day solves the entire problem, from the problem text up.
NB.  - The solution don't depend on any library; sometimes plot or viewmat used for visualisation.
NB.  - Recommended settings for vim: sw=2 ts=2 et fdm=marker foldmarker={{,}}

NB. Spin up threads up to # of cores & set boxdraw to ASCII (for Android)
0&T.@0^:(0>._1+([: {. 8&T.)-1&T.) ''
boxdraw_j_ 1 NB. set ascii boxes as others ugly on Android

NB. Daily solutions:
1 day {{ NB. Dusty Shed
  par =: ".;._2 
  p1 =: [: */ 3 {. (~.\:#/.~)@par
  p2 =: [: */ 3 {. (~./:#/.~)@par
  0
}}

2 day {{ NB. Fulminating Farmland
  c =: 'roygbv' NB. order of fields
  p1=: 0 ]F..(] + 6&|&.<:@:-) c i. }: NB. fold dif with some mod.
  p2=: [: p1 (/: (|.1|.c)&i.) NB. first sort into optimal order, then p1
  0
}}

3 day {{ NB. Foggy Forest
  par=: ];._2
  NB. Part one: how many squares have trees at 4 corners;
  NB. all would be +/*:i.$par io''=924490
  NB. Part 2: also "rotated" squares; keep squares as is, define addrot for getting all rotations.
  p =: {{
    'h w'=.$y[l=.,y  NB. Dimensions and linearised field
    NB. Optim of p1 doesn't work as starting corner differs between rots.
    sqc=. 4#,:i. h*w NB. init list of square corners, size 1x1
    NB. TODO try other ordering too (corners=col/squares is rows)
    NB. update squares to next bigger size: add offsets+filter outside
    NB.     filt bot right in & top right remains on same row.
    NB. prob could make faster by counting to mask instead of verifying.
    upd =. ((]#"1~((h*w)>{:@])*.=&(w <.@:%~ 1&{)) (0 1,w,w+1) +])
    addrot =. ]`(([:,/+/)"1 ((,-@|.)1,w) */ [:i.[:-~/2{.{."1)@.(x-1)
    ct=. 0 NB. start count at 0
    while. {:$sqc=. upd sqc do.
      ct=.ct++/'#'*./@:=l{~addrot sqc NB. count squares, all vert have tree.
    end.
  }}
  p1=: 1 p par
  p2=: 2 p par
  0
}}
run 3
NB. echo 'To run day 1-12, execute:',LF2,'   run >:i.12'
NB. vim: ts=2 sw=2 et fdm=marker foldmarker={{,}}
