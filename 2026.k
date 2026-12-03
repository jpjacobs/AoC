/ Amber solutions of AoC 2026
\l amber.k
\l sys.k

/ read input verb. Adjust path as needed; expects files named 2026xx.txt
i:{0: "/data/data/com.termux/files/home/aoc/data26/2026",(,/$10 10\x),".txt"}
sol:(0#0)!0#(::) /solution dict. sol's should be monad, taking raw input.

/ day 1: Dusty Shed
/  note: far faster to stay in char, and do eval after selection
/ sol[1]:{(*/.')'-3 3#\:(!g)@<. g:#'=x}
sol[1]:{(*/.')'-3 3#\:<#'=x} /shortest; <dict yields keys sorting vals
/ sol[1]:{(*/.'$)'-3 3#\:<#'=`$x} / initially slower; faster on subseq runs.

/ day 2: Fulminating Farmland
/ dat=*i;    p1: fold mod addition lookup in c   ; p2: order input to maximise distance; apply r to both input and rearranged input.   
sol[2]:{x:*x;r:{*(,0){x+1+6!-1+y-x}/y?x}[;c:"roygbv"];t:(*c),|1_c;r'(x;x@<t?x)}

/ day 3: Foggy forest
/ TODO: Could make faster by avoiding checks, and count instead.
/ s=square corners;u updates s to next size;r rotates for part 2 (excluding straight); start from 1x1 squares; update; count repeat till no more squares.
sol[3]:{h:#x;w:#*x;l:"#"=,/x;s:4#,!h*w;u:{[x;h;w]n:(0 1,w+0 1)+' x;n@\:&(=/(n@1;x@1)div'w)&(h*w)>n@3}[;h;w];r:{[x;m]x(,/+\:)'m*\:1+!-1+--/x[0 1;0]}[;(1,w,-w,1)];c::0 0;{0<#*x}{[x;u;r;l]n:u x;c+:(+/&/l@)'(n;r n);:n}[;u;r;l]/s;+\c}

/ run: if x is empty; run all; else, run specified.
run:{{sol[x]i x}'$[0=#x;! sol;x]}
/ visualise requested days: vis 1 (single) or vis "" (all); times exec+load
vis:{x:$[0=#x;!sol;isat x;,x;x];res:([]day:x;result:run x;ms:2 round {0.1*system"t:10 run ",$x}'x;len:(#$)'sol[x]); `0:"AoC 2026";show res; `0: "Timing";barh ((res`day)!res`ms)}
run@*|!sol
