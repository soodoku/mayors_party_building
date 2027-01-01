#!/bin/sh
set -eu
shasum -a 256 -c evidence/sources.sha256
pdftoppm -f 1 -singlefile -r 144 -x 162 -y 362 -W 896 -H 258 -png data/1.pdf evidence/abstract
pdftoppm -f 5 -singlefile -r 144 -x 112 -y 216 -W 982 -H 586 -png data/0.pdf evidence/recruitment
pdftoppm -f 13 -singlefile -r 144 -x 128 -y 1050 -W 966 -H 104 -png data/1.pdf evidence/figure7
pdftoppm -f 19 -singlefile -r 144 -x 112 -y 858 -W 982 -H 246 -png data/0.pdf evidence/winning
pdftoppm -f 20 -singlefile -r 144 -x 134 -y 640 -W 984 -H 256 -png data/0.pdf evidence/donations
pdftoppm -f 20 -singlefile -r 144 -x 136 -y 1134 -W 982 -H 288 -png data/0.pdf evidence/transfers
pdftoppm -f 21 -singlefile -r 144 -x 110 -y 1144 -W 988 -H 214 -png data/0.pdf evidence/deputies
pdftoppm -f 9 -singlefile -r 144 -x 618 -y 760 -W 486 -H 112 -png data/1.pdf evidence/average
pdftoppm -f 15 -singlefile -r 144 -x 114 -y 932 -W 980 -H 346 -png data/0.pdf evidence/panel
pdftoppm -f 7 -singlefile -r 144 -x 110 -y 770 -W 990 -H 156 -png data/0.pdf evidence/balance
pdftoppm -f 5 -singlefile -r 144 -x 620 -y 1284 -W 480 -H 132 -png data/1.pdf evidence/early_exit
pdftoppm -f 10 -singlefile -r 144 -x 590 -y 1060 -W 486 -H 188 -png data/1.pdf evidence/comparison
