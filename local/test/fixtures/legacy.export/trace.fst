$date
  ...
$end
$version
  Hardcaml
$end
$comment
  Hardware design in ocaml
$end
$timescale 1ns $end
$scope module inputs $end
$var wire 1 ! clock $end
$var wire 1 " reset $end
$var wire 1 # tick $end
$var wire 1 $ rst_in $end
$var wire 8 & di $end
$var wire 1 ' ready $end
$var wire 1 ( int_req $end
$var wire 1 ) hold $end
$upscope $end
$scope module outputs $end
$var wire 16 * a $end
$var wire 8 + dout $end
$var wire 1 , dout_en $end
$var wire 1 - sync $end
$var wire 1 . dbin $end
$var wire 1 / wr_n $end
$var wire 1 0 wait_ $end
$var wire 1 1 hlda $end
$var wire 1 2 inte $end
$var wire 1 3 sample $end
$var wire 8 4 acc $end
$var wire 16 5 bc $end
$var wire 16 6 de $end
$var wire 16 7 hl $end
$var wire 16 8 sp $end
$var wire 16 9 pc $end
$var wire 16 : wz $end
$var wire 1 ; z $end
$var wire 1 < s $end
$var wire 1 = p $end
$var wire 1 > c $end
$var wire 1 ? ac $end
$var wire 3 @ tstate $end
$var wire 3 A cycle $end
$var wire 1 B accept $end
$var wire 8 C opcode $end
$var wire 1 D memr_n $end
$var wire 1 E memw_n $end
$var wire 1 F ior_n $end
$var wire 1 G iow_n $end
$var wire 1 H inta_n $end
$var wire 1 I m1 $end
$var wire 1 J stack_cyc $end
$var wire 1 K halt_ack $end
$var wire 1 L bus_en $end
$upscope $end
$scope module various $end
$upscope $end
$enddefinitions $end
$dumpvars
x!
x"
x#
x$
bxxxxxxxx &
x'
x(
x)
bxxxxxxxxxxxxxxxx *
bxxxxxxxx +
x,
x-
x.
x/
x0
x1
x2
x3
bxxxxxxxx 4
bxxxxxxxxxxxxxxxx 5
bxxxxxxxxxxxxxxxx 6
bxxxxxxxxxxxxxxxx 7
bxxxxxxxxxxxxxxxx 8
bxxxxxxxxxxxxxxxx 9
bxxxxxxxxxxxxxxxx :
x;
x<
x=
x>
x?
bxxx @
bxxx A
xB
bxxxxxxxx C
xD
xE
xF
xG
xH
xI
xJ
xK
xL
$end
#0
0!
1"
0#
0$
b00000000 &
0'
0(
0)
b0000000000000000 *
b00000000 +
0,
0-
0.
0/
00
01
02
03
b00000000 4
b0000000000000000 5
b0000000000000000 6
b0000000000000000 7
b0000000000000000 8
b0000000000000000 9
b0000000000000000 :
0;
0<
0=
0>
0?
b000 @
b000 A
0B
b00000000 C
0D
0E
0F
0G
0H
0I
0J
0K
0L
#10
1!
0"
1#
1$
1'
1/
13
1D
1E
1F
1G
1H
1L
#15
0!
#20
1!
0"
#25
0!
#30
1!
0"
#35
0!
#40
1!
0"
#45
0!
#50
1!
0"
0$
#55
0!
#60
1!
0"
b10100010 +
1,
1-
b001 @
#65
0!
#70
1!
0"
b00111110 &
b00000000 +
0,
0-
1.
b0000000000000001 9
b010 @
0D
1I
#75
0!
#80
1!
0"
0.
b100 @
1B
b00111110 C
1D
#85
0!
#90
1!
0"
b101 @
0B
#95
0!
#100
1!
0"
b0000000000000001 *
b10000010 +
1,
1-
b001 @
b001 A
#105
0!
#110
1!
0"
b00101010 &
b00000000 +
0,
0-
1.
b0000000000000010 9
b010 @
0D
0I
#115
0!
#120
1!
0"
0.
b100 @
1B
1D
#125
0!
#130
1!
0"
b0000000000000010 *
b10100010 +
1,
1-
b00101010 4
b001 @
b000 A
0B
#135
0!
#140
1!
0"
b00110010 &
b00000000 +
0,
0-
1.
b0000000000000011 9
b010 @
0D
1I
#145
0!
#150
1!
0"
0.
b100 @
1B
b00110010 C
1D
#155
0!
#160
1!
0"
b101 @
0B
#165
0!
#170
1!
0"
b0000000000000011 *
b10000010 +
1,
1-
b001 @
b001 A
#175
0!
#180
1!
0"
b00000000 &
b00000000 +
0,
0-
1.
b0000000000000100 9
b010 @
0D
0I
#185
0!
#190
1!
0"
0.
b100 @
1B
1D
#195
0!
#200
1!
0"
b0000000000000100 *
b10000010 +
1,
1-
b001 @
b010 A
0B
#205
0!
#210
1!
0"
b00100000 &
b00000000 +
0,
0-
1.
b0000000000000101 9
b010 @
0D
#215
0!
#220
1!
0"
0.
b100 @
1B
1D
#225
0!
#230
1!
0"
b0010000000000000 *
1,
1-
b0010000000000000 :
b001 @
b011 A
0B
#235
0!
#240
1!
0"
b00101010 +
0-
b010 @
#245
0!
#250
1!
0"
0/
b100 @
1B
0E
#255
0!
#260
1!
0"
b0000000000000101 *
b10100010 +
1-
1/
b001 @
b000 A
0B
1E
#265
0!
#270
1!
0"
b01110110 &
b00000000 +
0,
0-
1.
b0000000000000110 9
b010 @
0D
1I
#275
0!
#280
1!
0"
0.
b100 @
1B
b01110110 C
1D
#285
0!
#290
1!
0"
b101 @
0B
#295
0!
#300
1!
0"
b0000000000000110 *
b10001010 +
1,
1-
b001 @
b001 A
#305
0!
#310
1!
0"
b00000000 +
0,
0-
b010 @
0I
1K
#315
0!
#320
1!
0"
10
b110 @
1B
#325
0!
#330
1!
0"
0B
#335
0!
#340
1!
0"
#345
0!
