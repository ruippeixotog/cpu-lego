// Multi-bit tri-state bus via $tribuf (WIDTH > 1), plus a directly instantiated
// $_AND_ cell: both serialize without port_directions.
module tristate_wide(a, b, sel_a, sel_b, bus, y);
  input [3:0] a;
  input [3:0] b;
  input sel_a;
  input sel_b;
  inout [3:0] bus;
  output [3:0] y;
  $tribuf #(.WIDTH(4)) t1(.A(a), .E(sel_a), .Y(bus));
  $tribuf #(.WIDTH(4)) t2(.A(b), .E(sel_b), .Y(bus));
  assign y = bus;
endmodule

module andgate(a, b, y);
  input a;
  input b;
  output y;
  $_AND_ g1(.A(a), .B(b), .Y(y));
endmodule
