`default_nettype none

module Top (input wire        clk_25mhz,
	    output wire       wifi_gpio0,
            output wire [7:0] led,
	    input wire        wifi_gpio16 // RX
            );

   // Tie gpio0 high, this keeps the board from rebooting
   assign wifi_gpio0 = 1'b1;

   wire clk_100mhz;
   pll u_pll(
       .clkin_25mhz(clk_25mhz),
       .clk_100mhz(clk_100mhz));

   // A reset line that goes low after 16 ticks
   reg [2:0] reset_cnt = 0;
   wire      reset = ~reset_cnt[2];
   always @(posedge clk_25mhz)
     if (reset) reset_cnt <= reset_cnt + 1;

  topEntity u_topEntity
    (.CLK_100MHZ(clk_100mhz),
     .RESET(reset),
     .RX(wifi_gpio16),
     .MORSE(led[0])
     );

endmodule
