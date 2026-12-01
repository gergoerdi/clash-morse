module Top(
           input wire        CLK100MHZ,
           input wire        CPU_RESETN,
           input wire        UART_TXD_IN,
           output wire [7:0] LED
           );

   topEntity u_topEntity
     (.CLK_100MHZ(CLK100MHZ),
      .RESET(~CPU_RESETN),
      .RX(UART_TXD_IN),
      .MORSE(LED[0])
      );

endmodule
