module pla_6510 (
    input  wire [15:0] addr,
    input  wire        rw,       // 1 = Read, 0 = Write
    input  wire [2:0]  p_out,    // Effective bits [2:0] = {CHAREN, HIRAM, LORAM}
    output reg         cs_ram,
    output reg         cs_basic,
    output reg         cs_kernal,
    output reg         cs_char,
    output reg         cs_io
);
    wire loram  = p_out[0];
    wire hiram  = p_out[1];
    wire charen = p_out[2];

    always @(*) begin
        cs_ram    = 1'b0;
        cs_basic  = 1'b0;
        cs_kernal = 1'b0;
        cs_char   = 1'b0;
        cs_io     = 1'b0;

        // Writes ALWAYS go to underlying RAM (except active $D000-$DFFF I/O)
        if (!rw) begin
            if ((addr[15:12] == 4'hD) && charen && (loram || hiram))
                cs_io  = 1'b1;
            else
                cs_ram = 1'b1;
        end else begin
            case (addr[15:12])
                4'hA, 4'hB: begin
                    if (loram && hiram) cs_basic = 1'b1;
                    else                cs_ram   = 1'b1;
                end
                4'hD: begin
                    if (!loram && !hiram)      cs_ram  = 1'b1;
                    else if (charen)           cs_io   = 1'b1;
                    else                       cs_char = 1'b1;
                end
                4'hE, 4'hF: begin
                    if (hiram) cs_kernal = 1'b1;
                    else       cs_ram    = 1'b1;
                end
                default: cs_ram = 1'b1;
            endcase
        end
    end
endmodule
