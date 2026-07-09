library ieee; use ieee.std_logic_1164.all; use ieee.numeric_std.all;
entity tb_probe is end entity;
architecture sim of tb_probe is
  signal clk : std_logic := '0';
  signal rst : std_logic := '1';
  signal instr_word, data_rd_data, code_rd_data : unsigned(7 downto 0) := (others=>'0');
  signal code_rd_addr, irq_vector : unsigned(15 downto 0) := (others=>'0');
  signal data_rd_addr, data_wr_addr, data_wr_data : unsigned(7 downto 0);
  signal data_wr_en, stall, irq_pending : std_logic := '0';
  type rom_t is array(0 to 15) of unsigned(7 downto 0);
  constant rom : rom_t := (0 => x"74", 1 => x"42", others => x"00");  -- MOV A,#0x42
begin
  dut: entity work.mcs51_cpu port map (
    sys=>clk, rst=>rst, instr_word=>instr_word, data_rd_data=>data_rd_data,
    code_rd_data=>code_rd_data, stall=>stall, irq_pending=>irq_pending, irq_vector=>irq_vector,
    code_rd_addr=>code_rd_addr, data_rd_addr=>data_rd_addr, data_wr_en=>data_wr_en,
    data_wr_addr=>data_wr_addr, data_wr_data=>data_wr_data);
  clk <= not clk after 5 ns;
  rst <= '0' after 12 ns;
  instr_word   <= rom(to_integer(code_rd_addr))   when to_integer(code_rd_addr)   < 16 else x"00";
  code_rd_data <= rom(to_integer(code_rd_addr)+1) when to_integer(code_rd_addr)+1 < 16 else x"00";
  process
    alias core is << signal dut.cpu_core : unsigned(79 downto 0) >>;
  begin
    wait for 200 ns;
    report "A = 0x" & to_hstring(core(79 downto 72)) & "  PC = " & integer'image(to_integer(core(31 downto 16)));
    assert core(79 downto 72) = x"42" report "FAIL: A /= 0x42" severity error;
    std.env.stop;
  end process;
end architecture;
