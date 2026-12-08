# Every scoreboard operation on the same two inputs (param_0, param_1).
# Division by zero is covered in tests/sim_regress/.
scoreboard players operation $o_add vars = param_0 vars
scoreboard players operation $o_add vars += param_1 vars
scoreboard players operation $o_sub vars = param_0 vars
scoreboard players operation $o_sub vars -= param_1 vars
scoreboard players operation $o_mul vars = param_0 vars
scoreboard players operation $o_mul vars *= param_1 vars
scoreboard players operation $o_div vars = param_0 vars
execute unless score param_1 vars matches 0 run scoreboard players operation $o_div vars /= param_1 vars
scoreboard players operation $o_mod vars = param_0 vars
execute unless score param_1 vars matches 0 run scoreboard players operation $o_mod vars %= param_1 vars
scoreboard players operation $o_min vars = param_0 vars
scoreboard players operation $o_min vars < param_1 vars
scoreboard players operation $o_max vars = param_0 vars
scoreboard players operation $o_max vars > param_1 vars
scoreboard players operation $o_addi vars = param_0 vars
scoreboard players add $o_addi vars 2147483647
scoreboard players operation $o_remi vars = param_0 vars
scoreboard players remove $o_remi vars -2147483648
