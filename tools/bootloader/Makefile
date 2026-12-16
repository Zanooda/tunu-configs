SDK ?=
OUT ?= build
CROSS ?= arm-none-eabi-
CPU := -mcpu=cortex-m4 -mthumb -mfloat-abi=hard -mfpu=fpv4-sp-d16

.PHONY: all
all: $(OUT)/inventory.bin

$(OUT)/inventory.bin: inventory.c $(SDK)/vesc_c_if.h $(SDK)/link.ld
	mkdir -p "$(OUT)"
	$(CROSS)gcc $(CPU) -Os -Wall -Wextra -Werror -fpic -std=gnu99 -I$(SDK) -DIS_VESC_LIB \
		-fomit-frame-pointer -falign-functions=16 -ffunction-sections -fdata-sections \
		-c $< -o "$(OUT)/inventory.o"
	$(CROSS)gcc $(CPU) -nostartfiles -static -Wl,--gc-sections,--undefined=init \
		-T$(SDK)/link.ld "$(OUT)/inventory.o" -o "$(OUT)/inventory.elf"
	$(CROSS)objcopy -O binary --gap-fill 0 "$(OUT)/inventory.elf" "$@"
