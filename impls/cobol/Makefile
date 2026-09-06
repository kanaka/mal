STEPS = step0_repl step1_read_print step2_eval step3_env step4_if_fn_do step5_tco step6_file step7_quote step8_macros step9_try stepA_mal

SOURCES = $(foreach s,$(STEPS),$(s).cob)
TARGETS = $(foreach s,$(STEPS),$(s))
COPYBOOKS = env.cpy eval.cpy printer.cpy reader.cpy types.cpy

all: $(TARGETS)

step%: step%.cob $(COPYBOOKS)
	cobc -x -free -o $@ $<

clean:
	rm -f $(TARGETS)

.PHONY: all clean
