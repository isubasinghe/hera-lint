# Example Hera workflow for testing the linter

# Step 1: generates output parameter "result_a"
step1(name="generate_a", outputs=["result_a"])

# Step 2: uses "result_a" (valid) and generates "result_b"
step2(name="process", inputs=["result_a"], outputs=["result_b"])

# Step 3: uses "result_b" (valid)
step3(name="consume", inputs=["result_b"])

# Step 4: ERROR - uses "undefined_param" which was never output
step4(name="bad_step", inputs=["undefined_param"])

# Step 5: uses "result_a" and "result_b" (both valid)
step5(name="combine", inputs=["result_a", "result_b"], outputs=["final"])
