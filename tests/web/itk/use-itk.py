import itk_check

print(itk_check.run()[0], end="")
print("the same as on this computer")

# The comparison itself must notice a difference.
for native in "image 1 2\n", "image 1\n", "median 1 2.1\n", "":
    try:
        itk_check.compare("image 1 2.1\n", native)
    except AssertionError:
        continue
    raise AssertionError(f"no difference seen with {native!r}")

itk_check.test_missing_file()
print("a missing file gives an error")
