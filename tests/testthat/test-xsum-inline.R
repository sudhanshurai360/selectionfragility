# Exact-sum checks that never skip (parity/PARITY.md 8.7.5). WRITTEN BY parity/tools/make_inline_tests.py
# from parity/fixtures/primitives.json; do not edit by hand. The records keep R CMD check and CRAN (which
# run without parity/) testing the primitives; the hand-written checks below cover the pass counter, the
# certified early exit's schedule and bracket, NA/NaN handling, and two run-time tripwires. Records are
# hex strings in Python's float.hex() form, which as.numeric() reads exactly (R on arm64, where long double
# is double, reads 0x1pK for K <= -1024 as 0, so subnormals use the 0x0.<hex>p-1022 form).

hx <- function(s) as.numeric(s)
# Bit-for-bit equality; a NaN result only needs to be NaN (a NaN's sign bit is not portable).
same <- function(a, b) if (is.nan(b)) is.nan(a) else identical(a, b, num.eq = FALSE)

sum_records <- list(
  list(family = "cancellation", x = c("0x1.5ac7ba0b82f17p-680", "-0x1.25a8eedb1f6e1p-639", "-0x1.f22b295f6eea3p-656", "0x1.28c2b4c4d9c5bp-730", "0x1.7953c1addddffp-652", "0x1.25a8eedb1f6e1p-639", "0x1.d3ffce416a5d8p-730", "-0x1.5ac7ba0b82f17p-680", "0x1.f22b295f6eea3p-656", "-0x1.7953c1addddffp-652"), s = "0x1.7e6141832211ap-729"),
  list(family = "cancellation", x = c("0x1.a13534ab8d58cp-646", "-0x1.420bb6dabbf99p-636", "0x1.420bb6dabbf99p-636", "-0x1.a13534ab8d58cp-646"), s = "0x0.0p+0"),
  list(family = "cancellation", x = c("-0x1.11fd37f107198p+647", "0x1.6b68ce28dddbep+654", "-0x1.6b68ce28dddbep+654", "0x1.11fd37f107198p+647"), s = "0x0.0p+0"),
  list(family = "empty", x = character(0), s = "0x0.0p+0"),
  list(family = "exponent_range", x = c("-0x1.b6fde6d931613p+536", "-0x1.98c585a119c17p-726", "-0x1.3d4b71a2a694dp+610", "0x1.5563a88b4a019p-328", "-0x1.e9838653f9196p+158", "-0x1.d0f0556d2986cp+82", "0x0.17c379dd908f2p-1022", "0x1.d7741a922d134p+410", "0x1.72d9300686f8ep-232", "0x1.335a7d3086e98p+734", "0x1.eab1a046f58fdp-699", "0x1.3c1e6c594c2d4p-577", "0x1.855ef7e1436cbp+511", "-0x1.ace0eb22b4d81p-974", "0x1.9a64b7d05b9ccp+574"), s = "0x1.335a7d3086e98p+734"),
  list(family = "exponent_range", x = c("0x1.ae65faf039ff7p+464", "0x1.ec34682bdba7bp-339", "0x1.87aa3d17b0505p+184", "0x1.5cf4184bce93ep-499", "0x1.41d5f4c0eb39ep+548", "0x1.13dbf5a9bc385p-134", "0x1.a3bcf6c2c976cp-934", "0x1.b40e917ddfe0dp+685", "0x1.43d8d902fa9fdp+543", "0x1.60464f39a67c2p+550", "0x1.6e499cc3de5e7p+230", "-0x1.d74795eb93777p-181", "0x1.983c73271769bp+311", "0x1.b886184306ea3p-814", "0x1.ba66b0a795489p+659", "-0x1.cf9e1e4deccf5p+460", "0x1.80d446bf38fcdp+363"), s = "0x1.b40e91ec798d0p+685"),
  list(family = "exponent_range", x = c("-0x1.07b2867c7794ep-824", "-0x1.5c5f82bf8ade1p+37", "0x1.6086ef7cde633p-425", "-0x1.a29e670e39a80p-619", "-0x0.0000000000022p-1022", "-0x1.94a75126158b6p+666", "0x1.674dac6efc245p-156", "-0x1.42200c20500b6p+828", "0x1.e501f6ed04ab9p+820", "0x1.6b785d3bf2f3fp-20", "0x1.34d6339948edfp-174", "-0x1.b6ee43b1c4752p-573", "0x1.d96c1af88d1c3p+919", "0x1.b1159d646a2abp-186", "0x1.3190a6388fcd7p-690", "-0x1.2e1491c2f17dbp-555", "0x1.b60117d9297d6p-392", "0x1.47da41f2d80bap+756", "0x1.15e07284bc758p-710", "0x1.7dbb08411f864p+531", "-0x1.08134821154d8p-988"), s = "0x1.d96c1af88d1c3p+919"),
  list(family = "half_ulp_ties", x = c("0x1.e2c80765bb17dp-862", "0x1.0000000000000p-915", "0x1.0000000000000p-985"), s = "0x1.e2c80765bb17ep-862"),
  list(family = "half_ulp_ties", x = c("0x1.84dfea73e0ca6p-67", "0x1.0000000000000p-120", "-0x1.0000000000000p-190"), s = "0x1.84dfea73e0ca6p-67"),
  list(family = "half_ulp_ties", x = c("0x1.1a72bc401ff27p-218", "0x1.0000000000000p-271", "0x1.0000000000000p-341"), s = "0x1.1a72bc401ff28p-218"),
  list(family = "subnormal", x = c("-0x0.5f1225e152f48p-1022", "0x0.41e798003ddedp-1022", "-0x0.a255b513f1c3dp-1022", "-0x0.8a90bdcb256c6p-1022", "-0x0.d66ad70f15cc7p-1022", "0x0.2b91ff38a1e7ap-1022"), s = "-0x1.f4e9d896a02abp-1022"),
  list(family = "subnormal", x = c("0x1.385908c7d5a5ep-1000", "0x1.e1ea33c6746eep-1002", "-0x1.8ca2272d4d607p-1002", "-0x1.230f103eeaaa4p-999", "0x1.7048ab7e1d7a2p-1000", "0x0.4c91f7d3f8d79p-1022", "-0x0.bee8b6675be8ep-1022", "0x0.60ac0b7e43ac6p-1022", "-0x0.fd3dcf1df9a63p-1022", "0x0.b960dc71d3614p-1022", "0x0.b2849e1260d96p-1022"), s = "0x1.df5661896dc18p-1002"),
  list(family = "subnormal", x = c("0x0.33ed59610abd6p-1022"), s = "0x0.33ed59610abd6p-1022"),
  list(family = "signed_zero", x = c("-0x0.0p+0"), s = "0x0.0p+0"),
  list(family = "signed_zero", x = c("-0x0.0p+0", "-0x0.0p+0"), s = "0x0.0p+0"),
  list(family = "signed_zero", x = c("-0x0.0p+0", "-0x0.0p+0", "-0x0.0p+0"), s = "0x0.0p+0"),
  list(family = "lengths", x = c("-0x1.05ff8a75c1b29p+13"), s = "-0x1.05ff8a75c1b29p+13"),
  list(family = "lengths", x = c("0x1.0f716083037d1p-16", "-0x1.0cbc0d55a7e04p+34"), s = "-0x1.0cbc0d55a7e00p+34"),
  list(family = "lengths", x = c("0x1.15610e297ed27p-32", "-0x1.fc057ce57de66p-7", "0x1.48960b24fbe7ep+37"), s = "0x1.48960b24fbc82p+37"),
  list(family = "rescale_trigger", x = c("0x1.9b243d8b755e4p+1018"), s = "0x1.9b243d8b755e4p+1018"),
  list(family = "rescale_trigger", x = c("0x1.352f3f79a42c9p+1018", "0x1.5507ecab3267dp+1017"), s = "0x1.dfb335cf3d608p+1018"),
  list(family = "rescale_trigger", x = c("0x1.73cae7f90bd75p+1017", "0x1.d2ae91a215112p+1016", "-0x1.8efd23d959330p+1016"), s = "0x1.95a39edd69c66p+1017"),
  list(family = "non_finite", x = c("nan"), s = "nan"),
  list(family = "non_finite", x = c("0x1.0000000000000p+0", "nan", "inf"), s = "nan"),
  list(family = "non_finite", x = c("inf", "-inf"), s = "nan"),
  list(family = "rescale_trigger_boundary", x = c("0x1.0000000000000p+1019", "-0x1.0000000000000p+1019", "0x0.0000000000001p-1022"), s = "0x0.0000000000001p-1022"),
  list(family = "rescale_trigger_boundary", x = c("0x1.0000000000000p+1020", "-0x1.0000000000000p+1020", "0x0.0000000000001p-1022"), s = "0x0.0p+0"),
  list(family = "rescale_trigger_boundary", x = c("0x1.0000000000000p+1019", "-0x1.0000000000000p+1019", "0x0.0000000000001p-1022", "0x0.0p+0", "0x0.0p+0", "0x0.0p+0"), s = "0x0.0000000000001p-1022"),
  list(family = "rescale_trigger", x = c("0x1.c39242a218379p+1019", "-0x1.c39242a218379p+1019", "0x1.f44dd4e8c1c07p-965"), s = "0x1.f44dd4e8c1c00p-965"),
  list(family = "rescale_trigger", x = c("0x1.10065d606eb04p+1018", "-0x1.10065d606eb04p+1018", "0x1.e7f043e6e97f8p-991"), s = "0x1.e7f043e6e97f8p-991"),
  list(family = "half_ulp_ties", x = c("0x1.237e003448378p+767", "0x1.0000000000000p+714", "0x1.0000000000000p+644"), s = "0x1.237e003448379p+767"),
  list(family = "cert_exit_midpoint", x = c("0x1.0000000000001p+60", "0x1.0000000000000p+7", "-0x1.8000000000000p-35", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40", "0x1.0000000000000p-40"), s = "0x1.0000000000002p+60"),
  list(family = "same_sign_near_max", x = c("-0x1.0000000000000p+92", "-0x1.ffffea025e9f7p+91", "-0x1.ffffe4819c2fbp+91", "-0x1.fffff99f0e9ccp+91", "-0x1.fffffa4c4a1d2p+91", "-0x1.fffff0ad68e5ap+91", "-0x1.fffff74f267cfp+91", "-0x1.fffff470a7e51p+91", "-0x1.fffff741b48a0p+91", "-0x1.fffff5b72b8c6p+91", "-0x1.fffffdccc1489p+91", "-0x1.fffff9c98dcdbp+91", "-0x1.ffffef32a5109p+91", "-0x1.ffffea8109bbap+91", "-0x1.ffffec87de2f8p+91", "-0x1.ffffe90416467p+91", "-0x1.ffffe576d193cp+91", "-0x1.ffffe30140742p+91", "-0x1.ffffe99436f5dp+91", "-0x1.ffffec0b7c396p+91", "-0x1.ffffebad84285p+91", "-0x1.fffff8e254496p+91", "-0x1.fffff73b09a84p+91", "-0x1.fffff4ecc2121p+91", "-0x1.ffffe386e630dp+91", "-0x1.fffff554daed2p+91", "-0x1.ffffe2c758a46p+91", "-0x1.ffffe0c9960afp+91", "-0x1.fffffc33b8539p+91", "-0x1.ffffe27117447p+91", "-0x1.fffff6f83b54fp+91", "-0x1.fffff5d47870ap+91", "-0x1.fffff23ffc95ap+91", "-0x1.fffff6c643779p+91", "-0x1.ffffe106fc55cp+91", "-0x1.fffffc2d76a62p+91", "-0x1.ffffee5b88e0ap+91", "-0x1.fffff1c705f54p+91", "-0x1.fffff35d977adp+91", "-0x1.fffff98ff9008p+91", "-0x1.fffffad5b8ba3p+91", "-0x1.fffffe1a8e6dfp+91", "-0x1.fffff8da6f0afp+91", "-0x1.ffffec25edf22p+91", "-0x1.fffff2f7569e9p+91", "-0x1.ffffe6b4510b5p+91", "-0x1.fffff1e3cac5fp+91", "-0x1.ffffe62b31f4fp+91", "-0x1.fffff31c20e92p+91", "-0x1.fffffb5644f77p+91", "-0x1.fffffffb135a9p+91", "-0x1.fffff8b004193p+91", "-0x1.ffffe4a695941p+91", "-0x1.ffffe84760e67p+91", "-0x1.ffffec630dca1p+91", "-0x1.fffff7ef3dfb9p+91", "-0x1.fffff1a5ce32cp+91", "-0x1.fffff17c8aa65p+91", "-0x1.fffffbfc5f83ap+91", "-0x1.fffff3211e9e7p+91", "-0x1.ffffe2e879fcep+91", "-0x1.ffffefd9576e6p+91", "-0x1.ffffe604da318p+91", "-0x1.fffff0a85e3fdp+91", "-0x1.ffffef6612a67p+91", "-0x1.fffffb1244969p+91", "-0x1.ffffe6e2a331cp+91", "-0x1.ffffe25f4dca2p+91", "-0x1.ffffeddddadbep+91", "-0x1.ffffe52de2c85p+91", "-0x1.fffff4cb29ba2p+91", "-0x1.ffffe0c163f39p+91", "-0x1.ffffeb4daa908p+91", "-0x1.fffffaf239cd3p+91", "-0x1.ffffeade01f44p+91", "-0x1.fffff9fbc903bp+91", "-0x1.fffffd476241ap+91", "-0x1.ffffec676af96p+91", "-0x1.fffff2a53d50cp+91", "-0x1.fffff2cb65f88p+91", "-0x1.ffffeeda28710p+91", "-0x1.ffffe2056d243p+91", "-0x1.ffffec30ef30dp+91", "-0x1.ffffec89f5d01p+91", "-0x1.fffff94322944p+91", "-0x1.ffffeee82c4b9p+91", "-0x1.fffff04723059p+91", "-0x1.ffffe7d45d28dp+91", "-0x1.ffffeb5339f0bp+91", "-0x1.ffffe3b896a7ep+91", "-0x1.ffffea087041bp+91", "-0x1.fffff7ed5cb7ap+91", "-0x1.fffffd12efbb3p+91", "-0x1.ffffe78718ee8p+91", "-0x1.ffffe0c7e721bp+91", "-0x1.ffffef2cdf139p+91", "-0x1.ffffe46d5e53ap+91", "-0x1.ffffed178b426p+91", "-0x1.ffffe2298f8ccp+91", "-0x1.fffff6e4d5990p+91", "-0x1.fffff977ace0fp+91", "-0x1.ffffe7bc1c7e0p+91", "-0x1.fffffbcf9901fp+91", "-0x1.ffffed46e3cf2p+91", "-0x1.fffff49bcadf7p+91", "-0x1.fffff4409e54cp+91", "-0x1.fffff14e3a980p+91", "-0x1.ffffe5b0e4043p+91", "-0x1.ffffe41f46d1bp+91", "-0x1.ffffe88e6b121p+91", "-0x1.ffffe5382af73p+91", "-0x1.fffffb8c8d0ffp+91", "-0x1.ffffe21258d57p+91", "-0x1.ffffe3235eac3p+91", "-0x1.fffffff7e9b40p+91", "-0x1.fffff98b8478ap+91", "-0x1.ffffe5b07a78fp+91", "-0x1.ffffeb153672ep+91", "-0x1.ffffed65b4011p+91", "-0x1.fffffcc30b370p+91", "-0x1.ffffe131b977dp+91", "-0x1.ffffe738272d6p+91", "-0x1.ffffea01bef8ep+91", "-0x1.fffff310df8cdp+91", "-0x1.ffffe2f0b7987p+91", "-0x1.ffffe073359dep+91", "-0x1.fffff56509ddcp+91", "-0x1.fffffc97d9272p+91", "-0x1.fffffbc56d881p+91", "-0x1.ffffe20f6934ap+91", "-0x1.fffffbaf50f00p+91", "-0x1.fffffb2a8a377p+91", "-0x1.ffffe53f59abfp+91", "-0x1.ffffef4e0d981p+91", "-0x1.ffffe4e14f68dp+91", "-0x1.fffffa705fa6cp+91", "-0x1.ffffe4802ba07p+91", "-0x1.fffff24635e4fp+91", "-0x1.fffff1ecd3074p+91", "-0x1.fffff1d3e7fe9p+91", "-0x1.ffffeb2f4ee09p+91", "-0x1.ffffeca61f2cdp+91", "-0x1.ffffe978944b5p+91", "-0x1.ffffe1b1a9027p+91", "-0x1.ffffefa5d550bp+91", "-0x1.ffffeee7390fbp+91", "-0x1.ffffeb4f957d4p+91", "-0x1.ffffe8b208f30p+91", "-0x1.fffff0f332c7bp+91", "-0x1.fffff863edef0p+91", "-0x1.fffff67fe6e9bp+91", "-0x1.ffffe205368f1p+91", "-0x1.ffffe01d9f3bdp+91", "-0x1.ffffeb82b74a1p+91", "-0x1.ffffe2c690062p+91", "-0x1.fffff5663a0a5p+91", "-0x1.ffffea24c328dp+91", "-0x1.ffffede8bc0d1p+91", "-0x1.ffffe3b62397ap+91", "-0x1.ffffea5479829p+91", "-0x1.ffffe289f2a72p+91", "-0x1.ffffebcdab8c3p+91", "-0x1.ffffe4366f8d2p+91", "-0x1.ffffe58556976p+91", "-0x1.fffff8b5fec22p+91", "-0x1.ffffe32b129e7p+91", "-0x1.fffff8557f2fbp+91", "-0x1.fffff4b066084p+91", "-0x1.fffff571a713cp+91", "-0x1.ffffe82bcc532p+91", "-0x1.fffff0f94d2b5p+91", "-0x1.ffffedb6ab4d8p+91", "-0x1.fffff69007cf1p+91", "-0x1.ffffe9d7932abp+91", "-0x1.fffff93a1072fp+91", "-0x1.fffff865a4a8fp+91", "-0x1.fffff9068abb4p+91", "-0x1.ffffedeb19964p+91", "-0x1.ffffe1f5688a4p+91", "-0x1.ffffe76a93be9p+91", "-0x1.ffffe691adaebp+91", "-0x1.ffffea51e4d10p+91", "-0x1.ffffeb1b60615p+91", "-0x1.fffff5004d0d5p+91", "-0x1.fffff02edbe75p+91", "-0x1.fffffbf552f4ep+91", "-0x1.ffffeac61640fp+91", "-0x1.fffffa89d9b43p+91", "-0x1.ffffebb0ac444p+91", "-0x1.ffffefac8e105p+91", "-0x1.ffffe59be92c0p+91", "-0x1.ffffe6e714611p+91"), s = "-0x1.7ffff32b6290ap+99")
)
pass_records <- list(
  list(family = "cert_exit_midpoint", x = c("-0x1.495c922b73749p-63", "-0x1.0fd5b1a80747cp-140", "-0x1.6737151e880e0p-97", "0x1.cce0225f8602ep-127", "0x1.914809d66c509p-22", "0x1.3b60e7524f900p-46", "-0x1.c90eeab21a135p-73", "0x1.761a6ede86bbfp-96", "-0x1.cf70247ff19bfp-163", "0x1.8261a4ae029b6p-41", "-0x1.0f1508653f2b9p-122", "-0x1.86b0a60c48634p-113", "0x1.022357d3a5f93p-69", "0x1.782eee1b1b57bp-132", "0x1.ce27af0a36204p-145", "0x1.19892eb049bd2p-103", "0x1.0d954f2350169p-86", "0x1.dc006762356b3p-72", "-0x1.3d21cfe50e3a3p-82", "-0x1.bbc343d5675eep-146", "0x1.3fc7dbf0f2c88p-136", "-0x1.84879df2de8dap-77", "0x1.27a73a298a882p-156", "0x1.e14f3f966583dp-144", "-0x1.dd52b41dcdfcep-90", "0x1.4d08cd3040ef2p-135", "-0x1.56100f9a41107p-44", "-0x1.dea5f1485ea31p-108", "0x1.f27c80e8a351dp-107", "0x1.2dfd3618b6eddp-29", "-0x1.5ad65e49bb693p-134", "-0x1.6a371b0d5bc2dp-151", "0x1.1b19eb5b67623p-139", "-0x1.2604b8f9a880bp-120", "0x1.48732353a85a2p-45", "0x1.87c65104aad9cp-131", "0x1.653a9ab57be8ap-61", "-0x1.75114a2c4f557p-78", "0x1.86b0a60c48634p-113", "0x1.dea5f1485ea31p-108", "0x1.84879df2de8dap-77", "-0x1.a43c9391bc840p-57", "-0x1.ce27af0a36204p-145", "0x1.3e03339340642p-100", "0x1.5bccde9cf4a7fp-152", "0x1.ba88c03ab033dp-128", "0x1.6b388942e546cp-169", "0x1.016c63ab90d8fp-51", "0x1.b6de6c689ff24p-74", "0x1.a7bf112d11724p-111", "0x1.2ed3d6a1f9755p-47", "0x1.e2a552110a5dbp-162", "-0x1.551da04951fc9p-26", "0x1.ab490fcf08cabp-165", "-0x1.87c65104aad9cp-131", "0x1.7408e1654721dp-60", "-0x1.0392c695318a7p-105", "0x1.59e08cab4dfd7p-116", "-0x1.eb9fc325d239fp-17", "-0x1.253456bd02f4ep-102", "0x1.1a5145eb6122ep-121", "0x1.d95e9c8ec5d5ep-36", "0x1.7a46634bec295p-168", "-0x1.33e82c024c7d6p-155", "0x1.4ee2d75d9a357p-171", "0x1.c7cafac63f059p-55", "-0x1.4a46a6ea88b68p-81", "0x1.2604b8f9a880bp-120", "0x1.6936634b99acfp-133", "0x1.a1e9b889e284ap-21", "0x1.b4713189eb221p-38", "0x1.95c1942eb5448p-94", "-0x1.5bccde9cf4a7fp-152", "0x1.83743fbb45913p-59", "-0x1.4c1cc3f688cefp-117", "-0x1.40ab2184755f0p-154", "-0x1.aa1a39d45d8e9p-147", "-0x1.27a73a298a882p-156", "-0x1.4b316206d0f45p-99", "-0x1.f11b345814762p-89", "-0x1.a7bf112d11724p-111", "0x1.3d21cfe50e3a3p-82", "-0x1.f6a64bf48403ap-161", "0x1.044b41e7bc8b6p-123", "0x1.4df57e2ade424p-153", "-0x1.58eb6945d9f91p-98", "0x1.32345265b1d35p-119", "-0x1.e14f3f966583dp-144", "-0x1.94a2006eaf5c0p-76", "-0x1.6340f00ff302fp-25", "0x1.b33bde2bbb7a7p-20", "0x1.88dcc154871e5p-149", "0x1.0392c695318a7p-105", "-0x1.c687f07109632p-37", "-0x1.3ee537714455ep-118", "-0x1.daaf0a6b2d10bp-54", "0x1.dffa1f8cc856fp-126", "0x1.71fa4184640d4p-24", "0x1.89f3f7881df53p-167", "-0x1.814fcc40c32dcp-23", "-0x1.bcfea6f779b96p-164", "-0x1.3c410bf525cf0p-64", "0x1.bbc343d5675eep-146", "0x1.58eb6945d9f91p-98", "-0x1.17faa94607da8p-67", "-0x1.7a46634bec295p-168", "0x1.18c1a545576c5p-85", "0x1.814fcc40c32dcp-23", "-0x1.ba88c03ab033dp-128", "0x1.99251c02940bdp-148", "0x1.253456bd02f4ep-102", "0x1.33e82c024c7d6p-155", "0x1.478a59ed92247p-27", "0x1.6340f00ff302fp-25", "0x1.eb9fc325d239fp-17", "-0x1.9803216731df4p-130", "-0x1.dc006762356b3p-72", "-0x1.016c63ab90d8fp-51", "0x1.4a46a6ea88b68p-81", "0x1.dd52b41dcdfcep-90", "0x1.9803216731df4p-130", "0x1.cb997ddae3a60p-109", "0x1.efbae22d8ac65p-71", "-0x1.22c6a48988ebdp-48", "-0x1.a5673e4f21701p-75", "-0x1.ee5b89b78e5a5p-53", "0x1.57f6f39de4b2ep-80", "0x1.17343a4e1feddp-49", "0x1.772450017ba80p-114", "-0x1.efbae22d8ac65p-71", "-0x1.730134043e764p-42", "0x1.b94f1b88e785dp-110", "0x1.730134043e764p-42", "0x1.495c922b73749p-63", "-0x1.18c1a545576c5p-85", "0x1.c90eeab21a135p-73", "0x1.643d6baa16732p-43", "-0x1.5cc40e212425cp-170", "0x1.a43c9391bc840p-57", "-0x1.26d5af50151c2p-138", "-0x1.b33bde2bbb7a7p-20", "-0x1.b94f1b88e785dp-110", "-0x1.57f6f39de4b2ep-80", "0x1.ca53c0d7c65bcp-91", "-0x1.4df57e2ade424p-153", "-0x1.2fab0fb4f0fefp-65", "0x1.551da04951fc9p-26", "0x1.b194b1db8d972p+39", "-0x1.32345265b1d35p-119", "0x1.a5673e4f21701p-75", "-0x1.93833880332bbp-58", "-0x1.2ed3d6a1f9755p-47", "0x1.859bbfdf825ddp-95", "-0x1.782eee1b1b57bp-132", "-0x1.330df1de9ba98p-137", "-0x1.23954ced7ad4ep-66", "-0x1.793a49b1b2383p-150", "-0x1.ecfd2a4525119p-35", "0x1.5cc40e212425cp-170", "0x1.3082e1be069ccp-83", "-0x1.e2a552110a5dbp-162", "-0x1.6b388942e546cp-169", "-0x1.8261a4ae029b6p-41", "-0x1.4ee2d75d9a357p-171", "-0x1.1096e3d7fdcebp-158", "-0x1.0c17b50d0b007p-50", "0x1.cf70247ff19bfp-163", "0x1.3c410bf525cf0p-64", "-0x1.ab490fcf08cabp-165", "0x1.3ee537714455ep-118", "0x1.0b59b2c1d7e31p-32", "0x1.330df1de9ba98p-137", "-0x1.59e08cab4dfd7p-116", "0x1.0000000000000p-1013", "0x1.050440574661dp-141", "-0x1.d95e9c8ec5d5ep-36", "-0x1.05bdc240fe140p-159", "0x1.b5a760bf77d3ep-56", "-0x1.315b4d29f06dap-101", "0x1.ecfd2a4525119p-35", "0x1.1096e3d7fdcebp-158", "-0x1.b4713189eb221p-38", "-0x1.3a81618ba4292p-28", "-0x1.0e54e7ae99c0fp-104", "0x1.a8ec3a7bbfffdp-129", "-0x1.f5420c04272aap-143", "-0x1.0b59b2c1d7e31p-32", "-0x1.c7cafac63f059p-55", "-0x1.21f88e9d3effbp-30", "0x1.793a49b1b2383p-150", "0x1.6836617c4f2c3p-115", "0x1.b816552210eafp-92", "0x1.6737151e880e0p-97", "-0x1.1a5145eb6122ep-121", "-0x1.cce0225f8602ep-127", "0x1.0cd63e62dfd26p-68", "-0x1.050440574661dp-141", "0x1.c545cb0fc1020p-19", "-0x1.0d954f2350169p-86", "-0x1.00b5f12e51111p-33", "0x1.418f089e46df5p-172", "0x1.26d5af50151c2p-138", "-0x1.a8ec3a7bbfffdp-129", "0x1.96e1f4512010bp-112", "0x1.0fd5b1a80747cp-140", "-0x1.761a6ede86bbfp-96", "0x1.17faa94607da8p-67", "-0x1.772450017ba80p-114", "0x1.00b5f12e51111p-33", "-0x1.57032b384b055p-62", "-0x1.a692bd509f0a2p-93", "-0x1.71fa4184640d4p-24", "0x1.0c17b50d0b007p-50", "0x1.9a47e4b55777fp-166", "0x1.3a81618ba4292p-28", "-0x1.dffa1f8cc856fp-126", "0x1.2fab0fb4f0fefp-65", "-0x1.6936634b99acfp-133", "-0x1.9a47e4b55777fp-166", "-0x1.0000000000000p-14", "0x1.ee5b89b78e5a5p-53", "-0x1.f3dec8912d622p-125", "-0x1.95c1942eb5448p-94", "0x1.05bdc240fe140p-159", "-0x1.89f3f7881df53p-167", "0x1.92653bd2cc326p-40", "0x1.56100f9a41107p-44", "-0x1.f27c80e8a351dp-107", "-0x1.66387db1ab852p-79", "-0x1.478a59ed92247p-27", "0x1.75114a2c4f557p-78", "-0x1.3fc7dbf0f2c88p-136", "0x1.daaf0a6b2d10bp-54", "-0x1.7408e1654721dp-60", "0x1.315b4d29f06dap-101", "-0x1.48732353a85a2p-45", "-0x1.653a9ab57be8ap-61", "-0x1.ca53c0d7c65bcp-91", "-0x1.b6de6c689ff24p-74", "-0x1.246488312d51bp-84", "-0x1.17343a4e1feddp-49", "0x1.bcfea6f779b96p-164", "-0x1.88dcc154871e5p-149", "-0x1.99251c02940bdp-148", "0x1.0e54e7ae99c0fp-104", "0x1.aa1a39d45d8e9p-147", "-0x1.3e03339340642p-100", "0x1.f6a64bf48403ap-161", "-0x1.a1e9b889e284ap-21", "0x1.166e57f9ab964p-31", "-0x1.0000000000000p-15", "0x1.d80f1d2389140p-18", "-0x1.92653bd2cc326p-40", "-0x1.4d08cd3040ef2p-135", "-0x1.643d6baa16732p-43", "0x1.f5420c04272aap-143", "0x1.246488312d51bp-84", "0x1.c687f07109632p-37", "-0x1.1be31f656de1ap-157", "0x1.f11b345814762p-89", "-0x1.b5a760bf77d3ep-56", "0x1.4c1cc3f688cefp-117", "0x1.f3dec8912d622p-125", "-0x1.3b60e7524f900p-46", "-0x1.3082e1be069ccp-83", "-0x1.19892eb049bd2p-103", "-0x1.914809d66c509p-22", "0x1.1be31f656de1ap-157", "0x1.66387db1ab852p-79", "-0x1.96e1f4512010bp-112", "0x1.21f88e9d3effbp-30", "0x1.4b316206d0f45p-99", "0x1.a692bd509f0a2p-93", "-0x1.d80f1d2389140p-18", "-0x1.83743fbb45913p-59", "0x1.5ad65e49bb693p-134", "-0x1.166e57f9ab964p-31", "-0x1.6836617c4f2c3p-115", "-0x1.022357d3a5f93p-69", "-0x1.02dace02b863fp-87", "-0x1.b816552210eafp-92", "-0x1.1b19eb5b67623p-139", "0x1.57032b384b055p-62", "0x1.93833880332bbp-58", "0x1.40ab2184755f0p-154", "0x1.02dace02b863fp-87", "0x1.6a371b0d5bc2dp-151", "0x1.a312bc81ff11ap-39", "-0x1.0cd63e62dfd26p-68", "-0x1.044b41e7bc8b6p-123", "0x1.22c6a48988ebdp-48", "0x1.0000000000000p-15", "0x1.23954ced7ad4ep-66", "-0x1.cb997ddae3a60p-109", "0x1.94a2006eaf5c0p-76", "-0x1.a312bc81ff11ap-39", "-0x1.2dfd3618b6eddp-29", "0x1.0f1508653f2b9p-122", "-0x1.c545cb0fc1020p-19", "-0x1.859bbfdf825ddp-95"), s = "0x1.b194b1db8d972p+39", k = 7L),
  list(family = "rescale_trigger", x = c("0x1.9b243d8b755e4p+1018"), s = "0x1.9b243d8b755e4p+1018", k = 2L),
  list(family = "exponent_range", x = c("0x1.fffffffffffffp+1023"), s = "0x1.fffffffffffffp+1023", k = 2L)
)
frexp_records <- list(
  list(m = "0x0.0000000000001p-1022", e = -1073L),
  list(m = "0x1.0000000000000p-1022", e = -1021L),
  list(m = "0x1.0000000000000p+0", e = 1L),
  list(m = "0x1.fffffffffffffp+1022", e = 1023L),
  list(m = "0x1.0000000000000p+1023", e = 1024L),
  list(m = "0x1.fffffffffffffp+1023", e = 1024L)
)
pow2_records <- list(
  list(k = -1074L, p = "0x0.0000000000001p-1022"),
  list(k = -1073L, p = "0x0.0000000000002p-1022"),
  list(k = -1023L, p = "0x0.8000000000000p-1022"),
  list(k = -1022L, p = "0x1.0000000000000p-1022"),
  list(k = -1L, p = "0x1.0000000000000p-1"),
  list(k = 0L, p = "0x1.0000000000000p+0"),
  list(k = 1L, p = "0x1.0000000000000p+1"),
  list(k = 1022L, p = "0x1.0000000000000p+1022"),
  list(k = 1023L, p = "0x1.0000000000000p+1023")
)
step2_records <- list(
  list(kind = "mean", family = "cancellation", x = c("0x1.5ac7ba0b82f17p-680", "-0x1.25a8eedb1f6e1p-639", "-0x1.f22b295f6eea3p-656", "0x1.28c2b4c4d9c5bp-730", "0x1.7953c1addddffp-652", "0x1.25a8eedb1f6e1p-639", "0x1.d3ffce416a5d8p-730", "-0x1.5ac7ba0b82f17p-680", "0x1.f22b295f6eea3p-656", "-0x1.7953c1addddffp-652"), w = character(0), out = c("0x1.31e7679c1b415p-732")),
  list(kind = "var", family = "cancellation", x = c("0x1.5ac7ba0b82f17p-680", "-0x1.25a8eedb1f6e1p-639", "-0x1.f22b295f6eea3p-656", "0x1.28c2b4c4d9c5bp-730", "0x1.7953c1addddffp-652", "0x1.25a8eedb1f6e1p-639", "0x1.d3ffce416a5d8p-730", "-0x1.5ac7ba0b82f17p-680", "0x1.f22b295f6eea3p-656", "-0x1.7953c1addddffp-652"), w = character(0), out = c("0x0.0p+0")),
  list(kind = "median", family = "cancellation", x = c("0x1.5ac7ba0b82f17p-680", "-0x1.25a8eedb1f6e1p-639", "-0x1.f22b295f6eea3p-656", "0x1.28c2b4c4d9c5bp-730", "0x1.7953c1addddffp-652", "0x1.25a8eedb1f6e1p-639", "0x1.d3ffce416a5d8p-730", "-0x1.5ac7ba0b82f17p-680", "0x1.f22b295f6eea3p-656", "-0x1.7953c1addddffp-652"), w = character(0), out = c("0x1.7e6141832211ap-730")),
  list(kind = "mean", family = "exponent_range", x = c("0x1.0000000000000p+1023", "-0x1.405c213b95751p+1023", "0x1.cf2ce172ebce9p+1023", "0x1.2f389427886bfp+1022", "0x1.ecc7110eaf30fp+1020", "0x1.520ddeea716ffp+1019", "-0x1.58d8f67add7ffp+1021", "-0x1.48fe80749ef6dp+1023", "0x1.fadb8de3f4b8bp+1022", "-0x1.f4fe2cc47d45fp+1021", "0x1.73fa0e1d0a2ebp+1022"), w = character(0), out = c("inf")),
  list(kind = "var", family = "exponent_range", x = c("0x1.0000000000000p+1023", "-0x1.405c213b95751p+1023", "0x1.cf2ce172ebce9p+1023", "0x1.2f389427886bfp+1022", "0x1.ecc7110eaf30fp+1020", "0x1.520ddeea716ffp+1019", "-0x1.58d8f67add7ffp+1021", "-0x1.48fe80749ef6dp+1023", "0x1.fadb8de3f4b8bp+1022", "-0x1.f4fe2cc47d45fp+1021", "0x1.73fa0e1d0a2ebp+1022"), w = character(0), out = c("inf")),
  list(kind = "median", family = "exponent_range", x = c("0x1.0000000000000p+1023", "-0x1.405c213b95751p+1023", "0x1.cf2ce172ebce9p+1023", "0x1.2f389427886bfp+1022", "0x1.ecc7110eaf30fp+1020", "0x1.520ddeea716ffp+1019", "-0x1.58d8f67add7ffp+1021", "-0x1.48fe80749ef6dp+1023", "0x1.fadb8de3f4b8bp+1022", "-0x1.f4fe2cc47d45fp+1021", "0x1.73fa0e1d0a2ebp+1022"), w = character(0), out = c("0x1.ecc7110eaf30fp+1020")),
  list(kind = "mean", family = "half_ulp_ties", x = c("0x1.e2c80765bb17dp-862", "0x1.0000000000000p-915", "0x1.0000000000000p-985"), w = character(0), out = c("0x1.41daaf9927654p-863")),
  list(kind = "var", family = "half_ulp_ties", x = c("0x1.e2c80765bb17dp-862", "0x1.0000000000000p-915", "0x1.0000000000000p-985"), w = character(0), out = c("0x0.0p+0")),
  list(kind = "median", family = "half_ulp_ties", x = c("0x1.e2c80765bb17dp-862", "0x1.0000000000000p-915", "0x1.0000000000000p-985"), w = character(0), out = c("0x1.0000000000000p-915")),
  list(kind = "mean", family = "subnormal", x = c("-0x0.5f1225e152f48p-1022", "0x0.41e798003ddedp-1022", "-0x0.a255b513f1c3dp-1022", "-0x0.8a90bdcb256c6p-1022", "-0x0.d66ad70f15cc7p-1022", "0x0.2b91ff38a1e7ap-1022"), w = character(0), out = c("-0x0.537c4ec3c55c7p-1022")),
  list(kind = "var", family = "subnormal", x = c("-0x0.5f1225e152f48p-1022", "0x0.41e798003ddedp-1022", "-0x0.a255b513f1c3dp-1022", "-0x0.8a90bdcb256c6p-1022", "-0x0.d66ad70f15cc7p-1022", "0x0.2b91ff38a1e7ap-1022"), w = character(0), out = c("0x0.0p+0")),
  list(kind = "median", family = "subnormal", x = c("-0x0.5f1225e152f48p-1022", "0x0.41e798003ddedp-1022", "-0x0.a255b513f1c3dp-1022", "-0x0.8a90bdcb256c6p-1022", "-0x0.d66ad70f15cc7p-1022", "0x0.2b91ff38a1e7ap-1022"), w = character(0), out = c("-0x0.74d171d63c307p-1022")),
  list(kind = "mean", family = "signed_zero", x = c("-0x0.0p+0"), w = character(0), out = c("0x0.0p+0")),
  list(kind = "median", family = "signed_zero", x = c("-0x0.0p+0"), w = character(0), out = c("0x0.0p+0")),
  list(kind = "var", family = "signed_zero", x = c("-0x0.0p+0", "-0x0.0p+0"), w = character(0), out = c("0x0.0p+0")),
  list(kind = "mean", family = "lengths", x = c("-0x1.05ff8a75c1b29p+13"), w = character(0), out = c("-0x1.05ff8a75c1b29p+13")),
  list(kind = "median", family = "lengths", x = c("-0x1.05ff8a75c1b29p+13"), w = character(0), out = c("-0x1.05ff8a75c1b29p+13")),
  list(kind = "var", family = "lengths", x = c("0x1.0f716083037d1p-16", "-0x1.0cbc0d55a7e04p+34"), w = character(0), out = c("0x1.1a1a460eedfe7p+67")),
  list(kind = "mean", family = "rescale_trigger", x = c("0x1.9b243d8b755e4p+1018"), w = character(0), out = c("0x1.9b243d8b755e4p+1018")),
  list(kind = "median", family = "rescale_trigger", x = c("0x1.9b243d8b755e4p+1018"), w = character(0), out = c("0x1.9b243d8b755e4p+1018")),
  list(kind = "var", family = "rescale_trigger", x = c("0x1.352f3f79a42c9p+1018", "0x1.5507ecab3267dp+1017"), w = character(0), out = c("inf")),
  list(kind = "median", family = "ties", x = c("0x1.0000000000000p+1", "0x1.0000000000000p+1", "-0x1.0000000000000p+0", "-0x1.8000000000000p+1", "0x1.8000000000000p+1", "-0x1.0000000000000p+0", "-0x1.0000000000000p+1"), w = character(0), out = c("-0x1.0000000000000p+0")),
  list(kind = "var", family = "constant_and_tiny", x = c("0x1.0000000000000p+0", "0x1.0000000000000p+0"), w = character(0), out = c("0x0.0p+0")),
  list(kind = "mean", family = "constant_and_tiny", x = c("0x1.0000000000000p+0", "0x1.0000000000000p+0"), w = character(0), out = c("0x1.0000000000000p+0")),
  list(kind = "wmean", family = "cancellation", x = c("0x1.5ac7ba0b82f17p-680", "-0x1.25a8eedb1f6e1p-639", "-0x1.f22b295f6eea3p-656", "0x1.28c2b4c4d9c5bp-730", "0x1.7953c1addddffp-652", "0x1.25a8eedb1f6e1p-639", "0x1.d3ffce416a5d8p-730", "-0x1.5ac7ba0b82f17p-680", "0x1.f22b295f6eea3p-656", "-0x1.7953c1addddffp-652"), w = c("0x1.e47ed93858507p+281", "0x1.ee8c83f30b2cap+5", "0x1.7f95675db5efep-11", "0x1.e6fdda3205d00p-302", "0x1.cdb7ada323915p-13", "0x1.a20754e8fb550p-96", "0x1.090590ce883b2p-479", "0x1.8b918e803802cp+24", "0x1.f5dea0852f838p-92", "0x1.031ed1a4be340p-584"), out = c("0x1.5ac7ba0b82f17p-680")),
  list(kind = "wmean", family = "half_ulp_ties", x = c("0x1.e2c80765bb17dp-862", "0x1.0000000000000p-915", "0x1.0000000000000p-985"), w = c("0x0.000000000030ap-1022", "0x0.0000000001b88p-1022", "0x0.0000000000073p-1022"), out = c("0x1.7a6501e5ac240p-865")),
  list(kind = "wmean", family = "subnormal", x = c("-0x0.5f1225e152f48p-1022", "0x0.41e798003ddedp-1022", "-0x0.a255b513f1c3dp-1022", "-0x0.8a90bdcb256c6p-1022", "-0x0.d66ad70f15cc7p-1022", "0x0.2b91ff38a1e7ap-1022"), w = c("0x0.00000000032f8p-1022", "0x0.000000000368bp-1022", "0x0.000000000011bp-1022", "0x0.0000000002a0dp-1022", "0x0.0000000003a80p-1022", "0x0.00000000005cfp-1022"), out = c("-0x0.5bc864014c27bp-1022")),
  list(kind = "wmean", family = "signed_zero", x = c("-0x0.0p+0"), w = c("0x0.0000000002a05p-1022"), out = c("0x0.0p+0")),
  list(kind = "wmean", family = "lengths", x = c("-0x1.05ff8a75c1b29p+13"), w = c("0x1.0000000000000p+0"), out = c("-0x1.05ff8a75c1b29p+13")),
  list(kind = "scale_weights", family = "scale_weights", x = character(0), w = c("0x0.0000000000001p-1022", "0x0.0p+0", "0x0.0p+0", "0x0.0000000000001p-1022"), out = c("0x1.0000000000000p+0", "0x0.0p+0", "0x0.0p+0", "0x1.0000000000000p+0"))
)
kstar_records <- list(
  list(family = "kstar_R_equals_tau", la = c("0x0.0p+0", "0x1.d99999999999ap+1", "0x1.8000000000000p+0", "0x0.0p+0", "0x0.0p+0", "0x1.ccccccccccccdp+2", "0x1.c000000000000p+1", "0x1.2cccccccccccdp+3", "0x0.0p+0", "0x1.f333333333333p+2", "0x1.f333333333333p+2"), lb = c("0x1.62b90e4b8de00p-35", "0x1.a000000000000p+2", "0x1.0cccccccccccdp+1", "0x1.7de69f9594600p-35", "-0x1.428f5b2d4b85ep-34", "0x1.0cccccccccccdp+3", "0x1.9333333333333p+2", "0x1.4000000000000p+3", "-0x1.1232c705e0600p-39", "0x1.f333333333333p+2", "0x1.f333333333333p+2"), w = c("0x1.8000000000000p+0", "0x1.8000000000000p+0", "0x1.0000000000000p+0", "0x1.c000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.4000000000000p+0", "0x1.8000000000000p+0", "0x1.8000000000000p+0", "0x1.c000000000000p+0"), k = 5L, removed = c(2L, 7L, 6L, 8L, 3L)),
  list(family = "kstar_est_straddle_down", la = c("0x1.a000000000000p+2", "0x1.999999999999ap-1", "0x1.ccccccccccccdp+2", "0x0.0p+0", "0x1.6000000000000p+2", "0x1.ecccccccccccdp+2", "0x1.2333333333333p+3", "0x1.4cccccccccccdp+0", "0x1.3000000000000p+3", "0x1.6666666666666p+2"), lb = c("0x1.fcccccccccccdp+3", "-0x1.8000000000000p+1", "0x1.4000000000000p+3", "0x1.c79b7b978d382p+1", "0x1.b333333333333p+2", "0x1.299999999999ap+3", "0x1.24cccccccccccp+4", "0x1.3333333333334p+3", "0x1.7333333333333p+2", "0x1.c333333333333p+3"), w = c("0x1.77a7ec7b88d13p+0", "0x1.9529f02aefb07p+0", "0x1.d3a9c5b1eb8f5p+0", "0x1.0000000000000p+0", "0x1.629f12dda3fe4p+0", "0x1.080f94a77503cp+0", "0x1.a9b0b0d06741bp+0", "0x1.7d54a0446b98dp+0", "0x1.a6da3d6c240a5p+0", "0x1.61bb12d27c556p+0"), k = 4L, removed = c(7L, 1L, 8L, 10L)),
  list(family = "kstar_ties", la = c("0x1.0000000000000p+1", "0x1.0000000000000p+0", "0x1.0000000000000p+1", "0x1.0000000000000p+2", "0x1.0000000000000p+1"), lb = c("0x1.8000000000000p+1", "0x1.0000000000000p+1", "0x1.0000000000000p+1", "0x1.8000000000000p+1", "0x1.0000000000000p+0"), w = c("0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p-1", "0x1.0000000000000p-1"), k = 1L, removed = c(1L)),
  list(family = "kstar_early_exit_equal", la = c("0x1.999999999999ap+1", "0x1.6000000000000p+2", "0x1.8cccccccccccdp+2", "0x1.4cccccccccccdp+2", "0x0.0p+0", "0x1.4000000000000p+1", "0x1.4666666666666p+2", "0x0.0p+0"), lb = c("0x1.6000000000000p+2", "0x1.999999999999ap+1", "0x1.4000000000000p+1", "0x1.4666666666666p+2", "0x1.121bb63194109p-35", "0x1.8cccccccccccdp+2", "0x1.4cccccccccccdp+2", "0x0.0p+0"), w = c("0x1.4000000000000p+0", "0x1.4000000000000p+0", "0x1.4000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.4000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0"), k = 0L, removed = integer(0)),
  list(family = "kstar_early_exit_above", la = c("0x0.0p+0", "0x1.7333333333333p+2", "0x1.acccccccccccdp+2", "0x0.0p+0", "0x1.2cccccccccccdp+2", "0x1.e666666666666p+1", "0x1.1333333333333p+3", "0x1.999999999999ap+0"), lb = c("0x0.0p+0", "0x1.acccccccccccdp+2", "0x1.7333333333333p+2", "0x1.12702778ccda6p-35", "0x1.999999999999ap+0", "0x1.1333333333333p+3", "0x1.e666666666666p+1", "0x1.2cccccccccccdp+2"), w = c("0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0", "0x1.0000000000000p+0"), k = 1L, removed = c(6L)),
  list(family = "kstar_h2_scale", la = c("0x1.ccccccccccccdp+0", "0x1.999999999999ap-4", "0x1.0000000000000p+2", "0x1.999999999999ap-3", "0x1.999999999999ap+0", "0x1.8cccccccccccdp+1", "0x1.ccccccccccccdp-1", "0x1.3333333333333p+0", "0x1.6666666666666p+0", "0x1.f333333333333p+1", "0x1.6666666666666p+0", "0x1.0000000000000p+1"), lb = c("0x1.0000000000000p+1", "0x1.0000000000000p+1", "0x1.e666666666666p+0", "0x1.999999999999ap-3", "0x1.199999999999ap+0", "0x1.ccccccccccccdp-1", "0x1.199999999999ap+0", "0x1.e666666666666p+1", "0x1.3333333333333p-2", "0x1.8cccccccccccdp+1", "0x1.ccccccccccccdp+1", "0x1.f333333333333p+1"), w = c("0x1.4000000000000p+300", "0x1.c000000000000p+300", "0x1.0000000000000p+300", "0x1.8000000000000p+300", "0x1.0000000000000p+300", "0x1.0000000000000p+300", "0x1.4000000000000p+300", "0x1.4000000000000p+300", "0x1.0000000000000p+300", "0x1.0000000000000p+300", "0x1.8000000000000p+300", "0x1.0000000000000p+300"), k = 2L, removed = c(2L, 11L)),
  list(family = "kstar_h2_1e-310", la = c("0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67", "0x1.79ca10c924223p-67"), lb = c("0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65", "0x1.1b578c96db19bp-65"), w = c("0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022", "0x0.012688b70e62bp-1022"), k = 10L, removed = c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L)),
  list(family = "kstar_h2_underflow", la = c("0x1.599999999999ap+1", "0x1.2d9d5d24c02aap+297", "0x1.2d9d5d24c02aap+299", "0x1.922726dbaae39p+299", "0x1.6666666666666p+1", "0x1.f6b0f092959c7p+297", "0x1.5fe2420035871p+300", "0x1.535108c958300p+300", "0x1.2d9d5d24c02aap+297", "0x1.3333333333333p+1"), lb = c("0x1.a666666666666p+1", "0x1.999999999999ap-1", "0x1.3333333333333p+0", "0x1.3333333333333p-2", "0x1.999999999999ap+0", "0x1.2666666666666p+1", "0x1.ccccccccccccdp-1", "0x1.ccccccccccccdp+0", "0x1.999999999999ap+1", "0x1.c000000000000p+1"), w = c("0x1.8000000000000p+300", "0x1.dc4f69aaf869ap-770", "0x1.e8186cf73d1d8p-770", "0x1.d76c4ae90ecd6p-770", "0x1.56fdd21c905aep+300", "0x1.d16d7d407dd32p-760", "0x1.058b4c0a89808p-770", "0x1.8944293b48507p-770", "0x1.c1313b83b3f6ap-760", "0x1.606abeacaf993p+300"), k = 0L, removed = integer(0)),
  list(family = "kstar_realistic", la = c("0x1.8000000000000p+1", "0x1.0000000000000p+1", "-0x1.999999999999ap-3", "0x1.0000000000000p-1", "0x1.999999999999ap+2", "0x1.3333333333333p+0", "0x1.0000000000000p-1", "0x1.6000000000000p+2", "0x1.3333333333333p+2"), lb = c("0x1.8cccccccccccdp+1", "0x1.3333333333333p+0", "0x1.0000000000000p+1", "0x1.ccccccccccccdp-1", "0x1.c666666666666p+2", "0x1.0000000000000p+0", "0x1.999999999999ap-3", "0x1.1333333333333p+2", "0x1.4000000000000p+1"), w = c("0x1.dffb690b94ba5p-1", "0x1.070aa43470103p+0", "0x1.cea1b48ea3329p-1", "0x1.0d28bf9d7cf1fp+0", "0x1.efa2cc3810a8fp-1", "0x1.70c3af2ef7e54p-1", "0x1.ab8a0c46f5bb1p-1", "0x1.04a88aaaf958fp-1", "0x1.0ed7de4d0ea81p-3"), k = 1L, removed = c(3L))
)

test_that("inline sum records match .xsum() bit for bit", {
  for (rec in c(sum_records, pass_records)) {
    expect_true(same(selectionfragility:::.xsum(hx(rec$x)), hx(rec$s)), info = rec$family)
  }
})

test_that("inline exponent and power-of-two records match", {
  for (rec in frexp_records) expect_identical(selectionfragility:::.frexp_e(hx(rec$m)), rec$e, info = rec$m)
  for (rec in pow2_records) expect_true(same(selectionfragility:::.p2(rec$k), hx(rec$p)), info = as.character(rec$k))
})

test_that("the rescaled path and the largest values", {
  big <- selectionfragility:::.p2(1023)
  dmax <- hx("0x1.fffffffffffffp+1023")
  expect_identical(selectionfragility:::.xsum(c(big, 10, -big)), 10)
  expect_identical(selectionfragility:::.xsum(dmax), dmax)
})

test_that("inline records appear in the shared fixture", {
  path <- testthat::test_path("..", "..", "parity", "fixtures", "primitives.json")
  skip_if_not(file.exists(path), "parity fixtures not present")
  recs <- jsonlite::fromJSON(path, simplifyVector = FALSE)$records
  key <- function(kind, a, b) paste(kind, paste(unlist(a), collapse = ","), b, sep = "|")
  have <- vapply(recs, function(r) switch(r$kind,
    sum = key("sum", r$inputs$x, r$expected$s),
    frexp_e = key("frexp_e", r$inputs$m, r$expected$e),
    pow2 = key("pow2", r$inputs$k, r$expected$p),
    ""), "")
  for (rec in c(sum_records, pass_records)) expect_true(key("sum", rec$x, rec$s) %in% have, info = rec$family)
  for (rec in frexp_records) expect_true(key("frexp_e", rec$m, rec$e) %in% have, info = rec$m)
  for (rec in pow2_records) expect_true(key("pow2", rec$k, rec$p) %in% have, info = as.character(rec$k))
  key2 <- function(kind, x, w, out) paste(kind, paste(unlist(x), collapse = ","), paste(unlist(w), collapse = ","),
                                          paste(unlist(out), collapse = ","), sep = "|")
  have2 <- vapply(Filter(function(r) r$kind %in% c("scale_weights", "mean", "var", "median", "wmean"), recs),
                  function(r) key2(r$kind, r$inputs$x, r$inputs$w,
                                   if (r$kind == "scale_weights") r$expected$u else r$expected$v), "")
  for (rec in step2_records) expect_true(key2(rec$kind, rec$x, rec$w, rec$out) %in% have2, info = rec$kind)
  keyk <- function(la, lb, w, k, rm) paste(paste(unlist(la), collapse = ","), paste(unlist(lb), collapse = ","),
                                            paste(unlist(w), collapse = ","), k, paste(unlist(rm), collapse = ","),
                                            sep = "|")
  havek <- vapply(Filter(function(r) r$kind == "kstar", recs),
                  function(r) keyk(r$inputs$la, r$inputs$lb, r$inputs$w, r$expected$k, r$expected$removed), "")
  for (rec in kstar_records) {
    expect_true(keyk(rec$la, rec$lb, rec$w, rec$k, rec$removed - 1L) %in% havek, info = rec$family)
  }
})

test_that("the certified early exit runs on the normative schedule (pass counts)", {
  st <- selectionfragility:::.xsum_state
  xsum <- selectionfragility:::.xsum
  p2 <- selectionfragility:::.p2
  T <- 60000
  w <- numeric(T)
  w[T] <- 1
  r <- hx("0x1.fae147ae147aep-1")  # 0.99, never a typed decimal
  for (i in (T - 1):1) w[i] <- w[i + 1] * r  # an explicit loop, never cumprod or ^
  t <- seq_len(T)
  m1 <- 1 + 1 / 100 + ((7919 * t + 104729 * 1) %% 1009) / 1009 - 0.5
  xsum(m1 * w)
  expect_identical(st$passes, 2L)
  for (n in c(12, 300, 60000)) {
    xsum(c(1, rep(p2(-100), n - 1)))
    expect_identical(st$passes, 1L, info = as.character(n))
  }
  pads <- function(p) unlist(lapply(seq_len(p) - 1L, function(i) c(p2(900 - 60 * i), -p2(900 - 60 * i))))
  for (pk in list(c(2L, 3L), c(3L, 4L), c(4L, 6L), c(7L, 8L))) {  # p = 4 tells "check every pass" apart
    xsum(c(pads(pk[1]), 1, rep(p2(-100), 297)))
    expect_identical(st$passes, pk[2], info = as.character(pk[1]))
  }
  for (rec in pass_records) {  # expected counts from the reference model
    xsum(hx(rec$x))
    expect_identical(st$passes, rec$k, info = rec$family)
  }
})

test_that("the pass counter resets", {
  st <- selectionfragility:::.xsum_state
  xsum <- selectionfragility:::.xsum
  xsum(c(1, 2))
  expect_true(st$passes >= 1L)
  xsum(numeric(0))
  expect_identical(st$passes, 0L)
  xsum(c(1, 2))
  xsum(c(1, NaN))
  expect_identical(st$passes, 0L)
})

test_that("NA wins over NaN in any order, NaN otherwise (8.1)", {
  xsum <- selectionfragility:::.xsum
  expect_identical(xsum(c(NaN, NA)), NA_real_)
  expect_identical(xsum(c(NA, NaN)), NA_real_)
  expect_identical(xsum(c(1, NA)), NA_real_)
  expect_true(is.nan(xsum(c(1, NaN))))
})

test_that("the certified early exit brackets downward", {
  x <- c(1, rep(-selectionfragility:::.p2(-56), 5))
  expect_true(same(selectionfragility:::.xsum(x), hx("0x1.fffffffffffffp-1")))
})

test_that("the rescale-trigger boundary, overflow and infinities", {
  xsum <- selectionfragility:::.xsum
  p2 <- selectionfragility:::.p2
  # a + ceil_log2(m) is exactly 1022: the plain path, which keeps the 2^-1074 bit; n = 3 and n = 6 (n + 2 = 8)
  expect_identical(xsum(c(p2(1019), -p2(1019), p2(-1074))), p2(-1074))
  expect_identical(xsum(c(p2(1019), -p2(1019), p2(-1074), 0, 0, 0)), p2(-1074))
  dmax <- hx("0x1.fffffffffffffp+1023")
  expect_identical(xsum(c(dmax, dmax)), Inf)
  expect_identical(xsum(c(Inf, -1)), Inf)
  expect_identical(xsum(-Inf), -Inf)
})

test_that("Mx at a power-of-two length, and the exponent helper's downward correction", {
  st <- selectionfragility:::.xsum_state
  p2 <- selectionfragility:::.p2
  # n + 2 = 4 is a power of two: Mx = 2, one pass (Mx one too large takes two)
  expect_identical(selectionfragility:::.xsum(c(1, p2(-50))), 1 + p2(-50))
  expect_identical(st$passes, 1L)
  # log2() rounds this value up to 101, so the guess must be corrected downward
  expect_identical(selectionfragility:::.frexp_e(hx("0x1.fffffffffffffp+100")), 101L)
})

test_that(".xsum() and the exponent helper refuse what Python refuses", {
  for (bad in list(NULL, "1", factor("10"), as.Date("2020-01-01"), 1 + 1i, list(1))) {
    expect_error(selectionfragility:::.xsum(bad), class = "selectionfragility_internal_error")
  }
  for (bad in list(0, -1, NaN, Inf, TRUE, "1", c(2, 3))) {
    expect_error(selectionfragility:::.frexp_e(bad), class = "selectionfragility_internal_error")
  }
  expect_identical(selectionfragility:::.xsum(1:3), 6)
  expect_identical(selectionfragility:::.xsum(c(TRUE, TRUE)), 2)
})

test_that("the internal error's text, and the counter on all-zero and non-finite input", {
  err <- tryCatch(selectionfragility:::.p2(2000), error = function(e) e)
  expect_s3_class(err, "selectionfragility_internal_error")
  expect_true(startsWith(conditionMessage(err), "selectionfragility internal error:"))
  st <- selectionfragility:::.xsum_state
  for (x in list(c(0, -0, 0), c(1, NaN), c(Inf, 1), c(Inf, -Inf), -Inf, c(1, NA))) {
    selectionfragility:::.xsum(c(1, 2))
    selectionfragility:::.xsum(x)
    expect_identical(st$passes, 0L)
  }
})

test_that(".msum() matches CPython's math.fsum, including its last partial", {
  msum <- selectionfragility:::.msum
  x <- hx(c("-0x1.0000000000001p-41", "-0x1.0000000000003p-20", "0x1.0000000000003p-20"))
  expect_true(same(msum(x), hx("-0x1.0000000000001p-41")))
  expect_true(same(msum(hx(c("0x1.0000000000000p+0", "0x1.0000000000000p-53", "0x1.0000000000000p-106"))),
                   hx("0x1.0000000000001p+0")))
})

test_that("this file is what parity/tools/make_inline_tests.py writes", {
  md5_path <- testthat::test_path("..", "..", "parity", "tools", "inline_tests.md5")
  skip_if_not(file.exists(md5_path), "parity tools not present")
  me <- testthat::test_path("test-xsum-inline.R")
  bytes <- readBin(me, "raw", file.size(me))
  tf <- tempfile()
  on.exit(unlink(tf))
  writeBin(bytes[bytes != as.raw(13L)], tf)  # line endings do not count
  want <- sub(" .*", "", grep("test-xsum-inline[.]R$", readLines(md5_path), value = TRUE))
  expect_identical(unname(tools::md5sum(tf)), want)
})

test_that(".p2() refuses anything but a whole number in -1074..1023", {
  p2 <- selectionfragility:::.p2
  for (bad in list(1.5, 1024, -1075, NA_real_, NaN, TRUE, "1", c(1, 2))) {
    expect_error(p2(bad), class = "selectionfragility_internal_error")
  }
})

test_that("inline step-2 records match .scale_weights(), .xmean(), .xvar(), .xmedian() and .xwmean()", {
  ns <- asNamespace("selectionfragility")
  for (rec in step2_records) {
    x <- hx(rec$x)
    got <- switch(rec$kind,
      scale_weights = ns$.scale_weights(hx(rec$w)),
      mean = ns$.xmean(x),
      var = ns$.xvar(x),
      median = ns$.xmedian(x),
      wmean = { u <- ns$.scale_weights(hx(rec$w)); ns$.xwmean(x, u, ns$.xsum(u)) })
    want <- hx(rec$out)
    expect_true(length(got) == length(want) && all(mapply(same, got, want)), info = paste(rec$kind, rec$family))
  }
})

test_that("step-2 hand checks", {
  ns <- asNamespace("selectionfragility")
  expect_error(ns$.scale_weights(c(0, -0)), "weights are all zero")
  expect_identical(ns$.scale_weights(c(1, 1, 0)), c(1, 1, 0))
  expect_identical(ns$.xvar(rep(3.7, 5)), 0)
  expect_identical(ns$.xvar(c(1e300, -1e300, 1e300)), Inf)
  expect_true(identical(ns$.xmedian(c(-0, 0)), 0, num.eq = FALSE))
  expect_identical(ns$.xmedian(c(3, 1, 2)), 2)
  for (bad in list(c(NaN, 1), c(Inf, 1), c(NA, 1))) {
    expect_error(ns$.scale_weights(bad), class = "selectionfragility_internal_error")
  }
  # Expected values from the independent reference (parity/tools/primitives_reference.py):
  expect_identical(ns$.scale_weights(c(-4, 1)), c(-1, 0.25))
  expect_identical(ns$.xwmean(c(2, 2), c(1, 1), 4), 1)  # su is used, not recomputed
  expect_identical(ns$.xvar(hx(c("0x1.1c37937e07ffdp+53", "0x1.1c37937e08000p+53"))), 18)
  expect_true(same(ns$.xvar(hx(c("0x1.7ffffffffffffp+1", "0x1.8p+1", "0x1.7fffffffffffep+1", "0x1.7ffffffffffffp+1",
                                 "0x1.8000000000002p+1", "0x1.7fffffffffffdp+1"))), hx("0x1.7bbbbbbbbbbbcp-101")))
  expect_true(same(ns$.xvar(hx(c("0x1.7ffffffffffffp+1", "0x1.7ffffffffffffp+1", "0x1.7fffffffffffdp+1"))),
                   hx("0x1.5555555555556p-102")))
  expect_identical(ns$.xmedian(rep(ns$.p2(-1074), 2)), ns$.p2(-1074))  # (a + b) / 2, not a / 2 + b / 2
  expect_true(same(ns$.xmedian(hx(c("0x1.9d0b6a9p-2", "0x1.52541698p-48"))), hx("0x1.9d0b6a9000055p-3")))
})

test_that("inline kstar records match both cores", {
  ns <- asNamespace("selectionfragility")
  for (rec in kstar_records) {
    la <- hx(rec$la); lb <- hx(rec$lb); w <- hx(rec$w)
    p <- ns$.breakdown_number_core(la, lb, w)
    d <- ns$.decision_breakdown_core(list(a = la, b = lb), w, "a")
    expect_identical(p$k, rec$k, info = rec$family)
    expect_identical(p$removed, rec$removed, info = rec$family)
    expect_identical(d$k, rec$k, info = rec$family)
    expect_identical(d$removed, rec$removed, info = rec$family)
    expect_identical(d$binding_opponent, "b", info = rec$family)
  }
})

test_that("tripwires: gradual underflow and no x87 double rounding", {
  expect_true(selectionfragility:::.p2(-1060) * 0.5 > 0)
  expect_true(1 + (hx("0x1.0000000000000p-53") + hx("0x1.0000000000000p-105")) == 1 + hx("0x1.0000000000000p-52"))
})
