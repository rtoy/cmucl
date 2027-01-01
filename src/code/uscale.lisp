;;;; Shortest and fixed-position digit generation for single-float and
;;;; double-float numbers using unrounded scaling from
;;;;
;;;;   Russ Cox, "Floating-Point Printing and Parsing Can Be Simple And
;;;;   Fast", https://research.swtch.com/fp
;;;;
;;;  Adapted from https://github.com/rsc/fpfmt/bench/uscalec/ftoa.c
;;;;
;;;; which is
;;;;
;;;;   Copyright 2025 The Go Authors. All rights reserved.
;;;;   Use of this source code is governed by a BSD-style license that
;;;;   can be found in the LICENSE file.
;;;;
;;;; That LICENSE file is
;;;;
;;;;   Copyright (c) 2009 The Go Authors. All rights reserved.
;;;;
;;;;   Redistribution and use in source and binary forms, with or without
;;;;   modification, are permitted provided that the following conditions are
;;;;   met:
;;;;
;;;;      * Redistributions of source code must retain the above copyright
;;;;   notice, this list of conditions and the following disclaimer.
;;;;      * Redistributions in binary form must reproduce the above
;;;;   copyright notice, this list of conditions and the following disclaimer
;;;;   in the documentation and/or other materials provided with the
;;;;   distribution.
;;;;      * Neither the name of Google Inc. nor the names of its
;;;;   contributors may be used to endorse or promote products derived from
;;;;   this software without specific prior written permission.
;;;;
;;;;   THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
;;;;   "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
;;;;   LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
;;;;   A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
;;;;   OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;;;   SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
;;;;   LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
;;;;   DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
;;;;   THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;;;;   (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
;;;;   OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.


(in-package "USCALE-PRINTER")

;;; Values from pow10.h

;;; Powers of ten for unrounded scaling, converted from
;;; pow10tab.go in https://github.com/rsc/fpfmt, which is
;;;
;;;   Copyright 2025 The Go Authors. All rights reserved.
;;;   Use of this source code is governed by a BSD-style license that
;;;   can be found in the LICENSE file.
;;;
;;; See the beginning of this file for the license.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +pow10-min+ -348)
  (defconstant +pow10-max+ 347))

(declaim (type (simple-array (unsigned-byte 64) (696 2)) +pow10-tab+))
(defparameter +pow10-tab+
  (make-array '(696 2)
	      :element-type '(unsigned-byte 64)
	      :initial-contents
	      '(
		(#xfa8fd5a0081c0289 #xe8cd3796329f1bac)	; 1e-348
		(#x9c99e58405118196 #xf18042bddfa3714b)	; 1e-347
		(#xc3c05ee50655e1fb #xade0536d578c4d9e)	; 1e-346
		(#xf4b0769e47eb5a79 #x19586848ad6f6106)	; 1e-345
		(#x98ee4a22ecf3188c #x6fd7412d6c659ca3)	; 1e-344
		(#xbf29dcaba82fdeaf #x8bcd1178c77f03cc)	; 1e-343
		(#xeef453d6923bd65b #xeec055d6f95ec4c0)	; 1e-342
		(#x9558b4661b6565f9 #xb53835a65bdb3af8)	; 1e-341
		(#xbaaee17fa23ebf77 #xa286430ff2d209b6)	; 1e-340
		(#xe95a99df8ace6f54 #x0b27d3d3ef868c23)	; 1e-339
		(#x91d8a02bb6c10595 #x86f8e46475b41796)	; 1e-338
		(#xb64ec836a47146fa #x68b71d7d93211d7b)	; 1e-337
		(#xe3e27a444d8d98b8 #x02e4e4dcf7e964da)	; 1e-336
		(#x8e6d8c6ab0787f73 #x01cf0f0a1af1df08)	; 1e-335
		(#xb208ef855c969f50 #x4242d2cca1ae56ca)	; 1e-334
		(#xde8b2b66b3bc4724 #x52d3877fca19ec7d)	; 1e-333
		(#x8b16fb203055ac77 #xb3c434afde5033ce)	; 1e-332
		(#xaddcb9e83c6b1794 #x20b541dbd5e440c2)	; 1e-331
		(#xd953e8624b85dd79 #x28e29252cb5d50f2)	; 1e-330
		(#x87d4713d6f33aa6c #x798d9b73bf1a5297)	; 1e-329
		(#xa9c98d8ccb009507 #x97f10250aee0e73d)	; 1e-328
		(#xd43bf0effdc0ba49 #xfded42e4da99210d)	; 1e-327
		(#x84a57695fe98746e #xfeb449cf089fb4a8)	; 1e-326
		(#xa5ced43b7e3e9189 #xbe615c42cac7a1d2)	; 1e-325
		(#xcf42894a5dce35eb #xadf9b3537d798a46)	; 1e-324
		(#x818995ce7aa0e1b3 #x8cbc10142e6bf66c)	; 1e-323
		(#xa1ebfb4219491a20 #xefeb14193a06f407)	; 1e-322
		(#xca66fa129f9b60a7 #x2be5d91f8888b109)	; 1e-321
		(#xfd00b897478238d1 #x76df4f676aaadd4b)	; 1e-320
		(#x9e20735e8cb16383 #xaa4b91a0a2aaca4f)	; 1e-319
		(#xc5a890362fddbc63 #x14de7608cb557ce2)	; 1e-318
		(#xf712b443bbd52b7c #x5a16138afe2adc1b)	; 1e-317
		(#x9a6bb0aa55653b2e #xb84dcc36dedac991)	; 1e-316
		(#xc1069cd4eabe89f9 #x66613f4496917bf5)	; 1e-315
		(#xf148440a256e2c77 #x3ff98f15bc35daf2)	; 1e-314
		(#x96cd2a865764dbcb #xc7fbf96d95a1a8d7)	; 1e-313
		(#xbc807527ed3e12bd #x39faf7c8fb0a130d)	; 1e-312
		(#xeba09271e88d976c #x0879b5bb39cc97d1)	; 1e-311
		(#x93445b8731587ea4 #x854c1195041fdee2)	; 1e-310
		(#xb8157268fdae9e4d #xa69f15fa4527d69b)	; 1e-309
		(#xe61acf033d1a45e0 #x9046db78d671cc42)	; 1e-308
		(#x8fd0c16206306bac #x5a2c492b86071fa9)	; 1e-307
		(#xb3c4f1ba87bc8697 #x70b75b766788e793)	; 1e-306
		(#xe0b62e2929aba83d #xcce53254016b2178)	; 1e-305
		(#x8c71dcd9ba0b4926 #x600f3f7480e2f4eb)	; 1e-304
		(#xaf8e5410288e1b70 #xf8130f51a11bb226)	; 1e-303
		(#xdb71e91432b1a24b #x3617d32609629eaf)	; 1e-302
		(#x892731ac9faf056f #x41cee3f7c5dda32d)	; 1e-301
		(#xab70fe17c79ac6cb #x92429cf5b7550bf9)	; 1e-300
		(#xd64d3d9db981787e #xf6d34433252a4ef7)	; 1e-299
		(#x85f0468293f0eb4f #xda440a9ff73a715a)	; 1e-298
		(#xa76c582338ed2622 #x50d50d47f5090db1)	; 1e-297
		(#xd1476e2c07286fab #xe50a5099f24b511e)	; 1e-296
		(#x82cca4db847945cb #xaf267260376f12b2)	; 1e-295
		(#xa37fce126597973d #x1af00ef8454ad75f)	; 1e-294
		(#xcc5fc196fefd7d0d #xe1ac12b6569d8d37)	; 1e-293
		(#xff77b1fcbebcdc50 #xda171763ec44f085)	; 1e-292
		(#x9faacf3df73609b2 #x884e6e9e73ab1653)	; 1e-291
		(#xc795830d75038c1e #x2a620a461095dbe8)	; 1e-290
		(#xf97ae3d0d2446f26 #xb4fa8cd794bb52e2)	; 1e-289
		(#x9becce62836ac578 #xb11c9806bcf513cd)	; 1e-288
		(#xc2e801fb244576d6 #xdd63be086c3258c0)	; 1e-287
		(#xf3a20279ed56d48b #x94bcad8a873eeef0)	; 1e-286
		(#x9845418c345644d7 #x7cf5ec7694875556)	; 1e-285
		(#xbe5691ef416bd60d #xdc33679439a92aac)	; 1e-284
		(#xedec366b11c6cb90 #xd340417948137557)	; 1e-283
		(#x94b3a202eb1c3f3a #x840828ebcd0c2956)	; 1e-282
		(#xb9e08a83a5e34f08 #x250a3326c04f33ac)	; 1e-281
		(#xe858ad248f5c22ca #x2e4cbff070630097)	; 1e-280
		(#x91376c36d99995bf #xdceff7f6463de05e)	; 1e-279
		(#xb58547448ffffb2e #x542bf5f3d7cd5875)	; 1e-278
		(#xe2e69915b3fff9fa #xe936f370cdc0ae93)	; 1e-277
		(#x8dd01fad907ffc3c #x51c2582680986d1c)	; 1e-276
		(#xb1442798f49ffb4b #x6632ee3020be8863)	; 1e-275
		(#xdd95317f31c7fa1e #xbfbfa9bc28ee2a7c)	; 1e-274
		(#x8a7d3eef7f1cfc53 #xb7d7ca159994da8d)	; 1e-273
		(#xad1c8eab5ee43b67 #x25cdbc9afffa1130)	; 1e-272
		(#xd863b256369d4a41 #x6f412bc1bff8957d)	; 1e-271
		(#x873e4f75e2224e69 #xa588bb5917fb5d6e)	; 1e-270
		(#xa90de3535aaae203 #x8eeaea2f5dfa34c9)	; 1e-269
		(#xd3515c2831559a84 #xf2a5a4bb3578c1fc)	; 1e-268
		(#x8412d9991ed58092 #x17a786f5016b793d)	; 1e-267
		(#xa5178fff668ae0b7 #x9d9168b241c6578d)	; 1e-266
		(#xce5d73ff402d98e4 #x04f5c2ded237ed70)	; 1e-265
		(#x80fa687f881c7f8f #x831999cb4362f466)	; 1e-264
		(#xa139029f6a239f73 #xe3e0003e143bb17f)	; 1e-263
		(#xc987434744ac874f #x5cd8004d994a9ddf)	; 1e-262
		(#xfbe9141915d7a923 #xb40e0060ff9d4557)	; 1e-261
		(#x9d71ac8fada6c9b6 #x9088c03c9fc24b56)	; 1e-260
		(#xc4ce17b399107c23 #x34aaf04bc7b2de2c)	; 1e-259
		(#xf6019da07f549b2c #x81d5ac5eb99f95b7)	; 1e-258
		(#x99c102844f94e0fc #xd1258bbb3403bd92)	; 1e-257
		(#xc0314325637a193a #x056eeeaa0104acf7)	; 1e-256
		(#xf03d93eebc589f89 #x86caaa548145d835)	; 1e-255
		(#x96267c7535b763b6 #xb43eaa74d0cba721)	; 1e-254
		(#xbbb01b9283253ca3 #x614e551204fe90e9)	; 1e-253
		(#xea9c227723ee8bcc #xb9a1ea56863e3523)	; 1e-252
		(#x92a1958a76751760 #xf405327613e6e136)	; 1e-251
		(#xb749faed14125d37 #x31067f1398e09984)	; 1e-250
		(#xe51c79a85916f485 #x7d481ed87f18bfe5)	; 1e-249
		(#x8f31cc0937ae58d3 #x2e4d13474f6f77ef)	; 1e-248
		(#xb2fe3f0b8599ef08 #x79e05819234b55ea)	; 1e-247
		(#xdfbdcece67006aca #x98586e1f6c1e2b65)	; 1e-246
		(#x8bd6a141006042be #x1f3744d3a392db1f)	; 1e-245
		(#xaecc49914078536e #xa70516088c7791e7)	; 1e-244
		(#xda7f5bf590966849 #x50c65b8aaf957661)	; 1e-243
		(#x888f99797a5e012e #x927bf936adbd69fc)	; 1e-242
		(#xaab37fd7d8f58179 #x371af784592cc47c)	; 1e-241
		(#xd5605fcdcf32e1d7 #x04e1b5656f77f59b)	; 1e-240
		(#x855c3be0a17fcd27 #xa30d115f65aaf980)	; 1e-239
		(#xa6b34ad8c9dfc070 #x0bd055b73f15b7e1)	; 1e-238
		(#xd0601d8efc57b08c #x0ec46b250edb25d9)	; 1e-237
		(#x823c12795db6ce58 #x893ac2f72948f7a7)	; 1e-236
		(#xa2cb1717b52481ee #xab8973b4f39b3591)	; 1e-235
		(#xcb7ddcdda26da269 #x566bd0a2308202f6)	; 1e-234
		(#xfe5d54150b090b03 #x2c06c4cabca283b3)	; 1e-233
		(#x9efa548d26e5a6e2 #x3b843afeb5e59250)	; 1e-232
		(#xc6b8e9b0709f109b #xca6549be635ef6e4)	; 1e-231
		(#xf867241c8cc6d4c1 #x3cfe9c2dfc36b49d)	; 1e-230
		(#x9b407691d7fc44f9 #x861f219cbda230e2)	; 1e-229
		(#xc21094364dfb5637 #x67a6ea03ed0abd1b)	; 1e-228
		(#xf294b943e17a2bc5 #xc190a484e84d6c62)	; 1e-227
		(#x979cf3ca6cec5b5b #x58fa66d3113063bd)	; 1e-226
		(#xbd8430bd08277232 #xaf390087d57c7cac)	; 1e-225
		(#xece53cec4a314ebe #x5b0740a9cadb9bd7)	; 1e-224
		(#x940f4613ae5ed137 #x78e4886a1ec94166)	; 1e-223
		(#xb913179899f68585 #xd71daa84a67b91c0)	; 1e-222
		(#xe757dd7ec07426e6 #xcce51525d01a7630)	; 1e-221
		(#x9096ea6f38489850 #xc00f2d37a21089de)	; 1e-220
		(#xb4bca50b065abe64 #xf012f8858a94ac56)	; 1e-219
		(#xe1ebce4dc7f16dfc #x2c17b6a6ed39d76b)	; 1e-218
		(#x8d3360f09cf6e4be #x9b8ed228544426a3)	; 1e-217
		(#xb080392cc4349ded #x427286b26955304c)	; 1e-216
		(#xdca04777f541c568 #x130f285f03aa7c5f)	; 1e-215
		(#x89e42caaf9491b61 #x0be9793b624a8dbb)	; 1e-214
		(#xac5d37d5b79b623a #xcee3d78a3add312a)	; 1e-213
		(#xd77485cb25823ac8 #x829ccd6cc9947d74)	; 1e-212
		(#x86a8d39ef77164bd #x51a20063fdfcce68)	; 1e-211
		(#xa8530886b54dbdec #x260a807cfd7c0203)	; 1e-210
		(#xd267caa862a12d67 #x2f8d209c3cdb0284)	; 1e-209
		(#x8380dea93da4bc61 #xbdb83461a608e192)	; 1e-208
		(#xa46116538d0deb79 #xad26417a0f8b19f7)	; 1e-207
		(#xcd795be870516657 #x986fd1d8936de074)	; 1e-206
		(#x806bd9714632dff7 #xff45e3275c24ac49)	; 1e-205
		(#xa086cfcd97bf97f4 #x7f175bf1332dd75b)	; 1e-204
		(#xc8a883c0fdaf7df1 #x9edd32ed7ff94d32)	; 1e-203
		(#xfad2a4b13d1b5d6d #x86947fa8dff7a07e)	; 1e-202
		(#x9cc3a6eec6311a64 #x341ccfc98bfac44f)	; 1e-201
		(#xc3f490aa77bd60fd #x412403bbeef97563)	; 1e-200
		(#xf4f1b4d515acb93c #x116d04aaeab7d2bb)	; 1e-199
		(#x991711052d8bf3c6 #x8ae422ead2b2e3b5)	; 1e-198
		(#xbf5cd54678eef0b7 #x2d9d2ba5875f9ca2)	; 1e-197
		(#xef340a98172aace5 #x7904768ee93783cb)	; 1e-196
		(#x9580869f0e7aac0f #x2ba2ca1951c2b25f)	; 1e-195
		(#xbae0a846d2195713 #x768b7c9fa6335ef6)	; 1e-194
		(#xe998d258869facd8 #xd42e5bc78fc036b4)	; 1e-193
		(#x91ff83775423cc07 #x849cf95cb9d82230)	; 1e-192
		(#xb67f6455292cbf09 #xe5c437b3e84e2abd)	; 1e-191
		(#xe41f3d6a7377eecb #xdf3545a0e261b56c)	; 1e-190
		(#x8e938662882af53f #xab814b848d7d1163)	; 1e-189
		(#xb23867fb2a35b28e #x16619e65b0dc55bc)	; 1e-188
		(#xdec681f9f4c31f32 #x9bfa05ff1d136b2b)	; 1e-187
		(#x8b3c113c38f9f37f #x217c43bf722c22fb)	; 1e-186
		(#xae0b158b4738705f #x69db54af4eb72bba)	; 1e-185
		(#xd98ddaee19068c77 #xc45229db2264f6a8)	; 1e-184
		(#x87f8a8d4cfa417ca #x1ab35a28f57f1a29)	; 1e-183
		(#xa9f6d30a038d1dbd #xa16030b332dee0b3)	; 1e-182
		(#xd47487cc8470652c #x89b83cdfff9698e0)	; 1e-181
		(#x84c8d4dfd2c63f3c #xd613260bffbe1f8c)	; 1e-180
		(#xa5fb0a17c777cf0a #x0b97ef8effada76f)	; 1e-179
		(#xcf79cc9db955c2cd #x8e7deb72bf99114b)	; 1e-178
		(#x81ac1fe293d599c0 #x390eb327b7bfaacf)	; 1e-177
		(#xa21727db38cb0030 #x47525ff1a5af9583)	; 1e-176
		(#xca9cf1d206fdc03c #x5926f7ee0f1b7ae3)	; 1e-175
		(#xfd442e4688bd304b #x6f70b5e992e2599c)	; 1e-174
		(#x9e4a9cec15763e2f #x65a671b1fbcd7801)	; 1e-173
		(#xc5dd44271ad3cdbb #xbf100e1e7ac0d602)	; 1e-172
		(#xf7549530e188c129 #x2ed411a619710b83)	; 1e-171
		(#x9a94dd3e8cf578ba #x7d448b07cfe6a731)	; 1e-170
		(#xc13a148e3032d6e8 #x1c95adc9c3e050fe)	; 1e-169
		(#xf18899b1bc3f8ca2 #x23bb193c34d8653e)	; 1e-168
		(#x96f5600f15a7b7e6 #xd654efc5a1073f46)	; 1e-167
		(#xbcb2b812db11a5df #x8bea2bb709490f18)	; 1e-166
		(#xebdf661791d60f57 #xeee4b6a4cb9b52de)	; 1e-165
		(#x936b9fcebb25c996 #x354ef226ff4113cb)	; 1e-164
		(#xb84687c269ef3bfc #xc2a2aeb0bf1158bd)	; 1e-163
		(#xe65829b3046b0afb #xf34b5a5ceed5aeed)	; 1e-162
		(#x8ff71a0fe2c2e6dd #xb80f187a15458d54)	; 1e-161
		(#xb3f4e093db73a094 #xa612de989a96f0a9)	; 1e-160
		(#xe0f218b8d25088b9 #xcf97963ec13cacd3)	; 1e-159
		(#x8c974f7383725574 #xe1bebde738c5ec04)	; 1e-158
		(#xafbd2350644eead0 #x1a2e6d6106f76705)	; 1e-157
		(#xdbac6c247d62a584 #x20ba08b948b540c6)	; 1e-156
		(#x894bc396ce5da773 #x94744573cd71487c)	; 1e-155
		(#xab9eb47c81f51150 #xf99156d0c0cd9a9b)	; 1e-154
		(#xd686619ba27255a3 #x37f5ac84f1010142)	; 1e-153
		(#x8613fd0145877586 #x42f98bd316a0a0c9)	; 1e-152
		(#xa798fc4196e952e8 #xd3b7eec7dc48c8fb)	; 1e-151
		(#xd17f3b51fca3a7a1 #x08a5ea79d35afb3a)	; 1e-150
		(#x82ef85133de648c5 #x6567b28c2418dd04)	; 1e-149
		(#xa3ab66580d5fdaf6 #x3ec19f2f2d1f1445)	; 1e-148
		(#xcc963fee10b7d1b4 #xce7206faf866d957)	; 1e-147
		(#xffbbcfe994e5c620 #x020e88b9b6808fad)	; 1e-146
		(#x9fd561f1fd0f9bd4 #x01491574121059cc)	; 1e-145
		(#xc7caba6e7c5382c9 #x019b5ad11694703f)	; 1e-144
		(#xf9bd690a1b68637c #xc20231855c398c4f)	; 1e-143
		(#x9c1661a651213e2e #xf9415ef359a3f7b1)	; 1e-142
		(#xc31bfa0fe5698db9 #xb791b6b0300cf59d)	; 1e-141
		(#xf3e2f893dec3f127 #xa576245c3c103305)	; 1e-140
		(#x986ddb5c6b3a76b8 #x0769d6b9a58a1fe3)	; 1e-139
		(#xbe89523386091466 #x09444c680eeca7dc)	; 1e-138
		(#xee2ba6c0678b5980 #x8b955f8212a7d1d3)	; 1e-137
		(#x94db483840b717f0 #x573d5bb14ba8e323)	; 1e-136
		(#xba121a4650e4ddec #x6d0cb29d9e931bec)	; 1e-135
		(#xe896a0d7e51e1567 #x884fdf450637e2e8)	; 1e-134
		(#x915e2486ef32cd61 #xf531eb8b23e2edd1)	; 1e-133
		(#xb5b5ada8aaff80b9 #xf27e666decdba945)	; 1e-132
		(#xe3231912d5bf60e7 #xef1e000968129396)	; 1e-131
		(#x8df5efabc5979c90 #x3572c005e10b9c3e)	; 1e-130
		(#xb1736b96b6fd83b4 #x42cf7007594e834d)	; 1e-129
		(#xddd0467c64bce4a1 #x53834c092fa22421)	; 1e-128
		(#x8aa22c0dbef60ee5 #x94320f85bdc55694)	; 1e-127
		(#xad4ab7112eb3929e #x793e93672d36ac39)	; 1e-126
		(#xd89d64d57a607745 #x178e3840f8845748)	; 1e-125
		(#x87625f056c7c4a8c #xeeb8e3289b52b68d)	; 1e-124
		(#xa93af6c6c79b5d2e #x2a671bf2c2276430)	; 1e-123
		(#xd389b4787982347a #xb500e2ef72b13d3c)	; 1e-122
		(#x843610cb4bf160cc #x31208dd5a7aec645)	; 1e-121
		(#xa54394fe1eedb8ff #x3d68b14b119a77d7)	; 1e-120
		(#xce947a3da6a9273f #x8cc2dd9dd60115cd)	; 1e-119
		(#x811ccc668829b888 #xf7f9ca82a5c0ada0)	; 1e-118
		(#xa163ff802a3426a9 #x35f83d234f30d908)	; 1e-117
		(#xc9bcff6034c13053 #x03764c6c22fd0f4a)	; 1e-116
		(#xfc2c3f3841f17c68 #x4453df872bbc531d)	; 1e-115
		(#x9d9ba7832936edc1 #x2ab46bb47b55b3f2)	; 1e-114
		(#xc5029163f384a932 #xf56186a19a2b20ee)	; 1e-113
		(#xf64335bcf065d37e #xb2b9e84a00b5e92a)	; 1e-112
		(#x99ea0196163fa42f #xafb4312e4071b1ba)	; 1e-111
		(#xc06481fb9bcf8d3a #x1ba13d79d08e1e29)	; 1e-110
		(#xf07da27a82c37089 #xa2898cd844b1a5b3)	; 1e-109
		(#x964e858c91ba2656 #xc595f8072aef0790)	; 1e-108
		(#xbbe226efb628afeb #x76fb7608f5aac974)	; 1e-107
		(#xeadab0aba3b2dbe6 #xd4ba538b33157bd1)	; 1e-106
		(#x92c8ae6b464fc970 #xc4f47436ffed6d62)	; 1e-105
		(#xb77ada0617e3bbcc #xf6319144bfe8c8bb)	; 1e-104
		(#xe55990879ddcaabe #x33bdf595efe2faea)	; 1e-103
		(#x8f57fa54c2a9eab7 #x6056b97db5eddcd2)	; 1e-102
		(#xb32df8e9f3546565 #xb86c67dd23695406)	; 1e-101
		(#xdff9772470297ebe #xa68781d46c43a908)	; 1e-100
		(#x8bfbea76c619ef37 #xa814b124c3aa49a5)	; 1e-99
		(#xaefae51477a06b04 #x1219dd6df494dc0e)	; 1e-98
		(#xdab99e59958885c5 #x16a054c971ba1312)	; 1e-97
		(#x88b402f7fd75539c #xee2434fde7144beb)	; 1e-96
		(#xaae103b5fcd2a882 #x29ad423d60d95ee6)	; 1e-95
		(#xd59944a37c0752a3 #xb41892ccb90fb6a0)	; 1e-94
		(#x857fcae62d8493a6 #x908f5bbff3a9d224)	; 1e-93
		(#xa6dfbd9fb8e5b88f #x34b332aff09446ad)	; 1e-92
		(#xd097ad07a71f26b3 #x81dfff5becb95858)	; 1e-91
		(#x825ecc24c8737830 #x712bff9973f3d737)	; 1e-90
		(#xa2f67f2dfa90563c #x8d76ff7fd0f0cd05)	; 1e-89
		(#xcbb41ef979346bcb #xb0d4bf5fc52d0046)	; 1e-88
		(#xfea126b7d78186bd #x1d09ef37b6784057)	; 1e-87
		(#x9f24b832e6b0f437 #xf2263582d20b2836)	; 1e-86
		(#xc6ede63fa05d3144 #x6eafc2e3868df244)	; 1e-85
		(#xf8a95fcf88747d95 #x8a5bb39c68316ed5)	; 1e-84
		(#x9b69dbe1b548ce7d #x36795041c11ee545)	; 1e-83
		(#xc24452da229b021c #x0417a45231669e97)	; 1e-82
		(#xf2d56790ab41c2a3 #x051d8d66bdc0463c)	; 1e-81
		(#x97c560ba6b0919a6 #x2332786036982be5)	; 1e-80
		(#xbdb6b8e905cb6010 #xabff1678443e36df)	; 1e-79
		(#xed246723473e3814 #xd6fedc16554dc497)	; 1e-78
		(#x9436c0760c86e30c #x065f498df5509ade)	; 1e-77
		(#xb94470938fa89bcf #x07f71bf172a4c196)	; 1e-76
		(#xe7958cb87392c2c3 #x49f4e2edcf4df1fb)	; 1e-75
		(#x90bd77f3483bb9ba #x4e390dd4a190b73d)	; 1e-74
		(#xb4ecd5f01a4aa829 #xe1c75149c9f4e50c)	; 1e-73
		(#xe2280b6c20dd5233 #xda39259c3c721e4f)	; 1e-72
		(#x8d590723948a5360 #xa863b781a5c752f1)	; 1e-71
		(#xb0af48ec79ace838 #xd27ca5620f3927ae)	; 1e-70
		(#xdcdb1b2798182245 #x071bceba9307719a)	; 1e-69
		(#x8a08f0f8bf0f156c #xe47161349be4a700)	; 1e-68
		(#xac8b2d36eed2dac6 #x1d8db981c2ddd0c0)	; 1e-67
		(#xd7adf884aa879178 #xa4f127e2339544f0)	; 1e-66
		(#x86ccbb52ea94baeb #x6716b8ed603d4b16)	; 1e-65
		(#xa87fea27a539e9a6 #xc0dc6728b84c9ddb)	; 1e-64
		(#xd29fe4b18e88640f #x711380f2e65fc552)	; 1e-63
		(#x83a3eeeef9153e8a #xe6ac3097cffbdb53)	; 1e-62
		(#xa48ceaaab75a8e2c #xa0573cbdc3fad228)	; 1e-61
		(#xcdb02555653131b7 #xc86d0bed34f986b2)	; 1e-60
		(#x808e17555f3ebf12 #x1d442774411bf42f)	; 1e-59
		(#xa0b19d2ab70e6ed7 #xa49531515162f13b)	; 1e-58
		(#xc8de047564d20a8c #x0dba7da5a5bbad8a)	; 1e-57
		(#xfb158592be068d2f #x11291d0f0f2a98ed)	; 1e-56
		(#x9ced737bb6c4183e #xaab9b229697a9f94)	; 1e-55
		(#xc428d05aa4751e4d #x55681eb3c3d94779)	; 1e-54
		(#xf53304714d9265e0 #x2ac22660b4cf9957)	; 1e-53
		(#x993fe2c6d07b7fac #x1ab957fc7101bfd6)	; 1e-52
		(#xbf8fdb78849a5f97 #x2167adfb8d422fcc)	; 1e-51
		(#xef73d256a5c0f77d #x69c1997a7092bbbf)	; 1e-50
		(#x95a8637627989aae #x2218ffec865bb557)	; 1e-49
		(#xbb127c53b17ec15a #xaa9f3fe7a7f2a2ad)	; 1e-48
		(#xe9d71b689dde71b0 #x55470fe191ef4b59)	; 1e-47
		(#x9226712162ab070e #x354c69ecfb358f17)	; 1e-46
		(#xb6b00d69bb55c8d2 #xc29f84683a02f2dd)	; 1e-45
		(#xe45c10c42a2b3b06 #x734765824883af95)	; 1e-44
		(#x8eb98a7a9a5b04e4 #x880c9f716d524dbd)	; 1e-43
		(#xb267ed1940f1c61d #xaa0fc74dc8a6e12c)	; 1e-42
		(#xdf01e85f912e37a4 #x9493b9213ad09977)	; 1e-41
		(#x8b61313bbabce2c7 #xdcdc53b4c4c25fea)	; 1e-40
		(#xae397d8aa96c1b78 #x541368a1f5f2f7e5)	; 1e-39
		(#xd9c7dced53c72256 #x691842ca736fb5de)	; 1e-38
		(#x881cea14545c7576 #x81af29be8825d1ab)	; 1e-37
		(#xaa242499697392d3 #x221af42e2a2f4616)	; 1e-36
		(#xd4ad2dbfc3d07788 #x6aa1b139b4bb179b)	; 1e-35
		(#x84ec3c97da624ab5 #x42a50ec410f4eec1)	; 1e-34
		(#xa6274bbdd0fadd62 #x134e527515322a71)	; 1e-33
		(#xcfb11ead453994bb #x9821e7125a7eb50d)	; 1e-32
		(#x81ceb32c4b43fcf5 #x7f15306b788f3128)	; 1e-31
		(#xa2425ff75e14fc32 #x5eda7c8656b2fd72)	; 1e-30
		(#xcad2f7f5359a3b3f #xf6911ba7ec5fbccf)	; 1e-29
		(#xfd87b5f28300ca0e #x74356291e777ac03)	; 1e-28
		(#x9e74d1b791e07e49 #x88a15d9b30aacb82)	; 1e-27
		(#xc612062576589ddb #x6ac9b501fcd57e62)	; 1e-26
		(#xf79687aed3eec552 #xc57c22427c0addfb)	; 1e-25
		(#x9abe14cd44753b53 #x3b6d95698d86cabd)	; 1e-24
		(#xc16d9a0095928a28 #x8a48fac3f0e87d6c)	; 1e-23
		(#xf1c90080baf72cb2 #xacdb3974ed229cc7)	; 1e-22
		(#x971da05074da7bef #x2c0903e91435a1fc)	; 1e-21
		(#xbce5086492111aeb #x770b44e359430a7b)	; 1e-20
		(#xec1e4a7db69561a6 #xd4ce161c2f93cd1a)	; 1e-19
		(#x9392ee8e921d5d08 #xc500cdd19dbc6030)	; 1e-18
		(#xb877aa3236a4b44a #xf6410146052b783d)	; 1e-17
		(#xe69594bec44de15c #xb3d141978676564c)	; 1e-16
		(#x901d7cf73ab0acda #xf062c8feb409f5ef)	; 1e-15
		(#xb424dc35095cd810 #xac7b7b3e610c736b)	; 1e-14
		(#xe12e13424bb40e14 #xd79a5a0df94f9046)	; 1e-13
		(#x8cbccc096f5088cc #x06c07848bbd1ba2c)	; 1e-12
		(#xafebff0bcb24aaff #x0870965aeac628b7)	; 1e-11
		(#xdbe6fecebdedd5bf #x4a8cbbf1a577b2e4)	; 1e-10
		(#x89705f4136b4a598 #xce97f577076acfcf)	; 1e-9
		(#xabcc77118461cefd #x023df2d4c94583c2)	; 1e-8
		(#xd6bf94d5e57a42bd #xc2cd6f89fb96e4b3)	; 1e-7
		(#x8637bd05af6c69b6 #x59c065b63d3e4ef0)	; 1e-6
		(#xa7c5ac471b478424 #xf0307f23cc8de2ac)	; 1e-5
		(#xd1b71758e219652c #x2c3c9eecbfb15b57)	; 1e-4
		(#x83126e978d4fdf3c #x9ba5e353f7ced916)	; 1e-3
		(#xa3d70a3d70a3d70b #xc28f5c28f5c28f5c)	; 1e-2
		(#xcccccccccccccccd #x3333333333333333)	; 1e-1
		(#x8000000000000000 #x0000000000000000)	; 1e0
		(#xa000000000000000 #x0000000000000000)	; 1e1
		(#xc800000000000000 #x0000000000000000)	; 1e2
		(#xfa00000000000000 #x0000000000000000)	; 1e3
		(#x9c40000000000000 #x0000000000000000)	; 1e4
		(#xc350000000000000 #x0000000000000000)	; 1e5
		(#xf424000000000000 #x0000000000000000)	; 1e6
		(#x9896800000000000 #x0000000000000000)	; 1e7
		(#xbebc200000000000 #x0000000000000000)	; 1e8
		(#xee6b280000000000 #x0000000000000000)	; 1e9
		(#x9502f90000000000 #x0000000000000000)	; 1e10
		(#xba43b74000000000 #x0000000000000000)	; 1e11
		(#xe8d4a51000000000 #x0000000000000000)	; 1e12
		(#x9184e72a00000000 #x0000000000000000)	; 1e13
		(#xb5e620f480000000 #x0000000000000000)	; 1e14
		(#xe35fa931a0000000 #x0000000000000000)	; 1e15
		(#x8e1bc9bf04000000 #x0000000000000000)	; 1e16
		(#xb1a2bc2ec5000000 #x0000000000000000)	; 1e17
		(#xde0b6b3a76400000 #x0000000000000000)	; 1e18
		(#x8ac7230489e80000 #x0000000000000000)	; 1e19
		(#xad78ebc5ac620000 #x0000000000000000)	; 1e20
		(#xd8d726b7177a8000 #x0000000000000000)	; 1e21
		(#x878678326eac9000 #x0000000000000000)	; 1e22
		(#xa968163f0a57b400 #x0000000000000000)	; 1e23
		(#xd3c21bcecceda100 #x0000000000000000)	; 1e24
		(#x84595161401484a0 #x0000000000000000)	; 1e25
		(#xa56fa5b99019a5c8 #x0000000000000000)	; 1e26
		(#xcecb8f27f4200f3a #x0000000000000000)	; 1e27
		(#x813f3978f8940985 #xc000000000000000)	; 1e28
		(#xa18f07d736b90be6 #xb000000000000000)	; 1e29
		(#xc9f2c9cd04674edf #x5c00000000000000)	; 1e30
		(#xfc6f7c4045812297 #xb300000000000000)	; 1e31
		(#x9dc5ada82b70b59e #x0fe0000000000000)	; 1e32
		(#xc5371912364ce306 #x93d8000000000000)	; 1e33
		(#xf684df56c3e01bc7 #x38ce000000000000)	; 1e34
		(#x9a130b963a6c115d #xc380c00000000000)	; 1e35
		(#xc097ce7bc90715b4 #xb460f00000000000)	; 1e36
		(#xf0bdc21abb48db21 #xe1792c0000000000)	; 1e37
		(#x96769950b50d88f5 #xecebbb8000000000)	; 1e38
		(#xbc143fa4e250eb32 #xe826aa6000000000)	; 1e39
		(#xeb194f8e1ae525fe #xa23054f800000000)	; 1e40
		(#x92efd1b8d0cf37bf #xa55e351b00000000)	; 1e41
		(#xb7abc627050305ae #x0eb5c261c0000000)	; 1e42
		(#xe596b7b0c643c71a #x926332fa30000000)	; 1e43
		(#x8f7e32ce7bea5c70 #x1b7dffdc5e000000)	; 1e44
		(#xb35dbf821ae4f38c #x225d7fd375800000)	; 1e45
		(#xe0352f62a19e306f #x2af4dfc852e00000)	; 1e46
		(#x8c213d9da502de46 #xbad90bdd33cc0000)	; 1e47
		(#xaf298d050e4395d7 #x698f4ed480bf0000)	; 1e48
		(#xdaf3f04651d47b4d #xc3f32289a0eec000)	; 1e49
		(#x88d8762bf324cd10 #x5a77f59604953800)	; 1e50
		(#xab0e93b6efee0054 #x7115f2fb85ba8600)	; 1e51
		(#xd5d238a4abe98069 #x8d5b6fba67292780)	; 1e52
		(#x85a36366eb71f042 #xb85925d48079b8b0)	; 1e53
		(#xa70c3c40a64e6c52 #x666f6f49a09826dc)	; 1e54
		(#xd0cf4b50cfe20766 #x000b4b1c08be3093)	; 1e55
		(#x82818f1281ed44a0 #x40070ef18576de5b)	; 1e56
		(#xa321f2d7226895c8 #x5008d2ade6d495f2)	; 1e57
		(#xcbea6f8ceb02bb3a #x640b07596089bb6f)	; 1e58
		(#xfee50b7025c36a09 #xfd0dc92fb8ac2a4b)	; 1e59
		(#x9f4f2726179a2246 #xfe289dbdd36b9a6f)	; 1e60
		(#xc722f0ef9d80aad7 #xbdb2c52d4846810a)	; 1e61
		(#xf8ebad2b84e0d58c #x2d1f76789a58214d)	; 1e62
		(#x9b934c3b330c8578 #x9c33aa0b607714d0)	; 1e63
		(#xc2781f49ffcfa6d6 #xc340948e3894da04)	; 1e64
		(#xf316271c7fc3908b #x7410b9b1c6ba1085)	; 1e65
		(#x97edd871cfda3a57 #x688a740f1c344a53)	; 1e66
		(#xbde94e8e43d0c8ed #xc2ad1112e3415ce8)	; 1e67
		(#xed63a231d4c4fb28 #xb35855579c11b422)	; 1e68
		(#x945e455f24fb1cf9 #x70173556c18b1095)	; 1e69
		(#xb975d6b6ee39e437 #x4c1d02ac71edd4bb)	; 1e70
		(#xe7d34c64a9c85d45 #x9f2443578e6949e9)	; 1e71
		(#x90e40fbeea1d3a4b #x4376aa16b901ce32)	; 1e72
		(#xb51d13aea4a488de #x9454549c674241be)	; 1e73
		(#xe264589a4dcdab15 #x396969c38112d22e)	; 1e74
		(#x8d7eb76070a08aed #x03e1e21a30abc35d)	; 1e75
		(#xb0de65388cc8ada9 #xc4da5aa0bcd6b434)	; 1e76
		(#xdd15fe86affad913 #xb610f148ec0c6141)	; 1e77
		(#x8a2dbf142dfcc7ac #x91ca96cd9387bcc8)	; 1e78
		(#xacb92ed9397bf997 #xb63d3c80f869abfb)	; 1e79
		(#xd7e77a8f87daf7fc #x23cc8ba1368416f9)	; 1e80
		(#x86f0ac99b4e8dafe #x965fd744c2128e5c)	; 1e81
		(#xa8acd7c0222311bd #x3bf7cd15f29731f3)	; 1e82
		(#xd2d80db02aabd62c #x0af5c05b6f3cfe6f)	; 1e83
		(#x83c7088e1aab65dc #x86d9983925861f05)	; 1e84
		(#xa4b8cab1a1563f53 #xa88ffe476ee7a6c7)	; 1e85
		(#xcde6fd5e09abcf27 #x12b3fdd94aa19079)	; 1e86
		(#x80b05e5ac60b6179 #xabb07ea7cea4fa4b)	; 1e87
		(#xa0dc75f1778e39d7 #x969c9e51c24e38de)	; 1e88
		(#xc913936dd571c84d #xfc43c5e632e1c716)	; 1e89
		(#xfb5878494ace3a60 #xfb54b75fbf9a38dc)	; 1e90
		(#x9d174b2dcec0e47c #x9d14f29bd7c06389)	; 1e91
		(#xc45d1df942711d9b #xc45a2f42cdb07c6b)	; 1e92
		(#xf5746577930d6501 #x3570bb13811c9b86)	; 1e93
		(#x9968bf6abbe85f21 #x816674ec30b1e134)	; 1e94
		(#xbfc2ef456ae276e9 #x61c012273cde5981)	; 1e95
		(#xefb3ab16c59b14a3 #x3a3016b10c15efe1)	; 1e96
		(#x95d04aee3b80ece6 #x445e0e2ea78db5ed)	; 1e97
		(#xbb445da9ca612820 #xd57591ba51712368)	; 1e98
		(#xea1575143cf97227 #x0ad2f628e5cd6c42)	; 1e99
		(#x924d692ca61be759 #xa6c3d9d98fa063a9)	; 1e100
		(#xb6e0c377cfa2e12f #x9074d04ff3887c93)	; 1e101
		(#xe498f455c38b997b #xf4920463f06a9bb8)	; 1e102
		(#x8edf98b59a373fed #xb8db42be7642a153)	; 1e103
		(#xb2977ee300c50fe8 #xa712136e13d349a8)	; 1e104
		(#xdf3d5e9bc0f653e2 #xd0d6984998c81c12)	; 1e105
		(#x8b865b215899f46d #x42861f2dff7d118b)	; 1e106
		(#xae67f1e9aec07188 #x1327a6f97f5c55ee)	; 1e107
		(#xda01ee641a708dea #x17f190b7df336b6a)	; 1e108
		(#x884134fe908658b3 #xcef6fa72eb802322)	; 1e109
		(#xaa51823e34a7eedf #x42b4b90fa6602bea)	; 1e110
		(#xd4e5e2cdc1d1ea97 #x9361e7538ff836e5)	; 1e111
		(#x850fadc09923329f #xfc1d309439fb224f)	; 1e112
		(#xa6539930bf6bff46 #x7b247cb94879eae3)	; 1e113
		(#xcfe87f7cef46ff17 #x19ed9be79a98659c)	; 1e114
		(#x81f14fae158c5f6f #xb0348170c09f3f81)	; 1e115
		(#xa26da3999aef774a #x1c41a1ccf0c70f62)	; 1e116
		(#xcb090c8001ab551d #xa3520a402cf8d33a)	; 1e117
		(#xfdcb4fa002162a64 #x8c268cd038370809)	; 1e118
		(#x9e9f11c4014dda7f #xd798180223226505)	; 1e119
		(#xc646d63501a1511e #x4d7e1e02abeafe47)	; 1e120
		(#xf7d88bc24209a566 #xe0dda58356e5bdd9)	; 1e121
		(#x9ae7575969460760 #xcc8a8772164f96a7)	; 1e122
		(#xc1a12d2fc3978938 #xffad294e9be37c51)	; 1e123
		(#xf209787bb47d6b85 #x3f9873a242dc5b65)	; 1e124
		(#x9745eb4d50ce6333 #x07bf484569c9b91f)	; 1e125
		(#xbd176620a501fc00 #x49af1a56c43c2767)	; 1e126
		(#xec5d3fa8ce427b00 #x5c1ae0ec754b3141)	; 1e127
		(#x93ba47c980e98ce0 #x3990cc93c94efec8)	; 1e128
		(#xb8a8d9bbe123f018 #x47f4ffb8bba2be7b)	; 1e129
		(#xe6d3102ad96cec1e #x59f23fa6ea8b6e1a)	; 1e130
		(#x9043ea1ac7e41393 #x783767c8529724d0)	; 1e131
		(#xb454e4a179dd1878 #xd64541ba673cee04)	; 1e132
		(#xe16a1dc9d8545e95 #x0bd69229010c2985)	; 1e133
		(#x8ce2529e2734bb1e #xe7661b59a0a799f3)	; 1e134
		(#xb01ae745b101e9e5 #xa13fa23008d18070)	; 1e135
		(#xdc21a1171d42645e #x898f8abc0b05e08c)	; 1e136
		(#x899504ae72497ebb #x95f9b6b586e3ac57)	; 1e137
		(#xabfa45da0edbde6a #xfb782462e89c976d)	; 1e138
		(#xd6f8d7509292d604 #xba562d7ba2c3bd49)	; 1e139
		(#x865b86925b9bc5c3 #xf475dc6d45ba564d)	; 1e140
		(#xa7f26836f282b733 #x719353889728ebe1)	; 1e141
		(#xd1ef0244af236500 #xcdf8286abcf326d9)	; 1e142
		(#x8335616aed761f20 #x80bb1942b617f847)	; 1e143
		(#xa402b9c5a8d3a6e8 #xa0e9df93639df659)	; 1e144
		(#xcd036837130890a2 #xc92457783c8573f0)	; 1e145
		(#x802221226be55a65 #x3db6b6ab25d36876)	; 1e146
		(#xa02aa96b06deb0fe #x0d246455ef484293)	; 1e147
		(#xc83553c5c8965d3e #x906d7d6b6b1a5338)	; 1e148
		(#xfa42a8b73abbf48d #x3488dcc645e0e806)	; 1e149
		(#x9c69a97284b578d8 #x00d589fbebac9104)	; 1e150
		(#xc38413cf25e2d70e #x010aec7ae697b545)	; 1e151
		(#xf46518c2ef5b8cd2 #x814da799a03da296)	; 1e152
		(#x98bf2f79d5993803 #x10d088c00426859e)	; 1e153
		(#xbeeefb584aff8604 #x5504aaf005302705)	; 1e154
		(#xeeaaba2e5dbf6785 #x6a45d5ac067c30c7)	; 1e155
		(#x952ab45cfa97a0b3 #x226ba58b840d9e7c)	; 1e156
		(#xba756174393d88e0 #x6b068eee6511061b)	; 1e157
		(#xe912b9d1478ceb18 #x85c832a9fe5547a2)	; 1e158
		(#x91abb422ccb812ef #x539d1faa3ef54cc5)	; 1e159
		(#xb616a12b7fe617ab #xa8846794ceb29ff6)	; 1e160
		(#xe39c49765fdf9d95 #x12a5817a025f47f4)	; 1e161
		(#x8e41ade9fbebc27e #xeba770ec417b8cf8)	; 1e162
		(#xb1d219647ae6b31d #xa6914d2751da7037)	; 1e163
		(#xde469fbd99a05fe4 #x9035a07126510c44)	; 1e164
		(#x8aec23d680043bef #xda218446b7f2a7ab)	; 1e165
		(#xada72ccc20054aea #x50a9e55865ef5195)	; 1e166
		(#xd910f7ff28069da5 #xe4d45eae7f6b25fb)	; 1e167
		(#x87aa9aff79042287 #x6f04bb2d0fa2f7bd)	; 1e168
		(#xa99541bf57452b29 #xcac5e9f8538bb5ac)	; 1e169
		(#xd3fa922f2d1675f3 #xbd776476686ea317)	; 1e170
		(#x847c9b5d7c2e09b8 #x966a9eca014525ee)	; 1e171
		(#xa59bc234db398c26 #xbc05467c81966f6a)	; 1e172
		(#xcf02b2c21207ef2f #x6b06981ba1fc0b44)	; 1e173
		(#x8161afb94b44f57e #xe2e41f11453d870a)	; 1e174
		(#xa1ba1ba79e1632dd #x9b9d26d5968ce8cd)	; 1e175
		(#xca28a291859bbf94 #x8284708afc302301)	; 1e176
		(#xfcb2cb35e702af79 #xa3258cadbb3c2bc1)	; 1e177
		(#x9defbf01b061adac #xc5f777ec95059b58)	; 1e178
		(#xc56baec21c7a1917 #xf77555e7ba47022f)	; 1e179
		(#xf6c69a72a3989f5c #x7552ab61a8d8c2ba)	; 1e180
		(#x9a3c2087a63f639a #xc953ab1d098779b4)	; 1e181
		(#xc0cb28a98fcf3c80 #x7ba895e44be95822)	; 1e182
		(#xf0fdf2d3f3c30ba0 #x9a92bb5d5ee3ae2a)	; 1e183
		(#x969eb7c47859e744 #x609bb51a5b4e4cda)	; 1e184
		(#xbc4665b596706115 #x78c2a260f221e011)	; 1e185
		(#xeb57ff22fc0c795a #x56f34af92eaa5815)	; 1e186
		(#x9316ff75dd87cbd9 #xf6580edbbd2a770d)	; 1e187
		(#xb7dcbf5354e9becf #xf3ee1292ac7514d0)	; 1e188
		(#xe5d3ef282a242e82 #x70e9973757925a05)	; 1e189
		(#x8fa475791a569d11 #x0691fe8296bb7843)	; 1e190
		(#xb38d92d760ec4456 #xc8367e233c6a5653)	; 1e191
		(#xe070f78d3927556b #x7a441dac0b84ebe8)	; 1e192
		(#x8c469ab843b89563 #x6c6a928b87331371)	; 1e193
		(#xaf58416654a6babc #xc785372e68ffd84d)	; 1e194
		(#xdb2e51bfe9d0696b #xf96684fa033fce61)	; 1e195
		(#x88fcf317f22241e3 #xbbe0131c4207e0fc)	; 1e196
		(#xab3c2fddeeaad25b #x2ad817e35289d93c)	; 1e197
		(#xd60b3bd56a5586f2 #x758e1ddc272c4f8b)	; 1e198
		(#x85c7056562757457 #x0978d2a9987bb1b6)	; 1e199
		(#xa738c6bebb12d16d #x4bd70753fe9a9e24)	; 1e200
		(#xd106f86e69d785c8 #x1eccc928fe4145ad)	; 1e201
		(#x82a45b450226b39d #x133ffdb99ee8cb8c)	; 1e202
		(#xa34d721642b06085 #xd80ffd2806a2fe6f)	; 1e203
		(#xcc20ce9bd35c78a6 #xce13fc72084bbe0b)	; 1e204
		(#xff290242c83396cf #x8198fb8e8a5ead8e)	; 1e205
		(#x9f79a169bd203e42 #xf0ff9d39167b2c79)	; 1e206
		(#xc75809c42c684dd2 #xad3f84875c19f797)	; 1e207
		(#xf92e0c3537826146 #x588f65a93320757d)	; 1e208
		(#x9bbcc7a142b17ccc #x77599f89bff4496e)	; 1e209
		(#xc2abf989935ddbff #x9530076c2ff15bca)	; 1e210
		(#xf356f7ebf83552ff #xfa7c09473bedb2bc)	; 1e211
		(#x98165af37b2153df #x3c8d85cc85748fb5)	; 1e212
		(#xbe1bf1b059e9a8d7 #x8bb0e73fa6d1b3a3)	; 1e213
		(#xeda2ee1c7064130d #xee9d210f9086208c)	; 1e214
		(#x9485d4d1c63e8be8 #x752234a9ba53d457)	; 1e215
		(#xb9a74a0637ce2ee2 #x926ac1d428e8c96d)	; 1e216
		(#xe8111c87c5c1ba9a #x370572493322fbc8)	; 1e217
		(#x910ab1d4db9914a1 #xe263676dbff5dd5d)	; 1e218
		(#xb54d5e4a127f59c9 #xdafc41492ff354b4)	; 1e219
		(#xe2a0b5dc971f303b #xd1bb519b7bf029e2)	; 1e220
		(#x8da471a9de737e25 #xa31513012d761a2d)	; 1e221
		(#xb10d8e1456105dae #x8bda57c178d3a0b8)	; 1e222
		(#xdd50f1996b947519 #x2ed0edb1d70888e6)	; 1e223
		(#x8a5296ffe33cc930 #x7d42948f26655590)	; 1e224
		(#xace73cbfdc0bfb7c #x9c9339b2effeaaf4)	; 1e225
		(#xd8210befd30efa5b #xc3b8081fabfe55b1)	; 1e226
		(#x8714a775e3e95c79 #x9a530513cb7ef58e)	; 1e227
		(#xa8d9d1535ce3b397 #x80e7c658be5eb2f2)	; 1e228
		(#xd31045a8341ca07d #xe121b7eeedf65faf)	; 1e229
		(#x83ea2b892091e44e #x6cb512f554b9fbcd)	; 1e230
		(#xa4e4b66b68b65d61 #x07e257b2a9e87ac0)	; 1e231
		(#xce1de40642e3f4ba #xc9daed9f54629971)	; 1e232
		(#x80d2ae83e9ce78f4 #x3e28d48394bd9fe6)	; 1e233
		(#xa1075a24e4421731 #x4db309a479ed07e0)	; 1e234
		(#xc94930ae1d529cfd #x211fcc0d986849d8)	; 1e235
		(#xfb9b7cd9a4a7443d #xe967bf10fe825c4e)	; 1e236
		(#x9d412e0806e88aa6 #x71e0d76a9f1179b1)	; 1e237
		(#xc491798a08a2ad4f #x0e590d4546d5d81d)	; 1e238
		(#xf5b5d7ec8acb58a3 #x51ef5096988b4e24)	; 1e239
		(#x9991a6f3d6bf1766 #x5335925e1f5710d6)	; 1e240
		(#xbff610b0cc6edd40 #xe802f6f5a72cd50c)	; 1e241
		(#xeff394dcff8a948f #x2203b4b310f80a4f)	; 1e242
		(#x95f83d0a1fb69cda #xb54250efea9b0671)	; 1e243
		(#xbb764c4ca7a44410 #x6292e52be541c80e)	; 1e244
		(#xea53df5fd18d5514 #x7b379e76de923a12)	; 1e245
		(#x92746b9be2f8552d #xcd02c30a4b1b644b)	; 1e246
		(#xb7118682dbb66a78 #xc04373ccdde23d5e)	; 1e247
		(#xe4d5e82392a40516 #xf05450c0155accb5)	; 1e248
		(#x8f05b1163ba6832e #xd634b2780d58bff1)	; 1e249
		(#xb2c71d5bca9023f9 #x8bc1df1610aeefed)	; 1e250
		(#xdf78e4b2bd342cf7 #x6eb256db94daabe9)	; 1e251
		(#x8bab8eefb6409c1b #xe52f76493d08ab71)	; 1e252
		(#xae9672aba3d0c321 #x5e7b53db8c4ad64e)	; 1e253
		(#xda3c0f568cc4f3e9 #x361a28d26f5d8be1)	; 1e254
		(#x8865899617fb1872 #x81d05983859a776d)	; 1e255
		(#xaa7eebfb9df9de8e #x22446fe467011548)	; 1e256
		(#xd51ea6fa85785632 #xaad58bdd80c15a9a)	; 1e257
		(#x8533285c936b35df #x2ac5776a7078d8a0)	; 1e258
		(#xa67ff273b8460357 #x7576d5450c970ec8)	; 1e259
		(#xd01fef10a657842d #xd2d48a964fbcd27a)	; 1e260
		(#x8213f56a67f6b29c #x63c4d69df1d6038c)	; 1e261
		(#xa298f2c501f45f43 #x7cb60c456e4b8470)	; 1e262
		(#xcb3f2f7642717714 #xdbe38f56c9de658c)	; 1e263
		(#xfe0efb53d30dd4d8 #x12dc732c7c55feef)	; 1e264
		(#x9ec95d1463e8a507 #x0bc9c7fbcdb5bf55)	; 1e265
		(#xc67bb4597ce2ce49 #x4ebc39fac1232f2a)	; 1e266
		(#xf81aa16fdc1b81db #x226b4879716bfaf5)	; 1e267
		(#x9b10a4e5e9913129 #x35830d4be6e37cd9)	; 1e268
		(#xc1d4ce1f63f57d73 #x02e3d09ee09c5c0f)	; 1e269
		(#xf24a01a73cf2dcd0 #x439cc4c698c37313)	; 1e270
		(#x976e41088617ca02 #x2a41fafc1f7a27ec)	; 1e271
		(#xbd49d14aa79dbc83 #xb4d279bb2758b1e7)	; 1e272
		(#xec9c459d51852ba3 #x22071829f12ede61)	; 1e273
		(#x93e1ab8252f33b46 #x35446f1a36bd4afc)	; 1e274
		(#xb8da1662e7b00a18 #xc2958ae0c46c9dbc)	; 1e275
		(#xe7109bfba19c0c9e #xf33aed98f587c52b)	; 1e276
		(#x906a617d450187e3 #xd804d47f9974db3a)	; 1e277
		(#xb484f9dc9641e9db #x4e06099f7fd21209)	; 1e278
		(#xe1a63853bbd26452 #xa1878c075fc6968c)	; 1e279
		(#x8d07e33455637eb3 #x24f4b7849bdc1e17)	; 1e280
		(#xb049dc016abc5e60 #x6e31e565c2d3259d)	; 1e281
		(#xdc5c5301c56b75f8 #x89be5ebf3387ef04)	; 1e282
		(#x89b9b3e11b6329bb #x5616fb378034f562)	; 1e283
		(#xac2820d9623bf42a #xab9cba05604232bb)	; 1e284
		(#xd732290fbacaf134 #x5683e886b852bf6a)	; 1e285
		(#x867f59a9d4bed6c1 #xb61271543333b7a2)	; 1e286
		(#xa81f301449ee8c71 #xa3970da94000a58b)	; 1e287
		(#xd226fc195c6a2f8d #x8c7cd1139000ceee)	; 1e288
		(#x83585d8fd9c25db8 #x37ce02ac3a008154)	; 1e289
		(#xa42e74f3d032f526 #x45c183574880a1aa)	; 1e290
		(#xcd3a1230c43fb270 #xd731e42d1aa0ca14)	; 1e291
		(#x80444b5e7aa7cf86 #x867f2e9c30a47e4c)	; 1e292
		(#xa0555e361951c367 #x281efa433ccd9de0)	; 1e293
		(#xc86ab5c39fa63441 #x7226b8d40c010558)	; 1e294
		(#xfa856334878fc151 #x4eb067090f0146ae)	; 1e295
		(#x9c935e00d4b9d8d3 #x912e4065a960cc2c)	; 1e296
		(#xc3b8358109e84f08 #xf579d07f13b8ff37)	; 1e297
		(#xf4a642e14c6262c9 #x32d8449ed8a73f05)	; 1e298
		(#x98e7e9cccfbd7dbe #x7fc72ae347688763)	; 1e299
		(#xbf21e44003acdd2d #x1fb8f59c1942a93c)	; 1e300
		(#xeeea5d5004981479 #xe7a733031f93538b)	; 1e301
		(#x95527a5202df0ccc #xf0c87fe1f3bc1437)	; 1e302
		(#xbaa718e68396cffe #x2cfa9fda70ab1945)	; 1e303
		(#xe950df20247c83fe #xb83947d10cd5df96)	; 1e304
		(#x91d28b7416cdd27f #xb323cce2a805abbe)	; 1e305
		(#xb6472e511c81471e #x1fecc01b520716ad)	; 1e306
		(#xe3d8f9e563a198e6 #xa7e7f0222688dc59)	; 1e307
		(#x8e679c2f5e44ff90 #xa8f0f615581589b7)	; 1e308
		(#xb201833b35d63f74 #xd32d339aae1aec25)	; 1e309
		(#xde81e40a034bcf50 #x07f8808159a1a72e)	; 1e310
		(#x8b112e86420f6192 #x04fb5050d805087d)	; 1e311
		(#xadd57a27d29339f7 #x863a24650e064a9c)	; 1e312
		(#xd94ad8b1c7380875 #xe7c8ad7e5187dd43)	; 1e313
		(#x87cec76f1c830549 #x70dd6c6ef2f4ea4a)	; 1e314
		(#xa9c2794ae3a3c69b #x4d14c78aafb224dd)	; 1e315
		(#xd433179d9c8cb842 #xa059f96d5b9eae14)	; 1e316
		(#x849feec281d7f329 #x24383be459432ccc)	; 1e317
		(#xa5c7ea73224deff4 #xed464add6f93f7ff)	; 1e318
		(#xcf39e50feae16bf0 #x2897dd94cb78f5ff)	; 1e319
		(#x81842f29f2cce376 #x195eea7cff2b99bf)	; 1e320
		(#xa1e53af46f801c54 #x9fb6a51c3ef6802f)	; 1e321
		(#xca5e89b18b602369 #xc7a44e634eb4203b)	; 1e322
		(#xfcf62c1dee382c43 #xb98d61fc2261284a)	; 1e323
		(#x9e19db92b4e31baa #x93f85d3d957cb92e)	; 1e324
		(#xc5a05277621be294 #x38f6748cfadbe77a)	; 1e325
		(#xf70867153aa2db39 #x473411b03992e158)	; 1e326
		(#x9a65406d44a5c904 #x8c808b0e23fbccd7)	; 1e327
		(#xc0fe908895cf3b45 #xafa0add1acfac00d)	; 1e328
		(#xf13e34aabb430a16 #x9b88d94618397010)	; 1e329
		(#x96c6e0eab509e64e #xa13587cbcf23e60a)	; 1e330
		(#xbc789925624c5fe1 #x4982e9bec2ecdf8d)	; 1e331
		(#xeb96bf6ebadf77d9 #x1be3a42e73a81770)	; 1e332
		(#x933e37a534cbaae8 #x716e469d08490ea6)	; 1e333
		(#xb80dc58e81fe95a2 #x8dc9d8444a5b524f)	; 1e334
		(#xe61136f2227e3b0a #x313c4e555cf226e3)	; 1e335
		(#x8fcac257558ee4e7 #xdec5b0f55a17584e)	; 1e336
		(#xb3bd72ed2af29e20 #x56771d32b09d2e62)	; 1e337
		(#xe0accfa875af45a8 #x6c14e47f5cc479fa)	; 1e338
		(#x8c6c01c9498d8b89 #x438d0ecf99facc3c)	; 1e339
		(#xaf87023b9bf0ee6b #x1470528380797f4b)	; 1e340
		(#xdb68c2ca82ed2a06 #x598c67246097df1e)	; 1e341
		(#x892179be91d43a44 #x77f7c076bc5eeb73)	; 1e342
		(#xab69d82e364948d5 #x95f5b0946b76a64f)	; 1e343
		(#xd6444e39c3db9b0a #x7b731cb986544fe3)	; 1e344
		(#x85eab0e41a6940e6 #x0d27f1f3f3f4b1ee)	; 1e345
		(#xa7655d1d21039120 #x9071ee70f0f1de6a)	; 1e346
		(#xd13eb46469447568 #xb48e6a0d2d2e5604)	; 1e347
		))
  "128-bit approximations of the powers of ten from 10^+pow10-min+ to
  10^+pow10-max+.  Row P - +pow10-min+ has HI and LO, where 10^P is about
  (HI*2^64 - LO)*2^(floor(log2(10^P)) - 127).")

(eval-when (:compile-toplevel :execute :load-toplevel)
(deftype word ()
  `(unsigned-byte 32))

;; The number of zero bits below the significand of a normal float in the
;; 64-bit M from UNPACK64.
(defconstant +single-extra-bits+
  (- 64 vm:single-float-digits))
(defconstant +double-extra-bits+
  (- 64 vm:double-float-digits))

;; The values of E from UNPACK64 for the smallest positive normal floats.
(defconstant +single-min-e+
  (- (+ vm:single-float-bias 63)))
(defconstant +double-min-e+
  (- (+ vm:double-float-bias 63)))

;; The value of E from UNPACK64 for the largest double-float.
(defconstant +double-max-e+
  (- vm:double-float-normal-exponent-max
     vm:double-float-bias
     64))

(deftype unpacked-exponent ()
  "The values of E from UNPACK64 for any positive single-float or
  double-float.  The smallest is for the smallest denormal double-float."
  `(integer ,(- +double-min-e+
		(1- vm:double-float-digits))
	    ,+double-max-e+)))

(declaim (inline unpack64 shift-right-2 log10-pow-2 log2-pow-10))

;; This follows the C code in ftoa.c, but CMUCL would use a bignum for most
;; of the 64-bit integers there.  So each uint64_t X in the C code is two
;; 32-bit words here, X-HI and X-LO, with X = X-HI*2^32 + X-LO.  The comments
;; give the C code for each step.
;;
;; As in the C code, an "unrounded" number U represents a real number X.  It
;; is floor(4*X), with the low bit also set if that isn't exact.  The low 2
;; bits are enough to round X correctly in any direction.
;;
;; The 64-bit arithmetic uses these functions, which work on words:
;;
;;   (%add-with-carry a b carry)          a + b + carry
;;   (%subtract-with-borrow a b borrow)   a - b - 1 + borrow
;;   (%multiply x y)                      x*y
;;   (%multiply-and-add x y c d)          x*y + c + d
;;   (%floor hi lo d)                     (hi*2^32 + lo)/d
;;
;; The first two return the low word of the result and the next carry or
;; borrow.  Note that a borrow of 1 means that there is NO borrow, so a
;; subtraction starts with 1.  The multiplies return the high and low words,
;; and %FLOOR returns the quotient and remainder.  HI must be less than D for
;; %FLOOR, so that the quotient fits in a word.
;;
;; SHORT and SHORT-AUX are not entry points, because then they would have to
;; return their values boxed, even for the calls from this block.
;;
;; These functions return high and low words.  If one branch of a function
;; returns a constant such as 0, and another returns a word, the compiler
;; boxes the word, so try to avoid constants there.
(declaim (ext:start-block digits-string uscale-float-digits
			  uscale-fixed-digits
			  parse))

;; Not in the C code.  Used where a 64-bit integer isn't already in words.
(defun split-words (x)
  "The high and low words of X."
  (declare (type (unsigned-byte 64) x))
  (flet ((one-word (lo)
	   ;; X isn't negative, so the sign bit gives the high word, 0.
	   (declare (type word lo))
	   (values (bignum::%digit-logical-shift-right lo 31)
		   lo)))
    (cond ((typep x 'fixnum)
	   (one-word (bignum::%fixnum-to-digit x)))
	  ((= (bignum::%bignum-length x) 1)
	   (one-word (bignum::%bignum-ref x 0)))
	  (t
	   (values (bignum::%bignum-ref x 1)
		   (bignum::%bignum-ref x 0))))))

;; In C, this is
;;
;;   int s = __builtin_clzll(x);
;;   x <<= s;
(defun normalize-words (hi lo)
  "Shift HI and LO, which must not both be zero, left until the high bit of
  HI is set.  Returns the new words and the number of bits shifted."
  (declare (type word hi lo))
  (let ((shift 0))
    (declare (type (integer 0 63) shift))
    (when (zerop hi)
      (setf hi lo)
      (setf lo 0)
      (setf shift 32))
    (let ((n (- 32 (integer-length hi))))
      (declare (type (integer 0 31) n))
      (if (zerop n)
	  (values hi lo shift)
	  (values (logior (bignum::%ashl hi n)
			  (bignum::%digit-logical-shift-right lo (- 32 n)))
		  (bignum::%ashl lo n)
		  (+ shift n))))))

;; This is unpack64 in C, but for single-floats too.  The fraction of a
;; double-float has 52 bits, so C shifts it left by 11 to put it just below
;; bit 63.  For a single-float, the 23 bits are shifted left by 40, which
;; leaves the low word 0.
(defun unpack64 (f)
  "Return the high and low words of M, and E, such that F = M*2^E and M has
  exactly 64 bits."
  (declare (type (or single-float double-float) f))
  (flet ((unpack (biased hi lo min-e)
	   ;; The fraction is in HI and LO, just below the high bit of HI.
	   ;; MIN-E is the value of E for the smallest positive normal
	   ;; float.
	   (declare (type (unsigned-byte
			   #.(byte-size vm:double-float-exponent-byte))
			  biased)
		    (type word hi lo)
		    (type (integer #.+double-min-e+ #.+single-min-e+) min-e))
	   (if (plusp biased)
	       ;; m |= 1ULL<<63;  e = biased - 1086, for a double-float.
	       (values (logior hi #x80000000)
		       lo
		       (+ min-e (1- biased)))
	       ;; Denormal: m <<= s;  e = -1085 - s, for a double-float.
	       (multiple-value-bind (hi lo shift)
		   (normalize-words hi lo)
		 (values hi lo (- min-e shift))))))
    (etypecase f
      (single-float
       (let ((bits (kernel:single-float-bits f)))
	 (unpack (ldb vm:single-float-exponent-byte bits)
		 (ash (ldb vm:single-float-significand-byte bits)
		      (- +single-extra-bits+ 32))
		 0
		 +single-min-e+)))
      (double-float
       (multiple-value-bind (hi lo)
	   (kernel:double-float-bits f)
	 ;; HI has the sign, 11 bits of exponent, and the top 20 bits of
	 ;; the fraction.  Shifting the fraction left by 11 moves the top
	 ;; 11 bits of LO into the high word.
	 (unpack (ldb vm:double-float-exponent-byte hi)
		 (logior (ash (ldb vm:double-float-significand-byte hi)
			      +double-extra-bits+)
			 (ash lo (- +double-extra-bits+ 32)))
		 (bignum::%ashl lo +double-extra-bits+)
		 +double-min-e+))))))

;; x >> 2
(defun shift-right-2 (hi lo)
  (declare (type word hi lo))
  (values (ash hi -2)
	  (logior (ash lo -2)
		  (ash (logand hi 3) 30))))

;; uround(u) = (u + 1 + ((u>>2)&1)) >> 2
(defun uround-words (u-hi u-lo)
  "Round the unrounded U to nearest, with ties to even."
  (declare (type word u-hi u-lo))
  (multiple-value-bind (lo carry)
      (bignum::%add-with-carry u-lo (+ 1 (ldb (byte 1 2) u-lo)) 0)
    (shift-right-2 (values (bignum::%add-with-carry u-hi 0 carry))
		   lo)))

;; uceil(unudge(u, +odd)) = (u + odd + 3) >> 2
(defun uceil-nudge (u-hi u-lo odd)
  (declare (type word u-hi u-lo)
	   (type bit odd))
  (multiple-value-bind (lo carry)
      (bignum::%add-with-carry u-lo (+ 3 odd) 0)
    (shift-right-2 (values (bignum::%add-with-carry u-hi 0 carry))
		   lo)))

;; ufloor(unudge(u, -odd)) = (u - odd) >> 2
(defun ufloor-nudge (u-hi u-lo odd)
  (declare (type word u-hi u-lo)
	   (type bit odd))
  (multiple-value-bind (lo borrow)
      (bignum::%subtract-with-borrow u-lo odd 1)
    (shift-right-2 (values (bignum::%subtract-with-borrow u-hi 0 borrow))
		   lo)))

;; (unsigned __int128)x * y, done the way it's taught in school, but with
;; 32-bit digits:
;;
;;                     x1     x0
;;                  *  y1     y0
;;                  ------------
;;                     x0 * y0
;;              x0 * y1
;;              x1 * y0
;;       x1 * y1
;;       -----------------------
;;       r3     r2     r1     r0
(defun multiply-words (x1 x0 y1 y0)
  "The four words of X*Y, most significant first, where X1 and X0 are the
  high and low words of X, and Y1 and Y0 are those of Y."
  (declare (type word x1 x0 y1 y0))
  (multiple-value-bind (p1 r0)
      (bignum::%multiply x0 y0)
    (multiple-value-bind (p2 p1)
	(bignum::%multiply-and-add x0 y1 p1)
      (multiple-value-bind (carry r1)
	  (bignum::%multiply-and-add x1 y0 p1)
	(multiple-value-bind (r3 r2)
	    (bignum::%multiply-and-add x1 y1 p2 carry)
	  (values r3 r2 r1 r0))))))

;; In C, this is
;;
;;   unsigned __int128 full = (unsigned __int128)x * c.pmHi;
;;   uint64_t hi = full>>64;
;;   uint64_t mid1 = full;
;;   uint64_t sticky = 1;
;;   if ((hi & ((1ULL<<c.s)-1)) == 0) {
;;     uint64_t mid2 = ((unsigned __int128)x * c.pmLo) >> 64;
;;     sticky = (mid1-mid2 > 1);
;;     hi -= mid1 < mid2;
;;   }
;;   return (hi>>c.s) | sticky;
;;
;; C-HI and C-LO are c.pmHi and c.pmLo, which are still 64-bit integers from
;; the table, and not two words.  HI and LO are the words of hi; MID-HI and
;; MID-LO are the words of mid1; and LOW-HI and LOW-LO are the words of mid2.
(defun uscale-words (x-hi x-lo c-hi c-lo s)
  "Scale X by the power of 10 given by C-HI, C-LO and S from PRESCALE.
  Returns the high and low words of the unrounded result.  X-HI and X-LO
  are the high and low words of X, which must be at least 2^62."
  (declare (type word x-hi x-lo)
	   (type (unsigned-byte 64) c-hi c-lo)
	   (type (integer 1 63) s))
  (multiple-value-bind (hi lo mid-hi mid-lo)
      ;; full = x * c.pmHi, where C-HI always has 64 bits.
      (multiply-words x-hi x-lo
		      (bignum::%bignum-ref c-hi 1)
		      (bignum::%bignum-ref c-hi 0))
    (declare (type word hi lo mid-hi mid-lo))
    (let ((sticky 1))
      (declare (type bit sticky))
      ;; (hi & ((1ULL<<c.s)-1)) == 0
      ;;
      ;; Only if the bits to be shifted out are all zero does the rest
      ;; of the product matter.
      (when (if (< s 32)
		(zerop (ldb (byte s 0) lo))
		(and (zerop lo)
		     (zerop (ldb (byte (- s 32) 0) hi))))
	(multiple-value-bind (c1 c0)
	    (split-words c-lo)
	  ;; mid2 = (x * c.pmLo) >> 64, so the low two words of the product
	  ;; aren't used.
	  (multiple-value-bind (low-hi low-lo)
	      (multiply-words x-hi x-lo c1 c0)
	    ;; D1 and D0 are the words of mid1 - mid2.
	    (multiple-value-bind (d0 borrow)
		(bignum::%subtract-with-borrow mid-lo low-lo 1)
	      (multiple-value-bind (d1 borrow)
		  (bignum::%subtract-with-borrow mid-hi low-hi borrow)
		;; sticky = (mid1-mid2 > 1)
		(setf sticky (if (and (zerop d1) (<= d0 1)) 0 1))
		;; hi -= mid1 < mid2.  There was a borrow from the last
		;; subtraction exactly when mid1 < mid2, so keep going.
		(multiple-value-bind (new-lo borrow)
		    (bignum::%subtract-with-borrow lo 0 borrow)
		  (setf lo new-lo)
		  (setf hi (values (bignum::%subtract-with-borrow
				    hi 0 borrow)))))))))
      ;; (hi>>c.s) | sticky
      (values (ash hi (- s))
	      (if (< s 32)
		  (logior (ash lo (- s))
			  (bignum::%ashl hi (- 32 s))
			  sticky)
		  (logior (ash hi (- 32 s))
			  sticky))))))

;; Floor of log10(2^x)
(defun log10-pow-2 (x)
  (declare (type (integer -1650 1650) x))
  (ash (* x 78913) -18))

;; Floor of log2(10^x)
(defun log2-pow-10 (x)
  (declare (type (integer -642 642) x))
  (ash (* x 108853) -15))

;; Floor of log10(3/4*2^e)
(defun skewed (e)
  (declare (type (integer #.(+ +double-min-e+ +double-extra-bits+)
			  #.(+ +double-max-e+ +double-extra-bits+))
		 e))
  (ash (- (* e 631305)
	  261663)
       -21))

;; prescale in C, which returns the values in a struct: pmHi, pmLo, and s.
(defun prescale (e p lp)
  "Return the table entry for 10^P and the shift to use when scaling a
  64-bit integer by 2^E*10^P.  LP is LOG2-POW-10 of P."
  (declare (type (integer -1192 1074) e)
	   (type (integer #.+pow10-min+ #.+pow10-max+) p)
	   (type (integer -1157 1152) lp))
  (assert (<= +pow10-min+ p +pow10-max+))
  ;; s = -(e + lp + 3), but C doesn't have the limit of 63.  If the shift
  ;; is 63 or more, the result is less than 1/2, so it's rounded to 0
  ;; whatever the shift is.
  (let ((s (min 63 (- (+ e lp 3))))
	(p (- p +pow10-min+)))
    (values (aref +pow10-tab+ p 0)
	    (aref +pow10-tab+ p 1)
	    s)))


;; This takes the place of FixedWidth in C, but the caller gives the position
;; of the last digit instead of the number of digits.  So P is already known,
;; and it can't give one digit too many, which C has to check for.  What's
;; left of the C code is
;;
;;   unrounded u = uscale(m, prescale(e, p, log2Pow10(p)));
;;   uint64_t d = uround(u);
(defun fixed-position (m-hi m-lo e position)
  "Return the high and low words of the integer D such that D*10^POSITION
  is M*2^E rounded to a multiple of 10^POSITION, with ties to even.  M-HI,
  M-LO, and E are from UNPACK64, and D must be less than 10^18."
  (declare (type word m-hi m-lo)
	   (type unpacked-exponent e)
	   (type (integer #.(- +pow10-max+) #.(- +pow10-min+)) position))
  (let ((p (- position)))
    (multiple-value-bind (pre-hi pre-lo pre-s)
	(prescale e p (log2-pow-10 p))
      (multiple-value-bind (hi lo)
	  (uscale-words m-hi m-lo pre-hi pre-lo pre-s)
	(uround-words hi lo)))))

;; This is Short in C, with these differences:
;;
;;   - SHORT-AUX has most of it, so it can be used for single-floats too.  C
;;     has 11 and -1085 where this has B and MIN-E.
;;   - C also removes the trailing zeros, but here DIGITS-STRING does that.
;;
;; M, min, max, dmin, dmax, and d are each two words.
(defun short-aux (m-hi m-lo e b min-e)
  "Do the work of SHORT for the float M*2^E, where M-HI, M-LO, and E are from
  UNPACK64.  B is the number of zero bits below the significand in M for a
  normal float.  MIN-E is the value of E for the smallest positive normal
  float; a smaller E means the float is denormal."
  (declare (type word m-hi m-lo)
	   (type unpacked-exponent e)
	   (type (integer #.+double-extra-bits+ 63) b)
	   (type (integer #.+double-min-e+ #.+single-min-e+) min-e))
  (let* (;; if (e < -1085) b = 11 + (-1085 - e);
	 (b (if (< e min-e)
		(+ b (- min-e e))
		b))
	 ;; m == 1ULL<<63 && e > -1085
	 ;;
	 ;; F is a power of 2, so the next smaller float is
	 ;; closer than the next larger one.
	 (closer (and (= m-hi #x80000000)
		      (zerop m-lo)
		      (> e min-e)))
	 ;; p = -skewed(e+b) or p = -log10Pow2(e+b)
	 (p (- (if closer
		   (skewed (+ e b))
		   (log10-pow-2 (+ e b)))))
	 ;; odd = (m>>b) & 1
	 (odd (if (if (< b 32)
		      (logbitp b m-lo)
		      (logbitp (- b 32) m-hi))
		  1
		  0)))
    (declare (type (integer #.+double-extra-bits+ 63) b)
	     (type bit odd))
    (flet ((power (n)
	     ;; The words of 1ULL<<N.
	     (declare (type (integer #.(- +double-extra-bits+ 2) 62) n))
	     (values (bignum::%ashl (if (< n 32) 0 1) (logand n 31))
		     (bignum::%ashl (if (< n 32) 1 0) (logand n 31)))))
      ;; min = m - (1ULL<<(b-2)) or min = m - (1ULL<<(b-1))
      (multiple-value-bind (min-hi min-lo)
	  (multiple-value-bind (half-hi half-lo)
	      (power (if closer (- b 2) (- b 1)))
	    (multiple-value-bind (lo borrow)
		(bignum::%subtract-with-borrow m-lo half-lo 1)
	      (values (values (bignum::%subtract-with-borrow
			       m-hi half-hi borrow))
		      lo)))
	(declare (type word min-hi min-lo))
	;; max = m + (1ULL<<(b-1))
	(multiple-value-bind (max-hi max-lo)
	    (multiple-value-bind (half-hi half-lo)
		(power (- b 1))
	      (multiple-value-bind (lo carry)
		  (bignum::%add-with-carry m-lo half-lo 0)
		(values (values (bignum::%add-with-carry
				 m-hi half-hi carry))
			lo)))
	  (declare (type word max-hi max-lo))
	  (multiple-value-bind (pre-hi pre-lo pre-s)
	      (prescale e p (log2-pow-10 p))
	    ;; dmin = uceil(unudge(uscale(min, pre), +odd))
	    (multiple-value-bind (dmin-hi dmin-lo)
		(multiple-value-bind (hi lo)
		    (uscale-words min-hi min-lo pre-hi pre-lo pre-s)
		  (uceil-nudge hi lo odd))
	      ;; dmax = ufloor(unudge(uscale(max, pre), -odd))
	      (multiple-value-bind (dmax-hi dmax-lo)
		  (multiple-value-bind (hi lo)
		      (uscale-words max-hi max-lo
				    pre-hi pre-lo pre-s)
		    (ufloor-nudge hi lo odd))
		;; C computes d0 = dmax / 10 * 10, and then tests
		;; d0 >= dmin.  Since d0 = dmax - dmax % 10, that's
		;; the same as dmax % 10 <= dmax - dmin.  WIDTH is
		;; dmax - dmin, and REM is dmax % 10.
		;;
		;; The interval is less than 10 wide, so the low
		;; words are enough to get its width.
		(let ((width (values (bignum::%subtract-with-borrow
				      dmax-lo dmin-lo 1))))
		  ;; dmax / 10 and dmax % 10, one word at a time.
		  (multiple-value-bind (q-hi rem)
		      (truncate dmax-hi 10)
		    (multiple-value-bind (q-lo rem)
			(bignum::%floor rem dmax-lo 10)
		      (cond ((<= rem width)
			     ;; d0 >= dmin, so use dmax/10.
			     (values q-hi q-lo (- 1 p)))
			    ((zerop width)
			     ;; dmin == dmax
			     (values dmin-hi dmin-lo (- p)))
			    (t
			     ;; d = uround(uscale(m, pre))
			     (multiple-value-bind (hi lo)
				 (uscale-words m-hi m-lo
					       pre-hi pre-lo pre-s)
			       (multiple-value-bind (d-hi d-lo)
				   (uround-words hi lo)
				 (values d-hi d-lo
					 (- p)))))))))))))))))

(defun short (f)
  "Return the high and low words of D, and P, such that D*10^P is the
  shortest decimal that reads back as F, and the closest to F of that
  length, except that D can have trailing zeros.  F must be a positive,
  finite single-float or double-float."
  (multiple-value-bind (m-hi m-lo e)
      (unpack64 f)
    (if (typep f 'single-float)
	(short-aux m-hi m-lo e +single-extra-bits+ +single-min-e+)
	(short-aux m-hi m-lo e +double-extra-bits+ +double-min-e+))))

;; This is countDigits in C, but N is less than 10^9.
(defun digit-count (n)
  "The number of decimal digits in N, which must be less than 10^9."
  (declare (type (integer 0 999999999) n))
  (cond ((< n 10000)
	 (if (< n 100)
	     (if (< n 10) 1 2)
	     (if (< n 1000) 3 4)))
	((< n 1000000)
	 (if (< n 100000) 5 6))
	((< n 10000000) 7)
	((< n 100000000) 8)
	(t 9)))

;; This is trimZeros in C, but X is less than 10^9, so it fits in a word.  C
;; cuts 8, 4, 2, and then 1 zeros, using 64-bit multiplies instead of
;; divisions.
(defun trim-zeros (x p)
  "Remove the trailing zeros from X, adding 1 to P for each one, so that
  X*10^P stays the same.  Returns the new X and P."
  (declare (type (integer 0 999999999) x)
	   (fixnum p))
  (unless (zerop x)
    (loop
      (multiple-value-bind (quot rem)
	  (truncate x 10)
	(unless (zerop rem)
	  (return))
	(setf x quot)
	(incf p))))
  (values x p))

;; This is formatBase10 in C, but X is less than 10^9, and it stores one
;; digit at a time.
(defun format-base10 (string x start end)
  "Store the decimal digits of X in STRING from START to END, with leading
  zeros if there are fewer digits than that."
  (declare (type (simple-array character (*)) string)
	   (type (integer 0 999999999) x)
	   (type (integer 0 18) start end))
  (loop while (> end start)
	do (multiple-value-bind (quot rem)
	       (truncate x 10)
	     (decf end)
	     (setf (schar string end)
		   (code-char (+ rem #.(char-code #\0))))
	     (setf x quot))))

;; C calls trimZeros and formatBase10 with all of D.  Here D is split into two
;; parts of 9 digits, HIGH and LOW, so that each part fits in a word:
;; D = HIGH*10^9 + LOW.
(defun digits-string (d-hi d-lo p)
  "Return the position of the decimal point and the digit string of D*10^P,
  without trailing zeros.  D-HI and D-LO are the high and low words of D,
  which must be less than 10^18."
  (declare (type word d-hi d-lo)
	   (type (integer -400 400) p))
  (multiple-value-bind (high low)
      (bignum::%floor d-hi d-lo 1000000000)
    (declare (type (integer 0 999999999) high low))
    (let* ((count (if (zerop high)
		      (digit-count low)
		      (+ 9 (digit-count high))))
	   (k (+ p count)))
      (declare (type (integer 0 18) count))
      (when (and (zerop low) (plusp high))
	(setf low high)
	(setf high 0)
	(incf p 9))
      (multiple-value-bind (low p)
	  (trim-zeros low p)
	;; END is the number of digits left, and the digits of LOW start at
	;; SPLIT.
	(let* ((end (- k p))
	       (string (make-string end))
	       (split (if (zerop high) 0 (- count 9))))
	  (declare (type (integer 0 18) end)
		   (type (integer 0 9) split))
	  (format-base10 string low split end)
	  (format-base10 string high 0 split)
	  (values k string))))))

;; Not in the C code.  FLONUM-TO-DIGITS uses this when it isn't given a
;; position.
(defun uscale-float-digits (f)
  (multiple-value-bind (d-hi d-lo p)
      (short f)
    (digits-string d-hi d-lo p)))

;; Not in the C code.  FLONUM-TO-DIGITS uses this when it's given a position,
;; so it has to return the same kind of result as BURGER-DYBVIG-DIGITS: if the
;; shortest digits end before the position, it returns those instead of more
;; digits of the exact value.
(defun uscale-fixed-digits (f position relativep)
  "Return the position of the decimal point and the digit string of F
  rounded to a multiple of 10^POSITION, with ties to even.  If RELATIVEP is
  true, POSITION is instead the number of digits wanted, counting from the
  decimal point if F is less than 1.  There are no trailing zeros, and no
  more digits than needed to read back as F.  If F rounds to zero, there
  is one digit, which is beyond the last place wanted."
  (declare (type (or single-float double-float) f)
	   (fixnum position))
  (multiple-value-bind (m-hi m-lo e)
      (unpack64 f)
    (let ((limit (+ (log10-pow-2 (+ e 63)) 2))
	  ;; The number of digits that any decimal can have and still be
	  ;; the same after it's converted to a float and back.
	  (safe-digits (if (typep f 'single-float)
			   (if (< e +single-min-e+) 0 6)
			   (if (< e +double-min-e+) 0 15))))
      ;; F is less than 10^LIMIT.
      (labels ((digits-at (position)
		 (declare (fixnum position))
		 ;; With this few digits, F can't have shorter digits that
		 ;; have to be used instead.
		 (if (<= 0 (- limit position) safe-digits)
		     (multiple-value-bind (d-hi d-lo)
			 (fixed-position m-hi m-lo e position)
		       (if (and (zerop d-hi) (zerop d-lo))
			   (check-shortest position)
			   (digits-string d-hi d-lo position)))
		     (check-shortest position)))
	       (check-shortest (position)
		 (declare (fixnum position))
		 (multiple-value-bind (k digits)
		     (uscale-float-digits f)
		   (declare (type (integer -400 400) k)
			    (type (simple-array character (*)) digits))
		   (if (>= (- k (length digits)) position)
		       (values k digits)
		       (multiple-value-bind (d-hi d-lo)
			   ;; F is less than 10^(K+1)/10, so this is still 0
			   ;; if POSITION is larger than K + 1.
			   (fixed-position m-hi m-lo e (min position (1+ k)))
			 (if (and (zerop d-hi) (zerop d-lo))
			     (let ((last (1- (if (string= digits "1")
						 k
						 (min (1+ k) position)))))
			       (multiple-value-bind (d-hi d-lo)
				   (fixed-position m-hi m-lo e last)
				 (digits-string d-hi d-lo last)))
			     (digits-string d-hi d-lo position)))))))
	(if relativep
	    (let ((int-digits (max (the fixnum
					(values (uscale-float-digits f)))
				   0)))
	      (multiple-value-bind (new-k new-digits)
		  (digits-at (- int-digits position))
		(declare (fixnum new-k))
		;; If rounding gave another digit before the point, use
		;; one more place, so the number of digits is the same
		;; as when it doesn't.
		(if (or (minusp position)
			(> new-k int-digits))
		    (digits-at (- int-digits position 1))
		    (values new-k new-digits))))
	    (digits-at position))))))

;; This is pack64 in C, but it also checks for overflow and underflow.  C
;; replaces the top bit of M, if it's set, with the exponent:
;;
;;   if((m & (1ULL<<52)) != 0)
;;     m = (m&~(1ULL<<52)) | ((uint64_t)(1075+e)<<52);
;;
;; Adding (1074+e)<<52 to M gives the same result.  Only the high word
;; changes, where bit 52 of M is bit 20.
(defun pack64-words (hi lo e)
  "Return the double-float M*2^E, where HI and LO are the high and low words
  of M, or NIL if it's zero or too large.  M must be at most 2^53, and can
  only be less than 2^52 if E is -1074."
  (declare (type word hi lo)
	   (type (integer -1074 1200) e))
  ;; If M has its top bit set, adding it also adds 1 to the exponent.
  (let ((high (+ (ash (+ e 1074) 20) hi)))
    (unless (or (>= high #x7ff00000)
		(and (zerop high)
		     (zerop lo)))
      (kernel:make-double-float high lo))))

;; The same for single-floats, where M is only one word.  Not in the C code.
(defun pack32 (m e)
  "Return the single-float M*2^E, or NIL if it's zero or too large.  M must
  be at most 2^24, and can only be less than 2^23 if E is -149."
  (declare (type word m)
	   (type (integer -149 1200) e))
  ;; Exponents from 255 are too large.  The limits keep BITS in a word.
  (let ((bits (+ (ash (min (+ e 149) 255) 23)
		 (ldb (byte 25 0) m))))
    (unless (or (>= bits #x7f800000)
		(zerop bits))
      (kernel:make-single-float bits))))

;; This is Parse in C, but for single-floats too.  C has 53 and 1074 where
;; SCALE has DIGITS and MAX-E.
(defun parse (d p format)
  "Return D*10^P rounded to the nearest float of type FORMAT, which is
  SINGLE-FLOAT or DOUBLE-FLOAT, with ties to even.  D must be positive.
  Returns NIL if the result would overflow or underflow to zero."
  (declare (type (unsigned-byte 64) d)
	   (type (integer #.+pow10-min+ #.+pow10-max+) p))
  (flet ((scale (digits max-e)
	   ;; Return the high and low words of M, and E, such that M*2^-E
	   ;; is D*10^P rounded to DIGITS bits.
	   ;;
	   ;; D-HI and D-LO are the words of d<<(64-b), and SHIFT is 64-b.
	   (multiple-value-bind (d-hi d-lo shift)
	       (multiple-value-bind (hi lo)
		   (split-words d)
		 (normalize-words hi lo))
	     (let* ((b (- 64 shift))
		    (lp (log2-pow-10 p))
		    (e (min max-e (- digits b lp))))
	       (declare (type (integer 1 64) b)
			(type (integer -1200 1074) e))
	       ;; u = uscale(d<<(64-b), prescale(e-(64-b), p, lp))
	       (multiple-value-bind (pre-hi pre-lo pre-s)
		   (prescale (- e shift) p lp)
		 (multiple-value-bind (hi lo)
		     (uscale-words d-hi d-lo pre-hi pre-lo pre-s)
		   (declare (type word hi lo))
		   ;; M can have one bit too many, which is bit DIGITS + 2
		   ;; of the unrounded value.  If so, do
		   ;;
		   ;;   u = (u>>1) | u&1;
		   ;;   e -= 1;
		   ;;
		   ;; C also does this if M would round up to 2^53, but
		   ;; PACK64-WORDS and PACK32 handle that.
		   (when (if (= digits 53)
			     (logbitp 23 hi)
			     (logbitp 26 lo))
		     (setf lo (logior (ash lo -1)
				      (ash (logand hi 1) 31)
				      (logand lo 1)))
		     (setf hi (ash hi -1))
		     (decf e))
		   (multiple-value-bind (m-hi m-lo)
		       (uround-words hi lo)
		     (values m-hi m-lo e))))))))
    (ecase format
      (single-float
       (multiple-value-bind (m-hi m-lo e)
	   (scale 24 149)
	 (declare (ignore m-hi))
	 (pack32 m-lo (- e))))
      (double-float
       (multiple-value-bind (m-hi m-lo e)
	   (scale 53 1074)
	 (pack64-words m-hi m-lo (- e)))))))
		      
(declaim (ext:end-block))


;;; Timing code.  COMPARE-SHORTEST and COMPARE-FORMAT compare this with
;;; Burger-Dybvig.  COMPARE-PARSE compares PARSE with LISP::MAKE-FLOAT-AUX.
#||
(defun time-short (&optional (n 1000000))
  (dolist (x '(0.1d0 2.2250738585072014d-308 0.1f0 3.4028235f38))
    (format t "~&uscale-float-digits ~S~%" x)
    (time (dotimes (i n)
	    (uscale-float-digits x)))))

(defun time-digits-string (&optional (n 1000000))
  (dolist (d '(1 123456789 12345678901234567))
    (format t "~&digits-string ~D~%" d)
    (let ((d-hi (ldb (byte 32 32) d))
	  (d-lo (ldb (byte 32 0) d)))
      (time (dotimes (i n)
	      (digits-string d-hi d-lo 0))))))

(defun compare-shortest (&optional (count 100000))
  "Time USCALE-FLOAT-DIGITS against BURGER-DYBVIG-DIGITS on the same
  floats."
  (flet ((run (label generator)
	   (let ((data (make-array count))
		 (differ 0))
	     (dotimes (i count)
	       (let ((f (funcall generator)))
		 (setf (svref data i) f)
		 (multiple-value-bind (k digits)
		     (uscale-float-digits f)
		   (multiple-value-bind (k2 digits2)
		       (lisp::burger-dybvig-digits f)
		     (unless (and (= k k2)
				  (string= digits digits2))
		       (incf differ))))))
	     (format t "~&~%;;; ~A: ~D of ~D differ~%" label differ count)
	     (format t "~&;;; ~A, uscale-float-digits~%" label)
	     (time (dotimes (i count)
		     (uscale-float-digits (svref data i))))
	     (format t "~&;;; ~A, burger-dybvig-digits~%" label)
	     (time (dotimes (i count)
		     (lisp::burger-dybvig-digits (svref data i)))))))
    (run "Random doubles"
	 #'(lambda ()
	     (kernel:make-double-float (+ #x00100000 (random #x7fe00000))
				       (random (ash 1 32)))))
    (run "Doubles, 1 to 1000"
	 #'(lambda ()
	     (+ 1 (random 999d0))))
    (run "Short doubles"
	 #'(lambda ()
	     (coerce (/ (1+ (random 100000)) (expt 10 (random 6)))
		     'double-float)))
    (run "Random singles"
	 #'(lambda ()
	     (kernel:make-single-float (+ #x00800000 (random #x7f000000)))))
    (run "Singles, 1 to 1000"
	 #'(lambda ()
	     (+ 1 (random 999f0))))
    (run "Short singles"
	 #'(lambda ()
	     (coerce (/ (1+ (random 100000)) (expt 10 (random 6)))
		     'single-float)))))

(defun compare-format (&optional (count 100000))
  "Time ~,3F and ~,6E with USCALE-FIXED-DIGITS and with Burger-Dybvig."
  (let ((data (make-array count))
	;; Not #'LISP::FLONUM-TO-DIGITS, because the compiler assumes a
	;; global function doesn't change and would look it up again.
	(new (fdefinition 'lisp::flonum-to-digits))
	(lisp::*enable-package-locked-errors* nil))
    (dotimes (i count)
      (setf (svref data i) (+ 1 (random 999d0))))
    (unwind-protect
	 (loop for (label function) in (list (list "uscale" new)
					     (list "Burger-Dybvig"
						   #'lisp::burger-dybvig-digits))
	       do
		  (setf (fdefinition 'lisp::flonum-to-digits) function)
		  (dolist (control '("~,3F" "~,6E"))
		    (format t "~&~%;;; ~A, ~A~%" control label)
		    (let ((total 0))
		      (declare (fixnum total))
		      (time (dotimes (i count)
			      (incf total
				    (length (format nil control
						    (svref data i))))))
		      (format t "~&;;; ~D characters~%" total))))
      (setf (fdefinition 'lisp::flonum-to-digits) new))))

(defun compare-parse (&optional (count 100000))
  "Time PARSE against LISP::MAKE-FLOAT-AUX on the same digits, and against
  reading the whole number with READ-FROM-STRING."
  (flet ((run (label format generator)
	   (let ((floats (make-array count))
		 (strings (make-array count))
		 (numbers (make-array count))
		 (powers (make-array count))
		 (exponents (make-array count))
		 (divisors (make-array count))
		 (differ 0))
	     (dotimes (i count)
	       (let ((f (funcall generator)))
		 (setf (svref floats i) f)
		 (setf (svref strings i) (prin1-to-string f))
		 (multiple-value-bind (d p)
		     (multiple-value-bind (k digits)
			 (uscale-float-digits f)
		       (values (parse-integer digits)
			       (- k (length digits))))
		   ;; Split this up the way the reader does.  Numbers from
		   ;; 10^-3 to 10^7 are printed without an exponent.
		   (let ((fraction 0)
			 (exponent 0))
		     (cond ((<= 1f-3 f 1f7)
			    (when (plusp p)
			      (setf d (* d (expt 10 p)))
			      (setf p 0))
			    (setf fraction (- p)))
			   (t
			    (setf fraction (1- (length (format nil "~D" d))))
			    (setf exponent (+ p fraction))))
		     (setf (svref numbers i) d)
		     (setf (svref powers i) p)
		     (setf (svref exponents i) exponent)
		     (setf (svref divisors i) (expt 10 fraction))))
		 (unless (= f
			    (parse (svref numbers i) (svref powers i) format)
			    (lisp::make-float-aux (svref exponents i)
						  (svref numbers i)
						  (svref divisors i)
						  format
						  *standard-input*))
		   (incf differ))))
	     (format t "~&~%;;; ~A: ~D of ~D differ~%" label differ count)
	     (format t "~&;;; ~A, parse~%" label)
	     (time (dotimes (i count)
		     (parse (svref numbers i) (svref powers i) format)))
	     (format t "~&;;; ~A, make-float-aux~%" label)
	     (time (dotimes (i count)
		     (lisp::make-float-aux (svref exponents i)
					   (svref numbers i)
					   (svref divisors i)
					   format
					   *standard-input*)))
	     (format t "~&;;; ~A, read-from-string~%" label)
	     (let ((bad 0))
	       (time (dotimes (i count)
		       (unless (= (read-from-string (svref strings i))
				  (svref floats i))
			 (incf bad))))
	       (format t "~&;;; ~D read wrong~%" bad)))))
    (run "Random doubles" 'double-float
	 #'(lambda ()
	     (kernel:make-double-float (+ #x00100000 (random #x7fd00000))
				       (random (ash 1 32)))))
    (run "Doubles, 1 to 1000" 'double-float
	 #'(lambda ()
	     (+ 1 (random 999d0))))
    (run "Random singles" 'single-float
	 #'(lambda ()
	     (kernel:make-single-float (+ #x00800000 (random #x7e800000)))))
    (run "Singles, 1 to 1000" 'single-float
	 #'(lambda ()
	     (+ 1 (random 999f0))))))
||#
