# Changelog

## [1.6.0](https://github.com/janekx21/owl-ms-language-server/compare/v1.5.3...v1.6.0) (2026-12-14)


### Features

* [#246](https://github.com/janekx21/owl-ms-language-server/issues/246) resolve functional todos ([#255](https://github.com/janekx21/owl-ms-language-server/issues/255)) ([2bcee83](https://github.com/janekx21/owl-ms-language-server/commit/2bcee8375cf1e442cdd3853230e2ecdef26b2842))

## [1.5.3](https://github.com/janekx21/owl-ms-language-server/compare/v1.5.2...v1.5.3) (2026-12-11)


### Bug Fixes

* revert pre publish compile & add install in cd.yml ([a7c1a6d](https://github.com/janekx21/owl-ms-language-server/commit/a7c1a6ddd478bf7e8b5f8c84964c2211a516f16a))

## [1.5.2](https://github.com/janekx21/owl-ms-language-server/compare/v1.5.1...v1.5.2) (2026-12-11)


### Bug Fixes

* [#249](https://github.com/janekx21/owl-ms-language-server/issues/249) remove pre publish compile ([c7d1986](https://github.com/janekx21/owl-ms-language-server/commit/c7d1986e849ee14e52d8c297908ae478edf8ffff))

## [1.5.1](https://github.com/janekx21/owl-ms-language-server/compare/v1.5.0...v1.5.1) (2026-12-11)


### Bug Fixes

* [#249](https://github.com/janekx21/owl-ms-language-server/issues/249) change turtle version & release the two new crates ([#250](https://github.com/janekx21/owl-ms-language-server/issues/250)) ([329a5f8](https://github.com/janekx21/owl-ms-language-server/commit/329a5f8b08e7c8673b94cd1a41e93a5bf8f4f14d))

## [1.5.0](https://github.com/janekx21/owl-ms-language-server/compare/v1.4.0...v1.5.0) (2026-11-19)


### Features

* [#229](https://github.com/janekx21/owl-ms-language-server/issues/229) add rename for ttl files omn -&gt; ttl ([#233](https://github.com/janekx21/owl-ms-language-server/issues/233)) ([ffc79bc](https://github.com/janekx21/owl-ms-language-server/commit/ffc79bc90c3be697dc5dab2a7a406e8dfd077eb9))
* [#230](https://github.com/janekx21/owl-ms-language-server/issues/230) handle deep imports (parent [#207](https://github.com/janekx21/owl-ms-language-server/issues/207)) ([#238](https://github.com/janekx21/owl-ms-language-server/issues/238)) ([5206c84](https://github.com/janekx21/owl-ms-language-server/commit/5206c8461618c076a3cc21b30fc86c2002cc634d))
* [#236](https://github.com/janekx21/owl-ms-language-server/issues/236) replace import url with iri ([#241](https://github.com/janekx21/owl-ms-language-server/issues/241)) ([73ccb87](https://github.com/janekx21/owl-ms-language-server/commit/73ccb8716f0ba958679324d2b27be3fe0967216e))
* [#240](https://github.com/janekx21/owl-ms-language-server/issues/240) validate iri on creation ([#242](https://github.com/janekx21/owl-ms-language-server/issues/242)) ([d0b9d07](https://github.com/janekx21/owl-ms-language-server/commit/d0b9d0718f3dc9bdb8a80a7f42440a0368d635f9))
* [#58](https://github.com/janekx21/owl-ms-language-server/issues/58) folding ranges ([#244](https://github.com/janekx21/owl-ms-language-server/issues/244)) ([399ebf9](https://github.com/janekx21/owl-ms-language-server/commit/399ebf90a0956a0e01f2f660224f0bc566438b7b))

## [1.4.0](https://github.com/janekx21/owl-ms-language-server/compare/v1.3.0...v1.4.0) (2026-10-21)


### Features

* [#219](https://github.com/janekx21/owl-ms-language-server/issues/219) add support for OWL-API style inverse object property ([#225](https://github.com/janekx21/owl-ms-language-server/issues/225)) ([9210020](https://github.com/janekx21/owl-ms-language-server/commit/92100209630c746bd72ba365f39d588a9bf239c9))
* [#228](https://github.com/janekx21/owl-ms-language-server/issues/228) add rename for ofn files (but only from omn files) ([#231](https://github.com/janekx21/owl-ms-language-server/issues/231)) ([d948f8a](https://github.com/janekx21/owl-ms-language-server/commit/d948f8a3f091866eedcac3edc95f0e6cbf7025ad))


### Bug Fixes

* [#213](https://github.com/janekx21/owl-ms-language-server/issues/213) OntoGraph-lite language conflict ([#214](https://github.com/janekx21/owl-ms-language-server/issues/214)) ([f6f3711](https://github.com/janekx21/owl-ms-language-server/commit/f6f37115f858140bf256c4b2b76576d4a0431fe4))
* [#216](https://github.com/janekx21/owl-ms-language-server/issues/216) non ascii prefix names ([#222](https://github.com/janekx21/owl-ms-language-server/issues/222)) ([#222](https://github.com/janekx21/owl-ms-language-server/issues/222)) ([e23c94c](https://github.com/janekx21/owl-ms-language-server/commit/e23c94c182b514dad3323b15af48827d0dd09738))
* [#217](https://github.com/janekx21/owl-ms-language-server/issues/217) language tags with digits yield errors ([#223](https://github.com/janekx21/owl-ms-language-server/issues/223)) ([af5df87](https://github.com/janekx21/owl-ms-language-server/commit/af5df878691568c8cd0ac3e1080f2a01b3c57da3))
* [#218](https://github.com/janekx21/owl-ms-language-server/issues/218) support full iri outside ascii set ([#224](https://github.com/janekx21/owl-ms-language-server/issues/224)) ([844ba20](https://github.com/janekx21/owl-ms-language-server/commit/844ba2094478b4596b6b1e64862a60cf9e5931c5))
* [#220](https://github.com/janekx21/owl-ms-language-server/issues/220) turtle comment runs past a lone carige return ([#226](https://github.com/janekx21/owl-ms-language-server/issues/226)) ([629031a](https://github.com/janekx21/owl-ms-language-server/commit/629031a97cb92f0918bbf57952443132aa408738))
* [#221](https://github.com/janekx21/owl-ms-language-server/issues/221) ttl prefix declaration with whitespace ([#227](https://github.com/janekx21/owl-ms-language-server/issues/227)) ([16218f8](https://github.com/janekx21/owl-ms-language-server/commit/16218f83a9c5f6e616d37604f7c3e3a91fa4bde9))

## [1.3.0](https://github.com/janekx21/owl-ms-language-server/compare/v1.2.0...v1.3.0) (2026-10-12)


### Features

* [#145](https://github.com/janekx21/owl-ms-language-server/issues/145) add code action for label creation ([#211](https://github.com/janekx21/owl-ms-language-server/issues/211)) ([f9bec1f](https://github.com/janekx21/owl-ms-language-server/commit/f9bec1fa49cae9312dcaed31e2a83529defe4957))
* [#146](https://github.com/janekx21/owl-ms-language-server/issues/146) shorten iris on format ([#203](https://github.com/janekx21/owl-ms-language-server/issues/203)) ([e0f0329](https://github.com/janekx21/owl-ms-language-server/commit/e0f0329e9bc273dc314bb5f92b98f17c1e4b964e))
* [#206](https://github.com/janekx21/owl-ms-language-server/issues/206) add omn texmate grammar for diff in vscode ([#210](https://github.com/janekx21/owl-ms-language-server/issues/210)) ([eaaef0d](https://github.com/janekx21/owl-ms-language-server/commit/eaaef0d6ca5ed520c67e628b655e42bc7560d10c))
* [#208](https://github.com/janekx21/owl-ms-language-server/issues/208) language priority list ([#209](https://github.com/janekx21/owl-ms-language-server/issues/209)) ([4482878](https://github.com/janekx21/owl-ms-language-server/commit/448287837a7b601c2208d801765be31d4b0c3491))
* [#23](https://github.com/janekx21/owl-ms-language-server/issues/23) support for rdf turtle syntax ([#205](https://github.com/janekx21/owl-ms-language-server/issues/205)) ([595826d](https://github.com/janekx21/owl-ms-language-server/commit/595826d6b400467c4dc3d77906a4f526c89a1b60))

## [1.2.0](https://github.com/janekx21/owl-ms-language-server/compare/v1.1.0...v1.2.0) (2026-09-17)


### Features

* [#147](https://github.com/janekx21/owl-ms-language-server/issues/147) add code action to create prefix from full iri ([#199](https://github.com/janekx21/owl-ms-language-server/issues/199)) ([58a4ee4](https://github.com/janekx21/owl-ms-language-server/commit/58a4ee44149dffdbe4ac2ac00dffe543fe102198))
* [#179](https://github.com/janekx21/owl-ms-language-server/issues/179) add missing prefix diagnostic ([#196](https://github.com/janekx21/owl-ms-language-server/issues/196)) ([7443ecc](https://github.com/janekx21/owl-ms-language-server/commit/7443ecc8360bfc21ba650872eb40e526d14d98ef))
* [#192](https://github.com/janekx21/owl-ms-language-server/issues/192) add file path godot definition ([#194](https://github.com/janekx21/owl-ms-language-server/issues/194)) ([080cf8b](https://github.com/janekx21/owl-ms-language-server/commit/080cf8ba62d291bd2210aa45a7a84b882ebddd8a))
* [#193](https://github.com/janekx21/owl-ms-language-server/issues/193) renaming prefixes ([#202](https://github.com/janekx21/owl-ms-language-server/issues/202)) ([946c1bc](https://github.com/janekx21/owl-ms-language-server/commit/946c1bc03c68f48b1ec1a115ea1d7184d8cda02e))
* [#197](https://github.com/janekx21/owl-ms-language-server/issues/197) add missing default prefix diagnostic ([#198](https://github.com/janekx21/owl-ms-language-server/issues/198)) ([18bad8f](https://github.com/janekx21/owl-ms-language-server/commit/18bad8f2630f40c702a8048fe98b6d68db97c3cb))
* [#200](https://github.com/janekx21/owl-ms-language-server/issues/200) shorten iris for new prefix ([#201](https://github.com/janekx21/owl-ms-language-server/issues/201)) ([73fb0c3](https://github.com/janekx21/owl-ms-language-server/commit/73fb0c326951623c57ea09b56e6cf2a5fe4897bd))

## [1.1.0](https://github.com/janekx21/owl-ms-language-server/compare/v1.0.0...v1.1.0) (2026-09-07)


### Features

* [#183](https://github.com/janekx21/owl-ms-language-server/issues/183) add (experimental) functional syntax support ([#184](https://github.com/janekx21/owl-ms-language-server/issues/184)) ([9b5428a](https://github.com/janekx21/owl-ms-language-server/commit/9b5428aeac2c550b18aecfc292dec8f0844b3ef3))
* [#187](https://github.com/janekx21/owl-ms-language-server/issues/187) add xsd default infos ([#189](https://github.com/janekx21/owl-ms-language-server/issues/189)) ([fd92b1a](https://github.com/janekx21/owl-ms-language-server/commit/fd92b1a716989a72c4c52a29cd6685410b167272))
* [#33](https://github.com/janekx21/owl-ms-language-server/issues/33) add file path url support ([#191](https://github.com/janekx21/owl-ms-language-server/issues/191)) ([f064811](https://github.com/janekx21/owl-ms-language-server/commit/f064811233db73769d469c37fdf36f445b718763))
* [#38](https://github.com/janekx21/owl-ms-language-server/issues/38) add support for deprecated entities/frames ([#190](https://github.com/janekx21/owl-ms-language-server/issues/190)) ([b53bd44](https://github.com/janekx21/owl-ms-language-server/commit/b53bd44a39997f73f272d5571a7675eaefeeadcd))
* [#51](https://github.com/janekx21/owl-ms-language-server/issues/51) datatype and language info on annotation literals ([#181](https://github.com/janekx21/owl-ms-language-server/issues/181)) ([7bca91e](https://github.com/janekx21/owl-ms-language-server/commit/7bca91eba83e37b0b627790702a44634e5b28209))


### Performance Improvements

* [#28](https://github.com/janekx21/owl-ms-language-server/issues/28) opimize borrows ([#185](https://github.com/janekx21/owl-ms-language-server/issues/185)) ([70a7923](https://github.com/janekx21/owl-ms-language-server/commit/70a792302d06a8ed62078c446ec2e616ac057ff4))

## [1.0.0](https://github.com/janekx21/owl-ms-language-server/compare/v0.13.2...v1.0.0) (2026-06-29)


### ⚠ BREAKING CHANGES

* just 1.0.0 release :>

### Features

* [#170](https://github.com/janekx21/owl-ms-language-server/issues/170) use look ahead iterator for syntax errors ([#174](https://github.com/janekx21/owl-ms-language-server/issues/174)) ([a87d0b5](https://github.com/janekx21/owl-ms-language-server/commit/a87d0b5a8670cfcef789abe6ebea785795cd4639))
* [#62](https://github.com/janekx21/owl-ms-language-server/issues/62) code actions for keywords ([#172](https://github.com/janekx21/owl-ms-language-server/issues/172)) ([8d062a7](https://github.com/janekx21/owl-ms-language-server/commit/8d062a71f7c35a558400574417a8c3567d39a803))


### Miscellaneous Chores

* update readme ([#177](https://github.com/janekx21/owl-ms-language-server/issues/177)) ([cab5e94](https://github.com/janekx21/owl-ms-language-server/commit/cab5e9443ba2d420cb607605f92d358d957c1647))

## [0.13.2](https://github.com/janekx21/owl-ms-language-server/compare/v0.13.1...v0.13.2) (2026-06-15)


### Bug Fixes

* [#168](https://github.com/janekx21/owl-ms-language-server/issues/168) stale diagnostics ([#169](https://github.com/janekx21/owl-ms-language-server/issues/169)) ([4859a07](https://github.com/janekx21/owl-ms-language-server/commit/4859a079867d731c4057df21d04ddea9c45e2773))


### Performance Improvements

* [#129](https://github.com/janekx21/owl-ms-language-server/issues/129) incremental edit ([#164](https://github.com/janekx21/owl-ms-language-server/issues/164)) ([cb174e6](https://github.com/janekx21/owl-ms-language-server/commit/cb174e6e40624c6c2166df15e5f6355aff1af31a))
* [#150](https://github.com/janekx21/owl-ms-language-server/issues/150) use lookahead iterator for keyword completions ([#166](https://github.com/janekx21/owl-ms-language-server/issues/166)) ([56fe95d](https://github.com/janekx21/owl-ms-language-server/commit/56fe95d9c2ce03b00028053dae9e3546567b442c))

## [0.13.1](https://github.com/janekx21/owl-ms-language-server/compare/v0.13.0...v0.13.1) (2026-06-01)


### Bug Fixes

* change mocha import style ([#162](https://github.com/janekx21/owl-ms-language-server/issues/162)) ([02e7f5a](https://github.com/janekx21/owl-ms-language-server/commit/02e7f5a99212d7b2b5bc009e4d8e731c257e41a3))

## [0.13.0](https://github.com/janekx21/owl-ms-language-server/compare/v0.12.1...v0.13.0) (2026-05-26)


### Features

* 104 benchmark requests ([#126](https://github.com/janekx21/owl-ms-language-server/issues/126)) ([76af9f7](https://github.com/janekx21/owl-ms-language-server/commit/76af9f74824d047decfc2fef8fd3e720c92eabff))
* 127 merge queries ([#151](https://github.com/janekx21/owl-ms-language-server/issues/151)) ([faec7e4](https://github.com/janekx21/owl-ms-language-server/commit/faec7e435447d9c5b2fad815acfeca4a65164f1a))
* 155 add some quality checks ([#156](https://github.com/janekx21/owl-ms-language-server/issues/156)) ([55d1077](https://github.com/janekx21/owl-ms-language-server/commit/55d10770c34ad1c2b2d4897544186924b1d1b3ad))
* 9 create missing frame action command ([#148](https://github.com/janekx21/owl-ms-language-server/issues/148)) ([9ecbf51](https://github.com/janekx21/owl-ms-language-server/commit/9ecbf517e217c766996384df9d540567308848c2))
* add reference urls to reachable urls and rename them from prefix to other ([#130](https://github.com/janekx21/owl-ms-language-server/issues/130)) ([9495c53](https://github.com/janekx21/owl-ms-language-server/commit/9495c53c65bc9dacd13dbf53c5008e28495e683b))


### Bug Fixes

* 158 memory leak ([#159](https://github.com/janekx21/owl-ms-language-server/issues/159)) ([f0c0008](https://github.com/janekx21/owl-ms-language-server/commit/f0c00088bf7fb3ab432279ec6649f4d4d58ccc5a))

## [0.12.1](https://github.com/janekx21/owl-ms-language-server/compare/v0.12.0...v0.12.1) (2026-04-14)


### Bug Fixes

* move tests ([#143](https://github.com/janekx21/owl-ms-language-server/issues/143)) ([01b0ce2](https://github.com/janekx21/owl-ms-language-server/commit/01b0ce2921f59691dc568611e8b0c220be9191cc))

## [0.12.0](https://github.com/janekx21/owl-ms-language-server/compare/v0.11.0...v0.12.0) (2026-04-14)


### Features

* update changelog.md & test release ([#141](https://github.com/janekx21/owl-ms-language-server/issues/141)) ([016f6d2](https://github.com/janekx21/owl-ms-language-server/commit/016f6d26dc4ee3e1a704a02001c2222fd6c7a957))

## [0.11.0](https://github.com/janekx21/owl-ms-language-server/compare/v0.10.0...v0.11.0) (2026-04-14)


### Features

* minor version bump ([#131](https://github.com/janekx21/owl-ms-language-server/issues/131)) ([a01cb84](https://github.com/janekx21/owl-ms-language-server/commit/a01cb845d9c596e643c4b30458f4880af1e5e173))



## Historical Notes (merged)

### Features

* add annotation property info ([72fce65](https://github.com/janekx21/owl-ms-language-server/commit/72fce6522dbc13b7a56d237e36656a9cd1a4f1b4))
* add case insensitive label completions & test ([#123](https://github.com/janekx21/owl-ms-language-server/issues/123)) ([a07576e](https://github.com/janekx21/owl-ms-language-server/commit/a07576e84dc882e6104c47b1314a3a03820720c8))
* add conditional filter for declarations ([#96](https://github.com/janekx21/owl-ms-language-server/issues/96)) ([283e258](https://github.com/janekx21/owl-ms-language-server/commit/283e25883beb444bfcccbdfda681f6421bc29831))
* add demo ontology ([857938e](https://github.com/janekx21/owl-ms-language-server/commit/857938edabbf8790b6c9b2b603a585ec1dd72ff3))
* add development section to readme ([93a3778](https://github.com/janekx21/owl-ms-language-server/commit/93a377821a0dcd82f4e65215331d8d3c10fcf354))
* add external document ([74afda1](https://github.com/janekx21/owl-ms-language-server/commit/74afda1cba80c468fdaf796855f6aca6d83ad0ca))
* add external document test ([cc6e27a](https://github.com/janekx21/owl-ms-language-server/commit/cc6e27a50de9e68ce95697c5c116b8c9d6a2faae))
* add external ontology types ([a168c4e](https://github.com/janekx21/owl-ms-language-server/commit/a168c4e996f1c7e6a29f6b0c991e23d25e51205e))
* add frontend files back in ([aaf53bb](https://github.com/janekx21/owl-ms-language-server/commit/aaf53bb47f07c179236b9fb14e7fd7d8517c6af5))
* add label to document symbol name ([#95](https://github.com/janekx21/owl-ms-language-server/issues/95)) ([05c88f2](https://github.com/janekx21/owl-ms-language-server/commit/05c88f240b51142cc1161de6cc4903c2fd1d7b20))
* add nix flake and .envrc ([6a0b925](https://github.com/janekx21/owl-ms-language-server/commit/6a0b9250c695b7e26b1ba7b170078caee524a5c4))
* add semantic token range endpoint ([#63](https://github.com/janekx21/owl-ms-language-server/issues/63)) ([139cfe1](https://github.com/janekx21/owl-ms-language-server/commit/139cfe1a502806e438a6d89d7b8c8c2103543645))
* add spawn_blocking & info frame matcher with score ([#110](https://github.com/janekx21/owl-ms-language-server/issues/110)) ([2cd858d](https://github.com/janekx21/owl-ms-language-server/commit/2cd858d042d621a572e55571d373f716180eb73e))
* add tests and debugging ([34044e7](https://github.com/janekx21/owl-ms-language-server/commit/34044e7d11efe7de124808a4c38bfcba2dbdfd29))
* add web cache (that never invalidates) ([#111](https://github.com/janekx21/owl-ms-language-server/issues/111)) ([27fce39](https://github.com/janekx21/owl-ms-language-server/commit/27fce39f2c639e8642cfaa8b3ba551b4280eca64))
* add workflow file back in ([3bf8759](https://github.com/janekx21/owl-ms-language-server/commit/3bf8759f49c2bf54832f338c265aa62fa86afc36))
* add workspace cargo file ([09346e6](https://github.com/janekx21/owl-ms-language-server/commit/09346e6aedeb7ccf6c8427aac1ec22871e9a33c0))
* added more goto_definition types ([b000b1d](https://github.com/janekx21/owl-ms-language-server/commit/b000b1d588bfacef7df1474cceb0399b2245dbb6))
* apply PR comments ([84f0ec8](https://github.com/janekx21/owl-ms-language-server/commit/84f0ec89561cb45c771a824ae9281c90d22b964c))
* better arrange functions ([ed30d9d](https://github.com/janekx21/owl-ms-language-server/commit/ed30d9da8f365c0b503373f763b0db5fdcc6602c))
* better iri query ([7bde2ff](https://github.com/janekx21/owl-ms-language-server/commit/7bde2ffa77666c1aad7c748cc9b4c6e61d375c31))
* change inlay hints to not use frame infos ([246f7be](https://github.com/janekx21/owl-ms-language-server/commit/246f7befc32ea7b798309786f761a094fd0b9a8d))
* cleanup ([0dd9eec](https://github.com/janekx21/owl-ms-language-server/commit/0dd9eec1373134ef191c1a52c6e89a803e021d7d))
* cleanup ([8f0bc50](https://github.com/janekx21/owl-ms-language-server/commit/8f0bc50fefeac8284eac759dc9653413d952d9ed))
* clippy fix ([81f998b](https://github.com/janekx21/owl-ms-language-server/commit/81f998b812d85b0cd6eefbfadd1e95edb103d94d))
* code action & better query ([e9911e2](https://github.com/janekx21/owl-ms-language-server/commit/e9911e21c959d177024f488d2478276e145c21ad))
* correct prefix mapping (missing owx & rdf because of bug) ([0d76115](https://github.com/janekx21/owl-ms-language-server/commit/0d76115fa16f429dc2b70455d27f0457204adc97))
* diagnostics ([0f3d8eb](https://github.com/janekx21/owl-ms-language-server/commit/0f3d8ebc322581020b4d68eb432a33c68a09635b))
* fast fix diagonostics ([4e5e070](https://github.com/janekx21/owl-ms-language-server/commit/4e5e0701623ccd0c2749589a013a3b72c76a5a98))
* fix bench, logs, parsing ([65e854f](https://github.com/janekx21/owl-ms-language-server/commit/65e854f53b8cbb1723030adc90353b9c950d1076))
* fix parsing O(n) -&gt; O(log n) ([3912661](https://github.com/janekx21/owl-ms-language-server/commit/391266122643553fe08d0a34c1627da771ea38e1))
* goto definition ([47d81a5](https://github.com/janekx21/owl-ms-language-server/commit/47d81a5af7ab896544494fbf99494f3c9508769c))
* hover fix tests ([8145561](https://github.com/janekx21/owl-ms-language-server/commit/8145561be66a3d192d56d19e7a9b0e1967a2a7f8))
* hover with owx is working ([c01950b](https://github.com/janekx21/owl-ms-language-server/commit/c01950b3b7d2115fa33b3918aca8df7c557c5f64))
* hover with rdf is working ([38d87ca](https://github.com/janekx21/owl-ms-language-server/commit/38d87ca5bba3f9dbc3ce33b6ac9bdaa2cbd425db))
* inlay hint for external document IRI's ([37f0ca6](https://github.com/janekx21/owl-ms-language-server/commit/37f0ca65d2619b02cfea491cbf8e9189ba8b9b43))
* keyword completion ([4ae98d4](https://github.com/janekx21/owl-ms-language-server/commit/4ae98d4368a62af40b998599782e0b5ba799073e))
* log to client ([a82a469](https://github.com/janekx21/owl-ms-language-server/commit/a82a469346b48c029f8597cc9a304ed6a52c7a55))
* logging, better diagnostics, performance upgrades ([737bb1d](https://github.com/janekx21/owl-ms-language-server/commit/737bb1d56dcb52e1ef46417f18d1675447213d5a))
* major version bump ([#100](https://github.com/janekx21/owl-ms-language-server/issues/100)) ([07428ac](https://github.com/janekx21/owl-ms-language-server/commit/07428acf4c37af1c05d85881ad69657490a73e94))
* merge repositories ([872fce6](https://github.com/janekx21/owl-ms-language-server/commit/872fce61601f3fee082c9c14f35432c764995473))
* minor version bump to 0.9.0 ([#117](https://github.com/janekx21/owl-ms-language-server/issues/117)) ([ce8d135](https://github.com/janekx21/owl-ms-language-server/commit/ce8d135eed98a5e5ab1ebf2ead415265e8dfb1ef))
* more hover info ([f37feb7](https://github.com/janekx21/owl-ms-language-server/commit/f37feb73d3596142154c723336d60a077ed45aaa))
* optimize "all frame infos" ([17dc3ef](https://github.com/janekx21/owl-ms-language-server/commit/17dc3ef17d597a7de4b6059becd619f5c8a79986))
* optimize "get frame info" with cache ([d184781](https://github.com/janekx21/owl-ms-language-server/commit/d18478122c9738cfa56403b8a4b45b0df7036964))
* refactor modules ([b3949dc](https://github.com/janekx21/owl-ms-language-server/commit/b3949dcf0406aee8ef30d70db727d3671b62d17f))
* **server:** add arguments ([89ae88b](https://github.com/janekx21/owl-ms-language-server/commit/89ae88bc58a54b71060c66dfac55ce8a2301d768))
* **server:** semantic tokens ([7db85cf](https://github.com/janekx21/owl-ms-language-server/commit/7db85cf0b18bdeada4fa5ef95bbb447512595300))
* support catalog groups ([bdb349e](https://github.com/janekx21/owl-ms-language-server/commit/bdb349e4d5b82c74c2cd5e2b08149ca9c0f3eea6))
* update readmes and images ([ba9bd89](https://github.com/janekx21/owl-ms-language-server/commit/ba9bd895c67ec6eb6d6db090067e207c6de4496f))
* update ubuntu in workflow ([1404527](https://github.com/janekx21/owl-ms-language-server/commit/1404527f4e4326fa83f0c1ce67aac031781c537b))
* use recursive imports for inlay hints & cleanup ([8066791](https://github.com/janekx21/owl-ms-language-server/commit/80667914c5911f5bc30e4cef98c78c71bd2a695a))
* version bump ([79d0140](https://github.com/janekx21/owl-ms-language-server/commit/79d0140d091ff8eedd136e1411cedd985b3fa136))
* version bump ([6a51f9a](https://github.com/janekx21/owl-ms-language-server/commit/6a51f9a934282ccaffff72474b54da5b2f0a7eb2))
* version bump ([432ee35](https://github.com/janekx21/owl-ms-language-server/commit/432ee351df2f62051d48e0d41472db2d4598a0c3))
* version bump ([b8aa2ad](https://github.com/janekx21/owl-ms-language-server/commit/b8aa2ad392932423c7c8d13c0e15d2ce84389584))
* version bump & ci fix? ([#88](https://github.com/janekx21/owl-ms-language-server/issues/88)) ([da730e0](https://github.com/janekx21/owl-ms-language-server/commit/da730e0d9228636075009e855733165d155766ba))
* wip ([2129fdd](https://github.com/janekx21/owl-ms-language-server/commit/2129fddf265164cd46c4f04b1c0ff4f77f1667de))
* wip external documents ([7b6d2e2](https://github.com/janekx21/owl-ms-language-server/commit/7b6d2e2bdc4107c33b550bd661d2897e49279073))
* wip external documents ([ec170dc](https://github.com/janekx21/owl-ms-language-server/commit/ec170dc90b0b3a44d4ed4df53801593244ded208))
* wip external ontologies ([4eb91f6](https://github.com/janekx21/owl-ms-language-server/commit/4eb91f688d447dd11dd68accc908727816a2540c))
* wip fix tests ([8e48e1b](https://github.com/janekx21/owl-ms-language-server/commit/8e48e1b9a78a1806add4558045e7ff89dbafb3ca))
* wip fix tests ([93aae68](https://github.com/janekx21/owl-ms-language-server/commit/93aae6840f64be6fb7d7d94b442f2e5aa3711d1e))
* wip goto definition ([0f2c99d](https://github.com/janekx21/owl-ms-language-server/commit/0f2c99de27dacd12e6fa66948386dc4b9bcb0e72))
* wip hover with owx ([d5afb48](https://github.com/janekx21/owl-ms-language-server/commit/d5afb487462874e412085b2b3363140d914ebe59))
* wip hover with owx ([7205e9b](https://github.com/janekx21/owl-ms-language-server/commit/7205e9bb90cd4569bb696c1555fd4b74140efd82))
* wip http stubb ([bc34ff3](https://github.com/janekx21/owl-ms-language-server/commit/bc34ff39fa48e57a3baf32e62501335bb75f0c53))
* wip log n rope reads ([a682bd4](https://github.com/janekx21/owl-ms-language-server/commit/a682bd40d8b53949c87de7692725745b9c53e274))
* wip multifile support ([6dac9b8](https://github.com/janekx21/owl-ms-language-server/commit/6dac9b8272ceedf36f50d7657b4cbd149bec2cc8))
* wip PR symbols ([99fbdcc](https://github.com/janekx21/owl-ms-language-server/commit/99fbdccc1afed797d83b59a15f75c96011362c12))
* wip PR symbols ([f11e7cb](https://github.com/janekx21/owl-ms-language-server/commit/f11e7cb8eb709953bb59d38341a7b700e8c8270b))
* wip refactoring ([ff97c39](https://github.com/janekx21/owl-ms-language-server/commit/ff97c39572c1718f998f502b2e33c5176debe0e0))
* wip symbols ([cc4a044](https://github.com/janekx21/owl-ms-language-server/commit/cc4a044ad9c6504724619069e1200eb156a77f1c))
* wip symbols ([40594cc](https://github.com/janekx21/owl-ms-language-server/commit/40594cc9d710a6c37b495838c651096a92a57b41))
* wip symbols ([5252735](https://github.com/janekx21/owl-ms-language-server/commit/52527358df49da6538f4c592ec001ee47edbf35d))
* wip symbols ([ad79e50](https://github.com/janekx21/owl-ms-language-server/commit/ad79e509a17110f0a1d8794b73217811adb88326))
* wip test ([8b0a265](https://github.com/janekx21/owl-ms-language-server/commit/8b0a265e4f68240f15d7eb4e030164dd9a9cb209))
* wip test ([2adcb5f](https://github.com/janekx21/owl-ms-language-server/commit/2adcb5fc07cc6124e9ceedf0bd90bdf554d8d1ee))


### Bug Fixes

* cargo fix ([645073a](https://github.com/janekx21/owl-ms-language-server/commit/645073a261e2651b195f865915f0372e79a222b9))
* catalog loading was not correct ([381e671](https://github.com/janekx21/owl-ms-language-server/commit/381e6711a8d577856a0271319c1a2bdee8212345))
* change restriction rules from data -&gt; object ([#71](https://github.com/janekx21/owl-ms-language-server/issues/71)) ([85b16d5](https://github.com/janekx21/owl-ms-language-server/commit/85b16d5971de33e28643d3ee35ef46b945aa24be))
* change used range indices to bytes instead of chars ([#80](https://github.com/janekx21/owl-ms-language-server/issues/80)) ([b5f6677](https://github.com/janekx21/owl-ms-language-server/commit/b5f667736e1f8f10a5271b7ecc78cd8e1a930625))
* cleanup ([bc9e1e1](https://github.com/janekx21/owl-ms-language-server/commit/bc9e1e1a78ec21bbc259fea64349002d2611a11d))
* fix tests ([c6f38f3](https://github.com/janekx21/owl-ms-language-server/commit/c6f38f32069fa7828fdc3d34e6b17ef46999f3a9))
* fix the tests ([4b8d5ba](https://github.com/janekx21/owl-ms-language-server/commit/4b8d5bab41d2e804350a5bc753ccb71989b3f202))
* gif height ([8d054b4](https://github.com/janekx21/owl-ms-language-server/commit/8d054b4d2ffaaa0470198395351bb17236fce7c4))
* gif path ([729cc37](https://github.com/janekx21/owl-ms-language-server/commit/729cc37468eb36a4c58ebc4add220e424034f538))
* group not working in catalog ([2eeb269](https://github.com/janekx21/owl-ms-language-server/commit/2eeb269a5d01c312b6f3f47ff6323302f3c81fe4))
* import ([188e884](https://github.com/janekx21/owl-ms-language-server/commit/188e884378c345e9d6b8f273bd4c6c6b2a4a24ef))
* plugin icon ([1e70536](https://github.com/janekx21/owl-ms-language-server/commit/1e7053666678fe1e966cc03d0092a4a6632d93ff))
* plugin icon ([f75ac83](https://github.com/janekx21/owl-ms-language-server/commit/f75ac83a82bfb906bbf3e6915617c5a27f8e45cc))
* rebase problems ([4dbb9c8](https://github.com/janekx21/owl-ms-language-server/commit/4dbb9c8d86bc492f7dc8c28f636c0e621938f347))


### Performance Improvements

* timing and rope provider ([72bccc3](https://github.com/janekx21/owl-ms-language-server/commit/72bccc3b74a9eb91631be7afc423d29ed0702c4c))
