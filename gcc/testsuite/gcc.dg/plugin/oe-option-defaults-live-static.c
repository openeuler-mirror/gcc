/* { dg-do compile { target { aarch64*-*-linux* x86_64-*-linux* } } } */
/* { dg-options "-O2 -flive-patching=inline-only-static -fplugin-arg-oe_option_defaults_plugin-ipa-off" } */

int value;
