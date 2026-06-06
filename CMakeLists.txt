# ecrypto - Crypto functionality in Emacs Lisp.
cmake_minimum_required(VERSION 3.16)

if(NOT DEFINED XEMACS_PKG_INSTALL_PREFIX)
  project(xemacs-pkg-ecrypto VERSION 0.23 LANGUAGES NONE)
  list(APPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/../../cmake")
  find_package(XEmacs REQUIRED)
  include(XEmacsPackage)
  set(XEMACS_PKG_INSTALL_PREFIX "share/xemacs/xemacs-packages")
  set(XEMACS_PKG_SOURCE_DIR_ecrypto "${CMAKE_CURRENT_SOURCE_DIR}" CACHE INTERNAL "")
endif()

xemacs_add_package(
  NAME ecrypto
  VERSION 0.23
  PKG_TYPE regular
  CATEGORY standard
  REQUIRES xemacs-base
  MAINTAINER "Simon Josefsson <simon@josefsson.org>"
  AUTHOR_VERSION 2.0

  ELCS
    ascii-armor.elc blowfish.elc des.elc paranoid.elc rander.elc
    rc16.elc sha1.elc md4.elc md5.elc md5-el.elc md5-dl.elc
    hex-util.elc rijndael.elc password.elc encrypt.elc
)
