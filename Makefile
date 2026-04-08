# Makefile for ecrypto lisp code.

# This file is part of XEmacs.

# XEmacs is free software; you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by the
# Free Software Foundation; either version 2, or (at your option) any
# later version.

# XEmacs is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
# FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
# for more details.

# You should have received a copy of the GNU General Public License
# along with XEmacs; see the file COPYING.  If not, write to
# the Free Software Foundation, Inc., 59 Temple Place - Suite 330,
# Boston, MA 02111-1307, USA.

# This XEmacs package contains single file (mostly) independent lisp packages

VERSION = 0.23
AUTHOR_VERSION = 2.0
MAINTAINER = Simon Josefsson <simon@josefsson.org>
PACKAGE = ecrypto
PKG_TYPE = regular
# xemacs-base is needed by password.el for `read-passwd'.
REQUIRES = xemacs-base
CATEGORY = standard

ELCS = ascii-armor.elc blowfish.elc des.elc paranoid.elc rander.elc	\
	rc16.elc sha1.elc md4.elc md5.elc md5-el.elc md5-dl.elc		\
	hex-util.elc rijndael.elc password.elc encrypt.elc

include ../../XEmacs.rules
