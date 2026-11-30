if [[ -n "$MSYSTEM" ]]; then
  readonly -a UTILS_NAME=('bsdtar'
                          'bzip2'
                          'bzr'
                          'cat'
                          'ccache'
                          'distcc'
                          'git'
                          'gpg'
                          'gzip'
                          'hg'
                          'lzip'
                          'lzop'
                          'openssl'
                          'svn'
                          'tput'
                          'uncompress'
                          'xargs'
                          'xz'
                          'zstd'
                         )

  for wrapper in ${UTILS_NAME[@]}; do
    eval "
    ${wrapper}"'() {
      local UTILS_PATH="/usr/bin/"
      if ! type -p ${UTILS_PATH}${FUNCNAME[0]} >/dev/null; then
        error "$(gettext "Cannot find the %s binary required for makepkg.")" "${UTILS_PATH}${FUNCNAME[0]}"
        exit 1
      fi
      ${UTILS_PATH}${FUNCNAME[0]} "$@"
    }'
  done
fi

for wrapper in find xargs
do
	eval "$wrapper"'() (
	export -n _ $(env | sed -nE \
		-e "/^(PATH|LANG|LANGUAGE|LC_[^=]*)=/d" \
		-e "/^(MSYSTEM|MSYS|SYSTEMROOT|WINDIR)=/d" \
		-e "/^(srcdir|pkgdir)=/d" \
		-e "/^(TEXTDOMAIN|TEXTDOMAINDIR)=/d" \
		-e "/^(BOLD|YELLOW|ALL_OFF)=/d" \
		-e "s/^([A-Za-z_][A-Za-z0-9_]*)=.*/\1/p")
	"/usr/bin/${FUNCNAME[0]}" "$@"
)'
done
