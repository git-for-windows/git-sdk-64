package MIME::Field::ParamVal;
use strict;
use warnings;
use Encode ();
use MIME::Words qw(decode_mimewords);

=head1 NAME

MIME::Field::ParamVal - subclass of Mail::Field, for structured MIME fields


=head1 SYNOPSIS

    # Create an object for a content-type field:
    $field = new Mail::Field 'Content-type';

    # Set some attributes:
    $field->param('_'        => 'text/html');
    $field->param('charset'  => 'us-ascii');
    $field->param('boundary' => '---ABC---');

    # Same:
    $field->set('_'        => 'text/html',
		'charset'  => 'us-ascii',
		'boundary' => '---ABC---');

    # Get an attribute, or undefined if not present:
    print "no id!"  if defined($field->param('id'));

    # Same, but use empty string for missing values:
    print "no id!"  if ($field->paramstr('id') eq '');

    # Output as string:
    print $field->stringify, "\n";


=head1 DESCRIPTION

This is an abstract superclass of most MIME fields.  It handles
fields with a general syntax like this:

    Content-Type: Message/Partial;
	number=2; total=3;
	id="oc=jpbe0M2Yt4s@thumper.bellcore.com"

Comments are supported I<between> items, like this:

    Content-Type: Message/Partial; (a comment)
	number=2  (another comment) ; (yet another comment) total=3;
	id="oc=jpbe0M2Yt4s@thumper.bellcore.com"


=head1 PUBLIC INTERFACE

=over 4

=cut

#------------------------------

require 5.001;

# Pragmas:
use strict;
use warnings;
use re 'taint';
use vars qw($VERSION @ISA);


# Other modules:
use Mail::Field;

# Kit modules:
use MIME::Tools qw(:config :msgs);

@ISA = qw(Mail::Field);


#------------------------------
#
# Public globals...
#
#------------------------------

# The package version, both in 1.23 style *and* usable by MakeMaker:
$VERSION = "5.524";


#------------------------------
#
# Private globals...
#
#------------------------------

# Pattern to match parameter names (like fieldnames, but = not allowed):
my $PARAMNAME = '[^\x00-\x1f\x80-\xff :;=()]+?';

# Pattern to match the first value on the line:
my $FIRST    = '[^\s\;"(\x00-\x1f\x80-\xff]*';

# Pattern to match an RFC 2045 token:
#
#      token      =  1*<any  (ASCII) CHAR except SPACE, CTLs, or tspecials>
#
my $TSPECIAL = '()<>@,;:\</[]?="';

#" Fix emacs highlighting...

my $TOKEN    = '[^ \x00-\x1f\x80-\xff' . "\Q$TSPECIAL\E" . ']+';

my $QUOTED_STRING = '"([^\\\\"]*(?:\\\\.(?:[^\\\\"]*))*)"';

# Encoded token:
my $ENCTOKEN = "=\\?[^?;\"]*\\?[A-Za-z]\\?[^?;\"]+\\?=";

# pattern to match comments
# (one that holds ; or " would hide a parameter from other readers)
my $COMMENT  = '\([^();"]*\)';

# pattern to match any flat comment, including ones holding ';' or '"'
# that $COMMENT does not skip; used by _suspicious_comments
my $FLATCOMMENT = '\([^()]*\)';

# Pattern to match spaces or comments:
my $SPCZ     = '(?:\s|' . $COMMENT . ')*';

# Pattern to match non-semicolon as fallback for broken MIME
# produced by some viruses
my $BADTOKEN = '[^;]+';

# Pattern to match whitespace allowed in header
my $WSP      = '[\t\ ]';

# Parameters whose values are case-insensitive per their defining RFC;
# only Content-Type and Content-Disposition parameters are queried:
my %case_insensitive_parameters = (
    'charset'     => 1,   # RFC 2046 4.1.2: explicitly NOT case sensitive
    'format'      => 1,   # RFC 3676 4: explicitly not case sensitive
    'delsp'       => 1,   # RFC 3676 4: explicitly not case sensitive
    'access-type' => 1,   # RFC 2046 5.2.3.1: explicitly not case sensitive
    'protocol'    => 1,   # RFC 1847 2.1: value is a media type (RFC 2045 5.1)
    'report-type' => 1,   # RFC 6522 3: value is a MIME subtype (RFC 2045 5.1)
    'type'        => 1,   # RFC 2387 3.1: value is a media type (RFC 2045 5.1)
);

#------------------------------
#
# Class init...
#
#------------------------------

#------------------------------

=item set [\%PARAMHASH | KEY=>VAL,...,KEY=>VAL]

I<Instance method.>  Set this field.
The paramhash should contain parameter names
in I<all lowercase>, with the special C<"_"> parameter name
signifying the "default" (unnamed) parameter for the field:

   # Set up to be...
   #
   #     Content-type: Message/Partial; number=2; total=3; id="ocj=pbe0M2"
   #
   $conttype->set('_'       => 'Message/Partial',
		  'number'  => 2,
		  'total'   => 3,
		  'id'      => "ocj=pbe0M2");

Note that a single argument is taken to be a I<reference> to
a paramhash, while multiple args are taken to be the elements
of the paramhash themselves.

Supplying undef for a hashref, or an empty set of values, effectively
clears the object.

The self object is returned.

=cut

sub set {
    my $self = shift;
    my $params = ((@_ == 1) ? (shift || {}) : {@_});
    %$self = %$params;    # set 'em
    $self;
}

#------------------------------

=item parse_params STRING

I<Class/instance utility method.>
Extract parameter info from a structured field, and return
it as a hash reference.  For example, here is a field with parameters:

    Content-Type: Message/Partial;
	number=2; total=3;
	id="oc=jpbe0M2Yt4s@thumper.bellcore.com"

Here is how you'd extract them:

    $params = $class->parse_params('content-type');
    if ($$params{'_'} eq 'message/partial') {
	$number = $$params{'number'};
	$total  = $$params{'total'};
	$id     = $$params{'id'};
    }

Like field names, parameter names are coerced to lowercase.
The special '_' parameter means the default parameter for the
field.

In addition to the parameters, the returned hash may contain the
special keys C<@unparsed_parameters>, C<@duplicate_parameters>,
C<@empty_parameters>, C<@bare_cr>, C<@boundary_ambiguous> and
C<@suspicious_comments> (see L<MIME::Head>).
They are independent signals that may be combined.  If none of them is
set, the values returned are what a conformant reader would derive
from the field.

B<NOTE:> This has been provided as a public method to support backwards
compatibility, but you probably shouldn't use it.

=cut

sub rfc2231decode {
    my($val) = @_;
    my($enc, $lang, $rest);

    local($1,$2,$3);
    if ($val =~ m/^([^']*)'([^']*)'(.*)\z/s) {
	$enc = $1;
	$lang = $2;
	$rest = $3;
    } elsif ($val =~ m/^([^']*)'([^']*)\z/s) {
	$enc = $1;
	$rest = $2;
    } else {
	$rest = $val;
	# $enc remains undefined when charset/language info is missing
    }
    return ($enc, $lang, $rest);
}

sub rfc2231percent {
    # Do percent-substitution
    my($str) = @_;
    local $1;
    $str =~ s/%([0-9a-fA-F]{2})/pack("C", hex($1))/ge;
    return $str;
}

# Junk skipped by the parameter parser (between parameters, after the
# last parameter, or where parsing gave up) can hide content from, or
# feed false content to, readers that split on ";", count quotes or
# strip comments.  Return true if junk may do any of that.
sub _ambiguous_junk {
    my ($junk) = @_;
    # a comment the parser skips (one that holds no ';' or '"') is read
    # the same by readers that strip comments or split on ';', so strip
    # it before the checks
    $junk =~ s/$COMMENT//g;
    # a comment still open at the end of the junk hides the text after it;
    # rindex is a single linear pass (a regex would rescale with the run
    # of "(" before a ")")
    return 1 if rindex($junk, '(') > rindex($junk, ')');
    # an odd '"' makes readers that count quotes split elsewhere; a
    # comment holding '"' is not skipped, so its quotes count here
    return 1 if ($junk =~ tr/"//) % 2;
    # junk can hide a param=value from readers that split on ';';
    # an '=' inside a comment holding ';' or '"' is not skipped either
    return 1 if $junk =~ /=/;
    return 0;
}

# Comment content that other readers could parse differently: RFC
# 2045 5.1.1 allows comments anywhere, and RFC 5322 3.2.2 allows ';',
# '"' and '=' as comment text (ctext), quoted-pairs and nested
# comments, so such comments are RFC-conformant, but readers that
# split on ';' or '=', count quotes, or strip comments with flat
# patterns could derive a different parameter list from their content.
sub _suspicious_comments {
    my ($junk) = @_;
    return 0 unless $junk =~ /\(/;
    # a '(' inside a quoted string or encoded word is not a comment
    $junk =~ s/$QUOTED_STRING//g;
    $junk =~ s/$ENCTOKEN//g;
    while ($junk =~ /($FLATCOMMENT)/g) {
        return 1 if $1 =~ /[;"=\\]/;
    }
    # a complete comment left over after removing the flat ones is
    # nested; flat comment-strippers close at the first ')' and read
    # the rest as parameters
    $junk =~ s/$FLATCOMMENT//g;
    return 1 if $junk =~ /\([^()]*\)/;
    return 0;
}



# If parameter appears twice with exactly the same value, then we can
# ignore the duplicate (return 1). If values differ only in case, we can
# ignore this for certain case-insensitive parameters like "charset"
# boundary is exempt: treat any repeated boundary tag as a security risk
# Values are compared after decoding to Perl strings; if a value cannot
# be decoded to a string, the field is flagged as unparsed (readers may
# then disagree on it); the duplicate is still reported unless the two
# values are byte-identical.
# Side effect: flags $params->{'@unparsed_parameters'} when a value
# cannot be decoded.
sub _duplicate_value_is_benign {
    my ($params, $param, $value1, $kind1, $value2, $kind2) = @_;
    return 0 if $param eq 'boundary';
    my $str1 = _decode_to_perl_string($value1, $kind1);
    my $str2 = _decode_to_perl_string($value2, $kind2);
    if (!defined($str1) || !defined($str2)) {
        $params->{'@unparsed_parameters'} ||= 1;
        return $value1 eq $value2;   # byte-identical duplicate is benign
    }
    return 1 if $str1 eq $str2;
    return 1 if $case_insensitive_parameters{$param}
             && lc($str1) eq lc($str2);
    return 0;
}

# Decode a parameter value to a Perl (Unicode) string for the duplicate
# comparison; return undef if the value cannot be decoded.  $kind is:
#   'plain'           literal value as written; RFC 2047 encoded words
#                     are decoded, raw 8-bit text is read as UTF-8
#   'rfc2231'         RFC 2231 value that used the charset/encoding
#                     form; parse_params re-encoded it as an encoded
#                     word, so decode it via its charset
#   'rfc2231-literal' RFC 2231 value from sections without the
#                     charset/encoding form; the value is literal text
#                     and nothing in it is decoded (RFC 2047 5, RFC 2231 3)
# RFCs sanction raw UTF-8 in parameter values, so raw 8-bit text is
# decoded as UTF-8; values that cannot be decoded (invalid UTF-8,
# unknown charset, 8-bit bytes without charset information) yield undef.
sub _decode_to_perl_string {
    my ($value, $kind) = @_;
    if ($kind eq 'rfc2231-literal') {
        return $value if $value =~ /\A[\x00-\x7F]*\z/;
        my $utf8 = eval { Encode::decode('UTF-8', $value, Encode::FB_CROAK) };
        return undef unless defined $utf8;
        return $utf8;
    }
    if ($kind ne 'rfc2231' && $value =~ /\A[\x00-\x7F]*\z/ && $value !~ /=\?/) {
        return $value;               # pure ASCII without encoded words
    }
    my $string = '';
    foreach my $chunk (decode_mimewords($value)) {
        my ($data, $charset) = @$chunk;
        if (!defined($charset)) {
            # raw text: 8-bit is read as UTF-8
            if ($data =~ /[\x80-\xFF]/) {
                my $utf8 = eval { Encode::decode('UTF-8', $data, Encode::FB_CROAK) };
                return undef unless defined $utf8;
                $string .= $utf8;
            } else {
                $string .= $data;
            }
        } else {
            $charset =~ s/\*.*\z//s; # RFC 2231 language suffix
            my $enc = Encode::find_encoding($charset);
            return undef unless $enc;
            if ($kind eq 'rfc2231') {
                # an 8-bit "US-ASCII" value was re-encoded from a missing
                # or blank charset: RFC 2231 4 assigns no default charset,
                # so the bytes are uninterpretable
                return undef if $enc->name =~ /\Aascii\z/i && $data =~ /[\x80-\xFF]/;
            }
            # decode strictly: bytes invalid for the charset are undecodable
            my $decoded = eval { $enc->decode($data, Encode::FB_CROAK) };
            return undef unless defined $decoded;
            $string .= $decoded;
        }
    }
    return $string;
}

sub parse_params {
    my ($self, $raw) = @_;
    my %params;
    my %dup_params;
    my %empty_params;
    my %rfc2231params;
    my %rfc2231encoding_is_used;
    my $param;
    my $val;
    my $part;

    # Get raw field, and unfold it:
    defined($raw) or $raw = '';
    # a bare CR (not part of a CRLF fold) is data that other readers
    # keep or treat as a line break: strip it, and flag the field
    $params{'@bare_cr'} = 1 if $raw =~ /\r(?!\n)/;
    $raw =~ tr/\r\n//d;             # unfold: remove CR and LF
    $raw =~ s/\s+\z//;              # Strip trailing whitespace

    $params{'@suspicious_comments'} = 1 if _suspicious_comments($raw);

    local($1,$2,$3,$4,$5);
    # Extract special first parameter:
    $raw =~ m/\A$SPCZ($FIRST)$SPCZ/og or return \%params;    # nada!
    $params{'_'} = $1;
    # text after the first value that is not comment/whitespace extends
    # the value for readers that split on ';'
    $params{'@unparsed_parameters'} = 1 if substr($raw, pos($raw)) !~ /\A$SPCZ(?:;|\z)/;

    my $boundary_leftover = 0;
    my $saw_semicolon= 0;

    # Extract subsequent parameters.
    # No, we can't just "split" on semicolons: they're legal in quoted strings!
    while (1) {                     # keep chopping away until done...
	$saw_semicolon = 0;
	$raw =~ m/\G([^;]*)((?:\;$SPCZ)+)/ogc or last;        # skip leading separator
	my $leftover = $1;
	my $sepfiller = $2;
	# junk and comments between parameters can hide content from or
	# mislead readers that split on ';' or count quotes and comments
	$params{'@unparsed_parameters'} = 1 if _ambiguous_junk($leftover . $sepfiller);
	$saw_semicolon = 1;

	# the previous param was 'boundary' and we had leftover data,
	# ignoring whitespace and comments (CFWS)
	if (defined($leftover) && defined($param) && $param eq 'boundary') {
	    $leftover =~ s/$SPCZ//g;
	    $boundary_leftover = 1 if length($leftover) > 0;
	}

	unless ($raw =~ m/\G($PARAMNAME)($COMMENT|$WSP)*=($COMMENT|$WSP)*/ogc) {
	    # give up if not a param, noting if later parameters are lost
	    $params{'@unparsed_parameters'} = 1 if _ambiguous_junk(substr($raw, pos($raw)));
	    last;
	}
	$param = lc($1);
	$raw =~ m/\G(?:$QUOTED_STRING|($ENCTOKEN)|($TOKEN)|($BADTOKEN)|())/gc or last;
	my ($qstr, $enctoken, $token, $badtoken, $empty_value) = ($1, $2, $3, $4, $5);
	# text between the value and the next ';' must be comment/whitespace,
	# or readers that split on ';' see a longer value; deliberately no
	# /g, so a failed match leaves pos($raw) in place and the \G loop
	# below does not restart the scan
	$params{'@unparsed_parameters'} = 1 if $raw !~ /\G$SPCZ(?:;|\z)/;
	if (defined($qstr)) {
	    # readers that count quotes take a final \" as escaped
	    $params{'@unparsed_parameters'} = 1 if $qstr =~ /\\\z/;
            # unescape
	    $qstr =~ s/\\(.)/$1/g;
	}
	if (defined($badtoken)) {
	    # Strip leading/trailing whitespace from badtoken
	    $badtoken =~ s/^$WSP+//;
	    $badtoken =~ s/$WSP+\z//;

	    # Only keep token parameters in badtoken;
	    # cut it off at the first non-token char.  CPAN RT #105455
	    my $old_badtoken = $badtoken;
	    $badtoken =~ /^($TOKEN)*/;
	    $badtoken = defined($1) ? $1 : '';
	    if (defined($badtoken)) {
		    # Cut it off at first whitespace too
		    $badtoken =~ s/\s.*//;
	    }

	    # a value we had to truncate is kept whole by other readers,
	    # which then see a different value
	    $params{'@unparsed_parameters'} = 1 if
		!defined($badtoken) || $badtoken ne $old_badtoken;

	    # there was a leftover after the last valid token
	    if ($param eq 'boundary') {
		$boundary_leftover = 1 if defined($badtoken) && $badtoken ne $old_badtoken;
		$boundary_leftover = 1 if !defined($badtoken) && length($old_badtoken) > 0;
	    }
	}
	$val = defined($qstr) ? $qstr :
	    (defined($enctoken) ? $enctoken :
	     (defined($badtoken) ? $badtoken :
              (defined($token) ? $token : $empty_value)));

	# Do RFC 2231 processing
	# Pick out the parts of the parameter
	if ($param =~ /\*/ &&
            $param =~ /^ ([^*]+) (?: \* ([^*]+) )? (\*)? \z/xs) {
	    # We have param*number* or param*number or param*
	    my($name, $num) = ($1, $2||0);
	    if (defined($3)) {
		# We have param*number* or param*
		# RFC 2231: Asterisks ("*") are reused to provide the
		# indicator that language and character set information
		# is present and encoding is being used
		$val = rfc2231percent($val);
		$rfc2231encoding_is_used{$name} = 1;
	    }
	    # A section number is digits, and "0" and "00" are the same section
	    if ($num !~ /\A[0-9]+\z/) {
	        # a non-numeric section number (RFC 2231 3) cannot be parsed;
	        # flag and skip storing in rfc2231params
	        $params{'@unparsed_parameters'} ||= 1;
	    } else {
	        my $section = 0 + $num;
	        $dup_params{$name} = 1 if exists($rfc2231params{$name}{$section});
	        $rfc2231params{$name}{$section} .= defined($val) ? $val : '';
	    }
	} else {
	    # Assign non-rfc2231 value directly.  If we
	    # did get a mix of rfc2231 and non-rfc2231 values,
            # the non-rfc2231 will be blown away in the
            # "extract reconstructed parameters" loop.
            if (defined($params{$param})) {
                # only flag as duplicate if value really differs
                $dup_params{$param} = 1
                    unless _duplicate_value_is_benign(\%params, $param,
                                                      $params{$param}, 'plain',
                                                      $val, 'plain');
            }
            $params{$param} = $val;
	}
        if (!defined($val) || ($val  eq '')) {
            # Allow filename and name parameters to be empty
            if ($param ne 'name' && $param ne 'filename') {
                $empty_params{$param} = 1;
            }
        }
    }

    # the last field was 'boundary' and there were non separator characters left,
    # ignoring whitespace and comments (CFWS)
    my $pos = pos($raw);
    if (defined($param) && $param eq 'boundary' && defined($pos) && $pos < length($raw) && !$saw_semicolon) {
	my $leftover = substr($raw, $pos);
	$leftover =~ s/$SPCZ//g;
	$boundary_leftover = 1 if length($leftover) > 0;
    }
    # junk after the last parameter without a ';' can hide content as well
    if (defined($pos) && $pos < length($raw) && !$saw_semicolon) {
	$params{'@unparsed_parameters'} = 1 if _ambiguous_junk(substr($raw, $pos));
    }

    my $boundary_is_rfc2231 = 0;

    # Extract reconstructed parameters
    foreach $param (keys %rfc2231params) {
	# If we got any RFC 2231 parameters, then
        # blow away any potential non-RFC 2231 parameter.
        my $this_param = '';
	# sections must run 0, 1, 2, ... or other readers join another value
	my @parts = sort { $a <=> $b } keys %{$rfc2231params{$param}};
	$params{'@unparsed_parameters'} ||= 1 if grep { $parts[$_] ne $_ } 0 .. $#parts;
	foreach $part (sort { $a <=> $b } keys %{$rfc2231params{$param}}) {
	    $this_param .= $rfc2231params{$param}{$part};
	}
	if ($rfc2231encoding_is_used{$param}) {
	    # there is no reason for the boundary to be encoded this way, since
	    # non-ascii characters are not allowed later anyway, so mark this
	    $boundary_is_rfc2231 = 1 if $param eq 'boundary';
	    my($enc, $lang, $val) = rfc2231decode($this_param);
	    if (defined $enc) {
		# an empty or malformed charset is read as US-ASCII
		$enc = 'US-ASCII' unless $enc =~ /\A[A-Za-z0-9!#\$%&+^_`{}~-]+\z/;
		# re-encode as QP, preserving charset info
		$val =~ s{([=?_\x00-\x1F\x7F-\xFF])}
			 {sprintf("=%02X", ord($1))}eg;
		$val =~ tr/ /_/;
		$this_param = '=?' . $enc . '?Q?' . $val . '?=';
	    }
	}
        if ($this_param eq '') {
            # Allow filename and name parameters to be empty
            if ($param ne 'name' && $param ne 'filename') {
                $empty_params{$param} = 1;
            }
        }
	debug "   field param <$param> = <$this_param>";
        # Now store it back in the $params array
        if (defined($params{$param})) {
            # only flag as duplicate if value really differs
            my $kind = $rfc2231encoding_is_used{$param} ? 'rfc2231' : 'rfc2231-literal';
            $dup_params{$param} = 1
                unless _duplicate_value_is_benign(\%params, $param,
                                                  $this_param, $kind,
                                                  $params{$param}, 'plain');
        }
        $params{$param} = $this_param;
    }

    # Check the boundary as multipart_boundary() sees it, after any
    # RFC 2231 continuations have been joined
    if (defined($params{'boundary'})) {
        # Mark parse ambiguous if boundary parameter is encoded, wholly
        # or in part, or has the "?= =?" that decode_mimewords() joins
        if ($params{'boundary'} =~ /^=\?.*\?[A-Z]\?.*\?=$/i ||
            $params{'boundary'} =~ /=\?[^?]*\?[A-Z]\?[^?]*\?=/i ||
            $params{'boundary'} =~ /\?=\s+=\?/) {
            $params{'@boundary_ambiguous'} = 1;
        }
        # multipart_boundary() strips trailing whitespace per RFC 2046,
        # so a verbatim parser sees a different boundary: mark ambiguous
        if ($params{'boundary'} =~ /\s+\z/) {
            $params{'@boundary_ambiguous'} = 1;
        }
    }

    # If there are any duplicate parameters, store them in the
    # special key '@duplicate_parameters' which should never be the
    # name of a real parameter
    if (%dup_params) {
        $params{'@duplicate_parameters'} = [ sort(keys(%dup_params)) ];
    }

    # If there are any empty parameters, store them in the
    # special key '@empty_parameters' which should never be the
    # name of a real parameter
    if (%empty_params) {
        $params{'@empty_parameters'} = [ sort(keys(%empty_params)) ];
    }

    if ($boundary_is_rfc2231 || $boundary_leftover) {
	$params{'@boundary_ambiguous'} = 1;
    }

    # Existence of '@unparsed_parameters' means "flagged":

    # Done:
    \%params;
}

#------------------------------

=item parse STRING

I<Class/instance method.>
Parse the string into the instance.  Any previous information is wiped.
The self object is returned.

May also be used as a constructor.

=cut

sub parse {
    my ($self, $string) = @_;

    # Allow use as constructor, for MIME::Head:
    ref($self) or $self = bless({}, $self);

    # Get params, and stuff them into the self object:
    $self->set($self->parse_params($string));
}

#------------------------------

=item param PARAMNAME,[VALUE]

I<Instance method.>
Return the given parameter, or undef if it isn't there.
With argument, set the parameter to that VALUE.
The PARAMNAME is case-insensitive.  A "_" refers to the "default" parameter.

=cut

sub param {
    my ($self, $paramname, $value) = @_;
    $paramname = lc($paramname);
    $self->{$paramname} = $value if (@_ > 2);
    $self->{$paramname}
}

#------------------------------

=item paramstr PARAMNAME,[VALUE]

I<Instance method.>
Like param(): return the given parameter, or I<empty> if it isn't there.
With argument, set the parameter to that VALUE.
The PARAMNAME is case-insensitive.  A "_" refers to the "default" parameter.

=cut

sub paramstr {
    my $val = shift->param(@_);
    (defined($val) ? $val : '');
}

#------------------------------

=item stringify

I<Instance method.>
Convert the field to a string, and return it.

=cut

sub stringify {
    my $self = shift;
    my ($key, $val);

    my $str = $self->{'_'};                   # default subfield
    foreach $key (sort keys %$self) {
	next if ($key !~ /^[a-z][a-z-_0-9]*$/);  # only lowercase ones!
	defined($val = $self->{$key}) or next;
        $val =~ s/(["\\])/\\$1/g;
	$str .= qq{; $key="$val"};
    }
    $str;
}

#------------------------------

=item tag

I<Instance method, abstract.>
Return the tag for this field.

=cut

sub tag { '' }

=back

=head1 SEE ALSO

L<Mail::Field>

=cut

#------------------------------
1;
