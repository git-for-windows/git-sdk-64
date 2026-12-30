
package Time::Zone;


require 5.006;

require Exporter;
use Carp;
use strict;
use POSIX qw(tzset tzname);
use Config ();

our $VERSION = '2.40'; # VERSION: generated
# ABSTRACT: miscellaneous timezone manipulations routines
our @ISA = qw(Exporter);
our @EXPORT = qw(tz2zone tz_local_offset tz_offset tz_name);

# Parts stolen from code by Paul Foley <paul@ascent.com>

# tz2zone memo keyed by caller input: emptied once it reaches $TZN_CACHE_MAX
# entries, so attacker-chosen zone strings cannot grow it without limit.
our %tzn_cache;
my $TZN_CACHE_MAX = 1024;

sub _tzn_cache_store {
    my ($key, $std, $dst) = @_;
    %tzn_cache = () if keys %tzn_cache >= $TZN_CACHE_MAX;
    $tzn_cache{$key} = [ $std, $dst ];
}

# POSIX::tzset() dies on platforms that lack it (MSWin32): IANA names then
# resolve to undef, like an unknown zone (GH#149).
my $HAS_TZSET = eval { tzset(); 1 } ? 1 : 0;

sub tz2zone (;$$$)
{
    my($TZ, $time, $isdst) = @_;

    my $from_env = !$TZ || (defined $ENV{'TZ'} && $TZ eq $ENV{'TZ'});
    $TZ = defined($ENV{'TZ'}) ? ( $ENV{'TZ'} ? $ENV{'TZ'} : 'GMT' ) : ''
        unless $TZ;

    # Hack to deal with 'PST8PDT' format of TZ
    # Note that this can't deal with all the esoteric forms, but it
    # does recognize the most common: [:]STDoff[DST[off][,rule]]

    if (! defined $isdst) {
        my $j;
        $time = time() unless defined $time && length $time;
        ($j, $j, $j, $j, $j, $j, $j, $j, $isdst) = localtime($time);
    }

    if (exists $tzn_cache{$TZ} && defined $tzn_cache{$TZ}->[$isdst]) {
        return $tzn_cache{$TZ}->[$isdst];
    }

    # Handle IANA timezone names (e.g., "America/Chicago", "Europe/Paris")
    if ($TZ =~ m{/}) {
        return undef unless $from_env || _is_safe_tz($TZ);
        my ($std, $dst_name) = _iana_tzname($TZ);
        _tzn_cache_store($TZ, $std, $dst_name);
        return $isdst ? $dst_name : $std;
    }

    if ($TZ =~ /^
            ( [^:\d+\-,] {3,} )
            ( [+-] ?
              \d {1,2}
              ( : \d {1,2} ) {0,2}
            )
            ( [^\d+\-,] {3,} )?
            /x
        ) {
        my $dsttz = defined($4) ? $4 : $1;
        $TZ = $isdst ? $dsttz : $1;
        _tzn_cache_store($TZ, $1, $dsttz);
    } else {
        _tzn_cache_store($TZ, $TZ, $TZ);
    }
    return $TZ;
}

my @tz_local;
sub tz_local_offset (;$)
{
    my ($time) = @_;

    $time = time() unless defined $time && length $time;
    my (@l) = localtime($time);
    my $isdst = $l[8];

    if (defined($tz_local[$isdst])) {
        return $tz_local[$isdst];
    }

    $tz_local[$isdst] = &calc_off($time);

    return $tz_local[$isdst];
}

sub calc_off
{
    my ($time) = @_;

    my (@l) = localtime($time);
    my (@g) = gmtime($time);

    my $off;

    $off =     $l[0] - $g[0]
        + ($l[1] - $g[1]) * 60
        + ($l[2] - $g[2]) * 3600;

    # subscript 7 is yday.

    if ($l[7] == $g[7]) {
        # done
    } elsif ($l[7] == $g[7] + 1) {
        $off += 86400;
    } elsif ($l[7] == $g[7] - 1) {
        $off -= 86400;
    } elsif ($l[7] < $g[7]) {
        # crossed over a year boundary!
        # localtime is beginning of year, gmt is end
        # therefore local is ahead
        $off += 86400;
    } else {
        $off -= 86400;
    }

    return $off;
}

# True when $tz cannot name a file outside the zoneinfo directory: no control
# character, not absolute (":/x" or "/x"), no ".." component. A FIFO or device
# path would block tzset() (GHSA-978p-9q5g-2633). Non-ASCII is refused too.
sub _is_safe_tz {
    my ($tz) = @_;
    return 0 if $tz =~ /[[:cntrl:]]/;
    return 0 if $tz =~ /[^\x20-\x7e]/;
    (my $path = $tz) =~ s/\A://;
    return 0 if $path =~ m{\A/};
    return 0 if $path =~ m{(?:\A|/)\.\.(?:/|\z)};
    return 1;
}

# Helper: run a block with TZ set to an IANA name. The caller's TZ and the
# C library state come back on every exit path; an error is rethrown.
sub _with_iana_tz (&$) {
    my ($code, $tz) = @_;
    return () unless $HAS_TZSET;
    my @result;
    my $ok = eval {
        local $ENV{TZ} = $tz;
        tzset();
        @result = $code->();
        1;
    };
    my $err = $@;
    tzset();
    die $err unless $ok;
    return @result;
}

# Return (std_name, dst_name) for an IANA timezone string.
sub _iana_tzname {
    my ($tz) = @_;
    my ($std, $dst) = _with_iana_tz { tzname() } $tz;
    $dst = $std unless defined $dst;
    return ($std, $dst);
}

# Return the UTC offset in seconds for an IANA timezone string at a given time,
# or undef for an Area/Location name with no zone file or a string of neither
# shape: libc would read a UTC fallback or a POSIX prefix ("EST5/x") from it.
sub _iana_offset {
    my ($tz, $time) = @_;
    return undef unless _is_iana_name($tz) || _is_posix_tz($tz);
    return undef if _iana_unknown($tz);
    $time = time() unless defined $time && length $time;
    my ($off) = _with_iana_tz { calc_off($time) } $tz;
    return $off;
}

# True when $tz is a POSIX TZ rule string: std offset [dst [offset]
# [,start[/time],end[/time]]], names alphabetic or <quoted> ("EST5EDT,M3.2.0/2,M11.1.0").
my $POSIX_NAME = qr{(?:[A-Za-z]{3,}|<[A-Za-z0-9+\-]{3,}>)};
my $POSIX_TIME = qr{[+-]?\d{1,3}(?::\d{1,2}){0,2}};
my $POSIX_DATE = qr{(?:[Jj]\d{1,3}|\d{1,3}|[Mm]\d{1,2}\.\d\.\d)(?:/$POSIX_TIME)?};
sub _is_posix_tz {
    my ($tz) = @_;
    return $tz =~ m{\A:?$POSIX_NAME$POSIX_TIME(?:$POSIX_NAME(?:$POSIX_TIME)?(?:,$POSIX_DATE,$POSIX_DATE)?)?\z} ? 1 : 0;
}

# Zone file directories: the usual Unix ones, perl's own prefix (Termux keeps
# tzdata under $PREFIX/share/zoneinfo) and, on Haiku, the system data
# directory.  Detection only: _iana_unknown() marks a name unknown when no
# zone file exists in these directories, but the offset itself comes from the
# C library, whose own search path may not include the extra entries -- a
# name whose file exists only there can still resolve as the libc UTC
# fallback (offset 0) instead of failing.
our @ZONEINFO_DIRS = _zoneinfo_candidates($^O, $Config::Config{prefix});

# The zone file directories to search on $osname with perl installed under
# $prefix: the usual Unix ones, $prefix/share/zoneinfo, and Haiku's data dir.
sub _zoneinfo_candidates {
    my ($osname, $prefix) = @_;
    my %seen;
    return grep { !$seen{$_}++ } (
        '/usr/share/zoneinfo', '/usr/lib/zoneinfo', '/usr/share/lib/zoneinfo',
        (defined $prefix && length $prefix ? "$prefix/share/zoneinfo" : ()),
        ($osname eq 'haiku' ? '/boot/system/data/zoneinfo' : ()),
    );
}

# The existing zoneinfo directories, $ENV{TZDIR} first when absolute.
sub _zoneinfo_dirs {
    return grep { defined && m{\A/} && -d } ($ENV{TZDIR}, @ZONEINFO_DIRS);
}

# True when $tz has the IANA Area/Location shape ("America/Chicago",
# ":Etc/GMT+5"); POSIX rule strings ("EST5EDT,M3.2.0/2,M11.1.0") do not.
sub _is_iana_name {
    my ($tz) = @_;
    return $tz =~ m{\A:?[A-Za-z0-9_+\-]+(?:/[A-Za-z0-9_+\-]+)+\z} ? 1 : 0;
}

# True when $tz is an Area/Location name with no zone file in any zoneinfo
# directory, so libc would use UTC or a POSIX prefix (GH#145). POSIX rule strings and hosts
# without a zoneinfo directory are left to libc. $tz already passed _is_safe_tz.
sub _iana_unknown {
    my ($tz) = @_;
    return 0 unless _is_iana_name($tz);
    (my $name = $tz) =~ s/\A://;
    my @dirs = _zoneinfo_dirs();
    return 0 unless @dirs;
    return !grep { -f "$_/$name" } @dirs;
}

# constants

my (%dstZone, %zoneOff, %dstZoneOff, %Zone);

CONFIG: {
    my @dstZone = (
        "ndt"  =>   -2*3600-1800,    # Newfoundland Daylight
        "brst" =>   -2*3600,         # Brazil Summer Time (East Daylight)
        "adt"  =>   -3*3600,     # Atlantic Daylight
        "edt"  =>   -4*3600,     # Eastern Daylight
        "cdt"  =>   -5*3600,     # Central Daylight
        "mdt"  =>   -6*3600,     # Mountain Daylight
        "pdt"  =>   -7*3600,     # Pacific Daylight
        "akdt" =>   -8*3600,         # Alaska Daylight
        "ydt"  =>   -8*3600,     # Yukon Daylight
        "hdt"  =>   -9*3600,     # Hawaii Daylight
        "bst"  =>   +1*3600,     # British Summer
        "west" =>   +1*3600,     # Western European Summer
        "cest" =>   +2*3600,     # Central European Summer (preferred)
        "mest" =>   +2*3600,     # Middle European Summer (alias, kept for compat)
        "metdst" => +2*3600,     # Middle European DST
        "sst"  =>   +2*3600,     # Swedish Summer
        "fst"  =>   +2*3600,     # French Summer
        "eest" =>   +3*3600,     # Eastern European Summer
        "msd"  =>   +4*3600,     # Moscow Daylight (historical; Russia abolished DST permanently in Oct 2014)
        "irdt" =>   +4*3600+1800,# Iran Daylight
        "wadt" =>   +8*3600,     # West Australian Daylight
        "kdt"  =>  +10*3600,     # Korean Daylight
        "acdt" =>  +10*3600+1800,# Australian Central Daylight
        "aedt" =>  +11*3600,     # Eastern Australian Daylight
        "eadt" =>  +11*3600,     # Eastern Australian Daylight
        "nzd"  =>  +13*3600,     # New Zealand Daylight
        "nzdt" =>  +13*3600,     # New Zealand Daylight
    );

    my @Zone = (
        "gmt"   =>   0,      # Greenwich Mean
        "ut"        =>   0,      # Universal (Coordinated)
        "utc"       =>   0,
        "wet"       =>   0,      # Western European
        "wat"       =>  -1*3600,     # West Africa
        "at"        =>  -2*3600,     # Azores
        "fnt"   =>  -2*3600,     # Brazil Time (Extreme East - Fernando Noronha)
        "brt"   =>  -3*3600,     # Brazil Time (East Standard - Brasilia)
    # For completeness.  BST is also British Summer, and GST is also Guam Standard.
    #   "bst"       =>  -3*3600,     # Brazil Standard
    #   "gst"       =>  -3*3600,     # Greenland Standard
        "nft"       =>  -3*3600-1800,# Newfoundland
        "nst"       =>  -3*3600-1800,# Newfoundland Standard
        "mnt"   =>  -4*3600,     # Brazil Time (West Standard - Manaus)
        "ewt"       =>  -4*3600,     # U.S. Eastern War Time
        "ast"       =>  -4*3600,     # Atlantic Standard
        "est"       =>  -5*3600,     # Eastern Standard
        "act"   =>  -5*3600,     # Brazil Time (Extreme West - Acre)
        "cst"       =>  -6*3600,     # Central Standard
        "mst"       =>  -7*3600,     # Mountain Standard
        "pst"       =>  -8*3600,     # Pacific Standard
        "akst"      =>  -9*3600,     # Alaska Standard
        "yst"   =>  -9*3600,     # Yukon Standard
        "hst"   => -10*3600,     # Hawaii Standard
        "cat"   => -10*3600,     # Central Alaska
        "ahst"  => -10*3600,     # Alaska-Hawaii Standard
        "nt"    => -11*3600,     # Nome
        "idlw"  => -12*3600,     # International Date Line West
        "cet"   =>  +1*3600,     # Central European
        "mez"   =>  +1*3600,     # Central European (German)
        "ect"   =>  +1*3600,     # Central European (French)
        "met"   =>  +1*3600,     # Middle European
        "mewt"  =>  +1*3600,     # Middle European Winter
        "swt"   =>  +1*3600,     # Swedish Winter
        "set"   =>  +1*3600,     # Seychelles
        "fwt"   =>  +1*3600,     # French Winter
        "eet"   =>  +2*3600,     # Eastern Europe, USSR Zone 1
        "ukr"   =>  +2*3600,     # Ukraine
        "sast"  =>  +2*3600,     # South African Standard
        "bt"    =>  +3*3600,     # Baghdad, USSR Zone 2
        "eat"   =>  +3*3600,     # East Africa
        "msk"   =>  +3*3600,     # Moscow (UTC+3; was UTC+4 in 2011-2014 when Russia used permanent DST, reverted Oct 2014)
        "trt"   =>  +3*3600,     # Turkey
        "irst"  =>  +3*3600+1800,# Iran Standard
        "aft"   =>  +4*3600+1800,# Afghanistan
        "zp4"   =>  +4*3600,     # USSR Zone 3
        "zp5"   =>  +5*3600,     # USSR Zone 4
        "pkt"   =>  +5*3600,     # Pakistan Standard
        "npt"   =>  +5*3600+2700,# Nepal (+5:45)
        "ist"   =>  +5*3600+1800,# Indian Standard
        "zp6"   =>  +6*3600,     # USSR Zone 5
    # For completeness.  NST is also Newfoundland Stanard, and SST is also Swedish Summer.
    #   "nst"   =>  +6*3600+1800,# North Sumatra
    #   "sst"   =>  +7*3600,     # South Sumatra, USSR Zone 6
        "ict"   =>  +7*3600,     # Indochina Time
    #   "jt"    =>  +7*3600+1800,# Java (3pm in Cronusland!)
        "wst"   =>  +8*3600,     # West Australian Standard
        "awst"  =>  +8*3600,     # Australian Western Standard
        "pht"   =>  +8*3600,     # Philippine Time
        "hkt"   =>  +8*3600,     # Hong Kong
        "cct"   =>  +8*3600,     # China Coast, USSR Zone 7
        "jst"   =>  +9*3600,     # Japan Standard, USSR Zone 8
        "kst"   =>  +9*3600,     # Korean Standard
        "acst"  =>  +9*3600+1800,# Australian Central Standard
        "aest"  => +10*3600,     # Eastern Australian Standard
        "east"  => +10*3600,     # Eastern Australian Standard
        "gst"   => +10*3600,     # Guam Standard, USSR Zone 9
        "nzt"   => +12*3600,     # New Zealand
        "nzst"  => +12*3600,     # New Zealand Standard
        "idle"  => +12*3600,     # International Date Line East
    );

    %Zone = @Zone;
    %dstZone = @dstZone;
    %zoneOff = reverse(@Zone);
    %dstZoneOff = reverse(@dstZone);

}

sub tz_offset (;$$)
{
    my ($zone, $time) = @_;

    return &tz_local_offset($time) unless($zone);

    $time = time() unless defined $time && length $time;
    my(@l) = localtime($time);
    my $dst = $l[8];

    # Handle IANA timezone names (e.g., "America/Chicago") before lowercasing
    if ($zone =~ m{/}) {
        return undef unless _is_safe_tz($zone);
        return _iana_offset($zone, $time);
    }

    $zone = lc $zone;

    if($zone =~ /^(([\-\+])[0-9][0-9]?)([0-9][0-9])$/) {
        my $v = $2 . $3;
        return $1 * 3600 + $v * 60;
    } elsif (exists $dstZone{$zone} && ($dst || !exists $Zone{$zone})) {
        return $dstZone{$zone};
    } elsif(exists $Zone{$zone}) {
        return $Zone{$zone};
    }
    undef;
}

sub tz_name (;$$)
{
    my ($off, $dst) = @_;

    $off = tz_offset()
        unless(defined $off);

    $dst = (localtime(time))[8]
        unless(defined $dst);

    if (exists $dstZoneOff{$off} && ($dst || !exists $zoneOff{$off})) {
        return $dstZoneOff{$off};
    } elsif (exists $zoneOff{$off}) {
        return $zoneOff{$off};
    }
    # $off is in seconds; format as +HHMM / -HHMM. Take the sign first, then
    # format the absolute value, so -1800 gives "-0030" and -9000 "-0230".
    my $sign = $off < 0 ? "-" : "+";
    my $abs  = abs($off);
    sprintf("%s%02d%02d", $sign, int($abs / 3600), int($abs % 3600 / 60));
}

1;

__END__

=pod

=encoding UTF-8

=head1 NAME

Time::Zone - miscellaneous timezone manipulations routines

=head1 VERSION

version 2.40

=head1 SYNOPSIS

    use Time::Zone;
    print tz2zone();
    print tz2zone($ENV{'TZ'});
    print tz2zone($ENV{'TZ'}, time());
    my $isdst = 0;
    print tz2zone($ENV{'TZ'}, undef, $isdst);
    my $offset = tz_local_offset();
    my $TZ = "EST";
    $offset = tz_offset($TZ);

=head1 DESCRIPTION

This is a collection of miscellaneous timezone manipulation routines.

C<tz2zone()> parses the TZ environment variable and returns a timezone
string suitable for inclusion in L<date(1)>-like output.  It optionally takes
a timezone string, a time, and a is-dst flag.

C<tz_local_offset()> determines the offset from GMT time in seconds.  It
only does the calculation once.

C<tz_offset()> determines the offset from GMT in seconds of a specified
timezone.

The optional time argument of C<tz2zone()>, C<tz_local_offset()> and
C<tz_offset()> is an epoch: an undefined or empty time means now, and 0 is
1970-01-01T00:00:00Z.

C<tz_name()> determines the name of the timezone based on its offset

=head2 IANA zone names

C<tz_offset()> and C<tz2zone()> also accept an IANA zone name, such as
C<"America/Chicago"> or C<"Europe/Paris">: any zone containing a C</> is
treated as one.  The lookup sets C<$ENV{TZ}> and calls C<POSIX::tzset()>, so
it needs the system zoneinfo database; C<TZ> is restored afterwards.  An
absolute path, a C<..> component or a control character is refused: both
functions return C<undef>.

=over 4

=item *

C<tz_offset($zone, $time)> returns the zone's offset at C<$time>
(default: now), daylight saving time included.

=item *

C<tz2zone($zone, $time, $isdst)> returns the zone's abbreviation, e.g.
C<CST> or C<CDT>.  Without C<$isdst> the choice follows the B<local> zone's
DST flag at C<$time>, not the named zone's, so pass C<$isdst> when they differ.

=item *

An unknown Area/Location name such as C<"Foo/Bar"> (letters, digits, C<_>,
C<+> and C<-> between slashes, with no file for it in C<$ENV{TZDIR}> when
absolute, F</usr/share/zoneinfo>, F</usr/lib/zoneinfo>,
F</usr/share/lib/zoneinfo>, F<share/zoneinfo> below perl's install prefix
(C<$Config{prefix}>, Termux) or F</boot/system/data/zoneinfo> (Haiku)) makes
C<tz_offset()> return C<undef>.  Check for it before doing arithmetic with the
result.  These directories only detect an unknown name: the offset itself is
read by the C library, which may not search them all, so a name whose file
exists only in the extra ones can come back as offset 0, the C library's UTC
fallback, rather than C<undef>.  Any other string with a C</>
that is neither such a name nor a POSIX rule string (C<"EST5EDT,M3.2.0/2,M11.1.0/2">),
such as C<"Foo/Bar.x"> or C<"America/Chicago/">, also gives C<undef>, and
C<time2str()> labels it C<UTC +0000>.  On a host with none of those
directories an Area/Location name is left to the C library, which usually
falls back to UTC (offset 0).  For an unknown zone C<tz2zone()> returns
whatever name the C library reports (often C<UTC>).

=item *

Names are case-sensitive: C<"america/chicago"> is unknown on Linux.  A
case-insensitive file system (the macOS default) accepts the wrong case.

=item *

Where C<POSIX::tzset()> is not implemented (MSWin32), both functions return
C<undef> for an IANA name.

=back

=head1 NAME

Time::Zone -- miscellaneous timezone manipulations routines

=head1 AUTHORS

Graham Barr <gbarr@pobox.com>
David Muir Sharnoff <muir@idiom.com>
Paul Foley <paul@ascent.com>

=head1 AUTHOR

Graham <gbarr@pobox.com>

=head1 COPYRIGHT AND LICENSE

This software is copyright (c) 2020 by Graham Barr.

This is free software; you can redistribute it and/or modify it under
the same terms as the Perl 5 programming language system itself.

=cut
