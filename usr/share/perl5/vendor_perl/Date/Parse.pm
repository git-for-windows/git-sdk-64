# Copyright (c) 1995-2009 Graham Barr. This program is free
# software; you can redistribute it and/or modify it under the same terms
# as Perl itself.

package Date::Parse;

require 5.000;
use strict;
use Time::Local;
use Carp;
use Time::Zone;
use Exporter;

our @ISA = qw(Exporter);
our @EXPORT = qw(&strtotime &str2time &strptime);

our $VERSION = '2.40'; # VERSION: generated
# ABSTRACT: Parse date strings into time values

my %month = (
    january   => 0,
    february  => 1,
    march     => 2,
    april     => 3,
    may       => 4,
    june      => 5,
    july      => 6,
    august    => 7,
    september => 8,
    sept      => 8,
    october   => 9,
    november  => 10,
    december  => 11,
    );

my %day = (
    sunday    => 0,
    monday    => 1,
    tuesday   => 2,
    tues      => 2,
    wednesday => 3,
    wednes    => 3,
    thursday  => 4,
    thur      => 4,
    thurs     => 4,
    friday    => 5,
    saturday  => 6,
    );

my @suf = (qw(th st nd rd th th th th th th)) x 3;
@suf[11,12,13] = qw(th th th);

#Abbreviations

map { $month{substr($_,0,3)} = $month{$_} } keys %month;
map { $day{substr($_,0,3)}   = $day{$_} }   keys %day;

my $strptime = <<'ESQ';
 my %month = map { lc $_ } %$mon_ref;
 my $daypat = join("|", map { lc $_ } reverse sort keys %$day_ref);
 my $monpat = join("|", reverse sort keys %month);
 my $sufpat = join("|", reverse sort map { lc $_ } @$suf_ref);

 my %ampm = (
    'a' => 0,  # AM
    'p' => 12, # PM
    );

 my($AM, $PM) = (0,12);

sub {

  my $dtstr = lc shift;
  return if length $dtstr > 1024; # no real date is this long
  my $merid = 24;

  my($century,$year,$month,$day,$hh,$mm,$ss,$zone,$dst,$frac);

  # An undef ZONE (a placeholder to reach EPOCH) means no zone, as if omitted.
  my $tz = shift;
  $zone = tz_offset($tz) if defined $tz;

  # One pass: each balanced top-level (...) becomes one space, nesting
  # included; an unmatched "(" or ")" is kept as is.
  my ($nocomment, @open) = (q{});
  for my $tok (split /([()])/, $dtstr) {
    if ($tok eq "(") { push @open, length $nocomment; $nocomment .= $tok }
    elsif ($tok eq ")" && @open) { substr($nocomment, pop @open) = " " }
    else { $nocomment .= $tok }
  }
  $dtstr = $nocomment;

  $dtstr =~ s#(\A|\n|\Z)# #sog;

  # ignore day names
  $dtstr =~ s#([0-9\w\s])[\.\,]\s#$1 #sog;
  $dtstr =~ s/(?<![0-9]),|,(?![0-9])/ /g;
  # A leading (?=\S) on a name alternation (no name starts with a space)
  # turns off perl's trie start scan, quadratic on "janjan..." runs.
  $dtstr =~ s#(?=\S)($daypat)(?![a-zA-Z])(\s+(den\s)?|\s*)# #o;
  # Time: 12:00 or 12:00:00 with optional am/pm

  return unless $dtstr =~ /\S/;

  # ISO 8601 week date: YYYY-Www-D or YYYYWwwD (with optional time suffix)
  # Must be matched before ISO compact and boost patterns to prevent misparse.
  # Without this, "2025-W17-1" would be caught by the boost pattern with
  # $month{"w17"} = undef, silently producing a wrong date.
  if ($dtstr =~ s/\s([0-9]{4})-?w([0-9][0-9])-?([0-9])(?:[-Tt ]([0-9][0-9]?)(?:([-:]?)([0-9][0-9]?)(?:\5([0-9][0-9]?)(?:[.,]([0-9]+))?)?)?)?(?=[^0-9])/ /) {
    my($wk_y,$wk_n,$wk_d) = ($1,$2,$3);
    ($hh,$mm,$ss,$frac) = ($4,$6,$7,$8);
    # Validate: year 1000 or later (Time::Local reads a year below 1000 as
    # an offset, so it would land in another century), week 1-53, day 1-7
    if ($wk_y >= 1000 && $wk_n >= 1 && $wk_n <= 53 && $wk_d >= 1 && $wk_d <= 7) {
      # Convert ISO week date to calendar date.
      # Jan 4 is always in ISO week 1. Find its ISO day-of-week,
      # then compute the target ordinal day and derive month/day.
      # Time::Local croaks for a year it cannot handle (32-bit perl: 1901..2038)
      my $jan4_t = eval { local $SIG{__DIE__}; timegm(0, 0, 12, 4, 0, $wk_y) };
      return unless defined $jan4_t;
      my $jan4_dow = (gmtime($jan4_t))[6] || 7;  # ISO: Mon=1..Sun=7
      my $ordinal = 4 + ($wk_n - 1) * 7 + $wk_d - $jan4_dow;
      my @cal = gmtime($jan4_t + ($ordinal - 4) * 86400);
      ($year,$month,$day) = ($cal[5] + 1900, $cal[4], $cal[3]);
      return if $year < 1000;  # 1000-W01-1 starts in December 999
    }
    else {
      return;  # invalid year, week or day number
    }
  }
  # ISO compact: YYYYMMDD without delimiter (month and day must be exactly 2 digits)
  elsif ($dtstr =~ s/\s([0-9]{4})([0-9][0-9])([0-9][0-9])(?:[-Tt ]([0-9][0-9]?)(?:([-:]?)([0-9][0-9]?)(?:\5([0-9][0-9]?)(?:[.,]([0-9]+))?)?)?)?(?=[^0-9])/ /) {
    ($year,$month,$day,$hh,$mm,$ss,$frac) = ($1,$2-1,$3,$4,$6,$7,$8);
    return if $year < 1000;  # Time::Local reads a year below 1000 as an offset
  }
  # Date with explicit delimiter: YYYY[-:]MM[-:]DD
  elsif ($dtstr =~ s/\s([0-9]{4})([-:])([0-9][0-9]?)\2([0-9][0-9]?)(?:[-Tt ]([0-9][0-9]?)(?:([-:]?)([0-9][0-9]?)(?:\6([0-9][0-9]?)(?:[.,]([0-9]+))?)?)?)?(?=[^0-9])/ /) {
    ($year,$month,$day,$hh,$mm,$ss,$frac) = ($1,$3-1,$4,$5,$7,$8,$9);
    return if $year < 1000;  # Time::Local reads a year below 1000 as an offset
  }
  # ISO 8601 ordinal date: YYYY-DDD (with optional time suffix)
  # Placed after compact and YYYY-MM-DD so a string holding a calendar date
  # keeps that parse; neither pattern can match YYYY-DDD itself.
  # DDD is the day-of-year (001-366). Delimiter required to avoid false positives
  # with 7-digit numbers.
  elsif ($dtstr =~ s/\s([0-9]{4})-([0-9]{3})(?:[-Tt ]([0-9][0-9]?)(?:([-:]?)([0-9][0-9]?)(?:\4([0-9][0-9]?)(?:[.,]([0-9]+))?)?)?)?(?=[^0-9])/ /) {
    my($ord_y,$ord_d) = ($1,$2);
    ($hh,$mm,$ss,$frac) = ($3,$5,$6,$7);
    return if $ord_y < 1000;  # Time::Local reads a year below 1000 as an offset
    my @md = _ordinal_to_md($ord_y, $ord_d)
      or return;  # day-of-year out of range for this year
    ($year,$month,$day) = ($ord_y, @md);
  }

  # default C++ boost timestamp is effectively %Y-%b-%d %H:%M:%S.%f
  # details: https://svn.boost.org/trac/boost/ticket/8839
  if ($dtstr =~ s/\s([0-9]{4})([-:]?)($monpat)\2([0-9][0-9]?)(?:[-Tt ]([0-9][0-9]?)(?:([-:]?)([0-9][0-9]?)(?:\6([0-9][0-9]?)(?:[.,]([0-9]+))?)?)?)?(?=[^0-9])/ /oi) {
    ($year,$month,$day,$hh,$mm,$ss,$frac) = ($1,$month{$3},$4,$5,$7,$8,$9);
    return if $year < 1000;  # Time::Local reads a year below 1000 as an offset
  }

  unless (defined $hh) {
    if ($dtstr =~ s#[:\s]([0-9][0-9]?):([0-9][0-9]?)(:([0-9][0-9]?)(?:\.([0-9]+))?)?(z)?\s*(?:([ap])\.?m?\.?)?\s# #o) {
      ($hh,$mm,$ss,$frac) = ($1,$2,$4,$5);
      $zone = 0 if $6;
      $merid = $ampm{$7} if $7;
    }

    # Time: 12 am

    elsif ($dtstr =~ s#\s([0-9][0-9]?)\s*([ap])\.?m?\.?\s# #o) {
      ($hh,$mm,$ss) = ($1,0,0);
      $merid = $ampm{$2};
    }
  }

  if (defined $hh and $hh <= 12 and $dtstr =~ s# ([ap])\.?m?\.?\s# #o) {
    $merid = $ampm{$1};
  }


  unless (defined $year) {
    # Date: 12-June-96 (using - . or /)

    if ($dtstr =~ s#\s([0-9][0-9]?)([\-\./])($monpat)(\2([0-9][0-9]+))?\s# #o) {
      ($month,$day) = ($month{$3},$1);
      $year = $5 if $5;
    }

    # Date: 12-12-96 (using '-', '.' or '/' )

    elsif ($dtstr =~ s#\s([0-9]+)([\-\./])([0-9][0-9]?)(\2([0-9]+))?\s# #o) {
      ($month,$day) = ($1 - 1,$3);

      if ($5) {
    $year = $5;
    # Possible match for 1995-01-24 or 31-12-2023
    # $month is 0-based ($1 - 1): 0..11 is a real month, so 12-01-2025
    # stays MM-DD (1 Dec). A first field of 13 or more cannot be a month.
    if ($month > 11) {
      if ($1 > 31) {
        # YYYY-MM-DD (mainframe date format)
        ($year,$month,$day) = ($1, $3 - 1, $5);
      }
      else {
        # DD-MM-YYYY (European date format)
        ($year,$month,$day) = ($5, $3 - 1, $1);
      }
    }
    return if length($year) > 2 and $year < 1901;
      }
    }
    elsif ($dtstr =~ s#\s([0-9]+)\s*(?:($sufpat)\s*)?($monpat)# #o) {
      ($month,$day) = ($month{$3},$1);
    }
    elsif ($dtstr =~ s#(?=\S)($monpat)\s*([0-9]+)\s*($sufpat)?\s# #o) {
      $month = $month{$1};
      # If the number is > 31 and no four-digit year remains in the string,
      # treat it as a year (e.g. 'December 2009' or 'January 95').
      # If a four-digit year still follows (e.g. 'September 34, 1984'), the
      # number must be a day - leave it as-is so the range check rejects it.
      # Save $2 before the lookahead: any regex with no captures resets $2.
      my $num = $2;
      if ($num > 31 && $dtstr !~ /\s[0-9]{4}\s/) { $year = $num } else { $day = $num }
    }
    elsif ($dtstr =~ s#(?=\S)($monpat)([\/-])([0-9]+)[\/-]# #o) {
      ($month,$day) = ($month{$1},$3);
    }

    # Date: 961212 (YYMMDD - only consume if month is in range 1-12)

    elsif ($dtstr =~ /\s([0-9][0-9])([0-9][0-9])([0-9][0-9])\s/o && $2 >= 1 && $2 <= 12) {
      $dtstr =~ s/\s([0-9][0-9])([0-9][0-9])([0-9][0-9])\s/ /;
      ($year,$month,$day) = ($1,$2-1,$3);
    }

    $year = $1 if !defined($year) and $dtstr =~ s#\s([0-9]{2}([0-9]{2})?)[\s\.,]# #o;

  }

  # Zone

  $dst = 1 if $dtstr =~ s#\bdst\b##o;

  if ($dtstr =~ s#\s"?([a-z]{3,4})(dst|[0-9]+[a-z]*|_[a-z]+)?"?\s# #o) {
    $dst = 1 if $2 and $2 eq 'dst';
    $zone = tz_offset($1);
    return unless defined $zone;
  }
  elsif ($dtstr =~ s#\s([a-z]{3,4})?([\-\+]?)-?([0-9][0-9]?):?([0-9][0-9])?(00)?\s# #o) {
    my $m = defined($4) ? "$2$4" : 0;
    my $h = "$2$3";
    $zone = defined($1) ? tz_offset($1) : 0;
    return unless defined $zone;
    $zone += 60 * ($m + (60 * $h));
  }

  if ($dtstr =~ /\S/) {
    # now for some dumb dates
    if ($dtstr =~ s/^\s*(ut?|z)\s*$//) {
      $zone = 0;
    }
    elsif ($dtstr =~ s#\s([a-z]{3,4})?([\-\+]?)-?([0-9][0-9]?)([0-9][0-9])?(00)?\s# #o) {
      my $m = defined($4) ? "$2$4" : 0;
      my $h = "$2$3";
      $zone = defined($1) ? tz_offset($1) : 0;
      return unless defined $zone;
      $zone += 60 * ($m + (60 * $h));
    }

    return if $dtstr =~ /\S/o;
  }

  if (defined $hh) {
    if ($merid != 24 and $hh > 12) {
      return;  # hours > 12 are incompatible with AM/PM
    }
    if ($hh == 12) {
      $hh = 0 if $merid == $AM;
    }
    elsif ($merid == $PM) {
      $hh += 12;
    }
  }

  if (defined $year && $year >= 100) {
    $century = int($year / 100);
    $year -= 1900;
  }

  $zone += 3600 if defined $zone && $dst;
  $ss += "0.$frac" if $frac;

  # Reject inputs that produced only a timezone with no date/time components.
  # A bare number like '1' or '+0500' gets consumed by the timezone regex,
  # leaving no meaningful date or time information - these are not valid dates.
  return unless defined $hh || defined $mm || defined $ss
             || defined $day || defined $month || defined $year;

  return ($ss,$mm,$hh,$day,$month,$year,$zone,$century);
}
ESQ

our ($day_ref, $mon_ref, $suf_ref, $obj);

# Convert a day-of-year (1-366) to a 0-based month and day of month.
# Plain arithmetic, so no Time::Local range rules or croaks apply.
# Returns an empty list when the day does not exist in that year.
sub _ordinal_to_md
{
 my ($year, $doy) = (0 + $_[0], 0 + $_[1]);  # "060" -> 60
 my $leap = ($year % 4 == 0 && $year % 100 != 0) || $year % 400 == 0;
 return if $doy < 1 || $doy > ($leap ? 366 : 365);
 my @mdays = (31, ($leap ? 29 : 28), 31, 30, 31, 30, 31, 31, 30, 31, 30, 31);
 my $mon = 0;
 while ($doy > $mdays[$mon]) {
   $doy -= $mdays[$mon++];
 }
 return ($mon, $doy);
}

sub gen_parser
{
 local($day_ref,$mon_ref,$suf_ref,$obj) = @_;

 if($obj)
  {
   my $obj_strptime = $strptime;
   substr($obj_strptime,index($strptime,"sub")+6,0) = <<'ESQ';
 shift; # package
ESQ
   my $sub = eval "$obj_strptime" or die $@;
   return $sub;
  }

 eval "$strptime" or die $@;

}

*strptime = gen_parser(\%day,\%month,\@suf);

sub str2time
{
 my $now = @_ > 2 ? splice(@_, 2, 1) : time;
 return _strptime_to_epoch($now, strptime(@_));
}

# Shared by Date::Parse::str2time and Date::Language::str2time: turn the list
# returned by strptime() into an epoch, filling missing fields from $now.
# Returns undef for an empty list or an invalid date.
sub _strptime_to_epoch
{
 my $now = shift;

 return undef
    unless @_;

 my($ss,$mm,$hh,$day,$month,$year,$zone, $century) = @_;
 my @lt  = localtime($now);

 $hh    ||= 0;
 $mm    ||= 0;
 $ss    ||= 0;

 my $frac = $ss - int($ss);
 $ss = int $ss;

 $month = $lt[4]
    unless(defined $month);

 $day  = $lt[3]
    unless(defined $day);

 unless (defined $year) {
   my $is_future = $month > $lt[4]
                || ($month == $lt[4] && $day > $lt[3]);
   $year = $is_future ? ($lt[5] - 1) : $lt[5];
 }

 # we were given a 4 digit year, so let's keep using those
 $year += 1900 if defined $century;

 # Normalize two-digit years to 4-digit before passing to Time::Local.
 # Time::Local's own windowing varies across versions, so we do it ourselves.
 # Convention: 69-99 -> 1969-1999, 0-68 -> 2000-2068 (POSIX strptime behavior).
 # Note: first-century dates (years 1-99 AD) are not representable through
 # str2time - same limitation as POSIX strptime.
 $year += ($year >= 69 ? 1900 : 2000) if $year < 100;

 return undef
    unless($month <= 11 && $day >= 1 && $day <= 31
        && $hh <= 23 && $mm <= 59 && $ss <= 59);

 my $result;

 if (defined $zone) {
   $result = eval {
     local $SIG{__DIE__} = sub {}; # Ick!
     timegm($ss,$mm,$hh,$day,$month,$year);
   };
   return undef
     if !defined $result
        or $result == -1
           && join("",$ss,$mm,$hh,$day,$month,$year)
                ne "59592331111969";
   # Detect integer overflow: post-1970 dates must produce a non-negative epoch
   return undef if $result < 0 && $year >= 1970;
   $result -= $zone;
 }
 else {
   $result = eval {
     local $SIG{__DIE__} = sub {}; # Ick!
     timelocal($ss,$mm,$hh,$day,$month,$year);
   };
   my @_neg1 = localtime(-1);
   $_neg1[5] += 1900;
   return undef
     if !defined $result
        or $result == -1
           && join("",$ss,$mm,$hh,$day,$month,$year)
                ne join("",@_neg1[0..5]);
   # Detect integer overflow: post-1970 dates must produce a non-negative epoch
   # Use 1971 to avoid false positives from timezone offsets near epoch 0
   return undef if $result < 0 && $year >= 1971;
 }

 return $result + $frac;
}

1;

__END__

=pod

=encoding UTF-8

=head1 NAME

Date::Parse - Parse date strings into time values

=head1 VERSION

version 2.40

=head1 SYNOPSIS

    use Date::Parse;

    my $date = "Wed, 16 Jun 94 07:29:35 CST";
    my $time = str2time($date);

    my ($ss,$mm,$hh,$day,$month,$year,$zone) = strptime($date);

=head1 DESCRIPTION

C<Date::Parse> provides two routines for parsing date strings into time values.

=over 4

=item str2time(DATE [, ZONE [, EPOCH]])

C<str2time> parses C<DATE> and returns a unix time value, or undef upon failure.
C<ZONE>, if given, specifies the timezone to assume when parsing if the
date string does not specify a timezone.
C<ZONE> may be an IANA name such as C<"America/Chicago"> (see
L<Time::Zone/IANA zone names>); its offset is taken at the current time, not
at the parsed date, so a date on the other side of a daylight saving change
is off by the DST shift. An undef C<ZONE> (to pass C<EPOCH> alone) is the
same as no C<ZONE>: local time at the parsed date.
C<EPOCH>, if given, is a unix epoch value used as the reference time when
filling in missing date components (month, day, or year).  Defaults to
C<time()>.  Useful when the current system clock cannot be trusted or when
parsing dates relative to a known reference point.

=item strptime(DATE [, ZONE])

C<strptime> takes the same arguments as str2time but returns an array of
values C<($ss,$mm,$hh,$day,$month,$year,$zone,$century)>. Elements are only
defined if they could be extracted from the date string. An empty array is
returned upon failure.

Both routines treat C<DATE> longer than 1024 characters as a failure, and
ignore any balanced parenthesised comment in it, nested ones included.

The return values follow the same conventions as Perl's built-in C<localtime>
and C<gmtime> functions:

=over 4

=item C<$month>

0-indexed: 0 = January, 1 = February, ..., 11 = December.

=item C<$year>

Years since 1900. For example, the year 2015 is returned as C<115>, and 1995
is returned as C<95>. To recover the full 4-digit year: C<$year + 1900>.

=item C<$zone>

Timezone offset in seconds from UTC, or C<undef> if no timezone was specified
in the input string.

=item C<$century>

Defined only when a 4-digit year was present in the input. Its value is
C<int($full_year / 100)> (e.g. C<20> for the year 2015). When C<$century> is
defined, C<$year + 1900> gives the original 4-digit year.

=back

For example, C<strptime("2015-01-24T09:08:17")> returns:

    ($ss, $mm, $hh, $day, $month, $year, $zone, $century)
    ( 17,   8,   9,   24,      0,   115,  undef,     20 )
    #                          ^--- January (0-indexed)
    #                               ^--- 2015 - 1900
    #                                          ^--- not in input
    #                                                 ^--- int(2015/100)

=back

=head1 NAME

Date::Parse - Parse date strings into time values

=head1 MULTI-LANGUAGE SUPPORT

Date::Parse is capable of parsing dates in several languages, these include
English, French, German and Italian.

    $lang = Date::Language->new('German');
    $lang->str2time("25 Jun 1996 21:09:55 +0100");

=head1 EXAMPLE DATES

Below is a sample list of dates that are known to be parsable with Date::Parse

 1995-01-24T09:08:17.1823213           ISO-8601
 2025-123                              ISO-8601 ordinal date (day 123 of 2025)
 2025-123T10:30:00Z                    ISO-8601 ordinal date with time
 2025-W17-1                            ISO-8601 week date (Monday of week 17)
 2025-W17-1T10:30:00Z                  ISO-8601 week date with time
 Wed, 16 Jun 94 07:29:35 CST           Comma and day name are optional
 Thu, 13 Oct 94 10:13:13 -0700
 Wed, 9 Nov 1994 09:50:32 -0500 (EST)  Text in ()'s will be ignored.
 21 dec 17:05                          Will be parsed in the current time zone
 21-dec 17:05
 21/dec 17:05
 21/dec/93 17:05
 1999 10:02:18 "GMT"
 16 Nov 94 22:28:20 PST

=head1 MISSING YEAR INFERENCE

When the input date string does not contain a year, C<str2time> assumes the
date refers to the most recent past occurrence.  If the month (and day) have
not yet occurred in the current year, the previous year is used.  For example,
parsing C<"25 Dec"> in June will return December 25 of the previous year, while
parsing C<"15 Mar"> in June will return March 15 of the current year.

The reference time used for this inference defaults to C<time()> but can be
overridden with the optional C<EPOCH> parameter.

=head1 BUGS

When both the month and the date are specified in the date as numbers
they are always parsed assuming that the month number comes before the
date. This is the usual format used in American dates.

The reason why it is like this and not dynamic is that it must be
deterministic. Several people have suggested using the current locale,
but this will not work as the date being parsed may not be in the format
of the current locale.

My plans to address this, which will be in a future release, is to allow
the programmer to state what order they want these values parsed in.

=head1 AUTHOR

Graham Barr <gbarr@pobox.com>

=head1 COPYRIGHT

Copyright (c) 1995-2009 Graham Barr. This program is free
software; you can redistribute it and/or modify it under the same terms
as Perl itself.

=head1 AUTHOR

Graham <gbarr@pobox.com>

=head1 COPYRIGHT AND LICENSE

This software is copyright (c) 2020 by Graham Barr.

This is free software; you can redistribute it and/or modify it under
the same terms as the Perl 5 programming language system itself.

=cut
