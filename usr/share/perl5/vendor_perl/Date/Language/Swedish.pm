##
## Swedish tables
## Contributed by Matthew Musgrove <muskrat@mindless.com>
## Corrected by dempa
##

package Date::Language::Swedish;

use strict;
use warnings;
use base 'Date::Language';
use Date::Language::English ();

our $VERSION = '2.38'; # VERSION: generated
# ABSTRACT: Swedish localization for Date::Format

our @MoY  = qw(januari februari mars april maj juni juli augusti september oktober november december);
our @MoYs = map { substr($_,0,3) } @MoY;
our @DoW  = map($_ . "dagen", qw(sön mån tis ons tors fre lör));
our @DoWs = map { substr($_,0,2) } @DoW;

# %o indexes @Dsuf by day number (slot 0 unused): ":a" for days ending in 1 or 2
# except 11 and 12, ":e" otherwise (1:a 2:a 3:e ... 11:e 12:e ... 21:a 22:a ... 31:a)
our @Dsuf = map { ($_ % 10 == 1 || $_ % 10 == 2) && $_ != 11 && $_ != 12 ? ':a' : ':e' } 0 .. 31;

our @AMPM =   @{Date::Language::English::AMPM};

our ( %MoY, %DoW );
Date::Language::_build_lookups();

# Formatting routines

sub format_a { $DoWs[$_[0]->[6]] }
sub format_A { $DoW[$_[0]->[6]] }
sub format_b { $MoYs[$_[0]->[4]] }
sub format_B { $MoY[$_[0]->[4]] }
sub format_h { $MoYs[$_[0]->[4]] }
sub format_p { $_[0]->[2] >= 12 ?  $AMPM[1] : $AMPM[0] }
sub format_o { sprintf("%2d%s",$_[0]->[3],$Dsuf[$_[0]->[3]]) }

1;

__END__

=pod

=encoding UTF-8

=head1 NAME

Date::Language::Swedish - Swedish localization for Date::Format

=head1 VERSION

version 2.38

=head1 AUTHOR

Graham <gbarr@pobox.com>

=head1 COPYRIGHT AND LICENSE

This software is copyright (c) 2020 by Graham Barr.

This is free software; you can redistribute it and/or modify it under
the same terms as the Perl 5 programming language system itself.

=cut
