grammar Button {
    token TOP {
        [ '[' <operation> ']' ]+ % \s+
        { make $<operation>».made.List }
    }

    token operation {
        || (\d) '->' (\d) {
            my ($a, $b) = ~$0, ~$1;
            make -> $x { $x.Str.subst($a, $b, :g).Int }
        }
        || '*' (\d+) { my $n = +$0; make * * $n }
        || '/' (\d+) { my $n = +$0; make * div $n }
        || (\d)      { my $n = +$0; make * * 10 + $n }
        || 'bksp'    { make * div 10 }
        || 'oct'     { make *.base(8).Int }
    }
}

my Callable @buttons = Button.parse("input".IO.slurp.trim).made;

sub solve(Real $lim = Inf, Int :$depth = -1) {
    my $seen = SetHash.new;

    sub visit($num, $d) {
        return unless $d;

        for @buttons -> &button {
            my $new = button($num);
            $new = $num if $new > $lim;

            next if $d < 0 && $seen{$new};

            $seen.set($new);
            visit($new, $d - 1);
        }
    }

    visit(0, $depth);
    $seen.keys.sum
}

sub time($label, &task) {
    my $t0 = now;
    my $result = task();
    my $ms = ((now - $t0) * 1000).round;

    printf "%-8s%s: %d\n", "({$ms}ms)", $label, $result;
}

time "Task one", { solve(:depth(3)) };
time "Task two", { solve(9999) };
