grammar Button {
    token TOP {
        <button>+ % \s+
        { make $<button>.map(*.made).List }
    }

    token button {
        '[' <operation> ']'
        { make $<operation>.made }
    }

    proto token operation {*}

    token operation:sym<replace> {
        (\d) '->' (\d)
        {
            my $from = $0.Str;
            my $to = $1.Str;
            make -> $x { $x.Str.subst($from, $to, :g).Int }
        }
    }

    token operation:sym<multiply> {
        '*' (\d+)
        { my $n = $0.Int; make * * $n }
    }

    token operation:sym<divide> {
        '/' (\d+)
        { my $n = $0.Int; make * div $n }
    }

    token operation:sym<append> {
        (\d)
        { my $n = $0.Int; make * * 10 + $n }
    }

    token operation:sym<bksp> {
        <sym>
        { make * div 10 }
    }

    token operation:sym<oct> {
        <sym>
        { make *.base(8).Int }
    }
}

sub solve(Int $num, Callable @buttons, SetHash $seen, Real $lim = Inf, Int :$depth = -1) {
    return if $depth == 0;
    for @buttons -> &button {
        my $new = button($num);
        $new = $num if $new > $lim;

        if $depth > 0 || !($seen{$new}:exists) {
            $seen{$new} = True;
            solve($new, @buttons, $seen, $lim, :depth($depth - 1));
        }
    }
}


sub time(Str $label, &task) {
    my $t0 = now;
    my $result = task();
    my $ms = ((now - $t0) * 1000).round.Int;

    printf "%-8s%s: %d\n", "({$ms}ms)", $label, $result;
}

my Callable @buttons = Button.parse("input".IO.slurp.trim).made;

sub task_one() {
    my $seen = SetHash.new;
    solve(0, @buttons, $seen, :depth(3));
    return $seen.keys.sum;
}

sub task_two() {
    my $seen = SetHash.new;
    solve(0, @buttons, $seen, 9999);
    return $seen.keys.sum;
}


time("Task one", &task_one);
time("Task two", &task_two);
