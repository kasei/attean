use Test::Modern;
use Test::Exception;

use v5.14;
use warnings;
no warnings 'redefine';

use Attean;
use Attean::RDF;
use Type::Tiny;
use Types::Standard qw(Int);

{
	note('ListIterator[Attean::Triple]');
	my $s	= Attean::Blank->new('x');
	my $p	= Attean::IRI->new('http://example.org/p');
	my $o1	= Attean::Literal->new(value => '1', datatype => 'http://www.w3.org/2001/XMLSchema#integer');
	my $o2	= Attean::Literal->new(value => '2', datatype => 'http://www.w3.org/2001/XMLSchema#integer');
	
	my $t1	= Attean::Triple->new($s, $p, $o1);
	my $t2	= Attean::Triple->new($s, $p, $o2);
	my $i	= Attean::ListIterator->new(values => [$t1, $t2], item_type => 'Attean::API::Triple');
	does_ok($i, 'Attean::API::Iterator');
	isa_ok($i, 'Attean::ListIterator');
	
	my $x1	= $i->next;
	does_ok($x1, 'Attean::API::Triple');
	
	my $x2	= $i->next;
	does_ok($x2, 'Attean::API::Triple');
	
	is($i->next, undef, 'eof');
}

SKIP: {
	note('ListIterator[Term != Triple]');
	skip('ATTEAN_TYPECHECK required for type checking tests', 1) unless ($ENV{ATTEAN_TYPECHECK});
	my $p	= Attean::IRI->new('http://example.org/p');
	my $g	= Attean::IRI->new('http://example.org/g');
	dies_ok {
		my $i	= Attean::ListIterator->new(values => [$p, $g], item_type => 'Attean::API::Triple');
	};
}

SKIP: {
	note('ListIterator[Int != Triple]');
	skip('ATTEAN_TYPECHECK required for type checking tests', 1) unless ($ENV{ATTEAN_TYPECHECK});
	dies_ok {
		my $i	= Attean::ListIterator->new(values => [1, 2, 3], item_type => 'Attean::API::Triple');
	};
}

{
	note('CodeIterator[Int]->map<Int>');
	my $value	= 0;
	my $code	= sub { return ++$value };
	my $iter	= Attean::CodeIterator->new( generator => $code, item_type => 'Int' );
	is($iter->next, 1, 'expected value');
	is($iter->next, 2, 'expected value');
	is($iter->next, 3, 'expected value');
	my $double	= $iter->map(sub { $_ * 2 });
	does_ok($double, 'Attean::API::Iterator');
	is($double->item_type, 'Int', 'expected item_type');
	is($double->next, 8, 'expected value');
	is($double->next, 10, 'expected value');
}

{
	note('CodeIterator[Int] with generator producing multiple items');
	my $value	= 0;
	my $code	= sub {
		my @list	= ($value+1, $value+2);
		$value		+= 2;
		return @list;
	};
	my $iter	= Attean::CodeIterator->new( generator => $code, item_type => 'Int' );
	is($iter->next, 1, 'expected value');
	is($iter->next, 2, 'expected value');
	is($iter->next, 3, 'expected value');
}

{
	note('CodeIterator[Int]->map<Literal>');
	my $value	= 0;
	my $code	= sub { return ++$value };
	my $iter	= Attean::CodeIterator->new( generator => $code, item_type => 'Int' );
	my $ints	= $iter->map(
		sub { Attean::Literal->new(value => $_, datatype => 'http://www.w3.org/2001/XMLSchema#integer') },
		'Attean::API::Literal'
	);
	does_ok($ints, 'Attean::API::Iterator');
	is($ints->item_type, 'Attean::API::Literal', 'expected item_type');
	
	my $l1	= $ints->next;
	does_ok($l1, 'Attean::API::Literal');
	is($l1->value, '1', 'expected value');
	is($l1->datatype->value, 'http://www.w3.org/2001/XMLSchema#integer', 'expected literal datatype');
	
	my $l2	= $ints->next;
	does_ok($l2, 'Attean::API::Literal');
	is($l2->value, '2', 'expected value');
}

{
	note('ListIterator[Int]->grep');
	my $value	= 0;
	my $iter	= Attean::ListIterator->new(values => [1, 2, 3, 4, 5], item_type => 'Int');
	my $evens	= $iter->grep(sub { $_ % 2 == 0 });
	does_ok($evens, 'Attean::API::Iterator');
	is($evens->item_type, 'Int', 'expected item_type');
	is($evens->next, 2, 'expected value');
	is($evens->next, 4, 'expected value');
	is($evens->next, undef, 'expected eof');
}

{
	note('ListIterator[Term]->uniq');
	my $value	= 0;
	my $iter	= Attean::ListIterator->new(values => [map { Attean::Literal->integer($_) } (1, 1, 2, 3, 2, 4, 4, 5, 4, 4, 4)], item_type => 'Attean::API::Term');
	my $uniq	= $iter->uniq();
	does_ok($uniq, 'Attean::API::Iterator');
	is($uniq->item_type, 'Attean::API::Term', 'expected item_type');
	my @elements	= map { int($_->value) } $uniq->elements();
	is_deeply(\@elements, [1,2,3,4,5]);
}

{
	note('CodeIterator[Int] slice');
	my $value	= 0;
	my $code	= sub { return ++$value };
	my $iter	= Attean::CodeIterator->new(generator => $code, item_type => 'Int')->offset(5)->limit(5);
	does_ok($iter, 'Attean::API::Iterator');
	is($iter->item_type, 'Int', 'expected item_type');
	is($iter->next, 6, 'expected value');
	is($iter->next, 7, 'expected value');
	is($iter->next, 8, 'expected value');
	is($iter->next, 9, 'expected value');
	is($iter->next, 10, 'expected value');
	is($iter->next, undef, 'expected eof');
}

{
	note('ListIterator[Int] reset');
	my $value	= 0;
	my $code	= sub { return ++$value };
	my $iter	= Attean::ListIterator->new(values => [1, 2], item_type => 'Int');
	does_ok($iter, 'Attean::API::RepeatableIterator');
	is($iter->next, 1, 'expected value');
	is($iter->next, 2, 'expected value');
	$iter->reset;
	is($iter->next, 1, 'expected value after reset');
	is($iter->next, 2, 'expected value');
	is($iter->next, undef, 'expected eof');
}

{
	note('ListIterator[Mixed] as_quads');
	my $t	= triple(blank('eve'), iri('http://xmlns.com/foaf/0.1/name'), literal('Eve'));
	my $q	= quad(blank('eve'), iri('http://xmlns.com/foaf/0.1/name'), literal('Eve'), iri('graph'));
	my $iter	= Attean::ListIterator->new(values => [$t, $q], item_type => 'Attean::API::TripleOrQuad');
	does_ok($iter, 'Attean::API::MixedStatementIterator');
	my $quads	= $iter->as_quads(iri('default'));
	does_ok($quads, 'Attean::API::QuadIterator');
	is($quads->next->as_string, '_:eve <http://xmlns.com/foaf/0.1/name> "Eve" <default> .', 'expected triple coerced to quad');
	is($quads->next->as_string, '_:eve <http://xmlns.com/foaf/0.1/name> "Eve" <graph> .', 'expected quad');
	is($iter->next, undef, 'expected eof');
}

{
	note('ListIterator[Mixed]->uniq');
	my $t	= triple(blank('eve'), iri('http://xmlns.com/foaf/0.1/name'), literal('Eve'));
	my $q	= quad(blank('eve'), iri('http://xmlns.com/foaf/0.1/name'), literal('Eve'), iri('graph'));
	my $iter	= Attean::ListIterator->new(values => [$t, $q, $t, $q, $t], item_type => 'Attean::API::TripleOrQuad');
	my $uniq	= $iter->uniq();
	does_ok($uniq, 'Attean::API::Iterator');
	is($uniq->item_type, 'Attean::API::TripleOrQuad', 'expected item_type');
	my @elements	= map { $_->as_string } $uniq->elements();
	is_deeply(\@elements, ['_:eve <http://xmlns.com/foaf/0.1/name> "Eve" .', '_:eve <http://xmlns.com/foaf/0.1/name> "Eve" <graph> .']);
}

SKIP: {
	skip "ATTEAN_TYPECHECK not set", 1 unless $ENV{ATTEAN_TYPECHECK};
	note('CodeIterator[Triple] with non-Triple scalar items');
	my $code	= sub {
		return 'Hello';
	};
	my $iter	= Attean::CodeIterator->new( generator => $code, item_type => 'Attean::API::Triple' );
	dies_ok { $iter->next } 'expected failure';
}

SKIP: {
	note('CodeIterator[Triple] with non-Triple object items');
	skip "ATTEAN_TYPECHECK not set", 1 unless $ENV{ATTEAN_TYPECHECK};
	my $value	= 0;
	my $code	= sub {
		return Attean::Literal->integer(++$value);
	};
	my $iter	= Attean::CodeIterator->new( generator => $code, item_type => 'Attean::API::Triple' );
	dies_ok { $iter->next } 'expected failure';
}

{
	my $iter	= Attean::IteratorSequence->new( item_type => 'Int' );
	$iter->push(Attean::ListIterator->new(values => [1, 2], item_type => 'Int'));
	$iter->push(Attean::ListIterator->new(values => [3, 4], item_type => 'Int'));
	my @ints	= $iter->elements;
	is_deeply(\@ints, [1..4], 'IteratorSequence push');
}

done_testing();
