package Test::Attean::PositionalTermAccessingQuadStore;

use v5.14;
use warnings;
use Test::Roo::Role;
use Test::Moose;
use Attean;
use Attean::RDF;

requires 'create_store';       # create_store( quads => \@quads )
with 'Test::Attean::StoreCleanup';

sub term_accessing_test_quads {
	my $q1		= quad(iri('s'), iri('p'), iri('o'), iri('g'));
	my $q2		= quad(iri('x'), iri('y'), iri('z'), iri('g'));
	my $q3		= quad(iri('x'), iri('p2'), iri('z'), iri('g2'));
	return ($q1, $q2, $q3);
}

test 'get subjects' => sub {
	my $self	= shift;
	my $store	= $self->create_store(quads => [term_accessing_test_quads()]);
	
	my $iter	= $store->uniq_subjects;
	ok($iter->does('Attean::API::TermIterator'));
	my @elements	= $iter->elements;
	is(scalar(@elements), 2, 'subject count');
	my @values	= sort map { $_->value } @elements;
	is_deeply(\@values, [qw's x']);
	$self->cleanup_store($store);
};

test 'get predicates' => sub {
	my $self	= shift;
	my $store	= $self->create_store(quads => [term_accessing_test_quads()]);
	
	my $iter	= $store->uniq_predicates;
	ok($iter->does('Attean::API::TermIterator'));
	my @elements	= $iter->elements;
	is(scalar(@elements), 3, 'predicate count');
	my @values	= sort map { $_->value } @elements;
	is_deeply(\@values, [qw'p p2 y']);
	$self->cleanup_store($store);
};

test 'get objects' => sub {
	my $self	= shift;
	my $store	= $self->create_store(quads => [term_accessing_test_quads()]);
	
	my $iter	= $store->uniq_objects;
	ok($iter->does('Attean::API::TermIterator'));
	my @elements	= $iter->elements;
	is(scalar(@elements), 2, 'object count');
	my @values	= sort map { $_->value } @elements;
	is_deeply(\@values, [qw'o z']);
	$self->cleanup_store($store);
};

test 'get graphs' => sub {
	my $self	= shift;
	my $store	= $self->create_store(quads => [term_accessing_test_quads()]);
	
	my $iter	= $store->uniq_graphs;
	ok($iter->does('Attean::API::TermIterator'));
	my @elements	= $iter->elements;
	is(scalar(@elements), 2, 'graph count');
	my @values	= sort map { $_->value } @elements;
	is_deeply(\@values, [qw'g g2']);
	$self->cleanup_store($store);
};

1;
