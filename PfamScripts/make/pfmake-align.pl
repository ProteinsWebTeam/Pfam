#!/usr/bin/env perl

use strict;
use warnings;
use Bio::Pfam::Config;
use Bio::Pfam::SeqFetch;

my $config = Bio::Pfam::Config->new;

my $seqDB = $config->pfamseqLoc."/pfamseq"; 

die "Could not find $seqDB\n" unless(-s $seqDB);   


my $fasta = "FA";
open(SC, "scores") || die "Error opening scores: [$!]\n";
open(FA,">$fasta") || die "Error opening fasta file $fasta: [$!]\n";

#This is actually a bit of a waste!  We could just use the HMM results set
my %seqList;
my $noSeqsRequested = Bio::Pfam::SeqFetch::parseScores(\*SC, \%seqList);
close (SC) || die "Error closing scores file:[$!]\n";  
my $noSeqsFound = &Bio::Pfam::SeqFetch::fetchSeqs(\%seqList, $seqDB, \*FA);
close(FA) || die "Error closing fasta file:[$!]\n";  

if($noSeqsFound != $noSeqsRequested){
  die "Did not find all the sequences you requested: Requested $noSeqsRequested; Got $noSeqsFound\n";
}  

makeALIGN(Bio::Pfam::Config->new, "FA");

sub makeALIGN {
  my ($config, $fasta) = @_;  
  
  unlink("ALIGN", "ALIGN.sto"); #Remove old ALIGN files
  unless(-s $fasta){
    warn "The fasta file has zero size\n";
    system("touch ALIGN"); #Make an empty ALIGN file
    exit;
  }

  system($config->hmmer3bin."/hmmalign HMM FA > ALIGN.sto") and die "Could not run H3 hmmalign:[$!]";
  unless(-s "ALIGN.sto"){
    die "Tried to make alignment, but it does not seem to be there:[$!]\n";
  }
  
  #Move sideways and remove stockholm format
  #We like nice un blocked alignments!
  my %reformat;
  my $maxlength = 0;
  open(ALISTO, "ALIGN.sto") || die "Could not open ALIGN.sto\n";
  open(ALIGN, ">ALIGN") || die "Could not open final align file:[$!]\n";
  
  while(<ALISTO>){
    if(/^(\S+)\s+(\S+)$/){
      $maxlength = length($1) if ($maxlength < length($1));
      $reformat{$1} .= $2;
    }elsif(/^#/){
      next;
    }elsif(/\/\//){
      next;
    }elsif(/^$/){
      next; 
    }else{ 
      warn "Did not parse $_ from the stockholm format\n";
    }
  }
  close(ALISTO) || die "Error closing ALIGN.sto\n";
  
  $maxlength += 2;
  foreach my $nse (keys %reformat){
     print ALIGN sprintf("%-".$maxlength."s", $nse);
     print ALIGN $reformat{$nse}."\n";
  }
  close(ALIGN);
  
  if( !-s "ALIGN" ) {
      warn "ALIGN file has zero size - this is probably not good\n";
  }
}