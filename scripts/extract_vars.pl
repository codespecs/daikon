#!/usr/bin/env perl

# extract_vars.pl - Extract variable values from a dtrace file and write
# them out in one of various input formats for different clustering
# algorithm implementations.  For each program point found in the decls
# file(s), this program creates a new file containing the variable values.
# These files are formatted for input into an implementation of a
# clustering algorithm (e.g., see the subroutines 'output_xmeans()',
# 'output_seq()').

# In extracting the variables, we want only scalar data.  We ignore
# (1) Hashcode of Objects (2) Arrays (3) Strings

use English;
use strict;
$WARNING = 1;			# "-w" flag

use Carp;
use List::Util 'shuffle';

# Put the script directory on the @INC path.
use File::Basename;
use lib dirname (__FILE__);

# The file `util_daikon.pm` appears in the same directory as this script.
use util_daikon;

sub usage () {
    print STDERR
	"Usage: extract_vars.pl [OPTIONS] DTRACE_FILES [DECL_FILES]\n",
	"If no DECL_FILES are given, the declarations in DTRACE_FILES are used.\n",
	"Reads compressed (gzipped) or uncompressed dtrace files\n",
	"Options:\n",
	" -a, --algorithm ALG\n",
	"        ALG specifies an implementation of a clustering algorithm.\n",
	"        Current options are 'km' (for kmeans), 'hierarchical',\n",
	"        and 'xm' (for xmeans). Default is xmeans.\n",
	;
} # usage

# die gracefully while printing the usage.
sub dieusage ( $ ) {
  my ($msg) = @_;
  if ($msg !~ /^\s*$/) {
    print STDERR "$msg\n";
  }
  &usage();
  croak;
}				# dieusage


srand(1);
my %nvars_to_maxsamples = ();
my %pptname_to_fhandles = (); # PPTNAME -> FILEHANDLE

# PPTNAME -> NUM (# variables to be clustered at that ppt)
my %pptname_to_nvars = ();

# PPTNAME -> ARRAY[<PPTNAME, INVOCATION_NONCE, @VAL>]
# each pptname is mapped to an array of its executions.
my %pptname_to_vararrays = ();

# PPTNAME -> ARRAY[VARNAME]
# each pptname is mapped to an array of the variables at that ppt
# which are Objects. These are represented by hashcodes and are not
# included in the clustering.
my %pptname_to_objectvars = ();

# PPTNAME -> ARRAY[INVOCATION_NONCE]
# For the ppts which don't have invocation nonces, this maps the pptname
# to an array of invocation nonces. The nonce starts from 0, and increases
# by 1 anytime the ppt is encountered in the data trace file.
my %pptname_to_nonces = ();

# PPTNAME -> ARRAY[VARNAME]
# keep track of the variable names to be clustered.
my %pptname_to_varnames = ();

# PPTNAME -> ARRAY[VARNAME]
# The names of the variables that appear in each record for the ppt in the
# dtrace file, in order.  Used to detect a dtrace file that does not match
# its declarations.
my %pptname_to_tracevars = ();

# The dtrace file being read, for error messages.
my $current_dtrace_file;

# This option is used to select the actual clustering algorithm
# implementation we are planning to use. It determines the format with
# which the extracted variables will be written to a file to be read
# in by a clustering tool. Each algorithm implementation needs a
# corresponding output subroutine to print out variable values in the
# appropriate format for the clustering tool's input. Different
# clustering implementations could use the same input format.
my $algorithm = "xm"; # currently, alternatives are 'hierarchical', 'xm' and 'km'

my @dtrace_files;		# the .dtrace files
my @decls_files;		# the decls files

while (scalar(@ARGV) > 0) {
  my $arg = shift @ARGV;
  if ($arg eq '-a' || $arg eq '--algorithm') {
    $algorithm = shift @ARGV;
  } elsif ($arg =~ /\.decls/) {
    push @decls_files, $arg;
  } elsif ( $arg =~/\.dtrace/ ) {
    push @dtrace_files, $arg;
  } else {
    &dieusage("Unrecognized argument \"$arg\"");
  }
}

if (!($algorithm eq 'km' || $algorithm eq 'hierarchical' || $algorithm eq 'xm')) {
  dieusage("Bad output format $algorithm");
}
if (scalar(@dtrace_files) == 0) {
    &dieusage("No dtrace files specified");
}
if (scalar(@decls_files) == 0) {
    # The declarations are in the dtrace files.
    @decls_files = @dtrace_files;
}


foreach my $decls_file (@decls_files) {
    &read_decls_file($decls_file);
}

foreach my $dtrace_file (@dtrace_files) {
  if ($dtrace_file =~ /\.gz/) {
    open (DTRACE, "-|", "zcat", $dtrace_file) || die("couldn't open dtrace file $dtrace_file with zcat\n");
  } else {
    open (DTRACE, $dtrace_file) || die("couldn't open dtrace file $dtrace_file\n");
  }
  $current_dtrace_file = $dtrace_file;

  # print "opened $dtrace_file\n";
  while (defined(my $line = &read_dtrace_line())) {
    if ($line =~ /^ppt\s/) {
      # A declaration in the dtrace file, not an execution.
      &skip_till_next(*DTRACE);
    } elsif ($line =~ /:::/) {
      my $pptname = $line;
      # Trim surrounding whitespace, as read_decls_file does for declarations.
      $pptname =~ s/^\s+|\s+$//g;

      if ($pptname =~ /:::ENTER/ || !(exists $pptname_to_fhandles{$pptname})) {
	&skip_till_next(*DTRACE);
      } else {
	my @ppt_execution = &read_execution($pptname); # [pptname, invocation_nonce, @variable_values]
	push @{$pptname_to_vararrays{$pptname}}, @ppt_execution;
	if ($algorithm eq 'km' || $algorithm eq 'hierarchical') {
	  &output_seq(@ppt_execution);
	} elsif ($algorithm eq 'xm') {
	  &output_xmeans(@ppt_execution);
	} else {
	  croak("bad output format $algorithm");
	}
      }
    }
  }
  # Closing the file resets the line number, $., and reports a zcat failure.
  close(DTRACE) || die("couldn't read dtrace file $dtrace_file\n");
}

# close all open filehandles
foreach my $pptname (keys %pptname_to_fhandles) {
  *FH = $pptname_to_fhandles{$pptname};
  close FH;
}

foreach my $pptname (keys %pptname_to_nvars) {
  if (!exists $pptname_to_vararrays{$pptname}) {
    my $to_delete = &cleanup_pptname($pptname);
    $to_delete = "$to_delete.runcluster_temp";
    unlink ($to_delete);
    # Does this mean there were no executions of the program point? -MDE
    # print "deleting $to_delete because no data\n";
  }
}

&sample_large_ppts();

exit();

####################### subroutines ###################

sub sample_large_ppts () {
# so far, memory has not been a problem. If it turns out to be a
# problem, we can read trace file again and printing only the sampled
# invocations, instead of saving all the values in
# %pptname_to_vararrays

  # sample limits for clustering algorithm implementations.
  if ($algorithm eq 'hierarchical') {
    # hierarchical implementation can't handle as much data.
    %nvars_to_maxsamples = (1, 1500, 2, 1500, 3, 1500 , 4, 1200, 5, 1000, 6, 900);
  } elsif ($algorithm eq 'km' || $algorithm eq 'xm')  {
    %nvars_to_maxsamples = (1, 6000, 2, 5000);
  }

  foreach my $pptname (keys %pptname_to_vararrays) {
    my $num = $pptname_to_nvars{$pptname};
    my $maxsamples;		# sample limit for this ppt.
    if (exists $nvars_to_maxsamples{$num}) {
      $maxsamples = $nvars_to_maxsamples{$num};
    } elsif ($algorithm eq 'hierarchical') {
      $maxsamples = 600;
    } elsif ($algorithm eq 'km' || $algorithm eq 'xm') {
      $maxsamples = 4000;
    } else {
      croak("bad output format $algorithm");
    }

    # find the number of samples for this program point
    my $temp = scalar( @{$pptname_to_vararrays{$pptname}} );
    my $nsamples = $temp/($num + 2);

    # if the number of samples is too large, sample.
    if ($nsamples > $maxsamples) {
      my @samples = &get_random_numbers($maxsamples, $nsamples);

      # open a file and print, but first clobber the original one
      my $pptfilename = &cleanup_pptname($pptname);
      my $old = "$pptfilename.runcluster_temp";
      unlink $old;
      my $new_filename = $pptfilename.".runcluster_temp.samp";
      if ($algorithm eq 'km' || $algorithm eq 'hierarchical') {
	&open_file_for_output_seq($pptname, $new_filename);
      } elsif ($algorithm eq 'xm') {
	&open_file_for_output_xmeans($pptname, $new_filename);
      } else {
	croak("bad output format $algorithm");
      }

      # vararray contains the pptname and the invoc, in addition to
      # the variable values
      my $block_size = $pptname_to_nvars{$pptname} + 2;

      for (my $i = 0; $i < $maxsamples; $i++) {
	my $start = $samples[$i] * $block_size;
	my $end = $start + $block_size - 1;

	my @invocation_slice = ();

	for (my $j = $start; $j <= $end; $j++) {
	  push @invocation_slice, $pptname_to_vararrays{$pptname}[$j];
	}
	if ($algorithm eq 'km' || $algorithm eq 'hierarchical') {
	  &output_seq(@invocation_slice);
	} elsif ($algorithm eq 'xm') {
	  &output_xmeans(@invocation_slice);
	} else {
	  croak("bad output format $algorithm");
	}
      }
    }
  }
}

# reads a paragraph of a dtrace file (an execution) and returns an
# array in the format [pptname, invocation_nonce, @variable_values]
sub read_execution ( $ ) {
  my @vararray = ();
  my @objarray;

  my $pptname = $_[0];
  # the pptname is the first element in the array. The variables follow it
  push @vararray, $pptname;

  # find out what the Object variables are for this ppt
  if (exists $pptname_to_objectvars{$pptname}) {
    @objarray = @{$pptname_to_objectvars{$pptname}};
  }

  my ($varname, $value);

  $varname = &read_dtrace_line();
  if (!defined($varname) || $varname !~ /this.invocation.nonce/) {
    $pptname_to_nonces{$pptname}++;
    push @vararray, $pptname_to_nonces{$pptname};
  } else {
    $value = &read_record_line($pptname, "value of this_invocation_nonce");
    push @vararray, $value;
    $varname = &read_dtrace_line();
  }

  # get the values of the variables at this ppt that we want to cluster
  my @tracevars = @{$pptname_to_tracevars{$pptname}};
  my $varindex = 0;
  while (defined($varname) && $varname !~ /^$/) {
    chomp( $varname );
    # Like Daikon, ignore whitespace around a variable name.
    $varname =~ s/^\s+|\s+$//g;
    if ($varindex >= scalar(@tracevars)) {
      &die_trace_mismatch($pptname, "end of record", $varname);
    }
    if ($varname ne $tracevars[$varindex]) {
      &die_trace_mismatch($pptname, "variable $tracevars[$varindex]", $varname);
    }
    $varindex++;
    $value = &read_record_line($pptname, "value of $varname");

    # see if the variable is an Object variable
    my $object = 0;
    if (scalar(@objarray) > 0) {
      foreach my $variablename (@objarray) {
	if ($variablename eq $varname) {
	  $object = 1;
	}
      }
    }

    if ($object) {
      if ($value =~ /null/) {
	$value = -5;
      } elsif ($value =~ /missing/) {
	$value = 0;
      } else {
	$value = 10;
      }
    }

    $value =~ s/false/-10/;
    $value =~ s/true/10/;
    $value =~ s/null/0/;
    $value =~ s/missing/-11111/;
    $value =~ s/NaN/1e10/;
    my $mod = &read_record_line($pptname, "modbit of $varname"); # unused

    # extract variables to be clustered.
    if ( exists $pptname_to_varnames{$pptname}{$varname}) {
      push @vararray, $value;
    }

    $varname = &read_dtrace_line();
  }
  if ($varindex < scalar(@tracevars)) {
    &die_trace_mismatch($pptname, "variable $tracevars[$varindex]",
                        defined($varname) ? "end of record" : "end of file");
  }
  return @vararray;
}

# Read and return the next line of the dtrace file, or undef at the end of
# the file.  Like Daikon, accept CRLF line terminators:  a returned line ends
# with "\n" alone.
sub read_dtrace_line () {
  my $line = <DTRACE>;
  if (defined($line)) {
    $line =~ s/\r\n\z/\n/;
  }
  return $line;
}

# Read and return the next line of the current record of the dtrace file,
# without its line terminator.  Dies if the record or the file has ended.
# Arguments are the program point name and a description of the expected line.
sub read_record_line ( $$ ) {
  my ($pptname, $expected) = @_;
  my $line = &read_dtrace_line();
  if (!defined($line)) {
    &die_trace_mismatch($pptname, $expected, "end of file");
  }
  chomp($line);
  if ($line =~ /^$/) {
    &die_trace_mismatch($pptname, $expected, "end of record");
  }
  return $line;
}

# Die with a message saying that the dtrace file does not match the
# declarations.  Arguments are the program point name, a description of what
# was expected, and what was found.
sub die_trace_mismatch ( $$$ ) {
  my ($pptname, $expected, $found) = @_;
  die("$current_dtrace_file line $.: expected $expected, got $found for program point $pptname\n");
}

sub open_file_for_output_seq ( $$ ) {
  # Prep the file for writing the variable values. Now it just prints the
  # number of variables at this program point.
  my ($pptname, $pptfilename) = @_;

  # create a filehandle for this program point
  my $nvars = $pptname_to_nvars{$pptname};
  if ($nvars > 0) {
    local *FNAME;
    open(FNAME, ">$pptfilename") || die("couldn't open $pptfilename for writing\n");
    my $fhandle = *FNAME;
    $pptname_to_fhandles{$pptname} = $fhandle;
    print $fhandle "$nvars\n";
  }
}				# open_file_for_output_seq

# This is for xmeans output. For each execution
# it stores a translation between the sequence
# number of the execution (the order in which it
# appears in the dtrace file, and hence in the file
# we are writing) and the invocation nonce.
my %pptname_to_nonce_translation = ();

sub open_file_for_output_xmeans ( $$ ) {
  # open and prepare a file for writing the variable values for the ppt
  # specified in args(0)

  my ($pptname, $pptfilename) = @_;

  # create a filehandle for this program point and for translation table
  my $nvars = $pptname_to_nvars{$pptname};
  if ($nvars > 0) {

    my $trans = $pptfilename.".trans";
    local *TRANS;
    open (TRANS, ">$trans") || die("couldn't open translation file $trans\n");
    my $fhandle2 = *TRANS;
    $pptname_to_nonce_translation{$pptname} = $fhandle2;

    local *FNAME;
    open(FNAME, ">$pptfilename") || die("couldn't open $pptfilename for writing\n");
    my $fhandle = *FNAME;
    $pptname_to_fhandles{$pptname} = $fhandle;


    print $fhandle "# Generated by extract_vars.pl\n\n";
    for (my $i = 0; $i < $nvars; $i++) {
      print $fhandle "x$i ";
    }
    print $fhandle "\n";
  }
}

# prints out the variable values in column format, one invocation per line
# point1 var1 var2 ... varN
# point2 var1 var2 ... varN
sub output_xmeans ( @ ) {
  my @output_vararray = @_;
  my $output_pptname = $output_vararray[0];
  my $output_nvars = $pptname_to_nvars{$output_pptname};
  my $output_string = "";
  local *FH = $pptname_to_fhandles{$output_pptname};
  local *FH2 = $pptname_to_nonce_translation{$output_pptname};

  ### ignore the invocation nonce (xmeans)
  for (my $k = 1; $k < $output_nvars+1; $k++) {
    $output_string = $output_string.$output_vararray[$k+1]." ";
  }
  chop $output_string;
  print FH "$output_string\n";
  print FH2 "$output_vararray[1]\n"; # print the invocation nonce to the translation table.
}


# prints out the variable values in the following form:
# vector length (N)
# point 1
# var1
# var2
# .
# .
# .
# varN
# point 2
# var1
# var2
# .
# .
# .
# varN
# point 3
# .
# .
# .
sub output_seq ( @ ) {
  my @output_vararray = @_;
  my $output_pptname = $output_vararray[0];
  my $output_nvars = $pptname_to_nvars{$output_pptname};
  local *FH = $pptname_to_fhandles{$output_pptname};
  # print the invoc nonce in addition to the variables.
  for (my $k = 0; $k < $output_nvars+1; $k++) {
    print FH "$output_vararray[$k+1]\n";
  }
}

# read an opened file till you reach a blank line, then return
# (used to skip a paragraph of lines).
sub skip_till_next ( * ) {
  local *FHANDLE = $_[0];
  while (my $line = <FHANDLE>) {
    if ($line =~ /^\s*$/) {
      return;
    }
  }
}				# skip_till_next

# return an array of $target random numbers between 0 (inclusive) and
# $max(exclusive). These are used to sample the invocations at a
# program point.
sub get_random_numbers ( $$ ) {
  my ($target, $max) = @_;
  if ($target < 2*$max) {
    my @list = (0.. $max-1);
    @list = shuffle(@list);
    return @list[0..$target-1];
  } else {
    my $num_selected = 0;
    my @list = ();
    my @selected = ();
    while ($num_selected < $target) {
      my $rand = int(rand($max));
      if ($selected[$rand] != 1) {
	push @list, $rand;
	$num_selected++;
	$selected[$rand] = 1;
      }
    }
    return @list;
  }
}				# get_random_numbers

# read a decls file, figure out the number of variables at each program
# point, and open an output file for each program point.
# The file must be in the version 2 declaration format.  It may be a dtrace
# file that contains declarations, in which case its samples are ignored.
sub read_decls_file ( $ ) {
  my $decls_file = $_[0];
  if ($decls_file =~ /\.gz$/) {
    open(DECL, "-|", "zcat", $decls_file) || &dieusage("cannot read decls file $decls_file with zcat");
  } else {
    open(DECL, $decls_file) || &dieusage("cannot read decls file $decls_file");
  }
  while (<DECL>) {
    my $line = $_;
    if ($line !~ /^ppt\s+(.*?)\s*$/) {
      next;
    }
    my $pptname = &read_decl_ppt($1);

    # extract the variables out of only the EXIT program
    # points. Corresponding ENTER and EXIT invocations must belong to a
    # single cluster, so we can perform clustering on either the ENTER or
    # the EXIT, but not both. We choose the exit program point because it
    # has more variables in scope there (eg. the return variable, etc).
    # OBJECT and CLASS program points are not clustered either:
    # decls-add-cluster.pl does not add the "cluster" variable to their
    # declarations, so dtrace-add-cluster.pl must drop their samples.
    if ($pptname !~ /:::ENTER$/ && $pptname !~ /:::(OBJECT|CLASS)$/) {
      my $pptfilename = &cleanup_pptname($pptname);
      $pptfilename = $pptfilename.".runcluster_temp";
      # The last declaration of a program point is used.  Discard the output
      # for any earlier declaration, which the last one might not replace.
      &discard_output($pptname, $pptfilename);
      if ($algorithm eq 'km' || $algorithm eq 'hierarchical') {
        &open_file_for_output_seq($pptname, $pptfilename);
      } elsif ($algorithm eq 'xm') {
        &open_file_for_output_xmeans($pptname, $pptfilename);
      } else {
        croak("bad output format $algorithm");
      }
    }
  }
  # For a compressed file, closing the pipe reports a zcat failure.
  close(DECL) || die("couldn't read decls file $decls_file\n");
}				# read_decls_file

# Close and remove the output files, if any, for the given program point.
# Arguments are the program point name and its output file name.
sub discard_output ( $$ ) {
  my ($pptname, $pptfilename) = @_;
  if (exists $pptname_to_fhandles{$pptname}) {
    close($pptname_to_fhandles{$pptname});
    delete $pptname_to_fhandles{$pptname};
    unlink($pptfilename);
  }
  if (exists $pptname_to_nonce_translation{$pptname}) {
    close($pptname_to_nonce_translation{$pptname});
    delete $pptname_to_nonce_translation{$pptname};
    unlink("$pptfilename.trans");
  }
}				# discard_output

# Record a declared variable, if it is to be clustered.
# Returns 1 if the variable is to be clustered, otherwise 0.
sub add_decl_var ( $$$ ) {
  my ($pptname, $varname, $rep_type) = @_;
  # Omit .class, arrays, and strings.  An array's contents are named "a[..]"
  # (or "a[]") and have an array rep-type.  An indexed element that is a
  # scalar or an object, such as "this[0]" with rep-type hashcode, is kept.
  if ($varname =~ /\.class/ || $varname =~ /\[(\.\.)?\]/ || $varname =~ /\.toString/
      || $rep_type =~ /\[\]/ || $rep_type =~ /String/) {
    return 0;
  }
  # If the variable is an Object, keep note of that.  Its value is a
  # hashcode, which read_execution converts to a number indicating whether
  # it is null.
  if ($rep_type =~ /hashcode/) {
    push @{$pptname_to_objectvars{$pptname}}, $varname;
  }
  $pptname_to_varnames{$pptname}{$varname} = 1;
  return 1;
}				# add_decl_var

# read a program point declaration.
# The argument is the program point name, from the "ppt" line, which has
# already been read.
sub read_decl_ppt ( $ ) {
  my ($pptname) = @_;
  my $nvars = 0;		# number of variables at the program point
  my $varname;			# the variable currently being read
  my $rep_type = "";		# the rep-type of $varname
  my $is_constant = 0;		# whether $varname has a constant value
  # A ppt may be declared more than once, such as in several decls files.
  # The last declaration is used.
  $pptname_to_tracevars{$pptname} = [];
  delete $pptname_to_varnames{$pptname};
  delete $pptname_to_objectvars{$pptname};
  # Record $varname, which has been completely read.
  my $finish_var = sub {
    # A constant does not appear in the dtrace file.
    if (defined($varname) && !$is_constant) {
      push @{$pptname_to_tracevars{$pptname}}, $varname;
      $nvars += &add_decl_var($pptname, $varname, $rep_type);
    }
  };
  my $line;
  while ( defined($line = <DECL>) && ($line !~ /^\s*$/) ) {
    if ($line =~ /^\s*variable\s+(.*?)\s*$/) {
      $finish_var->();
      $varname = $1;
      $rep_type = "";
      $is_constant = 0;
    } elsif ($line =~ /^\s*rep-type\s+(.*?)\s*$/) {
      $rep_type = $1;
    } elsif ($line =~ /^\s*constant\s/) {
      $is_constant = 1;
    }
  }
  $finish_var->();
  $pptname_to_nvars{$pptname} = $nvars;
  return $pptname;
}				# read_decl_ppt
