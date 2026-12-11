% compMRS_makeBasis.m
% Georg Oeltzschner, Johns Hopkins University 2026.
%
% USAGE:
% RF = io_makeBasis(rawFolder, outfile, vendor, seq, te, linewidth, excludeMMLip);
%
% DESCRIPTION:
% Converts a folder of individually simulated metabolite/MM/lipid basis
% FIDs (LCModel .RAW format, one metabolite per file, as produced by the
% FID-A/Simpson-Near MATLAB simulation program) into a single LCModel
% .basis file.
%
% Each input .RAW file is read with io_readlcmraw(filename,'raw'). Files
% are processed in alphabetical order by filename, which also determines
% the order of the $BASIS blocks written to the output file.
%
% INPUTS:
% rawFolder     = Path to a folder containing one .RAW file per
%                 metabolite/MM/lipid basis function.
% outfile       = Path and name of the output LCModel .basis file.
% vendor        = String with vendor name, used for the IDBASI field.
% seq           = Name of the sequence.
% te            = (Optional) Echo time in ms. If omitted or empty, TE is
%                 parsed from the 'Comment' header line of each .RAW file
%                 (e.g. 'echo time 11.12 ms'). An error is raised if te is
%                 omitted and cannot be parsed from any file.
% linewidth     = (Optional) Linewidth in Hz, used to compute the global
%                 FWHMBA field. If omitted or empty, it is parsed from the
%                 'Apodization' header line of a reference metabolite
%                 (Cr, if present in the folder; otherwise the first file
%                 in alphabetical order). An error is raised if linewidth
%                 is omitted and cannot be parsed.
% excludeMMLip  = (Optional) If true, exclude files whose name starts
%                 with 'MM' or 'Lip' (case-sensitive prefix match) from
%                 the conversion. Default = false.
%
% OUTPUTS:
% RF            = Real/imaginary data of the last basis function written
%                  to the .basis file (unused, but the .basis file is
%                  created as a side effect).

function RF = io_makeBasis(rawFolder, outfile, vendor, seq, te, linewidth, excludeMMLip)

if nargin < 7 || isempty(excludeMMLip)
    excludeMMLip = false;
end
if nargin < 6
    linewidth = [];
end
if nargin < 5
    te = [];
end

% Gather .RAW files (case-insensitive extension), sorted alphabetically
listing = [dir(fullfile(rawFolder, '*.raw')); dir(fullfile(rawFolder, '*.RAW'))];
[~, uniqueIdx] = unique({listing.name});
listing = listing(uniqueIdx);
[~, sortIdx] = sort(lower({listing.name}));
listing = listing(sortIdx);

if excludeMMLip
    keep = ~startsWith({listing.name}, 'MM') & ~startsWith({listing.name}, 'Lip');
    listing = listing(keep);
end

if isempty(listing)
    error('No .RAW files found in %s (after exclusion filter, if applied).', rawFolder);
end

nMets = length(listing);
names = cell(1, nMets);
data  = cell(1, nMets);
for kk = 1:nMets
    names{kk} = regexprep(listing(kk).name, '\.[Rr][Aa][Ww]$', '');
    data{kk}  = io_readlcmraw(fullfile(rawFolder, listing(kk).name), 'raw');
end

% Check consistency of Bo, vector size, and spectral width across files
ref = data{1};
for kk = 2:nMets
    if abs(data{kk}.Bo - ref.Bo) > 1e-3
        error('Inconsistent B0 field between %s and %s.', listing(1).name, listing(kk).name);
    end
    if any(data{kk}.sz ~= ref.sz)
        error('Inconsistent vector size between %s and %s.', listing(1).name, listing(kk).name);
    end
    if abs(data{kk}.spectralwidth - ref.spectralwidth) > 1e-3
        error('Inconsistent spectral width between %s and %s.', listing(1).name, listing(kk).name);
    end
end

% Determine TE, parsing from header comments if not supplied
if isempty(te)
    teValues = nan(1, nMets);
    for kk = 1:nMets
        hdr = parseRawHeader(fullfile(rawFolder, listing(kk).name));
        teValues(kk) = hdr.te;
    end
    teFound = teValues(~isnan(teValues));
    if isempty(teFound)
        error('Could not parse echo time from any .RAW file header. Please supply the ''te'' input argument.');
    end
    if max(teFound) - min(teFound) > 1e-3
        warning('Parsed echo times are inconsistent across files; using the value from the first file that reported one.');
    end
    te = teFound(1);
end

% Determine linewidth, parsing from a reference metabolite if not supplied
if isempty(linewidth)
    refIdx = find(strcmp(names, 'Cr'), 1);
    if isempty(refIdx)
        refIdx = 1;
    end
    hdr = parseRawHeader(fullfile(rawFolder, listing(refIdx).name));
    if isnan(hdr.apod)
        error('Could not parse apodization/linewidth from the header of %s. Please supply the ''linewidth'' input argument.', listing(refIdx).name);
    end
    linewidth = hdr.apod;
end

% Assemble the combined basis struct
Bo = ref.Bo;
dwelltime = 1/ref.spectralwidth;
centerFreq = 4.65; % matches the ppm reference assumed by io_readlcmraw('raw')

basisSet.Bo = Bo;
basisSet.dwelltime = dwelltime;
basisSet.spectralwidth = ref.spectralwidth;
basisSet.sz = [ref.sz(1) nMets];
basisSet.t = ref.t;
basisSet.te = te;
basisSet.linewidth = linewidth;
basisSet.centerFreq = centerFreq;
basisSet.seq = seq;
basisSet.name = names;
basisSet.nMets = nMets;
basisSet.fids = zeros(ref.sz(1), nMets);
for kk = 1:nMets
    basisSet.fids(:, kk) = data{kk}.fids;
end

%write to .basis file
HZPPPM = 42.577*Bo;
FWHMBA = basisSet.linewidth/HZPPPM;
ECHOT  = basisSet.te;
BADELT = basisSet.dwelltime;
NDATAB = basisSet.sz(1);

fid = fopen(outfile, 'w+');
fprintf(fid, ' $SEQPAR');
fprintf(fid, '\n FWHMBA = %5.6f,', FWHMBA);
fprintf(fid, '\n HZPPPM = %5.6f,', HZPPPM);
fprintf(fid, '\n ECHOT = %2.2f,', ECHOT);
fprintf(fid, '\n SEQ = ''%s''', seq);
fprintf(fid, '\n $END');
fprintf(fid, '\n $BASIS1');
fprintf(fid, '\n IDBASI = ''%s'',', [vendor ' ' seq ' ' num2str(ECHOT) ' ms']);
fprintf(fid, '\n FMTBAS = ''(2E15.6)'',');
fprintf(fid, '\n BADELT = %5.6f,', BADELT);
fprintf(fid, '\n NDATAB = %i', NDATAB);
fprintf(fid, '\n $END\n');
for kk = 1:nMets
    RF = shiftCenterFreq(basisSet.fids(:, kk), basisSet.t, Bo, centerFreq);
    fprintf(fid, ' $NMUSED');
    fprintf(fid, '\n XTRASH = %2.2f', 0);
    fprintf(fid, '\n $END');
    fprintf(fid, '\n $BASIS');
    fprintf(fid, '\n ID = ''%s'',', basisSet.name{kk});
    fprintf(fid, '\n METABO = ''%s'',', basisSet.name{kk});
    fprintf(fid, '\n CONC = 1.,');
    fprintf(fid, '\n TRAMP = 1.,');
    fprintf(fid, '\n VOLUME = 1.,');
    fprintf(fid, '\n ISHIFT = 0');
    fprintf(fid, '\n $END\n');
    fprintf(fid, ' %7.6e  %7.6e\n', RF');
end

fclose(fid);

end


function [hdr] = parseRawHeader(filename)
% Parses the free-text header of a .RAW file (before the $NMID block) for
% an echo time (from a 'Comment' line, e.g. 'echo time 11.12 ms') and an
% apodization/linewidth value (from an 'Apodization = X Hz' line). Returns
% NaN for either field if it cannot be found.

hdr.te = NaN;
hdr.apod = NaN;

fid = fopen(filename);
line = fgets(fid);
while ischar(line) && ~contains(line, '$NMID')
    teMatch = regexpi(line, 'echo time\s*([\d.]+)\s*ms', 'tokens');
    if ~isempty(teMatch)
        hdr.te = str2double(teMatch{1}{1});
    end
    apodMatch = regexpi(line, 'Apodization\s*=\s*([\d.]+)', 'tokens');
    if ~isempty(apodMatch)
        hdr.apod = str2double(apodMatch{1}{1});
    end
    line = fgets(fid);
end
fclose(fid);

end


function [RF] = shiftCenterFreq(fids, t, Bo, centerFreq)
% Frequency-corrects a single basis FID so its center frequency aligns with
% the 4.68 ppm convention expected by LCModel, and takes the complex
% conjugate (LCModel's sense of rotation is opposite to FID-A's).

hzpppm = Bo*42.577;
f = (4.68 - centerFreq)*hzpppm;
fids = fids.*exp(-1i*t(:)*f*2*pi);
fids = conj(fids);
specs = fft(fids);
RF = zeros(length(specs), 2);
RF(:, 1) = real(specs);
RF(:, 2) = imag(specs);

end
