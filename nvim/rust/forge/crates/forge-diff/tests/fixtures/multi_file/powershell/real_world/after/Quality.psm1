using module ./Network.psm1
using namespace System.Collections.Generic

Set-StrictMode -Version Latest

class GaugeAudit {
    [Gauge] $Station
    [int] $Measured
    [int] $Estimated
    [int] $Offline
    [long] $Missed
    [Observation] $Peak
    [Observation] $Latest
    hidden [bool] $IncludeEstimates

    GaugeAudit([Gauge] $Station, [bool] $IncludeEstimates) {
        $this.Station = $Station
        $this.IncludeEstimates = $IncludeEstimates
    }

    [void] Observe([Observation] $Sample) {
        if ($this.Station.Code -ne $Sample.Station.Code) { throw 'Gauge mismatch' }
        if ($null -ne $this.Latest) {
            $elapsed = $Sample.At - $this.Latest.At
            if ($elapsed.Ticks -le 0) { throw "Out-of-order sample $Sample" }
            $this.Missed += [Math]::Ceiling($elapsed.Ticks / $this.Station.Interval.Ticks) - 1
        }

        $this.Latest = $Sample
        switch ($Sample.Quality) {
            Measured { $this.Measured++ }
            Estimated { $this.Estimated++ }
            Offline { $this.Offline++ }
        }

        if ($null -eq $Sample.Height) { return }
        if ($Sample.Quality -eq [ReadingQuality]::Estimated -and -not $this.IncludeEstimates) { return }
        if ($null -eq $this.Peak -or $Sample.Height -ge $this.Peak.Height) {
            $this.Peak = $Sample
        }
    }

    [double] CoveragePercent() {
        $expected = $this.Measured + $this.Estimated + $this.Offline + $this.Missed
        if ($expected -eq 0) { return 0 }
        return [Math]::Round(100.0 * $this.Measured / $expected, 2)
    }
}

function Measure-GaugeQuality {
    <#
    .SYNOPSIS
    Count missing intervals separately from explicit offline observations.
    .EXAMPLE
    Get-Gauge | Import-Observation | Measure-GaugeQuality -IncludeEstimates
    #>
    [CmdletBinding()]
    [OutputType([GaugeAudit])]
    param(
        [Parameter(Mandatory, ValueFromPipeline)]
        [Observation] $Sample,

        [switch] $IncludeEstimates
    )

    begin {
        $audits = [ordered]@{}
    }
    process {
        $code = $Sample.Station.Code
        if (-not $audits.Contains($code)) {
            $audits[$code] = [GaugeAudit]::new($Sample.Station, $IncludeEstimates.IsPresent)
        }
        $audits[$code].Observe($Sample)
    }
    end {
        foreach ($audit in $audits.Values) { $audit }
    }
}

filter Select-FieldIssue {
    param([ValidateRange(0, 100)] [double] $Target = 98)

    if ($_.Missed -gt 0 -or $_.Offline -gt 0 -or $_.CoveragePercent() -lt $Target) {
        $_
    }
}

function ConvertTo-DeskRow {
    [CmdletBinding()]
    param(
        [Parameter(Mandatory, ValueFromPipeline)]
        [GaugeAudit] $Audit
    )
    process {
        $peak = if ($null -ne $Audit.Peak) {
            '{0:F3} m · {1}' -f $Audit.Peak.Height, $Audit.Peak.Classify()
        }
        else { 'No eligible sample' }

        [pscustomobject][ordered]@{
            Station = $Audit.Station.ToString()
            LastUTC = $Audit.Latest.At.UtcDateTime.ToString('HH:mm')
            Band = $Audit.Latest.Classify()
            Peak = $peak
            MeasuredPercent = $Audit.CoveragePercent()
            Estimates = $Audit.Estimated
            Offline = $Audit.Offline
            Missing = $Audit.Missed
            Measured = $Audit.Measured
        }
    }
}

Export-ModuleMember -Function Measure-GaugeQuality, Select-FieldIssue, ConvertTo-DeskRow
