using namespace System.Globalization
using namespace System.Collections.Generic

Set-StrictMode -Version Latest

enum ReadingQuality {
    Measured
    Estimated
    Offline
}

enum Band {
    Unknown
    Normal
    Warning
    Critical
}

class Gauge {
    [string] $Code
    [string] $Name
    [TimeSpan] $Interval
    [bool] $Enabled
    [string] $Maintenance
    hidden [decimal] $Warning
    hidden [decimal] $Critical

    Gauge([psobject] $Definition) {
        if ($Definition.interval -le 0 -or $Definition.levels.warning -ge $Definition.levels.critical) {
            throw "Invalid station policy for $($Definition.code)"
        }

        $this.Code = $Definition.code
        $this.Name = $Definition.name
        $this.Interval = [TimeSpan]::FromMinutes($Definition.interval)
        $this.Enabled = $Definition.enabled
        $this.Maintenance = $Definition.maintenance
        $this.Warning = $Definition.levels.warning
        $this.Critical = $Definition.levels.critical
    }

    [Band] BandForHeight([decimal] $Height) {
        if ($Height -ge $this.Critical) { return [Band]::Critical }
        if ($Height -ge $this.Warning) { return [Band]::Warning }
        return [Band]::Normal
    }

    [string] ToString() {
        return '{0} · {1}' -f $this.Code, $this.Name
    }
}

class Observation {
    [Gauge] $Station
    [DateTimeOffset] $At
    [Nullable[decimal]] $Height
    [ReadingQuality] $Quality

    Observation([Gauge] $Station, [DateTimeOffset] $At) {
        $this.Station = $Station
        $this.At = $At
        $this.Quality = [ReadingQuality]::Offline
    }

    Observation(
        [Gauge] $Station,
        [DateTimeOffset] $At,
        [decimal] $Height,
        [ReadingQuality] $Quality
    ) {
        if ($Quality -eq [ReadingQuality]::Offline) {
            throw 'An offline reading cannot have a height'
        }

        $this.Station = $Station
        $this.At = $At
        $this.Height = $Height
        $this.Quality = $Quality
    }

    [Band] Classify() {
        if ($null -eq $this.Height) { return [Band]::Unknown }
        return $this.Station.BandForHeight($this.Height)
    }

    [string] ToString() {
        return '{0} {1:u} · {2}' -f $this.Station.Code, $this.At, $this.Classify()
    }
}

function ConvertFrom-SurveyTime {
    param([string] $Stamp)

    [DateTimeOffset]::ParseExact(
        $Stamp,
        "yyyy-MM-dd'T'HH:mm:ss'Z'",
        [CultureInfo]::InvariantCulture,
        [DateTimeStyles]::AssumeUniversal
    )
}

function Import-Observation {
    [CmdletBinding()]
    [OutputType([Observation])]
    param(
        [Parameter(Mandatory, ValueFromPipeline)]
        [Gauge] $Station
    )

    begin {
        $roster = [Dictionary[string, Gauge]]::new([StringComparer]::OrdinalIgnoreCase)
        $path = Join-Path $PSScriptRoot '../../data/levels.csv'
    }
    process {
        $roster.Add($Station.Code, $Station)
    }
    end {
        foreach ($row in Import-Csv -LiteralPath $path -Encoding utf8 -ErrorAction Stop) {
            if (-not $roster.ContainsKey($row.code)) { continue }
            $gauge = $roster[$row.code]
            $at = ConvertFrom-SurveyTime $row.observed_at
            $quality = [ReadingQuality] $row.quality

            if ($quality -eq [ReadingQuality]::Offline) {
                if ($row.height) { throw "Unexpected offline height at $at" }
                [Observation]::new($gauge, $at)
            }
            else {
                $height = [decimal]::Parse($row.height, [CultureInfo]::InvariantCulture)
                [Observation]::new($gauge, $at, $height, $quality)
            }
        }
    }
}

function Get-Gauge {
    <#
    .SYNOPSIS
    Read the field roster in network order, including paused gauges on request.
    #>
    [CmdletBinding(DefaultParameterSetName = 'Active')]
    [OutputType([Gauge])]
    param(
        [Parameter(ParameterSetName = 'Active')]
        [ValidateSet('rain', 'tide', 'wind')]
        [string] $Sensor,

        [Parameter(ParameterSetName = 'All')]
        [switch] $IncludePaused,

        [Parameter(ParameterSetName = 'Named', Mandatory)]
        [ValidateNotNullOrEmpty()]
        [string[]] $Code
    )

    $path = Join-Path $PSScriptRoot '../../json/integration/network.json'
    $network = Get-Content -LiteralPath $path -Raw -Encoding utf8 -ErrorAction Stop | ConvertFrom-Json
    foreach ($definition in $network.stations) {
        switch ($PSCmdlet.ParameterSetName) {
            'Active' {
                if ($definition.enabled -and (-not $Sensor -or $Sensor -in $definition.sensors)) {
                    [Gauge]::new($definition)
                }
            }
            'Named'  { if ($definition.code -in $Code) { [Gauge]::new($definition) } }
            'All'    { if ($IncludePaused -or $definition.enabled) { [Gauge]::new($definition) } }
        }
    }
}

Export-ModuleMember -Function Get-Gauge, Import-Observation
