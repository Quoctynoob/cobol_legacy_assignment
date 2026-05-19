identification division.
program-id. statmeasure.

environment division.
input-output section.
file-control.
    select data-file assign to user-filename
        organization is line sequential
        file status is file-check.

data division.
file section.
fd data-file.
01 file-line pic x(80).

working-storage section.
*> file stuff
77 user-filename pic x(100).
77 file-check pic xx.
77 end-of-file pic 9 value 0.
77 raw-text pic x(20).
77 parsed-number pic 9(8).

*> core stats
77 running-total pic s9(10)v9(2) value 0.
77 value-count pic 9(4) value 0.
77 avg-value pic s9(6)v9(2) value 0.
77 spread pic s9(6)v9(2) value 0.

77 idx pic 9(4) value 0.

*> storage for all values
01 value-array.
    02 stored-val pic s9(6)v9(2) occurs 1000 times.

*> calculation helpers
77 difference pic s9(10)v9(4) value 0.
77 variance-total pic s9(14)v9(2) value 0.

*> advanced calculations
77 geom-avg pic s9(6)v9(2) value 0.
77 harm-avg pic s9(6)v9(2) value 0.
77 quad-mean pic s9(6)v9(2) value 0.
77 recip-total pic s9(10)v9(6) value 0.
77 square-total pic s9(14)v9(2) value 0.

procedure division.
start-program.
    perform ask-for-file
    perform try-open-file
    perform load-values
    
    if value-count > 0 then
        perform compute-basics
        perform compute-extras
        perform print-report
    else
        display "error: no numbers found"
    end-if
    
    close data-file
    stop run.

ask-for-file.
    display "input file: " with no advancing
    accept user-filename from console.

try-open-file.
    open input data-file.
    if file-check not = "00" then
        display "cannot open: " user-filename
        stop run
    end-if.

load-values.
    perform until end-of-file = 1
        read data-file into raw-text
            at end
                move 1 to end-of-file
            not at end
                move function numval(raw-text) to parsed-number
                add 1 to value-count
                if value-count <= 1000 then
                    compute stored-val(value-count) = 
                        parsed-number / 100
                    compute running-total = 
                        running-total + stored-val(value-count)
                end-if
        end-read
    end-perform.

compute-basics.
    compute avg-value = running-total / value-count.
    
    move 0 to variance-total
    perform varying idx from 1 by 1 until idx > value-count
        compute difference = stored-val(idx) - avg-value
        compute variance-total = 
            variance-total + (difference * difference)
    end-perform.
    
    compute spread = (variance-total / value-count) ** 0.5.

compute-extras.
    move 0 to recip-total
    move 0 to square-total
    move 0 to difference
    
    *> loop through all values once
    perform varying idx from 1 by 1 until idx > value-count
        
        *> geometric uses log trick
        compute difference = 
            difference + function log(stored-val(idx))
        
        *> harmonic needs reciprocals
        compute recip-total = 
            recip-total + (1 / stored-val(idx))
        
        *> rms needs squares
        compute square-total = 
            square-total + (stored-val(idx) ** 2)
    end-perform.
    
    compute geom-avg = function exp(difference / value-count)
    compute harm-avg = value-count / recip-total
    compute quad-mean = (square-total / value-count) ** 0.5.

print-report.
    display " ".
    display "statistical summary".
    display "==================".
    display " ".
    display "dataset size: " value-count " values".
    display " ".
    display "central tendency measures:".
    display "  mean (arithmetic): " avg-value.
    display "  mean (geometric):  " geom-avg.
    display "  mean (harmonic):   " harm-avg.
    display " ".
    display "dispersion measures:".
    display "  std deviation:     " spread.
    display "  root mean square:  " quad-mean.
    display " ".
    display "total sum: " running-total.
    display " ".