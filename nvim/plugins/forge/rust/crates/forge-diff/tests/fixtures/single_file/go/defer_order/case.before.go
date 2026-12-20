package archive

import (
	"bufio"
	"os"
)

func writeLog(file *os.File, line string) {
	output := bufio.NewWriter(file)
	defer output.Flush()
	defer file.Close()
	output.WriteString(line)
}
