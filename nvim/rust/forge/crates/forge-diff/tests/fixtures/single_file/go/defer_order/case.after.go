package archive

import (
	"bufio"
	"os"
)

func writeLog(file *os.File, line string) {
	output := bufio.NewWriter(file)
	defer file.Close()
	defer output.Flush()
	output.WriteString(line)
}
