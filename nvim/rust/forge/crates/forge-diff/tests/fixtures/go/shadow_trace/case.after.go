package trace

import "fmt"

func report(cause error, history []error) {
	for _, err := range history {
		fmt.Println("previous", err)
	}
	fmt.Println("latest", cause)
}
