#!/bin/sh
DISK=`basename $1 .ydsk`
echo "mkdir disks/$DISK"
mkdir disks/$DISK
echo 'printf "cp -c -s *: u:disks/$DISK" | ./cdm $1'
printf "cp -c -s *: u:disks/$DISK" | ./cdm $1
