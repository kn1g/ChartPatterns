#include <Rcpp.h>
#include <queue>
#include <vector>
#include <limits>
#include <algorithm>
using namespace Rcpp;

// Struktur zur Repräsentation eines Segments zwischen zwei PIPs
struct Segment {
  int start;      // Index des linken Endpunkts (PIP)
  int end;        // Index des rechten Endpunkts (PIP)
  double error;   // Maximale quadratische Abweichung (Fehler) in diesem Segment
  int maxIndex;   // Index, bei dem der Fehler maximal ist
};

// Vergleichsfunktion für die Priority Queue: Höchster Fehler zuerst
struct SegmentCompare {
  bool operator()(const Segment& a, const Segment& b) const {
    return a.error < b.error;
  }
};

// Berechnet in einem Segment [start, end] (exklusive Endpunkte) den quadratischen Fehler 
// zwischen den Originalwerten y und der linearen Interpolation zwischen (x[start], y[start]) und (x[end], y[end]).
// Liefert den maximalen Fehler (Error) und den zugehörigen Index (maxIndex) zurück.
double computeSegmentError(const std::vector<double>& x, const std::vector<double>& y, 
                           int start, int end, int &maxIndex) {
  double x1 = x[start], y1 = y[start];
  double x2 = x[end], y2 = y[end];
  double dx = x2 - x1;
  if (dx == 0) dx = 1e-10;  // Absicherung gegen Division durch 0
  double slope = (y2 - y1) / dx;
  double maxError = 0.0;
  maxIndex = -1;
  for (int i = start + 1; i < end; i++) {
    double interp = slope * (x[i] - x1) + y1;
    double error = (y[i] - interp) * (y[i] - interp);
    if (error > maxError) {
      maxError = error;
      maxIndex = i;
    }
  }
  return maxError;
}

// [[Rcpp::export]]
IntegerVector findPIPSelective(NumericVector x, NumericVector y) {
  int n = x.size();
  int ny = y.size();
  
  if(n < 2 | n != ny) {
    stop("Dataset must have at least two points");
  }
  
  // Umwandeln in std::vector zur schnelleren Verarbeitung
  std::vector<double> xvec(x.begin(), x.end());
  std::vector<double> yvec(y.begin(), y.end());
  
  // Initialisiere das Ergebnisvektor (Länge = n) mit -1 wie im Originalcode
  IntegerVector outResult(n, -1);
  outResult[0] = 0;
  outResult[1] = n - 1;
  
  // Priority Queue für Segmente (höchster Fehler zuerst)
  std::priority_queue<Segment, std::vector<Segment>, SegmentCompare> segQueue;
  
  // Initiales Segment von Index 0 bis n-1
  int maxIdx;
  double err = computeSegmentError(xvec, yvec, 0, n - 1, maxIdx);
  Segment initSeg;
  initSeg.start = 0;
  initSeg.end = n - 1;
  initSeg.error = err;
  initSeg.maxIndex = maxIdx;
  segQueue.push(initSeg);
  
  // Die Originalfunktion läuft von z=2 bis z < n. In jeder Iteration wird der Punkt
  // mit dem maximalen Fehler (über alle Punkte) als neuer PIP gewählt und in outResult[z] 
  // abgelegt. Falls kein signifikanter Fehler mehr gefunden wird (maxIndex == -1 oder error == 0),
  // wird vorzeitig zurückgegeben.
  for (int z = 2; z < n; z++) {
    if (segQueue.empty()) break; // Keine weiteren Segmente
    Segment seg = segQueue.top();
    segQueue.pop();
    
    // Falls kein neuer PIP gefunden wurde, entspricht newPIP == -1 oder der Fehler ist 0
    if (seg.maxIndex == -1 || seg.error == 0) {
      break;
    }
    
    int newPIP = seg.maxIndex;
    outResult[z] = newPIP;
    
    // Nun teilen wir das aktuelle Segment in zwei Teilsegmente:
    // [seg.start, newPIP] und [newPIP, seg.end]
    if (newPIP - seg.start > 1) { // Es gibt mindestens einen inneren Punkt
      int maxIdxLeft;
      double errLeft = computeSegmentError(xvec, yvec, seg.start, newPIP, maxIdxLeft);
      Segment leftSeg;
      leftSeg.start = seg.start;
      leftSeg.end = newPIP;
      leftSeg.error = errLeft;
      leftSeg.maxIndex = maxIdxLeft;
      segQueue.push(leftSeg);
    }
    if (seg.end - newPIP > 1) {
      int maxIdxRight;
      double errRight = computeSegmentError(xvec, yvec, newPIP, seg.end, maxIdxRight);
      Segment rightSeg;
      rightSeg.start = newPIP;
      rightSeg.end = seg.end;
      rightSeg.error = errRight;
      rightSeg.maxIndex = maxIdxRight;
      segQueue.push(rightSeg);
    }
  }
  
  return outResult;
}
